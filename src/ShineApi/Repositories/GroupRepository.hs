module ShineApi.Repositories.GroupRepository
  ( GroupRepository (..)
  , mkPostgresGroupRepository
  ) where

import Ask
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, addDays, addGregorianMonthsClip, defaultTimeLocale, formatTime, parseTimeM)
import ShineApi.Domain.Group
  ( ActivityLog (..)
  , FeedAgendaItem (..)
  , FeedGroupCard (..)
  , FeedResponse (..)
  , Group (..)
  , GroupError (..)
  , GroupMemberView (..)
  , GroupRoomView (..)
  , Round (..)
  )

data GroupRepository = GroupRepository
  { listForUser :: Int64 -> IO [Group]
  , getFeedForUser :: Int64 -> IO FeedResponse
  , getRoomView :: Int64 -> Int64 -> IO (Either GroupError GroupRoomView)
  , createAtomic :: Int64 -> Text -> Text -> Text -> Int64 -> Maybe Int64 -> Text -> Text -> Int -> Text -> IO Group
  , joinByCodeAtomic :: Int64 -> Text -> IO (Either GroupError Group)
  , startCycleAtomic :: Int64 -> Int64 -> Text -> Maybe Int -> IO (Either GroupError GroupRoomView)
  , listActivity :: Int64 -> Int64 -> IO (Either GroupError [ActivityLog])
  }

newtype ScalarText = ScalarText Text

instance FromSqlRow ScalarText where
  fromSqlRow row = ScalarText <$> col 0 row

newtype ScalarInt64 = ScalarInt64 Int64

instance FromSqlRow ScalarInt64 where
  fromSqlRow row = ScalarInt64 <$> col 0 row

data RawMemberRow = RawMemberRow
  { userId :: !Int64
  , fullName :: !Text
  , avatarUrl :: !Text
  , role :: !Text
  , turnOrder :: !(Maybe Int)
  , trustScore :: !Int
  , contributionId :: !(Maybe Int64)
  , contributionStatus :: !(Maybe Text)
  }

instance FromSqlRow RawMemberRow where
  fromSqlRow row =
    RawMemberRow
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row
      <*> col 3 row
      <*> col 4 row
      <*> col 5 row
      <*> col 6 row
      <*> col 7 row

data RawAgendaRow = RawAgendaRow
  { groupId :: !Int64
  , groupName :: !Text
  , roundId :: !Int64
  , roundNumber :: !Int
  , dueDate :: !Text
  , amountCents :: !Int64
  , currency :: !Text
  , beneficiaryName :: !(Maybe Text)
  , myContributionStatus :: !(Maybe Text)
  }

instance FromSqlRow RawAgendaRow where
  fromSqlRow row =
    RawAgendaRow
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row
      <*> col 3 row
      <*> col 4 row
      <*> col 5 row
      <*> col 6 row
      <*> col 7 row
      <*> col 8 row

groupSelectCols :: Text
groupSelectCols =
  "g.id, g.owner_id, g.name, g.description, g.mode, g.contribution_cents, g.goal_amount_cents, "
    <> "g.currency, g.frequency, g.grace_period_hours, g.status, g.invite_code, "
    <> "to_char(g.created_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')"

roundSelectCols :: Text
roundSelectCols =
  "r.id, r.group_id, r.round_number, r.beneficiary_user_id, r.due_date, r.status, "
    <> "CASE WHEN r.payout_confirmed_at IS NULL THEN NULL ELSE to_char(r.payout_confirmed_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') END"

insertAudit :: DbConnection -> Int64 -> Int64 -> Text -> Text -> IO ()
insertAudit conn gid actorId actType msg = do
  _ <-
    executeSql
      conn
      "INSERT INTO activity_logs (group_id, actor_user_id, action_type, summary) VALUES ($1, $2, $3, $4)"
      [SqlInteger gid, SqlInteger actorId, SqlText actType, SqlText msg]
  pure ()

findMemberRoleConn :: DbConnection -> Int64 -> Int64 -> IO (Maybe Text)
findMemberRoleConn conn gid uid = do
  mRow <-
    queryOne @ScalarText
      conn
      "SELECT role FROM group_members WHERE group_id = $1 AND user_id = $2 LIMIT 1"
      [SqlInteger gid, SqlInteger uid]
  pure $ case mRow of
    Just (ScalarText r) -> Just r
    Nothing -> Nothing

findGroupConn :: DbConnection -> Int64 -> IO (Maybe Group)
findGroupConn conn gid =
  queryOne
    conn
    ("SELECT " <> groupSelectCols <> " FROM groups g WHERE g.id = $1 LIMIT 1")
    [SqlInteger gid]

listRoundsConn :: DbConnection -> Int64 -> IO [Round]
listRoundsConn conn gid =
  queryRows
    conn
    ("SELECT " <> roundSelectCols <> " FROM rounds r WHERE r.group_id = $1 ORDER BY r.round_number ASC")
    [SqlInteger gid]

pickCurrentRound :: [Round] -> Maybe Round
pickCurrentRound rs =
  case filter (\r -> r.status == "OPEN") rs of
    (r : _) -> Just r
    [] -> case filter (\r -> r.status == "UPCOMING") rs of
      (r : _) -> Just r
      [] -> case reverse rs of
        (r : _) -> Just r
        [] -> Nothing

loadMembersForRoundConn :: DbConnection -> Int64 -> Maybe Round -> IO [GroupMemberView]
loadMembersForRoundConn conn gid mRound = do
  let roundIdParam = maybe SqlNull (SqlInteger . (.id)) mRound
      benefId = mRound >>= (.beneficiaryUserId)
  rawRows <-
    queryRows @RawMemberRow
      conn
      ( "SELECT u.id, u.full_name, u.avatar_url, gm.role, gm.turn_order, u.trust_score, c.id, c.status "
          <> "FROM group_members gm "
          <> "JOIN users u ON u.id = gm.user_id "
          <> "LEFT JOIN contributions c ON c.round_id = $2 AND c.user_id = u.id "
          <> "WHERE gm.group_id = $1 "
          <> "ORDER BY COALESCE(gm.turn_order, 9999) ASC, gm.id ASC"
      )
      [SqlInteger gid, roundIdParam]
  pure
    ( map
        ( \r ->
            GroupMemberView
              { userId = r.userId
              , fullName = r.fullName
              , avatarUrl = r.avatarUrl
              , role = r.role
              , turnOrder = r.turnOrder
              , trustScore = r.trustScore
              , isBeneficiary = benefId == Just r.userId
              , contributionId = r.contributionId
              , contributionStatus = r.contributionStatus
              }
        )
        rawRows
    )

buildRoomViewConn :: DbConnection -> Int64 -> Int64 -> IO (Either GroupError GroupRoomView)
buildRoomViewConn conn gid uid = do
  mRole <- findMemberRoleConn conn gid uid
  case mRole of
    Nothing -> pure (Left (GroupForbidden "Vous n'êtes pas membre de cette tontine"))
    Just myRole -> do
      mGrp <- findGroupConn conn gid
      case mGrp of
        Nothing -> pure (Left (GroupNotFound "Tontine introuvable"))
        Just grp -> do
          roundsList <- listRoundsConn conn gid
          let mCurr = pickCurrentRound roundsList
          membersList <- loadMembersForRoundConn conn gid mCurr
          let confirmedCount = length (filter (\m -> m.contributionStatus == Just "CONFIRMED") membersList)
              memberCount = length membersList
              collected = fromIntegral confirmedCount * grp.contributionCents
              expected = fromIntegral memberCount * grp.contributionCents
          pure $
            Right
              GroupRoomView
                { group = grp
                , myRole = myRole
                , currentRound = mCurr
                , rounds = roundsList
                , members = membersList
                , collectedCents = collected
                , expectedCents = expected
                }

computeRoundDueDate :: Day -> Text -> Int -> Text
computeRoundDueDate startDay freq idx =
  let nextDay = case freq of
        "WEEKLY" -> addDays (fromIntegral (idx * 7)) startDay
        "BIWEEKLY" -> addDays (fromIntegral (idx * 14)) startDay
        _ -> addGregorianMonthsClip (fromIntegral idx) startDay
   in T.pack (formatTime defaultTimeLocale "%Y-%m-%d" nextDay)

mkPostgresGroupRepository :: DbHandle -> GroupRepository
mkPostgresGroupRepository db =
  GroupRepository
    { listForUser = \uid -> withDbConnection db $ \conn ->
        queryRows
          conn
          ( "SELECT "
              <> groupSelectCols
              <> " FROM groups g "
              <> "JOIN group_members gm ON gm.group_id = g.id "
              <> "WHERE gm.user_id = $1 ORDER BY g.id DESC"
          )
          [SqlInteger uid]
    , getFeedForUser = \uid -> withDbConnection db $ \conn -> do
        agendaRows <-
          queryRows @RawAgendaRow
            conn
            ( "SELECT g.id, g.name, r.id, r.round_number, r.due_date, g.contribution_cents, g.currency, bu.full_name, c.status "
                <> "FROM group_members gm "
                <> "JOIN groups g ON g.id = gm.group_id "
                <> "JOIN rounds r ON r.group_id = g.id AND r.status = 'OPEN' "
                <> "LEFT JOIN users bu ON bu.id = r.beneficiary_user_id "
                <> "LEFT JOIN contributions c ON c.round_id = r.id AND c.user_id = $1 "
                <> "WHERE gm.user_id = $1 "
                <> "ORDER BY r.due_date ASC, r.id ASC LIMIT 5"
            )
            [SqlInteger uid]
        let agenda =
              map
                ( \a ->
                    FeedAgendaItem
                      { groupId = a.groupId
                      , groupName = a.groupName
                      , roundId = a.roundId
                      , roundNumber = a.roundNumber
                      , dueDate = a.dueDate
                      , amountCents = a.amountCents
                      , currency = a.currency
                      , beneficiaryName = a.beneficiaryName
                      , myContributionStatus = a.myContributionStatus
                      }
                )
                agendaRows
        myGroups <-
          queryRows @Group
            conn
            ( "SELECT "
                <> groupSelectCols
                <> " FROM groups g "
                <> "JOIN group_members gm ON gm.group_id = g.id "
                <> "WHERE gm.user_id = $1 ORDER BY g.id DESC"
            )
            [SqlInteger uid]
        cards <- mapM (buildCard conn) myGroups
        pure FeedResponse {upcomingAgenda = agenda, groups = cards}
    , getRoomView = \gid uid -> withDbConnection db (\conn -> buildRoomViewConn conn gid uid)
    , createAtomic = \ownerUid nameTxt descTxt modeTxt contribCents mGoalCents currTxt freqTxt graceHrs codeTxt ->
        withDbTransaction db $ \conn -> do
          mGrp <-
            queryOne @Group
              conn
              ( "INSERT INTO groups (owner_id, name, description, mode, contribution_cents, goal_amount_cents, currency, frequency, grace_period_hours, invite_code) "
                  <> "VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10) "
                  <> "RETURNING id, owner_id, name, description, mode, contribution_cents, goal_amount_cents, currency, frequency, grace_period_hours, status, invite_code, "
                  <> "to_char(created_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')"
              )
              [ SqlInteger ownerUid
              , SqlText nameTxt
              , SqlText descTxt
              , SqlText modeTxt
              , SqlInteger contribCents
              , toSqlValue mGoalCents
              , SqlText currTxt
              , SqlText freqTxt
              , SqlInteger (fromIntegral graceHrs)
              , SqlText codeTxt
              ]
          case mGrp of
            Nothing -> fail "Failed to create group"
            Just grp -> do
              _ <-
                executeSql
                  conn
                  "INSERT INTO group_members (group_id, user_id, role, turn_order) VALUES ($1, $2, 'OWNER', 1)"
                  [SqlInteger grp.id, SqlInteger ownerUid]
              insertAudit conn grp.id ownerUid "GROUP_CREATED" ("Tontine créée : " <> grp.name)
              pure grp
    , joinByCodeAtomic = \uid rawCode -> withDbTransaction db $ \conn -> do
        mGrp <-
          queryOne @Group
            conn
            ("SELECT " <> groupSelectCols <> " FROM groups g WHERE UPPER(g.invite_code) = UPPER($1) LIMIT 1")
            [SqlText rawCode]
        case mGrp of
          Nothing -> pure (Left (GroupNotFound "Code d'invitation introuvable"))
          Just grp -> do
            mRole <- findMemberRoleConn conn grp.id uid
            case mRole of
              Just _ -> pure (Right grp)
              Nothing
                | grp.status /= "DRAFT" ->
                    pure (Left (GroupConflict "Impossible de rejoindre une tontine déjà démarrée"))
                | otherwise -> do
                    mCount <-
                      queryOne @ScalarInt64
                        conn
                        "SELECT COUNT(*) FROM group_members WHERE group_id = $1"
                        [SqlInteger grp.id]
                    let nextOrder = case mCount of
                          Just (ScalarInt64 c) -> c + 1
                          Nothing -> 1
                    _ <-
                      executeSql
                        conn
                        "INSERT INTO group_members (group_id, user_id, role, turn_order) VALUES ($1, $2, 'MEMBER', $3)"
                        [SqlInteger grp.id, SqlInteger uid, SqlInteger nextOrder]
                    insertAudit conn grp.id uid "MEMBER_JOINED" "Un nouveau membre a rejoint la tontine"
                    pure (Right grp)
    , startCycleAtomic = \gid uid firstDueStr mTotalRounds -> withDbTransaction db $ \conn -> do
        mRole <- findMemberRoleConn conn gid uid
        case mRole of
          Nothing -> pure (Left (GroupForbidden "Vous n'êtes pas membre de cette tontine"))
          Just roleTxt
            | roleTxt /= "OWNER" && roleTxt /= "TREASURER" ->
                pure (Left (GroupForbidden "Seul l'organisateur ou le trésorier peut démarrer le cycle"))
            | otherwise -> do
                mGrp <- findGroupConn conn gid
                case mGrp of
                  Nothing -> pure (Left (GroupNotFound "Tontine introuvable"))
                  Just grp
                    | grp.status /= "DRAFT" ->
                        pure (Left (GroupConflict "Ce cycle a déjà été démarré"))
                    | otherwise ->
                        case parseTimeM True defaultTimeLocale "%Y-%m-%d" (T.unpack firstDueStr) of
                          Nothing -> pure (Left (GroupBadRequest "firstDueDate doit être au format YYYY-MM-DD"))
                          Just startDay -> do
                            memberRows <-
                              queryRows @ScalarInt64
                                conn
                                "SELECT user_id FROM group_members WHERE group_id = $1 ORDER BY COALESCE(turn_order, 9999) ASC, id ASC"
                                [SqlInteger gid]
                            let memberIds = map (\(ScalarInt64 x) -> x) memberRows
                            if null memberIds
                              then pure (Left (GroupBadRequest "Aucun membre dans cette tontine"))
                              else do
                                let roundCount =
                                      if grp.mode == "ROTATING"
                                        then length memberIds
                                        else max 1 (fromMaybe (length memberIds) mTotalRounds)
                                _ <-
                                  executeSql
                                    conn
                                    "UPDATE groups SET status = 'ACTIVE' WHERE id = $1"
                                    [SqlInteger gid]
                                mapM_
                                  ( \idx -> do
                                      let rNum = idx + 1
                                          rStatus = if idx == 0 then "OPEN" else "UPCOMING"
                                          dueTxt = computeRoundDueDate startDay grp.frequency idx
                                          mBenef =
                                            if grp.mode == "ROTATING"
                                              then Just (memberIds !! (idx `mod` length memberIds))
                                              else Nothing
                                      mRoundId <-
                                        queryOne @ScalarInt64
                                          conn
                                          ( "INSERT INTO rounds (group_id, round_number, beneficiary_user_id, due_date, status) "
                                              <> "VALUES ($1, $2, $3, $4, $5) RETURNING id"
                                          )
                                          [ SqlInteger gid
                                          , SqlInteger (fromIntegral rNum)
                                          , toSqlValue mBenef
                                          , SqlText dueTxt
                                          , SqlText rStatus
                                          ]
                                      case (idx == 0, mRoundId) of
                                        (True, Just (ScalarInt64 rid)) ->
                                          mapM_
                                            ( \mid ->
                                                executeSql
                                                  conn
                                                  "INSERT INTO contributions (round_id, user_id, amount_cents, status) VALUES ($1, $2, $3, 'PENDING')"
                                                  [SqlInteger rid, SqlInteger mid, SqlInteger grp.contributionCents]
                                            )
                                            memberIds
                                        _ -> pure ()
                                  )
                                  [0 .. roundCount - 1]
                                insertAudit conn gid uid "CYCLE_STARTED" ("Cycle démarré (" <> T.pack (show roundCount) <> " tours)")
                                buildRoomViewConn conn gid uid
    , listActivity = \gid uid -> withDbConnection db $ \conn -> do
        mRole <- findMemberRoleConn conn gid uid
        case mRole of
          Nothing -> pure (Left (GroupForbidden "Vous n'êtes pas membre de cette tontine"))
          Just _ -> do
            logs <-
              queryRows @ActivityLog
                conn
                ( "SELECT al.id, al.group_id, al.actor_user_id, COALESCE(u.full_name, 'Système'), al.action_type, al.summary, "
                    <> "to_char(al.created_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') "
                    <> "FROM activity_logs al "
                    <> "LEFT JOIN users u ON u.id = al.actor_user_id "
                    <> "WHERE al.group_id = $1 ORDER BY al.id DESC LIMIT 50"
                )
                [SqlInteger gid]
            pure (Right logs)
    }
  where
    buildCard :: DbConnection -> Group -> IO FeedGroupCard
    buildCard conn grp = do
      roundsList <- listRoundsConn conn grp.id
      let mCurr = pickCurrentRound roundsList
      membersList <- loadMembersForRoundConn conn grp.id mCurr
      let mCount = length membersList
          cCount = length (filter (\m -> m.contributionStatus == Just "CONFIRMED") membersList)
      pure
        FeedGroupCard
          { group = grp
          , memberCount = mCount
          , confirmedCount = cCount
          , potCents = fromIntegral mCount * grp.contributionCents
          , currentRoundNumber = (.roundNumber) <$> mCurr
          , nextDueDate = (.dueDate) <$> mCurr
          , previewMembers = take 5 membersList
          }
