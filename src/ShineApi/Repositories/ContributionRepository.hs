module ShineApi.Repositories.ContributionRepository
  ( ContributionRepository (..)
  , mkPostgresContributionRepository
  ) where

import Ask
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import ShineApi.Domain.Contribution (Contribution (..), ContributionError (..))

data ContributionRepository = ContributionRepository
  { declareAtomic :: Int64 -> Int64 -> Text -> Text -> IO (Either ContributionError Contribution)
  , confirmAtomic :: Int64 -> Int64 -> IO (Either ContributionError Contribution)
  , disputeAtomic :: Int64 -> Int64 -> Text -> IO (Either ContributionError Contribution)
  }

newtype ScalarInt64 = ScalarInt64 Int64

instance FromSqlRow ScalarInt64 where
  fromSqlRow row = ScalarInt64 <$> col 0 row

newtype ScalarText = ScalarText Text

instance FromSqlRow ScalarText where
  fromSqlRow row = ScalarText <$> col 0 row

data ContributionContext = ContributionContext
  { contribution :: !Contribution
  , groupId :: !Int64
  , roundNumber :: !Int
  , beneficiaryUserId :: !(Maybe Int64)
  , groupContributionCents :: !Int64
  }

instance FromSqlRow ContributionContext where
  fromSqlRow row =
    ContributionContext
      <$> ( Contribution
              <$> col 0 row
              <*> col 1 row
              <*> col 2 row
              <*> col 3 row
              <*> col 4 row
              <*> col 5 row
              <*> col 6 row
              <*> col 7 row
              <*> col 8 row
              <*> col 9 row
          )
      <*> col 10 row
      <*> col 11 row
      <*> col 12 row
      <*> col 13 row

contribSelectCols :: Text
contribSelectCols =
  "c.id, c.round_id, c.user_id, c.amount_cents, c.status, c.proof_url, c.payment_ref, c.dispute_reason, "
    <> "CASE WHEN c.declared_at IS NULL THEN NULL ELSE to_char(c.declared_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') END, "
    <> "CASE WHEN c.confirmed_at IS NULL THEN NULL ELSE to_char(c.confirmed_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') END"

loadContextConn :: DbConnection -> Int64 -> IO (Maybe ContributionContext)
loadContextConn conn cid =
  queryOne
    conn
    ( "SELECT "
        <> contribSelectCols
        <> ", r.group_id, r.round_number, r.beneficiary_user_id, g.contribution_cents "
        <> "FROM contributions c "
        <> "JOIN rounds r ON r.id = c.round_id "
        <> "JOIN groups g ON g.id = r.group_id "
        <> "WHERE c.id = $1 LIMIT 1"
    )
    [SqlInteger cid]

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

canValidate :: Maybe Text -> Maybe Int64 -> Int64 -> Bool
canValidate mRole mBenef actorId =
  mRole == Just "OWNER" || mRole == Just "TREASURER" || mBenef == Just actorId

insertAudit :: DbConnection -> Int64 -> Int64 -> Text -> Text -> IO ()
insertAudit conn gid actorId actType msg = do
  _ <-
    executeSql
      conn
      "INSERT INTO activity_logs (group_id, actor_user_id, action_type, summary) VALUES ($1, $2, $3, $4)"
      [SqlInteger gid, SqlInteger actorId, SqlText actType, SqlText msg]
  pure ()

recalcTrustScoreConn :: DbConnection -> Int64 -> IO ()
recalcTrustScoreConn conn uid = do
  _ <-
    executeSql
      conn
      ( "UPDATE users SET trust_score = COALESCE(("
          <> "  SELECT LEAST(100, GREATEST(0, ROUND((COUNT(*) FILTER (WHERE status = 'CONFIRMED')::numeric / NULLIF(COUNT(*), 0)) * 100)::int)) "
          <> "  FROM contributions WHERE user_id = $1 AND status IN ('CONFIRMED', 'LATE', 'DISPUTED')"
          <> "), 100) WHERE id = $1"
      )
      [SqlInteger uid]
  pure ()

maybeAdvanceRoundConn :: DbConnection -> Int64 -> Int64 -> Int64 -> Int64 -> IO ()
maybeAdvanceRoundConn conn gid roundId actorId contribCents = do
  mRemaining <-
    queryOne @ScalarInt64
      conn
      "SELECT COUNT(*) FROM contributions WHERE round_id = $1 AND status <> 'CONFIRMED'"
      [SqlInteger roundId]
  case mRemaining of
    Just (ScalarInt64 0) -> do
      _ <-
        executeSql
          conn
          "UPDATE rounds SET status = 'COMPLETED', payout_confirmed_at = NOW() WHERE id = $1"
          [SqlInteger roundId]
      mNextRound <-
        queryOne @ScalarInt64
          conn
          "SELECT id FROM rounds WHERE group_id = $1 AND status = 'UPCOMING' ORDER BY round_number ASC LIMIT 1"
          [SqlInteger gid]
      case mNextRound of
        Nothing -> do
          _ <- executeSql conn "UPDATE groups SET status = 'COMPLETED' WHERE id = $1" [SqlInteger gid]
          insertAudit conn gid actorId "CYCLE_COMPLETED" "Toutes les cotisations ont été confirmées : cycle terminé !"
        Just (ScalarInt64 nextRid) -> do
          _ <- executeSql conn "UPDATE rounds SET status = 'OPEN' WHERE id = $1" [SqlInteger nextRid]
          memberRows <-
            queryRows @ScalarInt64
              conn
              "SELECT user_id FROM group_members WHERE group_id = $1 ORDER BY id ASC"
              [SqlInteger gid]
          mapM_
            ( \(ScalarInt64 mid) ->
                executeSql
                  conn
                  "INSERT INTO contributions (round_id, user_id, amount_cents, status) VALUES ($1, $2, $3, 'PENDING') ON CONFLICT (round_id, user_id) DO NOTHING"
                  [SqlInteger nextRid, SqlInteger mid, SqlInteger contribCents]
            )
            memberRows
          insertAudit conn gid actorId "ROUND_OPENED" "Tour clôturé et tour suivant ouvert automatiquement"
    _ -> pure ()

mkPostgresContributionRepository :: DbHandle -> ContributionRepository
mkPostgresContributionRepository db =
  ContributionRepository
    { declareAtomic = \cid actorId proofTxt refTxt -> withDbTransaction db $ \conn -> do
        mCtx <- loadContextConn conn cid
        case mCtx of
          Nothing -> pure (Left (ContributionNotFound "Cotisation introuvable"))
          Just ctx
            | ctx.contribution.userId /= actorId ->
                pure (Left (ContributionForbidden "Vous ne pouvez déclarer que votre propre cotisation"))
            | ctx.contribution.status == "CONFIRMED" ->
                pure (Left (ContributionConflict "Cette cotisation est déjà confirmée"))
            | otherwise -> do
                mUpdated <-
                  queryOne @Contribution
                    conn
                    ( "UPDATE contributions SET status = 'DECLARED', proof_url = $2, payment_ref = $3, dispute_reason = '', declared_at = NOW() "
                        <> "WHERE id = $1 RETURNING "
                        <> T.replace "c." "" contribSelectCols
                    )
                    [SqlInteger cid, SqlText proofTxt, SqlText refTxt]
                insertAudit
                  conn
                  ctx.groupId
                  actorId
                  "CONTRIBUTION_DECLARED"
                  ("Cotisation déclarée pour le tour #" <> T.pack (show ctx.roundNumber))
                pure $ case mUpdated of
                  Just updated -> Right updated
                  Nothing -> Left (ContributionNotFound "Cotisation introuvable après mise à jour")
    , confirmAtomic = \cid actorId -> withDbTransaction db $ \conn -> do
        mCtx <- loadContextConn conn cid
        case mCtx of
          Nothing -> pure (Left (ContributionNotFound "Cotisation introuvable"))
          Just ctx -> do
            mRole <- findMemberRoleConn conn ctx.groupId actorId
            if not (canValidate mRole ctx.beneficiaryUserId actorId)
              then pure (Left (ContributionForbidden "Seul le trésorier, l'organisateur ou le bénéficiaire peut confirmer"))
              else
                if ctx.contribution.status == "CONFIRMED"
                  then pure (Left (ContributionConflict "Cette cotisation est déjà confirmée"))
                  else do
                    mUpdated <-
                      queryOne @Contribution
                        conn
                        ( "UPDATE contributions SET status = 'CONFIRMED', dispute_reason = '', confirmed_at = NOW() "
                            <> "WHERE id = $1 RETURNING "
                            <> T.replace "c." "" contribSelectCols
                        )
                        [SqlInteger cid]
                    recalcTrustScoreConn conn ctx.contribution.userId
                    insertAudit
                      conn
                      ctx.groupId
                      actorId
                      "CONTRIBUTION_CONFIRMED"
                      ("Cotisation confirmée pour le tour #" <> T.pack (show ctx.roundNumber))
                    maybeAdvanceRoundConn conn ctx.groupId ctx.contribution.roundId actorId ctx.groupContributionCents
                    pure $ case mUpdated of
                      Just updated -> Right updated
                      Nothing -> Left (ContributionNotFound "Cotisation introuvable après confirmation")
    , disputeAtomic = \cid actorId reasonTxt -> withDbTransaction db $ \conn -> do
        mCtx <- loadContextConn conn cid
        case mCtx of
          Nothing -> pure (Left (ContributionNotFound "Cotisation introuvable"))
          Just ctx -> do
            mRole <- findMemberRoleConn conn ctx.groupId actorId
            if not (canValidate mRole ctx.beneficiaryUserId actorId)
              then pure (Left (ContributionForbidden "Seul le trésorier, l'organisateur ou le bénéficiaire peut contester"))
              else
                if ctx.contribution.status == "CONFIRMED"
                  then pure (Left (ContributionConflict "Impossible de contester une cotisation déjà confirmée"))
                  else do
                    mUpdated <-
                      queryOne @Contribution
                        conn
                        ( "UPDATE contributions SET status = 'DISPUTED', dispute_reason = $2 "
                            <> "WHERE id = $1 RETURNING "
                            <> T.replace "c." "" contribSelectCols
                        )
                        [SqlInteger cid, SqlText reasonTxt]
                    recalcTrustScoreConn conn ctx.contribution.userId
                    insertAudit
                      conn
                      ctx.groupId
                      actorId
                      "CONTRIBUTION_DISPUTED"
                      ("Cotisation contestée (tour #" <> T.pack (show ctx.roundNumber) <> ") : " <> reasonTxt)
                    pure $ case mUpdated of
                      Just updated -> Right updated
                      Nothing -> Left (ContributionNotFound "Cotisation introuvable après contestation")
    }
