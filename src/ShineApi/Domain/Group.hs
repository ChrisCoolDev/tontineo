module ShineApi.Domain.Group
  ( Group (..)
  , GroupMemberView (..)
  , Round (..)
  , ActivityLog (..)
  , CreateGroupInput (..)
  , JoinGroupInput (..)
  , StartGroupInput (..)
  , GroupRoomView (..)
  , FeedAgendaItem (..)
  , FeedGroupCard (..)
  , FeedResponse (..)
  , GroupError (..)
  , validateCreateGroup
  , validateJoinGroup
  , validateStartGroup
  ) where

import Ask
import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import GHC.Generics (Generic)

data Group = Group
  { id :: !Int64
  , ownerId :: !Int64
  , name :: !Text
  , description :: !Text
  , mode :: !Text
  , contributionCents :: !Int64
  , goalAmountCents :: !(Maybe Int64)
  , currency :: !Text
  , frequency :: !Text
  , gracePeriodHours :: !Int
  , status :: !Text
  , inviteCode :: !Text
  , createdAt :: !Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance FromSqlRow Group where
  fromSqlRow row =
    Group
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
      <*> col 10 row
      <*> col 11 row
      <*> col 12 row

-- | Member card tailored for the Clubhouse 3-column squircle avatar grid.
data GroupMemberView = GroupMemberView
  { userId :: !Int64
  , fullName :: !Text
  , avatarUrl :: !Text
  , role :: !Text
  , turnOrder :: !(Maybe Int)
  , trustScore :: !Int
  , isBeneficiary :: !Bool
  , contributionId :: !(Maybe Int64)
  , contributionStatus :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data Round = Round
  { id :: !Int64
  , groupId :: !Int64
  , roundNumber :: !Int
  , beneficiaryUserId :: !(Maybe Int64)
  , dueDate :: !Text
  , status :: !Text
  , payoutConfirmedAt :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance FromSqlRow Round where
  fromSqlRow row =
    Round
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row
      <*> col 3 row
      <*> col 4 row
      <*> col 5 row
      <*> col 6 row

data ActivityLog = ActivityLog
  { id :: !Int64
  , groupId :: !Int64
  , actorUserId :: !(Maybe Int64)
  , actorName :: !Text
  , actionType :: !Text
  , summary :: !Text
  , createdAt :: !Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance FromSqlRow ActivityLog where
  fromSqlRow row =
    ActivityLog
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row
      <*> col 3 row
      <*> col 4 row
      <*> col 5 row
      <*> col 6 row

-- | Payload for the Clubhouse "Room" screen (active tontine circle).
data GroupRoomView = GroupRoomView
  { group :: !Group
  , myRole :: !Text
  , currentRound :: !(Maybe Round)
  , rounds :: ![Round]
  , members :: ![GroupMemberView]
  , collectedCents :: !Int64
  , expectedCents :: !Int64
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Upcoming due item for the Clubhouse warm beige top agenda card.
data FeedAgendaItem = FeedAgendaItem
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
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | White card in the Clubhouse "All rooms" Home Feed.
data FeedGroupCard = FeedGroupCard
  { group :: !Group
  , memberCount :: !Int
  , confirmedCount :: !Int
  , potCents :: !Int64
  , currentRoundNumber :: !(Maybe Int)
  , nextDueDate :: !(Maybe Text)
  , previewMembers :: ![GroupMemberView]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data FeedResponse = FeedResponse
  { upcomingAgenda :: ![FeedAgendaItem]
  , groups :: ![FeedGroupCard]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CreateGroupInput = CreateGroupInput
  { name :: !Text
  , description :: !(Maybe Text)
  , mode :: !Text
  , contributionCents :: !Int64
  , goalAmountCents :: !(Maybe Int64)
  , currency :: !(Maybe Text)
  , frequency :: !Text
  , gracePeriodHours :: !(Maybe Int)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateCreateGroup :: CreateGroupInput -> Validation ValidationErrors CreateGroupInput
validateCreateGroup raw =
  CreateGroupInput
    <$> field "name" [notBlank, minLength 2, maxLength 100] raw.name
    <*> optionalField "description" [maxLength 300] raw.description
    <*> field "mode" [oneOf ["ROTATING", "GOAL"]] raw.mode
    <*> field "contributionCents" [positive, maxValue 100000000] raw.contributionCents
    <*> optionalField "goalAmountCents" [positive, maxValue 1000000000] raw.goalAmountCents
    <*> optionalField "currency" [oneOf ["EUR", "XOF", "XAF", "USD", "CAD", "GBP"]] raw.currency
    <*> field "frequency" [oneOf ["WEEKLY", "BIWEEKLY", "MONTHLY"]] raw.frequency
    <*> optionalField "gracePeriodHours" [minValue 0, maxValue 720] raw.gracePeriodHours

newtype JoinGroupInput = JoinGroupInput
  { inviteCode :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateJoinGroup :: JoinGroupInput -> Validation ValidationErrors JoinGroupInput
validateJoinGroup raw =
  JoinGroupInput
    <$> field "inviteCode" [notBlank, minLength 4, maxLength 20] raw.inviteCode

data StartGroupInput = StartGroupInput
  { firstDueDate :: !Text
  , totalRounds :: !(Maybe Int)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateStartGroup :: StartGroupInput -> Validation ValidationErrors StartGroupInput
validateStartGroup raw =
  StartGroupInput
    <$> field "firstDueDate" [notBlank, lengthBetween 10 32] raw.firstDueDate
    <*> optionalField "totalRounds" [minValue 1, maxValue 60] raw.totalRounds

data GroupError
  = GroupNotFound !Text
  | GroupForbidden !Text
  | GroupConflict !Text
  | GroupBadRequest !Text
  deriving stock (Eq, Show)
