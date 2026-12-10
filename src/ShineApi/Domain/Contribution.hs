module ShineApi.Domain.Contribution
  ( Contribution (..)
  , DeclareContributionInput (..)
  , DisputeContributionInput (..)
  , ContributionError (..)
  , validateDeclareContribution
  , validateDisputeContribution
  ) where

import Ask
import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import GHC.Generics (Generic)

data Contribution = Contribution
  { id :: !Int64
  , roundId :: !Int64
  , userId :: !Int64
  , amountCents :: !Int64
  , status :: !Text
  , proofUrl :: !Text
  , paymentRef :: !Text
  , disputeReason :: !Text
  , declaredAt :: !(Maybe Text)
  , confirmedAt :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance FromSqlRow Contribution where
  fromSqlRow row =
    Contribution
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

data DeclareContributionInput = DeclareContributionInput
  { proofUrl :: !(Maybe Text)
  , paymentRef :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateDeclareContribution :: DeclareContributionInput -> Validation ValidationErrors DeclareContributionInput
validateDeclareContribution raw =
  DeclareContributionInput
    <$> optionalField "proofUrl" [maxLength 400] raw.proofUrl
    <*> optionalField "paymentRef" [maxLength 120] raw.paymentRef

newtype DisputeContributionInput = DisputeContributionInput
  { reason :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateDisputeContribution :: DisputeContributionInput -> Validation ValidationErrors DisputeContributionInput
validateDisputeContribution raw =
  DisputeContributionInput
    <$> field "reason" [notBlank, minLength 3, maxLength 240] raw.reason

data ContributionError
  = ContributionNotFound !Text
  | ContributionForbidden !Text
  | ContributionConflict !Text
  deriving stock (Eq, Show)
