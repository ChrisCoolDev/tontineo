module ShineApi.Domain.User
  ( User (..)
  , UserPublic (..)
  , toUserPublic
  , RegisterInput (..)
  , LoginInput (..)
  , UpdateProfileInput (..)
  , AuthResponse (..)
  , UserError (..)
  , validateRegister
  , validateLogin
  , validateUpdateProfile
  ) where

import Ask
import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import GHC.Generics (Generic)

data User = User
  { id :: !Int64
  , email :: !Text
  , passwordHash :: !Text
  , fullName :: !Text
  , avatarUrl :: !Text
  , payoutDetails :: !Text
  , trustScore :: !Int
  , createdAt :: !Text
  }
  deriving stock (Eq, Show, Generic)

instance FromSqlRow User where
  fromSqlRow row =
    User
      <$> col 0 row
      <*> col 1 row
      <*> col 2 row
      <*> col 3 row
      <*> col 4 row
      <*> col 5 row
      <*> col 6 row
      <*> col 7 row

data UserPublic = UserPublic
  { id :: !Int64
  , email :: !Text
  , fullName :: !Text
  , avatarUrl :: !Text
  , payoutDetails :: !Text
  , trustScore :: !Int
  , createdAt :: !Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

toUserPublic :: User -> UserPublic
toUserPublic u =
  UserPublic
    { id = u.id
    , email = u.email
    , fullName = u.fullName
    , avatarUrl = u.avatarUrl
    , payoutDetails = u.payoutDetails
    , trustScore = u.trustScore
    , createdAt = u.createdAt
    }

data RegisterInput = RegisterInput
  { email :: !Text
  , password :: !Text
  , fullName :: !Text
  , payoutDetails :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateRegister :: RegisterInput -> Validation ValidationErrors RegisterInput
validateRegister raw =
  RegisterInput
    <$> field "email" [notBlank, minLength 5, maxLength 160] raw.email
    <*> field "password" [notBlank, minLength 8, maxLength 128] raw.password
    <*> field "fullName" [notBlank, minLength 2, maxLength 80] raw.fullName
    <*> optionalField "payoutDetails" [maxLength 120] raw.payoutDetails

data LoginInput = LoginInput
  { email :: !Text
  , password :: !Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateLogin :: LoginInput -> Validation ValidationErrors LoginInput
validateLogin raw =
  LoginInput
    <$> field "email" [notBlank, maxLength 160] raw.email
    <*> field "password" [notBlank, maxLength 128] raw.password

data UpdateProfileInput = UpdateProfileInput
  { fullName :: !(Maybe Text)
  , avatarUrl :: !(Maybe Text)
  , payoutDetails :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

validateUpdateProfile :: UpdateProfileInput -> Validation ValidationErrors UpdateProfileInput
validateUpdateProfile raw =
  UpdateProfileInput
    <$> optionalField "fullName" [notBlank, minLength 2, maxLength 80] raw.fullName
    <*> optionalField "avatarUrl" [maxLength 300] raw.avatarUrl
    <*> optionalField "payoutDetails" [maxLength 120] raw.payoutDetails

data AuthResponse = AuthResponse
  { token :: !Text
  , user :: !UserPublic
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data UserError
  = EmailAlreadyUsed
  | InvalidCredentials
  | UserNotFound !Text
  deriving stock (Eq, Show)
