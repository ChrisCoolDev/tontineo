module ShineApi.Repositories.UserRepository
  ( UserRepository (..)
  , mkPostgresUserRepository
  ) where

import Ask
import Data.Int (Int64)
import Data.Text (Text)
import ShineApi.Domain.User (User (..))

data UserRepository = UserRepository
  { findById :: Int64 -> IO (Maybe User)
  , findByEmail :: Text -> IO (Maybe User)
  , create :: Text -> Text -> Text -> Text -> IO User
  , updateProfile :: Int64 -> Maybe Text -> Maybe Text -> Maybe Text -> IO (Maybe User)
  }

userSelectCols :: Text
userSelectCols =
  "id, email, password_hash, full_name, avatar_url, payout_details, trust_score, to_char(created_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')"

mkPostgresUserRepository :: DbHandle -> UserRepository
mkPostgresUserRepository db =
  UserRepository
    { findById = \uid -> withDbConnection db $ \conn ->
        queryOne
          conn
          ("SELECT " <> userSelectCols <> " FROM users WHERE id = $1 LIMIT 1")
          [SqlInteger uid]
    , findByEmail = \mail -> withDbConnection db $ \conn ->
        queryOne
          conn
          ("SELECT " <> userSelectCols <> " FROM users WHERE LOWER(email) = LOWER($1) LIMIT 1")
          [SqlText mail]
    , create = \mail passHash name payout -> withDbConnection db $ \conn -> do
        mUser <-
          queryOne
            conn
            ( "INSERT INTO users (email, password_hash, full_name, payout_details) "
                <> "VALUES ($1, $2, $3, $4) RETURNING "
                <> userSelectCols
            )
            [SqlText mail, SqlText passHash, SqlText name, SqlText payout]
        case mUser of
          Just u -> pure u
          Nothing -> fail "Failed to return created user"
    , updateProfile = \uid mName mAvatar mPayout -> withDbConnection db $ \conn ->
        queryOne
          conn
          ( "UPDATE users SET "
              <> "full_name = COALESCE($2, full_name), "
              <> "avatar_url = COALESCE($3, avatar_url), "
              <> "payout_details = COALESCE($4, payout_details) "
              <> "WHERE id = $1 RETURNING "
              <> userSelectCols
          )
          [SqlInteger uid, toSqlValue mName, toSqlValue mAvatar, toSqlValue mPayout]
    }
