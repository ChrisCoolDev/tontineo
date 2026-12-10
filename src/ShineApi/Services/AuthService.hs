module ShineApi.Services.AuthService
  ( AuthService (..)
  , mkAuthService
  , registerAuthService
  ) where

import Ask (Config, ContainerBuilder, DbHandle, getTextOr, resolveIn, singleton)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import ShineApi.Domain.User
  ( AuthResponse (..)
  , LoginInput (..)
  , RegisterInput (..)
  , UpdateProfileInput (..)
  , User (..)
  , UserError (..)
  , UserPublic
  , toUserPublic
  )
import ShineApi.Infra.Auth (AuthConfig (..), hashPassword, signJwt, verifyPassword)
import ShineApi.Repositories.UserRepository (UserRepository (..), mkPostgresUserRepository)

data AuthService = AuthService
  { register :: RegisterInput -> IO (Either UserError AuthResponse)
  , login :: LoginInput -> IO (Either UserError AuthResponse)
  , getProfile :: Int64 -> IO (Maybe UserPublic)
  , updateProfile :: Int64 -> UpdateProfileInput -> IO (Maybe UserPublic)
  }

mkAuthService :: AuthConfig -> UserRepository -> AuthService
mkAuthService authCfg userRepo =
  AuthService
    { register = \input -> do
        let cleanEmail = T.toLower (T.strip input.email)
            cleanName = T.strip input.fullName
            cleanPayout = T.strip (fromMaybe "" input.payoutDetails)
        existing <- userRepo.findByEmail cleanEmail
        case existing of
          Just _ -> pure (Left EmailAlreadyUsed)
          Nothing -> do
            passHash <- hashPassword input.password
            u <- userRepo.create cleanEmail passHash cleanName cleanPayout
            tok <- signJwt authCfg u.id u.email
            pure (Right (AuthResponse {token = tok, user = toUserPublic u}))
    , login = \input -> do
        let cleanEmail = T.toLower (T.strip input.email)
        mUser <- userRepo.findByEmail cleanEmail
        case mUser of
          Nothing -> pure (Left InvalidCredentials)
          Just u
            | not (verifyPassword input.password u.passwordHash) ->
                pure (Left InvalidCredentials)
            | otherwise -> do
                tok <- signJwt authCfg u.id u.email
                pure (Right (AuthResponse {token = tok, user = toUserPublic u}))
    , getProfile = \uid -> fmap toUserPublic <$> userRepo.findById uid
    , updateProfile = \uid input ->
        fmap toUserPublic
          <$> userRepo.updateProfile
            uid
            (T.strip <$> input.fullName)
            (T.strip <$> input.avatarUrl)
            (T.strip <$> input.payoutDetails)
    }

registerAuthService :: ContainerBuilder ()
registerAuthService = do
  db <- resolveIn @DbHandle
  cfg <- resolveIn @Config
  let secretTxt = getTextOr "JWT_SECRET" "dev-change-me-super-secret-tontine-key-2026" cfg
      authCfg = AuthConfig {jwtSecret = TE.encodeUtf8 secretTxt}
      userRepo = mkPostgresUserRepository db
      svc = mkAuthService authCfg userRepo
  singleton authCfg
  singleton userRepo
  singleton svc
