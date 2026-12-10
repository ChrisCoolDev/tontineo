module ShineApi.Controllers.AuthController
  ( register
  , login
  , me
  , updateMe
  ) where

import Ask hiding (register)
import ShineApi.Domain.User
  ( UserError (..)
  , validateLogin
  , validateRegister
  , validateUpdateProfile
  )
import ShineApi.Infra.Auth (AuthUser (..), requireAuth)
import ShineApi.Services.AuthService (AuthService (..))

abortUserError :: UserError -> AskM env a
abortUserError err = case err of
  EmailAlreadyUsed -> abortConflict "Cet email est déjà utilisé"
  InvalidCredentials -> abortUnauthorized "Email ou mot de passe incorrect"
  UserNotFound msg -> abortNotFound msg

register :: AppHandler
register req = do
  payload <- validatedJsonBody validateRegister req
  svc <- resolve @AuthService
  res <- liftIO (svc.register payload)
  case res of
    Left err -> abortUserError err
    Right authRes -> created authRes

login :: AppHandler
login req = do
  payload <- validatedJsonBody validateLogin req
  svc <- resolve @AuthService
  res <- liftIO (svc.login payload)
  case res of
    Left err -> abortUserError err
    Right authRes -> ok authRes

me :: AppHandler
me req = do
  auth <- requireAuth req
  svc <- resolve @AuthService
  mUser <- liftIO (svc.getProfile auth.userId)
  u <- orAbortNotFound "Utilisateur introuvable" mUser
  ok u

updateMe :: AppHandler
updateMe req = do
  auth <- requireAuth req
  payload <- validatedJsonBody validateUpdateProfile req
  svc <- resolve @AuthService
  mUser <- liftIO (svc.updateProfile auth.userId payload)
  u <- orAbortNotFound "Utilisateur introuvable" mUser
  ok u
