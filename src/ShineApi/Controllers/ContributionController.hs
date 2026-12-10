module ShineApi.Controllers.ContributionController
  ( declarePayment
  , confirmPayment
  , disputePayment
  ) where

import Ask
import Data.Int (Int64)
import ShineApi.Domain.Contribution
  ( ContributionError (..)
  , validateDeclareContribution
  , validateDisputeContribution
  )
import ShineApi.Infra.Auth (AuthUser (..), requireAuth)
import ShineApi.Services.ContributionService (ContributionService (..))

abortContributionError :: ContributionError -> AskM env a
abortContributionError err = case err of
  ContributionNotFound msg -> abortNotFound msg
  ContributionForbidden msg -> abortForbidden msg
  ContributionConflict msg -> abortConflict msg

declarePayment :: AppHandler
declarePayment req = do
  auth <- requireAuth req
  cid <- requireParam @Int64 "id" req
  payload <- validatedJsonBody validateDeclareContribution req
  svc <- resolve @ContributionService
  res <- liftIO (svc.declareContribution cid auth.userId payload)
  case res of
    Left err -> abortContributionError err
    Right c -> ok c

confirmPayment :: AppHandler
confirmPayment req = do
  auth <- requireAuth req
  cid <- requireParam @Int64 "id" req
  svc <- resolve @ContributionService
  res <- liftIO (svc.confirmContribution cid auth.userId)
  case res of
    Left err -> abortContributionError err
    Right c -> ok c

disputePayment :: AppHandler
disputePayment req = do
  auth <- requireAuth req
  cid <- requireParam @Int64 "id" req
  payload <- validatedJsonBody validateDisputeContribution req
  svc <- resolve @ContributionService
  res <- liftIO (svc.disputeContribution cid auth.userId payload)
  case res of
    Left err -> abortContributionError err
    Right c -> ok c
