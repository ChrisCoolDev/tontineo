module ShineApi.Services.ContributionService
  ( ContributionService (..)
  , mkContributionService
  , registerContributionService
  ) where

import Ask (ContainerBuilder, DbHandle, LogLevel (..), Logger, resolveIn, singleton, writeLog)
import Data.Aeson (Value (..))
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import ShineApi.Domain.Contribution
  ( Contribution (..)
  , ContributionError
  , DeclareContributionInput (..)
  , DisputeContributionInput (..)
  )
import ShineApi.Repositories.ContributionRepository (ContributionRepository (..), mkPostgresContributionRepository)

data ContributionService = ContributionService
  { declareContribution :: Int64 -> Int64 -> DeclareContributionInput -> IO (Either ContributionError Contribution)
  , confirmContribution :: Int64 -> Int64 -> IO (Either ContributionError Contribution)
  , disputeContribution :: Int64 -> Int64 -> DisputeContributionInput -> IO (Either ContributionError Contribution)
  }

mkContributionService :: Logger -> ContributionRepository -> ContributionService
mkContributionService logger repo =
  ContributionService
    { declareContribution = \cid actorId input -> do
        res <-
          repo.declareAtomic
            cid
            actorId
            (T.strip (fromMaybe "" input.proofUrl))
            (T.strip (fromMaybe "" input.paymentRef))
        case res of
          Right c ->
            writeLog logger Info "Contribution declared" [("contributionId", Number (fromIntegral c.id))]
          Left _ -> pure ()
        pure res
    , confirmContribution = \cid actorId -> do
        res <- repo.confirmAtomic cid actorId
        case res of
          Right c ->
            writeLog logger Info "Contribution confirmed" [("contributionId", Number (fromIntegral c.id))]
          Left _ -> pure ()
        pure res
    , disputeContribution = \cid actorId input -> do
        res <- repo.disputeAtomic cid actorId (T.strip input.reason)
        case res of
          Right c ->
            writeLog logger Info "Contribution disputed" [("contributionId", Number (fromIntegral c.id))]
          Left _ -> pure ()
        pure res
    }

registerContributionService :: ContainerBuilder ()
registerContributionService = do
  db <- resolveIn @DbHandle
  logger <- resolveIn @Logger
  let repo = mkPostgresContributionRepository db
      svc = mkContributionService logger repo
  singleton repo
  singleton svc
