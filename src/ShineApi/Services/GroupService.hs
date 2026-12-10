module ShineApi.Services.GroupService
  ( GroupService (..)
  , mkGroupService
  , registerGroupService
  ) where

import Ask (ContainerBuilder, DbHandle, LogLevel (..), Logger, resolveIn, singleton, writeLog)
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value (..))
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import ShineApi.Domain.Group
  ( ActivityLog
  , CreateGroupInput (..)
  , FeedResponse
  , Group (..)
  , GroupError
  , GroupRoomView
  , JoinGroupInput (..)
  , StartGroupInput (..)
  )
import ShineApi.Repositories.GroupRepository (GroupRepository (..), mkPostgresGroupRepository)

data GroupService = GroupService
  { listMyGroups :: Int64 -> IO [Group]
  , getFeed :: Int64 -> IO FeedResponse
  , getRoom :: Int64 -> Int64 -> IO (Either GroupError GroupRoomView)
  , createGroup :: Int64 -> CreateGroupInput -> IO Group
  , joinGroup :: Int64 -> JoinGroupInput -> IO (Either GroupError Group)
  , startCycle :: Int64 -> Int64 -> StartGroupInput -> IO (Either GroupError GroupRoomView)
  , getActivity :: Int64 -> Int64 -> IO (Either GroupError [ActivityLog])
  }

inviteAlphabet :: Text
inviteAlphabet = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"

generateInviteCode :: IO Text
generateInviteCode = do
  bytes <- getRandomBytes 8 :: IO BS.ByteString
  let len = T.length inviteAlphabet
      pick b = T.index inviteAlphabet (fromIntegral b `mod` len)
  pure (T.pack (map pick (BS.unpack bytes)))

mkGroupService :: Logger -> GroupRepository -> GroupService
mkGroupService logger repo =
  GroupService
    { listMyGroups = repo.listForUser
    , getFeed = repo.getFeedForUser
    , getRoom = repo.getRoomView
    , createGroup = \ownerId input -> do
        code <- generateInviteCode
        grp <-
          repo.createAtomic
            ownerId
            (T.strip input.name)
            (T.strip (fromMaybe "" input.description))
            input.mode
            input.contributionCents
            input.goalAmountCents
            (fromMaybe "EUR" input.currency)
            input.frequency
            (fromMaybe 48 input.gracePeriodHours)
            code
        writeLog
          logger
          Info
          "Tontine group created"
          [ ("groupId", Number (fromIntegral grp.id))
          , ("mode", String grp.mode)
          , ("inviteCode", String grp.inviteCode)
          ]
        pure grp
    , joinGroup = \uid input ->
        repo.joinByCodeAtomic uid (T.strip input.inviteCode)
    , startCycle = \gid uid input ->
        repo.startCycleAtomic gid uid (T.strip input.firstDueDate) input.totalRounds
    , getActivity = repo.listActivity
    }

registerGroupService :: ContainerBuilder ()
registerGroupService = do
  db <- resolveIn @DbHandle
  logger <- resolveIn @Logger
  let repo = mkPostgresGroupRepository db
      svc = mkGroupService logger repo
  singleton repo
  singleton svc
