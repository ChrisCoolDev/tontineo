module ShineApi.Controllers.GroupController
  ( feed
  , index
  , showRoom
  , store
  , join
  , startCycle
  , activity
  ) where

import Ask
import Data.Int (Int64)
import ShineApi.Domain.Group
  ( GroupError (..)
  , validateCreateGroup
  , validateJoinGroup
  , validateStartGroup
  )
import ShineApi.Infra.Auth (AuthUser (..), requireAuth)
import ShineApi.Services.GroupService (GroupService (..))

abortGroupError :: GroupError -> AskM env a
abortGroupError err = case err of
  GroupNotFound msg -> abortNotFound msg
  GroupForbidden msg -> abortForbidden msg
  GroupConflict msg -> abortConflict msg
  GroupBadRequest msg -> abortBadRequest msg

feed :: AppHandler
feed req = do
  auth <- requireAuth req
  svc <- resolve @GroupService
  res <- liftIO (svc.getFeed auth.userId)
  ok res

index :: AppHandler
index req = do
  auth <- requireAuth req
  svc <- resolve @GroupService
  items <- liftIO (svc.listMyGroups auth.userId)
  ok items

showRoom :: AppHandler
showRoom req = do
  auth <- requireAuth req
  gid <- requireParam @Int64 "id" req
  svc <- resolve @GroupService
  res <- liftIO (svc.getRoom gid auth.userId)
  case res of
    Left err -> abortGroupError err
    Right room -> ok room

store :: AppHandler
store req = do
  auth <- requireAuth req
  payload <- validatedJsonBody validateCreateGroup req
  svc <- resolve @GroupService
  grp <- liftIO (svc.createGroup auth.userId payload)
  created grp

join :: AppHandler
join req = do
  auth <- requireAuth req
  payload <- validatedJsonBody validateJoinGroup req
  svc <- resolve @GroupService
  res <- liftIO (svc.joinGroup auth.userId payload)
  case res of
    Left err -> abortGroupError err
    Right grp -> ok grp

startCycle :: AppHandler
startCycle req = do
  auth <- requireAuth req
  gid <- requireParam @Int64 "id" req
  payload <- validatedJsonBody validateStartGroup req
  svc <- resolve @GroupService
  res <- liftIO (svc.startCycle gid auth.userId payload)
  case res of
    Left err -> abortGroupError err
    Right room -> ok room

activity :: AppHandler
activity req = do
  auth <- requireAuth req
  gid <- requireParam @Int64 "id" req
  svc <- resolve @GroupService
  res <- liftIO (svc.getActivity gid auth.userId)
  case res of
    Left err -> abortGroupError err
    Right logs -> ok logs
