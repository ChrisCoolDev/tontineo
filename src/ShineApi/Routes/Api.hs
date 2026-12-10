module ShineApi.Routes.Api (apiRoutes) where

import Ask
import ShineApi.Controllers.AuthController qualified as AuthController
import ShineApi.Controllers.ContributionController qualified as ContributionController
import ShineApi.Controllers.GroupController qualified as GroupController
import ShineApi.Controllers.HealthController qualified as HealthController
-- [ask:route-imports]

apiRoutes :: AppRoutes
apiRoutes = group "/api/v1" $ do
  get "/health" HealthController.index

  -- Auth & Profile
  post "/auth/register" AuthController.register
  post "/auth/login" AuthController.login
  get "/me" AuthController.me
  patch "/me" AuthController.updateMe

  -- Clubhouse Home Feed (Upcoming Agenda + Active Tontine Cards)
  get "/feed" GroupController.feed

  -- Tontine Groups & Clubhouse Room View
  get "/groups" GroupController.index
  post "/groups" GroupController.store
  post "/groups/join" GroupController.join
  get "/groups/:id" GroupController.showRoom
  post "/groups/:id/start" GroupController.startCycle
  get "/groups/:id/activity" GroupController.activity

  -- Contributions (Declare -> Confirm / Dispute -> Trust Score & Auto-Advance)
  post "/contributions/:id/declare" ContributionController.declarePayment
  patch "/contributions/:id/confirm" ContributionController.confirmPayment
  patch "/contributions/:id/dispute" ContributionController.disputePayment
  -- [ask:routes]
