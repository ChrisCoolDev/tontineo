module ShineApi.Providers.AppServiceProvider (appProviders) where

import Ask (ContainerBuilder)
import ShineApi.Services.AuthService (registerAuthService)
import ShineApi.Services.ContributionService (registerContributionService)
import ShineApi.Services.GroupService (registerGroupService)
-- [ask:provider-imports]

appProviders :: ContainerBuilder ()
appProviders = do
  registerAuthService
  registerGroupService
  registerContributionService
  -- [ask:providers]
  pure ()
