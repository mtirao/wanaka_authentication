{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module Api (API, api) where

import Servant
import Data.Text (Text)

import TokenModel (TokenResponse(..))
import GroupsDTO (GroupsDTO(..))
import UserPermissionsDTO (UserPermissionsDTO(..), UserAuthorizationRequestDTO(..), UserAuthorizationDTO(..))
import ResourceMapDTO (ResourceMapDTO(..))

-- API definition
type API =
        "api" :> "wanaka" :> "accounts" :> "login"
            :> Header "Authorization" Text
            :> Get '[JSON] TokenResponse
    :<|> "api" :> "wanaka" :> "token"
            :> Header "x-client-id" Text
            :> Header "x-client-secret" Text
            :> Header "x-grant-type" Text
            :> Get '[JSON] TokenResponse
    :<|> "api" :> "wanaka" :> "token" :> "validate"
            :> Header "Authorization" Text
            :> Header "x-client-id" Text
            :> Get '[JSON] TokenResponse
    :<|> "api" :> "wanaka" :> "group"
            :> Header "Authorization" Text   -- admin only (AdminGuard)
            :> ReqBody '[JSON] GroupsDTO
            :> Post '[JSON] NoContent
    :<|> "api" :> "wanaka" :> "group"
            :> Capture "id" Text
            :> Get '[JSON] [GroupsDTO]
    :<|> "api" :> "wanaka" :> "group"
            :> Capture "id" Text
            :> Header "Authorization" Text   -- admin only (AdminGuard)
            :> Delete '[JSON] NoContent
    :<|> "api" :> "wanaka" :> "permission"
            :> ReqBody '[JSON] UserPermissionsDTO
            :> Post '[JSON] NoContent
    :<|> "api" :> "wanaka" :> "permission"
            :> Capture "resource" Text
            :> Get '[JSON] [UserPermissionsDTO]
    :<|> "api" :> "wanaka" :> "permission"
            :> Capture "resource" Text
            :> Delete '[JSON] NoContent
    :<|> "api" :> "wanaka" :> "authorize"
            :> ReqBody '[JSON] UserAuthorizationRequestDTO
            :> Post '[JSON] UserAuthorizationDTO
    :<|> "api" :> "wanaka" :> "map"
            :> ReqBody '[JSON] ResourceMapDTO
            :> Post '[JSON] NoContent
    :<|> "api" :> "wanaka" :> "map"
            :> Capture "resource" Text
            :> Get '[JSON] ResourceMapDTO
    :<|> "api" :> "wanaka" :> "map"
            :> Capture "resource" Text
            :> Delete '[JSON] NoContent

api :: Proxy API
api = Proxy
