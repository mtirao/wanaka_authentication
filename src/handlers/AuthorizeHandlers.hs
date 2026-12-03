{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module AuthorizeHandlers(loginHandler, authorizeHandler) where

import Servant
import ApiError (throwApiError, internalError)
import DbError (dbFailure)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Control.Monad.IO.Class (liftIO)
import Hasql.Connection (Connection)
import qualified Hasql.Pool as P
import Hasql.Pool (Pool)
import UserPermissionsDTO (UserPermissionsDTO(..), UserAuthorizationRequestDTO(..), UserAuthorizationDTO(..)    )
import qualified UserPermissions
import qualified Tenant
import TokenModel (TokenResponse(..), userTokenUse, adminRole)
import qualified Group
import qualified Token as Tkn
import Data.Time.Clock.POSIX (getPOSIXTime)
import TokenService (JwtSecret, buildToken, toInt64, tokenExperitionTime, decodeToken)
import Network.Wai.Middleware.HttpAuth (extractBasicAuth, extractBearerAuth)

loginHandler :: JwtSecret -> Pool -> Maybe Text -> Handler TokenResponse
loginHandler secret pool mAuth = case mAuth of
    Nothing -> throwApiError err401 "MISSING_CREDENTIALS" "The Authorization header is required."
    Just auth -> case extractBasicAuth (TE.encodeUtf8 auth) of
        Nothing -> throwApiError err401 "INVALID_AUTHORIZATION_HEADER" "The Authorization header must use Basic auth."
        Just (u, p) -> do
            let userText = TE.decodeUtf8 u
            let passText = TE.decodeUtf8 p
            res <- liftIO $ Tenant.findTenant userText passText pool
            case res of
                Left e -> dbFailure "TENANT" e
                Right [] -> throwApiError err401 "INVALID_CREDENTIALS" "Username or password is incorrect."
                Right (t:_) -> do
                    -- roles are read at login; a group change applies from the next login
                    groups <- liftIO $ Group.findGroup (Tenant.getUserId t) pool
                    roles <- case groups of
                        Left e -> dbFailure "GROUP" e
                        Right gs -> pure [adminRole | any ((== adminRole) . Group.getGroupId) gs]
                    cur <- liftIO getPOSIXTime
                    let expTime = toInt64 cur + 864000
                    let token = buildToken secret userTokenUse roles "client_credentials" (Tenant.getUserId t) expTime
                    _ <- liftIO $ Tkn.insertToken token "client_credentials" pool
                    return $ TokenResponse token "JWT" ""
    

authorizeHandler :: Pool -> UserAuthorizationRequestDTO -> Handler UserAuthorizationDTO
authorizeHandler pool body = do
    res <- liftIO $ validateAuthorization body pool
    case res of
        Left e -> dbFailure "AUTHORIZATION" e
        Right Nothing -> throwApiError err404 "AUTHORIZATION_NOT_FOUND" "No permissions are defined for this user on this resource."
        Right (Just authRes) -> return authRes  


-- Helper functions
validateAuthorization :: UserAuthorizationRequestDTO -> Pool -> IO (Either P.UsageError (Maybe UserAuthorizationDTO))
validateAuthorization body pool = do
    res <- UserPermissions.findUserAuthorization (authResource body) (authUserId body) pool
    pure $ case res of
        Left err       -> Left err
        Right []       -> Right Nothing
        Right (auth:_) -> Right (Just (UserPermissions.toUserAuthorizationDTO auth))