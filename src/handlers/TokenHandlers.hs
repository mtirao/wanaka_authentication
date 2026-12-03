{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module TokenHandlers(tokenCreateHandler, tokenValidateHandler) where

import Servant
import ApiError (throwApiError, internalError)
import DbError (dbFailure)
import Data.Text (Text)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text.Encoding as TE
import qualified Token as Tkn
import qualified Realm
import TokenService (JwtSecret, buildToken, toInt64, tokenExperitionTime, decodeToken)
import TokenModel (TokenResponse(..), serviceTokenUse)
import Hasql.Connection (Connection)
import qualified Hasql.Pool as P
import Hasql.Pool (Pool)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.Wai.Middleware.HttpAuth (extractBasicAuth, extractBearerAuth)

-- Handler for generating a token

tokenCreateHandler :: JwtSecret -> Pool -> Maybe Text -> Maybe Text -> Maybe Text -> Handler TokenResponse
tokenCreateHandler secret pool mClientId mClientSecret mGrant = case (mClientId, mClientSecret, mGrant) of
    (Just cid, Just csecret, Just _gtype) -> do
        res <- liftIO $ Realm.findRealm csecret pool
        case res of
            Left e -> dbFailure "REALM" e
            Right [] -> throwApiError err401 "INVALID_CLIENT_CREDENTIALS" "Client id or secret is invalid."
            Right (r:_) -> do
                let grantType = Realm.getGrantType r
                let clientid = Realm.getClientId r
                if cid == clientid then do
                    cur <- liftIO getPOSIXTime
                    let expTime = toInt64 cur + 864000
                    let token = buildToken secret serviceTokenUse [] grantType clientid expTime
                    _ <- liftIO $ Tkn.insertToken token grantType pool
                    return $ TokenResponse token "JWT" ""
                else throwApiError err401 "INVALID_CLIENT_CREDENTIALS" "Client id or secret is invalid."
    _ -> throwApiError err400 "MISSING_HEADERS" "x-client-id, x-client-secret and x-grant-type headers are required."

tokenValidateHandler :: JwtSecret -> Pool -> Maybe Text -> Maybe Text -> Handler TokenResponse
tokenValidateHandler secret pool mAuth mClientId = case (mAuth, mClientId) of
    (Just auth, Just clientId) -> case extractBearerAuth (TE.encodeUtf8 auth) of
        Nothing -> throwApiError err401 "INVALID_AUTHORIZATION_HEADER" "The Authorization header must use Bearer auth."
        Just tok -> case decodeToken secret (TE.decodeUtf8 tok) of
            Nothing -> throwApiError err401 "INVALID_TOKEN" "The token could not be decoded."
            Just payload -> do
                cur <- liftIO getPOSIXTime
                if tokenExperitionTime payload >= toInt64 cur then do
                    res <- liftIO $ Tkn.findToken (TE.decodeUtf8 tok) pool
                    case res of
                        Left e -> dbFailure "TOKEN" e
                        Right [] -> throwApiError err401 "INVALID_TOKEN" "The token is not recognised."
                        Right (t:_) -> if Tkn.getClientId t == clientId then
                                        return $ TokenResponse (TE.decodeUtf8 tok) "JWT" ""
                                     else throwApiError err401 "TOKEN_CLIENT_MISMATCH" "The token was not issued to this client."
                else throwApiError err401 "TOKEN_EXPIRED" "The token has expired."
    _ -> throwApiError err400 "MISSING_HEADERS" "Authorization and x-client-id headers are required."
