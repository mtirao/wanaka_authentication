{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module Server (app) where

import Servant
import Network.Wai (Application, Middleware, Request(..), responseLBS, getRequestBodyChunk)
import Network.HTTP.Types (status401)
import Data.Text (Text)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString as B
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Text.Encoding as TE
import Control.Monad.IO.Class (liftIO)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.Wai.Middleware.HttpAuth (extractBasicAuth, extractBearerAuth)

import Hasql.Connection (Connection)
import qualified Hasql.Pool as P
import Hasql.Pool (Pool)

import qualified Token as Tkn
import qualified Tenant
import qualified UserPermissions
import TokenService (JwtSecret, buildToken, toInt64, tokenExperitionTime, decodeToken)
import TokenModel (TokenResponse(..))
import GroupsDTO (GroupsDTO(..))
import UserPermissionsDTO (UserPermissionsDTO(..), UserAuthorizationRequestDTO(..), UserAuthorizationDTO(..)    )
import ResourceMapDTO (ResourceMapDTO(..))

-- Handlers
import TokenHandlers (tokenCreateHandler, tokenValidateHandler)
import GroupHandlers (createGroupHandler, getGroupHandler, deleteGroupHandler)
import PermissionHandlers (createPermissionHandler, getPermissionHandler, deletePermissionHandler)
import MapHandlers (createMapHandler, getMapHandler, deleteMapHandler)
import AuthorizeHandlers (loginHandler, authorizeHandler)

import Api (API, api)
import ApiDocs (DocsAPI, apiSpec)
import ApiError (errorFormatters, jsonErrorMiddleware, jsonErrorResponse)

-- API definition lives in Api; OpenAPI spec in ApiDocs
type FullAPI = DocsAPI :<|> API

fullApi :: Proxy FullAPI
fullApi = Proxy

-- Application entrypoint
app :: JwtSecret -> Pool -> Application
app secret pool = loggingMiddleware
         $ jsonErrorMiddleware
         $ tokenMiddleware secret pool
         $ serveWithContext fullApi (errorFormatters :. EmptyContext) (pure apiSpec :<|> server secret pool)

-- Server implementation
server :: JwtSecret -> Pool -> Server API
server secret pool = loginHandler secret pool
         :<|> tokenCreateHandler secret pool
         :<|> tokenValidateHandler secret pool
         :<|> createGroupHandler secret pool
         :<|> getGroupHandler pool
         :<|> deleteGroupHandler secret pool
         :<|> createPermissionHandler pool
         :<|> getPermissionHandler pool
         :<|> deletePermissionHandler pool
         :<|> authorizeHandler pool
         :<|> createMapHandler pool
         :<|> getMapHandler pool
         :<|> deleteMapHandler pool 


-- Middleware and helpers

-- | Simple token check using same logic as tokenValidateHandler (minus clientId)
checkToken :: JwtSecret -> Pool -> Text -> IO Bool
checkToken secret pool t = case decodeToken secret t of
    Nothing -> return False
    Just payload -> do
        cur <- liftIO getPOSIXTime
        if tokenExperitionTime payload >= toInt64 cur then do
            res <- Tkn.findToken t pool
            case res of
                Left _ -> return False
                Right [] -> return False
                Right _  -> return True
        else return False

-- | Determine if the request path should skip authentication
skipAuth :: [Text] -> Bool
skipAuth path = path == ["api","wanaka","accounts","login"]
               || path == ["api","wanaka","token","validate"]
               || path == ["api","wanaka","openapi.json"]

-- | Middleware that validates bearer token on all endpoints except login/validate
loggingMiddleware :: Middleware
loggingMiddleware app req respond = do
    -- capture time
    now <- getCurrentTime
    let timeStr = formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" now
    -- read and store body for replay
    chunksRef <- newIORef []
    let pullBody acc = do
            chunk <- getRequestBodyChunk req
            if B.null chunk then return (reverse acc)
            else pullBody (chunk:acc)
    chunks <- pullBody []
    writeIORef chunksRef chunks
    let bodyBS = B.concat chunks
    -- log metadata
    let method = BS.unpack (requestMethod req)
        path   = show (pathInfo req)
        hdrs   = show (requestHeaders req)
        qs     = show (queryString req)
        bodyStr = show bodyBS
    putStrLn $ "[Request] " ++ timeStr ++ " " ++ method ++ " " ++ path
    putStrLn $ "  headers: " ++ hdrs
    putStrLn $ "  query: " ++ qs
    putStrLn $ "  body: " ++ bodyStr
    -- rebuild request body for downstream handlers
    let req' = req { requestBody = do
                        hs <- readIORef chunksRef
                        case hs of
                            [] -> return B.empty
                            (h:rest) -> do
                                writeIORef chunksRef rest
                                return h
                    }
    app req' respond


tokenMiddleware :: JwtSecret -> Pool -> Middleware
tokenMiddleware secret pool app req respond =
    if skipAuth (pathInfo req) then
        app req respond
    else case lookup "authorization" (requestHeaders req) of
        Nothing -> respond unauthorized
        Just auth -> case extractBearerAuth auth of
            Nothing -> respond unauthorized
            Just tok -> do
                let tokText = TE.decodeUtf8 tok
                valid <- checkToken secret pool tokText
                if valid then app req respond
                         else respond unauthorized
  where
    unauthorized = jsonErrorResponse status401 "UNAUTHORIZED" "A valid Bearer token is required."
