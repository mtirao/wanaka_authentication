{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

-- | OpenAPI 3 specification derived from the Servant 'API' type.
module ApiDocs (DocsAPI, apiSpec, apiSpecJson) where

import Control.Lens ((&), (.~), (?~), ix, at, Traversal')
import Data.Text (Text)
import qualified Data.HashMap.Strict.InsOrd as IOHM
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as BL
import Data.OpenApi
import Servant
import Servant.OpenApi (toOpenApi)

import Api (api)
import ApiError (ApiError)
import Network.HTTP.Media ((//))

-- | Endpoint serving the spec itself.
type DocsAPI = "api" :> "wanaka" :> "openapi.json" :> Get '[JSON] OpenApi

-- | Authentication is enforced by 'tokenMiddleware', which is invisible to
-- the API type, so the security schemes are declared here by hand:
-- bearer JWT globally, Basic for login, bearer (unchecked by middleware) for validate.
apiSpec :: OpenApi
apiSpec = toOpenApi api
    & info . title       .~ "Wanaka Authentication API"
    & info . version     .~ "0.1.0.0"
    & info . description ?~ "Authentication and authorization service for Wanaka."
    & components . securitySchemes .~ SecurityDefinitions (IOHM.fromList
        [ ("bearerAuth", SecurityScheme (SecuritySchemeHttp (HttpSchemeBearer (Just "JWT"))) Nothing)
        , ("basicAuth",  SecurityScheme (SecuritySchemeHttp HttpSchemeBasic) (Just "Tenant username/password"))
        ])
    & security .~ [SecurityRequirement (IOHM.fromList [("bearerAuth", [])])]
    & paths . ix "/api/wanaka/accounts/login" . get . traverse . security
        .~ [SecurityRequirement (IOHM.fromList [("basicAuth", [])])]
    & components . schemas . at "ApiError" ?~ toSchema (Proxy :: Proxy ApiError)
    & allOperations . responses . default_ ?~ Inline errorResponse
    & servers .~ ["http://localhost:3001"]
    & describe "/api/wanaka/accounts/login"       get    "login"            "Log in with Basic auth and obtain a JWT"
    & describe "/api/wanaka/token"                get    "createToken"      "Issue a token using client credentials"
    & describe "/api/wanaka/token/validate"       get    "validateToken"    "Validate a bearer token for a client"
    & describe "/api/wanaka/group"                post   "createGroup"      "Add a user to a group"
    & describe "/api/wanaka/group/{id}"           get    "getGroups"        "List group memberships"
    & describe "/api/wanaka/group/{id}"           delete "deleteGroup"      "Delete a group membership"
    & describe "/api/wanaka/permission"           post   "createPermission" "Create permissions for a resource"
    & describe "/api/wanaka/permission/{resource}" get   "getPermissions"   "Get permissions for a resource"
    & describe "/api/wanaka/permission/{resource}" delete "deletePermission" "Delete permissions for a resource"
    & describe "/api/wanaka/authorize"            post   "authorize"        "Resolve a user's effective permissions on a resource"
    & describe "/api/wanaka/map"                  post   "createMap"        "Map a user/group to a resource"
    & describe "/api/wanaka/map/{resource}"       get    "getMap"           "Get the mapping for a resource"
    & describe "/api/wanaka/map/{resource}"       delete "deleteMap"        "Delete the mapping for a resource"

-- | Every error status returns the standard 'ApiError' envelope.
errorResponse :: Response
errorResponse = mempty
    & description .~ "Error response (any 4xx/5xx status)"
    & content .~ IOHM.fromList
        [ ("application" // "json", mempty & schema ?~ Ref (Reference "ApiError")) ]

-- | Set operationId (used by client generators for method names) and summary.
describe :: FilePath -> Traversal' PathItem (Maybe Operation) -> Text -> Text -> OpenApi -> OpenApi
describe path method opId summ spec = spec
    & paths . ix path . method . traverse . operationId ?~ opId
    & paths . ix path . method . traverse . summary     ?~ summ

-- | Pretty-printed JSON, used by the @--openapi@ CLI flag.
apiSpecJson :: BL.ByteString
apiSpecJson = encodePretty apiSpec
