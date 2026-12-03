{-# LANGUAGE OverloadedStrings #-}

-- | Authorization checks inside handlers. 'tokenMiddleware' has already
-- verified that the bearer token is valid and known; these look at its claims.
module AdminGuard (requireAdmin) where

import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Network.Wai.Middleware.HttpAuth (extractBearerAuth)
import Servant

import ApiError (throwApiError)
import TokenModel (Payload(..), adminRole, userTokenUse)
import TokenService (JwtSecret, decodeToken)

-- | Pass only for a user token whose @roles@ claim contains 'adminRole'
-- (users in the admin group, as of their last login). Service tokens are refused.
requireAdmin :: JwtSecret -> Maybe Text -> Handler ()
requireAdmin secret mAuth =
    case mAuth >>= extractBearerAuth . TE.encodeUtf8 >>= decodeToken secret . TE.decodeUtf8 of
        Nothing -> throwApiError err401 "UNAUTHORIZED" "A valid Bearer token is required."
        Just p
            | p.tokenUse == Just userTokenUse && adminRole `elem` p.roles -> pure ()
            | otherwise -> throwApiError err403 "ADMIN_REQUIRED" "Only admins can manage groups."
