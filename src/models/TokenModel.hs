{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE RecordWildCards       #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}


module TokenModel where

import Data.Text 
import Data.Aeson
import Data.OpenApi (ToSchema(..))
import SchemaHelpers (objectSchema, textProp, int64Prop)
import GHC.Int
import Data.Maybe (fromMaybe)

-- Token Response
data TokenResponse = TokenResponse
    { accessToken :: Text
    , tokenType :: Text
    , refreshToken :: Text
    } deriving (Show)

instance ToJSON TokenResponse where
    toJSON (TokenResponse accessToken tokenType refreshToken) = object
        [
            "accesstoken" .= accessToken,
            "tokentype" .= tokenType,
            "refreshtoken" .= refreshToken
        ]                           

-- Token Request
data TokenRequest = TokenRequest
    { clientid :: Text
    , clientsecret :: Text
    , granttype :: Text
    } deriving (Show)

instance ToJSON TokenRequest where
    toJSON (TokenRequest clientid clientsecret granttype) = object
        [
            "clientid" .= clientid,
            "clientsecret" .= clientsecret,
            "granttype" .= granttype
        ]

-- | JWT claims. @token_use@ says what @sub@ is: "user" (login, sub = user id)
-- or "service" (client credentials, sub = client id). Resource services such
-- as wanaka_profiles rely on it. It is optional when decoding so tokens issued
-- before the claim existed still validate here.
data Payload = Payload
    {
        aud :: Text,
        sub :: Text,
        exp :: Int64,
        tokenUse :: Maybe Text,
        roles :: [Text]           -- ^ @roles@ claim; omitted when empty
    } deriving (Show)

-- | Values of the @token_use@ claim.
userTokenUse, serviceTokenUse :: Text
userTokenUse = "user"
serviceTokenUse = "service"

-- | Members of this group get it in their login token's @roles@ claim.
-- wanaka_profiles lets an admin user read and change any profile.
adminRole :: Text
adminRole = "admin"

instance ToJSON Payload where
    toJSON (Payload aud sub exp tokenUse roles) = object $
        [
            "aud" .= aud,
            "sub" .= sub,
            "exp" .= exp
        ] ++ maybe [] (\u -> ["token_use" .= u]) tokenUse
          ++ (if Prelude.null roles then [] else ["roles" .= roles])

instance FromJSON Payload where
    parseJSON = withObject "Payload" $ \v -> Payload <$>
        v .: "aud" <*>
        v .: "sub" <*>
        v .: "exp" <*>
        v .:? "token_use" <*>
        (fromMaybe [] <$> v .:? "roles")

instance ToSchema TokenResponse where
    declareNamedSchema _ = pure $ objectSchema "TokenResponse"
        [ textProp "accesstoken", textProp "tokentype", textProp "refreshtoken" ]
