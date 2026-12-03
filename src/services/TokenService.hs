{-# LANGUAGE OverloadedStrings #-}

module TokenService where

import Data.Time
import Data.Aeson (FromJSON, ToJSON, encode, decode)
import Data.Time.Clock.POSIX
import Data.Text (Text, unpack, pack)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TL
import qualified Data.ByteString.Lazy.Internal as BL
import qualified Data.ByteString.Internal as BI
import qualified Data.Text.Encoding as T

import Control.Monad.IO.Class

import GHC.Int
import qualified Data.ByteString as BS

import Jose.Jws
import Jose.Jwa
import Jose.Jwt (Jwt(Jwt), JwsHeader(JwsHeader))
import Network.Wai.Middleware.HttpAuth

import ErrorMessage
import qualified Token as Tkn
import Realm
import TokenModel
import Control.Monad.Trans.Class (MonadTrans(lift))



-- | HMAC key used to sign and verify tokens. Loaded at startup from the
-- JWT_SECRET env var or jwt.secret in application.conf (shared with wanaka_profiles).
newtype JwtSecret = JwtSecret BS.ByteString

-- Token helpers
convertToString :: Text -> [Text] -> Text -> Text -> Int64 -> [Char]
convertToString use roles aud sub t = BL.unpackChars (encode $ Payload aud sub t (Just use) roles)

-- | @buildToken secret tokenUse roles aud sub exp@; tokenUse is 'userTokenUse'
-- or 'serviceTokenUse', roles go in the @roles@ claim (e.g. ['adminRole']).
buildToken :: JwtSecret -> Text -> [Text] -> Text -> Text -> Int64 -> Text
buildToken (JwtSecret key) use roles aud sub t = case token of
                        Left _ -> ""
                        Right (Jwt jwt) -> T.decodeUtf8 jwt
                    where
                        payload = BI.packChars $ convertToString use roles aud sub t
                        token = hmacEncode HS256 key payload

decodeToken :: JwtSecret -> Text -> Maybe Payload
decodeToken (JwtSecret key) t = case token of
                    Left _ -> Nothing
                    Right (_, jwt) -> convertToPayload jwt
                where
                    token = hmacDecode key $ tokenFromHeader (TL.fromStrict t)
                    tokenFromHeader t = BL.toStrict $ TL.encodeUtf8 t


--- Helper Functions
convertToPayload :: BI.ByteString -> Maybe Payload
convertToPayload t = ( decode $  BL.packChars $ BI.unpackChars t ) :: Maybe Payload

tokenExpiration :: NominalDiffTime -> Int64
tokenExpiration u = toInt64 u + 864000

toInt64 :: NominalDiffTime -> Int64
toInt64 = floor . nominalDiffTimeToSeconds

tokenExperitionTime :: Payload -> Int64
tokenExperitionTime p = p.exp