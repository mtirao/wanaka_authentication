{-# LANGUAGE OverloadedStrings #-}

-- | Helpers for hand-written 'ToSchema' instances. The DTOs use custom
-- JSON field names, so generic schema derivation would not match the wire format.
module SchemaHelpers (objectSchema, textProp, int64Prop) where

import Control.Lens ((&), (.~), (?~))
import qualified Data.HashMap.Strict.InsOrd as IOHM
import Data.Int (Int64)
import Data.OpenApi
import Data.Proxy (Proxy(..))
import Data.Text (Text)

-- | A named object schema where every listed property is required.
objectSchema :: Text -> [(Text, Referenced Schema)] -> NamedSchema
objectSchema name props = NamedSchema (Just name) $ mempty
    & type_      ?~ OpenApiObject
    & properties .~ IOHM.fromList props
    & required   .~ map fst props

textProp :: Text -> (Text, Referenced Schema)
textProp n = (n, Inline (toSchema (Proxy :: Proxy Text)))

int64Prop :: Text -> (Text, Referenced Schema)
int64Prop n = (n, Inline (toSchema (Proxy :: Proxy Int64)))
