{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE RecordWildCards       #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}


module UserPermissionsDTO where

import Data.Text
import Data.Aeson
import Data.OpenApi (ToSchema(..))
import SchemaHelpers (objectSchema, textProp, int64Prop)
import Control.Lens.Internal.CTypes (Int64)

-- User Permissions DTO
data UserAuthorizationDTO = UserAuthorizationDTO
    { authUserExec :: Int64
    , authUserRead :: Int64
    , authUserWrite :: Int64
    } deriving (Show)

instance ToJSON UserAuthorizationDTO where
    toJSON UserAuthorizationDTO {..} = object [
            "userexec" .= authUserExec,
            "userread" .= authUserRead,
            "userwrite" .= authUserWrite
        ]

data UserAuthorizationRequestDTO = UserAuthorizationRequestDTO
    { authUserId :: Text
    , authResource :: Text
    } deriving (Show)

instance FromJSON UserAuthorizationRequestDTO where
    parseJSON (Object v) = UserAuthorizationRequestDTO <$>
        v .: "userid" <*>
        v .: "resource"
        
-- User Permissions DTO
data UserPermissionsDTO = UserPermissionsDTO
    { permGroupExec :: Int64
    , permGroupRead :: Int64
    , permGroupWrite :: Int64
    , permOtherExec :: Int64
    , permOtherRead :: Int64
    , permOtherWrite :: Int64
    , permResource :: Text
    , permUserExec :: Int64
    , permUserRead :: Int64
    , permUserWrite :: Int64
    } deriving (Show)

instance FromJSON UserPermissionsDTO where
    parseJSON (Object v) = UserPermissionsDTO <$>
        v .: "groupexec" <*>
        v .: "groupread" <*>
        v .: "groupwrite" <*>
        v .: "otherexec" <*>
        v .: "otherread" <*>
        v .: "otherwrite" <*>
        v .: "resource" <*>
        v .: "userexec" <*>
        v .: "userread" <*>
        v .: "userwrite"

instance ToJSON UserPermissionsDTO where
    toJSON UserPermissionsDTO {..} = object [
            "groupexec" .= permGroupExec,
            "groupread" .= permGroupRead,
            "groupwrite" .= permGroupWrite,
            "otherexec" .= permOtherExec,
            "otherread" .= permOtherRead,
            "otherwrite" .= permOtherWrite,
            "resource" .= permResource, 
            "userexec" .= permUserExec,
            "userread" .= permUserRead,
            "userwrite" .= permUserWrite
        ]

instance ToSchema UserAuthorizationDTO where
    declareNamedSchema _ = pure $ objectSchema "UserAuthorizationDTO"
        [ int64Prop "userexec", int64Prop "userread", int64Prop "userwrite" ]

instance ToSchema UserAuthorizationRequestDTO where
    declareNamedSchema _ = pure $ objectSchema "UserAuthorizationRequestDTO"
        [ textProp "userid", textProp "resource" ]

instance ToSchema UserPermissionsDTO where
    declareNamedSchema _ = pure $ objectSchema "UserPermissionsDTO"
        [ int64Prop "groupexec", int64Prop "groupread", int64Prop "groupwrite"
        , int64Prop "otherexec", int64Prop "otherread", int64Prop "otherwrite"
        , textProp "resource"
        , int64Prop "userexec", int64Prop "userread", int64Prop "userwrite"
        ]
