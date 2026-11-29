{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE RecordWildCards       #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}


module GroupsDTO where

import Data.Text
import Data.Aeson
import Data.OpenApi (ToSchema(..))
import SchemaHelpers (objectSchema, textProp, int64Prop)

-- Tenant
data GroupsDTO = GroupsDTO 
    { groupUserId :: Text
    , groupId :: Text
    } deriving (Show)

instance FromJSON GroupsDTO where
    parseJSON (Object v) = GroupsDTO <$>
        v .: "userid" <*>
        v .: "groupid"

instance ToJSON GroupsDTO where
    toJSON GroupsDTO {..} = object [
            "userid" .= groupUserId ,
            "groupid" .= groupId
        ]

instance ToSchema GroupsDTO where
    declareNamedSchema _ = pure $ objectSchema "GroupsDTO"
        [ textProp "userid", textProp "groupid" ]
