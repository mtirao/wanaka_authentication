{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

module GroupHandlers(createGroupHandler, getGroupHandler, deleteGroupHandler) where


import Servant
import ApiError (throwApiError, internalError)
import DbError (dbFailure)
import Data.Text (Text)
import Control.Monad.IO.Class (liftIO)
import Hasql.Connection (Connection)
import qualified Hasql.Pool as P
import Hasql.Pool (Pool)
import qualified Group
import GroupsDTO (GroupsDTO(..))

createGroupHandler :: Pool -> GroupsDTO -> Handler NoContent
createGroupHandler pool body = do
    res <- liftIO $ Group.insertGroup body pool
    case res of
        Left e -> dbFailure "GROUP" e
        Right [] -> internalError  -- INSERT ... RETURNING yields one row; empty is unexpected
        Right _ -> return NoContent

getGroupHandler :: Pool -> Text -> Handler [GroupsDTO]
getGroupHandler pool gid = do
    res <- liftIO $ Group.findGroup gid pool
    case res of
        Left e -> dbFailure "GROUP" e
        Right [] -> throwApiError err404 "GROUP_NOT_FOUND" "No group exists with this id."
        Right as -> return $ map Group.toGroupDTO as

deleteGroupHandler :: Pool -> Text -> Handler NoContent
deleteGroupHandler pool gid = do
    res <- liftIO $ Group.deleteGroup gid pool
    case res of
        Left e -> dbFailure "GROUP" e
        Right [] -> throwApiError err404 "GROUP_NOT_FOUND" "No group exists with this id."
        Right _ -> return NoContent