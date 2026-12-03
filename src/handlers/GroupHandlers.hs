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
import AdminGuard (requireAdmin)
import TokenService (JwtSecret)

-- | Admin only: group membership grants roles (see AdminGuard).
createGroupHandler :: JwtSecret -> Pool -> Maybe Text -> GroupsDTO -> Handler NoContent
createGroupHandler secret pool mAuth body = do
    requireAdmin secret mAuth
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

-- | Admin only.
deleteGroupHandler :: JwtSecret -> Pool -> Text -> Maybe Text -> Handler NoContent
deleteGroupHandler secret pool gid mAuth = do
    requireAdmin secret mAuth
    res <- liftIO $ Group.deleteGroup gid pool
    case res of
        Left e -> dbFailure "GROUP" e
        Right [] -> throwApiError err404 "GROUP_NOT_FOUND" "No group exists with this id."
        Right _ -> return NoContent