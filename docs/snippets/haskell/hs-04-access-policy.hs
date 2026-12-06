{-# LANGUAGE TypeOperators #-}

module Snippet_hs_04_access_policy where

import Data.Int (Int64)
import Haskavel.Auth.Policy (Access, RouteAccessLevel (..))
import Servant.API (Capture, DeleteNoContent, Get, JSON, Post, (:-), (:>))

newtype PostId = PostId Int64
data PostSummaryDto = PostSummaryDto
data PostDto = PostDto
data PageResponse a = PageResponse [a]

-- @SNIPPET_BODY@
