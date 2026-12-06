{- |
Module      : Haskavel.Driver.Redis
Description : Optional MIT Redis/Valkey 8 driver umbrella re-export module for Haskavel.
License     : MIT

Provides opt-in Valkey 8 / Redis 7 implementations of 'Haskavel.Cache.CacheStore',
'Haskavel.Web.Session.SessionStore', and 'Haskavel.RateLimit.RateLimiter', plus
a dedicated 'Haskavel.Driver.Redis.PubSub.RedisPubSubConn' seam, readiness probe,
and @redis:status@ / @redis:check@ CLI commands.
-}
module Haskavel.Driver.Redis (
  module Haskavel.Driver.Redis.Config,
  module Haskavel.Driver.Redis.Cache,
  module Haskavel.Driver.Redis.Session,
  module Haskavel.Driver.Redis.RateLimit,
  module Haskavel.Driver.Redis.PubSub,
  module Haskavel.Driver.Redis.Broadcast,
  module Haskavel.Driver.Redis.Extension,
) where

import Haskavel.Driver.Redis.Broadcast
import Haskavel.Driver.Redis.Cache
import Haskavel.Driver.Redis.Config
import Haskavel.Driver.Redis.Extension
import Haskavel.Driver.Redis.PubSub
import Haskavel.Driver.Redis.RateLimit
import Haskavel.Driver.Redis.Session
