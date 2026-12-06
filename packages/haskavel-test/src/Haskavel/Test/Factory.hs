module Haskavel.Test.Factory (
  FactorySeq,
  newFactorySeq,
  nextFactorySeq,
  Factory (..),
  mkFactory,
  withOverride,
  buildOne,
  buildMany,
  createOne,
  createMany,
  createInApp,
  createManyInApp,
) where

import Control.Monad (replicateM)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Word (Word64)
import Database.Persist (Entity (..), PersistEntity, PersistEntityBackend, SafeToInsert, insert)
import Database.Persist.Postgresql (SqlBackend)
import Haskavel.Core.App (AppM)
import Haskavel.Data (transaction_)
import Haskavel.Data.Tx (TxM, runSql)

newtype FactorySeq = FactorySeq (IORef Word64)

newFactorySeq :: IO FactorySeq
newFactorySeq = FactorySeq <$> newIORef 0

nextFactorySeq :: FactorySeq -> IO Word64
nextFactorySeq (FactorySeq ref) =
  atomicModifyIORef' ref (\n -> let !n' = n + 1 in (n', n'))

-- | Pure deterministic factory parameterized by a monotonic sequence number.
newtype Factory a = Factory
  { runFactory :: Word64 -> a
  }
  deriving stock (Functor)

mkFactory :: (Word64 -> a) -> Factory a
mkFactory = Factory

withOverride :: (a -> a) -> Factory a -> Factory a
withOverride f (Factory gen) = Factory (f . gen)

buildOne :: Word64 -> Factory a -> a
buildOne n (Factory gen) = gen n

buildMany :: Word64 -> Int -> Factory a -> [a]
buildMany startSeq count (Factory gen) =
  [gen (startSeq + fromIntegral i) | i <- [0 .. max 0 count - 1]]

createOne ::
  (PersistEntity a, PersistEntityBackend a ~ SqlBackend, SafeToInsert a) =>
  Word64 ->
  Factory a ->
  TxM (Entity a)
createOne seqNum factory = do
  let record = buildOne seqNum factory
  key <- runSql (insert record)
  pure (Entity key record)

createMany ::
  (PersistEntity a, PersistEntityBackend a ~ SqlBackend, SafeToInsert a) =>
  Word64 ->
  Int ->
  Factory a ->
  TxM [Entity a]
createMany startSeq count factory =
  traverse (\i -> createOne (startSeq + fromIntegral i) factory) [0 .. max 0 count - 1]

createInApp ::
  (PersistEntity a, PersistEntityBackend a ~ SqlBackend, SafeToInsert a) =>
  FactorySeq ->
  Factory a ->
  AppM (Entity a)
createInApp seqCounter factory = do
  seqNum <- liftIO (nextFactorySeq seqCounter)
  transaction_ (createOne seqNum factory)

createManyInApp ::
  (PersistEntity a, PersistEntityBackend a ~ SqlBackend, SafeToInsert a) =>
  FactorySeq ->
  Int ->
  Factory a ->
  AppM [Entity a]
createManyInApp seqCounter count factory = do
  seqNums <- replicateM (max 0 count) (liftIO (nextFactorySeq seqCounter))
  transaction_ (traverse (\n -> createOne n factory) seqNums)
