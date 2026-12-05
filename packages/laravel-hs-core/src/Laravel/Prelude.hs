module Laravel.Prelude (
  -- * Safe Prelude subset (excludes partial head, tail, init, last, read, maximum, minimum, (!!))
  module SafePrelude,

  -- * Ubiquitous data types and helpers
  ByteString,
  LazyByteString,
  Text,
  Map,
  Set,
  Int64,
  Word64,
  Day,
  UTCTime,
  NonEmpty (..),
  Void,
  fromMaybe,
  listToMaybe,
  mapMaybe,
  readMaybe,
  for_,
  traverse_,
  when,
  unless,
  (&),
  (<&>),
  MonadIO (..),

  -- * Core Laravel Haskell runtime types
  AppM (..),
  WebM (..),
  TxM,
  Patch (..),
  FieldErrors (..),
  Validation (..),
  emptyFieldErrors,
  singletonFieldError,
  firstFieldErrors,
  allFieldErrors,
  andThen,
  fromEitherField,
  validatePatch,
) where

import Control.Monad (unless, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.Foldable (for_, traverse_)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Data.Void (Void)
import Data.Word (Word64)
import Laravel.Contract (Patch (..))
import Laravel.Core.App (AppM (..), WebM (..))
import Laravel.Data.Tx (TxM)
import Laravel.Validation (
  FieldErrors (..),
  Validation (..),
  allFieldErrors,
  andThen,
  emptyFieldErrors,
  firstFieldErrors,
  fromEitherField,
  singletonFieldError,
  validatePatch,
 )
import Text.Read (readMaybe)
import Prelude as SafePrelude hiding (head, init, last, maximum, minimum, read, tail, (!!))
