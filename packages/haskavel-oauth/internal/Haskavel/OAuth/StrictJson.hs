{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.StrictJson
Description : JSON decoding that refuses duplicate object members.
License     : MIT

RFC 7515, RFC 7517, and RFC 7519 require unique member names. Aeson keeps one
of the duplicates, so another consumer can read the same signed bytes in a
different way. This module keeps every member until uniqueness is checked.
-}
module Haskavel.OAuth.StrictJson (
  Document (..),
  parseDocument,
  uniqueNames,
  decodeDocument,
  decodeUnique,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecodeStrict')
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (Lit (..), TkArray (..), TkRecord (..), Tokens (..))
import Data.Aeson.Decoding.Tokens qualified as Tokens
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | A JSON document that still has every object member, in source order.
data Document
  = DocumentObject ![(Key, Document)]
  | DocumentArray ![Document]
  | DocumentScalar !Value

-- | Parses a complete JSON document without removing duplicate members.
parseDocument :: ByteString -> Either Text Document
parseDocument bytes = do
  -- Aeson checks the whole input, including bytes after the document.
  _ <- first T.pack (eitherDecodeStrict' @Value bytes)
  first T.pack (fst <$> fromTokens (bsToTokens bytes))

fromTokens :: forall k. Tokens k String -> Either String (Document, k)
fromTokens tokens =
  case tokens of
    TkLit literal rest -> Right (DocumentScalar (literalValue literal), rest)
    TkText text rest -> Right (DocumentScalar (String text), rest)
    TkNumber number rest -> Right (DocumentScalar (numberValue number), rest)
    TkArrayOpen items -> first DocumentArray <$> fromItems items
    TkRecordOpen members -> first DocumentObject <$> fromMembers members
    TkErr err -> Left err
  where
    literalValue LitNull = Null
    literalValue LitTrue = Bool True
    literalValue LitFalse = Bool False
    numberValue (Tokens.NumInteger n) = Number (fromInteger n)
    numberValue (Tokens.NumDecimal n) = Number n
    numberValue (Tokens.NumScientific n) = Number n

fromItems :: forall k. TkArray k String -> Either String ([Document], k)
fromItems (TkArrayEnd rest) = Right ([], rest)
fromItems (TkArrayErr err) = Left err
fromItems (TkItem tokens) = do
  (item, rest) <- fromTokens tokens
  first (item :) <$> fromItems rest

fromMembers :: forall k. TkRecord k String -> Either String ([(Key, Document)], k)
fromMembers (TkRecordEnd rest) = Right ([], rest)
fromMembers (TkRecordErr err) = Left err
fromMembers (TkPair name tokens) = do
  (member, rest) <- fromTokens tokens
  first ((name, member) :) <$> fromMembers rest

-- | Refuses an object that has two members with the same name.
uniqueNames :: [(Key, a)] -> Either Text ()
uniqueNames = go Set.empty . map fst
  where
    go _ [] = Right ()
    go seen (name : rest)
      | name `Set.member` seen = Left ("duplicate member " <> T.pack (show (Key.toText name)))
      | otherwise = go (Set.insert name seen) rest

-- | Decodes a document and refuses duplicate members at every depth.
decodeDocument :: FromJSON a => Document -> Either Text a
decodeDocument document = toValue document >>= first T.pack . parseEither parseJSON
  where
    toValue (DocumentScalar value) = Right value
    toValue (DocumentArray items) = toJSON <$> traverse toValue items
    toValue (DocumentObject members) = do
      uniqueNames members
      Object . KeyMap.fromList <$> traverse (traverse toValue) members

-- | Like 'eitherDecodeStrict'', but refuses duplicate members at every depth.
decodeUnique :: FromJSON a => ByteString -> Either Text a
decodeUnique bytes = parseDocument bytes >>= decodeDocument
