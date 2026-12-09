{- |
Module      : Haskavel.Web.AcceptLanguage
Description : Deterministic RFC 9110 Accept-Language negotiation for locale catalogs.
License     : MIT

Parses @Accept-Language@ quality values, prefers exact locale matches over
same-primary-language matches, honours wildcards and explicit @q=0@ exclusions,
and falls back deterministically when a header is missing, malformed, or wholly
unsupported.

The negotiator matches catalog identifiers case-insensitively and treats
underscores and hyphens as equivalent separators, so @en-US@ selects an
@en_US@ catalog. It performs no filesystem or network access.
-}
module Haskavel.Web.AcceptLanguage (
  AcceptLanguageConfig (..),
  defaultAcceptLanguageConfig,
  mkAcceptLanguageConfig,
  LanguageRange (..),
  parseAcceptLanguage,
  negotiateAcceptLanguage,
  acceptLanguageVaryHeader,
) where

import Data.ByteString (ByteString)
import Data.Char (isAscii, isDigit, toLower)
import Data.List (maximumBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (HeaderName, hVary)

-- | Validated locale catalog and fallback selection.
data AcceptLanguageConfig = AcceptLanguageConfig
  { acceptLanguageSupported :: ![Text]
  , acceptLanguageFallback :: !Text
  }
  deriving stock (Eq, Show)

-- | The minimal starter catalogs: @en_US@, @es@, and @fr@ with an @en_US@ fallback.
defaultAcceptLanguageConfig :: AcceptLanguageConfig
defaultAcceptLanguageConfig =
  AcceptLanguageConfig
    { acceptLanguageSupported = ["en_US", "es", "fr"]
    , acceptLanguageFallback = "en_US"
    }

{- | Validates a non-empty locale catalog and resolves the optional fallback to
its canonical catalog spelling. A missing fallback prefers @en_US@ when it is
supported and otherwise uses the first catalog entry.
-}
mkAcceptLanguageConfig :: [Text] -> Maybe Text -> Either Text AcceptLanguageConfig
mkAcceptLanguageConfig supported mFallback
  | null supported = Left "Accept-Language negotiation requires at least one supported locale."
  | otherwise =
      case fallbackRaw of
        Just raw ->
          case canonicalLocale supported raw of
            Just canonical ->
              Right
                AcceptLanguageConfig
                  { acceptLanguageSupported = supported
                  , acceptLanguageFallback = canonical
                  }
            Nothing ->
              Left
                ( "Accept-Language fallback '"
                    <> raw
                    <> "' is not present in the supported locale catalog."
                )
        Nothing ->
          Right
            AcceptLanguageConfig
              { acceptLanguageSupported = supported
              , acceptLanguageFallback = defaultFallback
              }
  where
    defaultFallback =
      case canonicalLocale supported "en_US" of
        Just canonical -> canonical
        Nothing -> fromMaybe "en_US" (listToMaybe supported)
    fallbackRaw = fmap T.strip mFallback

-- | One parsed client language range with an exact integer quality (0..1000).
data LanguageRange = LanguageRange
  { languageRangeTag :: !Text
  , languageRangeWildcard :: !Bool
  , languageRangeQuality :: !Int
  , languageRangeIndex :: !Int
  }
  deriving stock (Eq, Show)

{- | Parses an @Accept-Language@ header value. Malformed ranges and malformed
quality values are skipped without rejecting well-formed sibling ranges.
-}
parseAcceptLanguage :: ByteString -> [LanguageRange]
parseAcceptLanguage raw =
  [ range
  | (idx, part) <- zip [0 ..] (T.splitOn "," (TE.decodeUtf8Lenient raw))
  , Just range <- [parseRange idx part]
  ]

parseRange :: Int -> Text -> Maybe LanguageRange
parseRange idx raw =
  case T.splitOn ";" raw of
    [] -> Nothing
    (rawTag : params) -> do
      let tag = normalizeTag rawTag
          wildcard = tag == "*"
      if not wildcard && not (validLanguageTag tag)
        then Nothing
        else do
          quality <- parseQualityParams params
          pure
            LanguageRange
              { languageRangeTag = tag
              , languageRangeWildcard = wildcard
              , languageRangeQuality = quality
              , languageRangeIndex = idx
              }

parseQualityParams :: [Text] -> Maybe Int
parseQualityParams [] = Just fullQuality
parseQualityParams (param : rest) =
  case T.breakOn "=" param of
    (name, afterEq)
      | T.toLower (T.strip name) == "q" && not (T.null afterEq) ->
          parseQualityValue (T.drop 1 afterEq)
    _ -> parseQualityParams rest

-- | Quality values are represented as thousandths to keep ordering exact.
parseQualityValue :: Text -> Maybe Int
parseQualityValue raw =
  case T.splitOn "." (T.strip raw) of
    [whole]
      | whole == "0" -> Just 0
      | whole == "1" -> Just fullQuality
      | otherwise -> Nothing
    [whole, fraction]
      | (whole == "0" || whole == "1")
      , T.length fraction <= 3
      , T.all isDigit fraction ->
          let thousandths = readThousandths fraction
           in if whole == "1" && thousandths /= 0
                then Nothing
                else Just thousandths
    _ -> Nothing
  where
    readThousandths fraction =
      case T.length fraction of
        0 -> 0
        1 -> digitAt 0 * 100
        2 -> digitAt 0 * 100 + digitAt 1 * 10
        _ -> digitAt 0 * 100 + digitAt 1 * 10 + digitAt 2
      where
        digitAt i =
          case T.uncons (T.drop i fraction) of
            Just (c, _) -> fromEnum c - fromEnum '0'
            Nothing -> 0

fullQuality :: Int
fullQuality = 1000

{- | Selects a supported locale for a header value. Missing, empty, malformed,
and wholly unsupported headers return the configured fallback.
-}
negotiateAcceptLanguage :: AcceptLanguageConfig -> Maybe ByteString -> Text
negotiateAcceptLanguage cfg mHeader =
  case fmap (T.strip . TE.decodeUtf8Lenient) mHeader of
    Nothing -> fallback
    Just raw | T.null raw -> fallback
    Just raw ->
      case chooseBestCandidate candidates of
        Just candidate -> candidateLanguageRange candidate
        Nothing -> fallback
      where
        ranges = parseAcceptLanguage (TE.encodeUtf8 raw)
        candidates =
          [ Candidate
              { candidateLocale = locale
              , candidateSupportedIndex = supportedIndex
              , candidateRange = local
              , candidateSpecificity = specificity
              }
          | (supportedIndex, locale) <- zip [0 :: Int ..] cfg.acceptLanguageSupported
          , Just (local, specificity) <- [bestLocal ranges (normalizeTag locale)]
          , local.languageRangeQuality > 0
          ]
  where
    fallback = cfg.acceptLanguageFallback

data Candidate = Candidate
  { candidateLocale :: !Text
  , candidateSupportedIndex :: !Int
  , candidateRange :: !LanguageRange
  , candidateSpecificity :: !Int
  }

candidateLanguageRange :: Candidate -> Text
candidateLanguageRange candidate = candidate.candidateLocale

bestLocal :: [LanguageRange] -> Text -> Maybe (LanguageRange, Int)
bestLocal ranges supportedTag =
  case matches of
    [] -> Nothing
    _ ->
      let maxSpecificity = maximum (map snd matches)
          mostSpecific = [(range, specificity) | (range, specificity) <- matches, specificity == maxSpecificity]
       in if any (\(range, _) -> range.languageRangeQuality == 0) mostSpecific
            then Just (bestBySpecificityThenIndex mostSpecific)
            else Just (bestPositiveMatch matches)
  where
    matches =
      [ (range, specificity)
      | range <- ranges
      , Just specificity <- [matchSpecificity range supportedTag]
      ]

bestPositiveMatch :: [(LanguageRange, Int)] -> (LanguageRange, Int)
bestPositiveMatch matches =
  maximumBy
    ( comparing
        ( \(range, specificity) ->
            (range.languageRangeQuality, specificity, negate range.languageRangeIndex)
        )
    )
    [match | match@(range, _) <- matches, range.languageRangeQuality > 0]

bestBySpecificityThenIndex :: [(LanguageRange, Int)] -> (LanguageRange, Int)
bestBySpecificityThenIndex matches =
  maximumBy
    ( comparing
        ( \(range, specificity) ->
            (specificity, negate range.languageRangeIndex)
        )
    )
    matches

chooseBestCandidate :: [Candidate] -> Maybe Candidate
chooseBestCandidate [] = Nothing
chooseBestCandidate (first : rest) = Just (foldl pick first rest)
  where
    pick current candidate =
      if betterCandidate candidate current then candidate else current

betterCandidate :: Candidate -> Candidate -> Bool
betterCandidate candidate current =
  case compare candidateQuality currentQuality of
    GT -> True
    LT -> False
    EQ ->
      case (candidateExplicit, currentExplicit) of
        (True, False) -> True
        (False, True) -> False
        _ ->
          candidateIndex < currentIndex
            || ( candidateIndex == currentIndex
                   && ( candidate.candidateSpecificity > current.candidateSpecificity
                          || ( candidate.candidateSpecificity == current.candidateSpecificity
                                 && candidate.candidateSupportedIndex < current.candidateSupportedIndex
                             )
                      )
               )
  where
    candidateQuality = candidate.candidateRange.languageRangeQuality
    currentQuality = current.candidateRange.languageRangeQuality
    candidateExplicit = candidate.candidateSpecificity > 0
    currentExplicit = current.candidateSpecificity > 0
    candidateIndex = candidate.candidateRange.languageRangeIndex
    currentIndex = current.candidateRange.languageRangeIndex

matchSpecificity :: LanguageRange -> Text -> Maybe Int
matchSpecificity range supportedTag
  | range.languageRangeWildcard = Just 0
  | range.languageRangeTag == supportedTag = Just 2
  | primarySubtag range.languageRangeTag == primarySubtag supportedTag = Just 1
  | otherwise = Nothing

-- | Header pair suitable for appending to an existing @Vary@ response header.
acceptLanguageVaryHeader :: (HeaderName, ByteString)
acceptLanguageVaryHeader = (hVary, "Accept-Language")

normalizeTag :: Text -> Text
normalizeTag =
  T.map (\c -> if c == '_' then '-' else c)
    . T.toLower
    . T.strip

primarySubtag :: Text -> Text
primarySubtag = T.takeWhile (/= '-')

validLanguageTag :: Text -> Bool
validLanguageTag tag =
  case T.splitOn "-" tag of
    [] -> False
    [""] -> False
    (primary : rest) ->
      validSubtag True primary && all (validSubtag False) rest

validSubtag :: Bool -> Text -> Bool
validSubtag primary subtag =
  let len = T.length subtag
      firstOk =
        if primary
          then maybe False (isAsciiLetter . toLower . fst) (T.uncons subtag)
          else True
   in len >= 1
        && len <= 8
        && firstOk
        && T.all (\c -> isAsciiLetter c || isDigit c) subtag

isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAscii c && (c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z')

canonicalLocale :: [Text] -> Text -> Maybe Text
canonicalLocale supported raw =
  let normalized = normalizeTag raw
   in case [locale | locale <- supported, normalizeTag locale == normalized] of
        (locale : _) -> Just locale
        [] -> Nothing
