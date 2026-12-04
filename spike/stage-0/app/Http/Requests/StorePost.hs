module Http.Requests.StorePost
  ( PostDto (..)
  , PostsIndexItemDto (..)
  , PostsIndexProps (..)
  , PostEditProps (..)
  , UpdatePostInput (..)
  , ValidatedPostPatch (..)
  , domainPostToDto
  , validateUpdatePost
  , allPostContracts
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, (.:), (.:!), (.:?), (.=))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Posts
  ( DomainPost (..)
  , PostId (..)
  , PostStatus (..)
  , PostTitle
  , TitleError (..)
  , UserId (..)
  , maxPostTitleLength
  , mkPostTitle
  , unPostTitle
  )
import Framework.Contract
  ( ContractDef (..)
  , FieldSpec (..)
  , HasContract (..)
  , Patch (..)
  , TsType (..)
  , ViaContract (..)
  )

data PostDto = PostDto
  { id       :: Int
  , authorId :: Int
  , title    :: Text
  , subtitle :: Maybe Text
  , body     :: Text
  , status   :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostDto)

instance HasContract PostDto where
  contractDef _ =
    ContractDef
      { contractName = "PostDto"
      , contractFields =
          [ FieldSpec "id" TsNumber False
          , FieldSpec "authorId" TsNumber False
          , FieldSpec "title" TsString False
          , FieldSpec "subtitle" (TsNullable TsString) False
          , FieldSpec "body" TsString False
          , FieldSpec "status" (TsUnion [TsLiteral "draft", TsLiteral "scheduled", TsLiteral "published"]) False
          ]
      , manualOverride = False
      }
  contractToValue dto =
    object
      [ "id" .= dto.id
      , "authorId" .= dto.authorId
      , "title" .= dto.title
      , "subtitle" .= dto.subtitle
      , "body" .= dto.body
      , "status" .= dto.status
      ]
  contractParseValue =
    withObject "PostDto" $ \o ->
      PostDto
        <$> o .: "id"
        <*> o .: "authorId"
        <*> o .: "title"
        <*> o .:? "subtitle"
        <*> o .: "body"
        <*> o .: "status"

data PostsIndexItemDto = PostsIndexItemDto
  { id    :: Int
  , title :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexItemDto)

instance HasContract PostsIndexItemDto where
  contractDef _ =
    ContractDef
      { contractName = "PostsIndexItemDto"
      , contractFields =
          [ FieldSpec "id" TsNumber False
          , FieldSpec "title" TsString False
          ]
      , manualOverride = False
      }
  contractToValue item =
    object
      [ "id" .= item.id
      , "title" .= item.title
      ]
  contractParseValue =
    withObject "PostsIndexItemDto" $ \o ->
      PostsIndexItemDto <$> o .: "id" <*> o .: "title"

data PostsIndexProps = PostsIndexProps
  { posts :: [PostsIndexItemDto]
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostsIndexProps)

instance HasContract PostsIndexProps where
  contractDef _ =
    ContractDef
      { contractName = "PostsIndexProps"
      , contractFields =
          [ FieldSpec "posts" (TsArray (TsNamed "PostsIndexItemDto")) False
          ]
      , manualOverride = False
      }
  contractToValue p = object ["posts" .= p.posts]
  contractParseValue = withObject "PostsIndexProps" $ \o -> PostsIndexProps <$> o .: "posts"

data PostEditProps = PostEditProps
  { post      :: PostDto
  , updateUrl :: Text
  , indexUrl  :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostEditProps)

instance HasContract PostEditProps where
  contractDef _ =
    ContractDef
      { contractName = "PostEditProps"
      , contractFields =
          [ FieldSpec "post" (TsNamed "PostDto") False
          , FieldSpec "updateUrl" TsString False
          , FieldSpec "indexUrl" TsString False
          ]
      , manualOverride = False
      }
  contractToValue p =
    object
      [ "post" .= p.post
      , "updateUrl" .= p.updateUrl
      , "indexUrl" .= p.indexUrl
      ]
  contractParseValue =
    withObject "PostEditProps" $ \o ->
      PostEditProps
        <$> o .: "post"
        <*> o .: "updateUrl"
        <*> o .: "indexUrl"

data UpdatePostInput = UpdatePostInput
  { title    :: Text
  , subtitle :: Patch Text
  , body     :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract UpdatePostInput)

instance HasContract UpdatePostInput where
  contractDef _ =
    ContractDef
      { contractName = "UpdatePostInput"
      , contractFields =
          [ FieldSpec "title" TsString False
          , FieldSpec "subtitle" (TsNullable TsString) True
          , FieldSpec "body" TsString False
          ]
      , manualOverride = False
      }
  contractToValue inp =
    let baseFields =
          [ "title" .= inp.title
          , "body" .= inp.body
          ]
        subField =
          case inp.subtitle of
            Keep  -> []
            Clear -> ["subtitle" .= Null]
            Set s -> ["subtitle" .= s]
     in object (baseFields <> subField)
  contractParseValue =
    withObject "UpdatePostInput" $ \o ->
      -- (.:!) yields Nothing only when the key is absent, so an explicit
      -- null reaches Patch's FromJSON instance and decodes to Clear.
      UpdatePostInput
        <$> o .: "title"
        <*> (fromMaybe Keep <$> o .:! "subtitle")
        <*> o .: "body"

data ValidatedPostPatch = ValidatedPostPatch
  { validTitle    :: PostTitle
  , validSubtitle :: Patch Text
  , validBody     :: Text
  }
  deriving stock (Eq, Show)

domainPostToDto :: DomainPost -> PostDto
domainPostToDto p =
  let statusTag =
        case p.status of
          Draft         -> "draft"
          Scheduled _   -> "scheduled"
          Published _ _ -> "published"
   in PostDto
        { id = fromIntegral p.postId.unPostId
        , authorId = fromIntegral p.authorId.unUserId
        , title = unPostTitle p.title
        , subtitle = p.subtitle
        , body = p.body
        , status = statusTag
        }

validateUpdatePost :: UpdatePostInput -> Either (Map Text Text) ValidatedPostPatch
validateUpdatePost inp =
  let titleCheck =
        case mkPostTitle inp.title of
          Right t -> Right t
          Left TitleBlank -> Left ("title", "Title cannot be blank.")
          Left (TitleTooLong n) ->
            Left
              ( "title"
              , "Title length (" <> T.pack (show n) <> ") exceeds maximum of " <> T.pack (show maxPostTitleLength) <> "."
              )
      bodyTrimmed = T.strip inp.body
      bodyCheck =
        if T.null bodyTrimmed
          then Left ("body", "Body cannot be blank.")
          else Right bodyTrimmed
      errs =
        Map.fromList $
          [e | Left e <- [titleCheck]] <> [e | Left e <- [bodyCheck]]
   in case (titleCheck, bodyCheck) of
        (Right vt, Right vb) ->
          Right
            ValidatedPostPatch
              { validTitle = vt
              , validSubtitle = fmap T.strip inp.subtitle
              , validBody = vb
              }
        _ -> Left errs

allPostContracts :: [ContractDef]
allPostContracts =
  [ contractDef (Proxy @PostDto)
  , contractDef (Proxy @PostsIndexItemDto)
  , contractDef (Proxy @PostsIndexProps)
  , contractDef (Proxy @PostEditProps)
  , contractDef (Proxy @UpdatePostInput)
  ]
