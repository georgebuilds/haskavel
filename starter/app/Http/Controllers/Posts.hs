module Http.Controllers.Posts (
  postsIndexSummary,
) where

import Data.Text (Text)
import Domain.Posts (Post (..), unPostTitle)

postsIndexSummary :: [Post] -> [Text]
postsIndexSummary = map (unPostTitle . (.postTitle))
