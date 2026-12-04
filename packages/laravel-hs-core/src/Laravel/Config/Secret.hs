module Laravel.Config.Secret (
  Secret,
  mkSecret,
  exposeSecret,
) where

newtype Secret a = Secret a
  deriving stock (Eq)

instance Show (Secret a) where
  show _ = "<redacted>"

mkSecret :: a -> Secret a
mkSecret = Secret

exposeSecret :: Secret a -> a
exposeSecret (Secret value) = value
