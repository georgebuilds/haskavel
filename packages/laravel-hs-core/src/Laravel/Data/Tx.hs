module Laravel.Data.Tx (
  TxM,
) where

newtype TxM a = TxM (IO a)
  deriving newtype (Functor, Applicative, Monad)
