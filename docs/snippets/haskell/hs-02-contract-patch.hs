module Snippet_hs_02_contract_patch where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (Day)
import Haskavel.Contract (
  HasContract (..),
  Patch,
  ViaContract (..),
  int64DecimalContract,
  isoDateContract,
  objectContract,
  patchField,
  reqField,
  textContract,
 )

-- @SNIPPET_BODY@
