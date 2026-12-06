module ObjectKeyToJsonFail where

import Data.Aeson (Value, toJSON)
import Haskavel.Services (ObjectKey)

-- Intentional compile failure: ObjectKey must never serialize via ToJSON into JSON or Inertia props.
forbiddenEncodeObjectKey :: ObjectKey -> Value
forbiddenEncodeObjectKey = toJSON
