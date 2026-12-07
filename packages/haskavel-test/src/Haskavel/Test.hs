{- |
Module      : Haskavel.Test
Description : Umbrella re-export of Haskavel testing helpers, fakes, factories, and assertions.
License     : MIT

Re-exports deterministic capability fakes, SQLite and PostgreSQL test runners,
query-count budgets, factories, contract round-trip checks, compile-fail
harnesses, and Inertia, jobs, mail, observability, and security assertions.
-}
module Haskavel.Test (
  module Haskavel.Test.Fakes,
  module Haskavel.Test.Broadcast,
  module Haskavel.Test.CompileFail,
  module Haskavel.Test.Contract,
  module Haskavel.Test.Database,
  module Haskavel.Test.Factory,
  module Haskavel.Test.Inertia,
  module Haskavel.Test.Jobs,
  module Haskavel.Test.Mail,
  module Haskavel.Test.Notifications,
  module Haskavel.Test.Observability,
  module Haskavel.Test.Security,
  module Haskavel.Test.Workflow,
) where

import Haskavel.Test.Broadcast
import Haskavel.Test.CompileFail
import Haskavel.Test.Contract
import Haskavel.Test.Database
import Haskavel.Test.Factory
import Haskavel.Test.Fakes
import Haskavel.Test.Inertia
import Haskavel.Test.Jobs
import Haskavel.Test.Mail
import Haskavel.Test.Notifications
import Haskavel.Test.Observability
import Haskavel.Test.Security
import Haskavel.Test.Workflow
