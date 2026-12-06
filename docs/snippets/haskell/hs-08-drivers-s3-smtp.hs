module Snippet_hs_08_drivers_s3_smtp where

import Haskavel.Config (AppEnvMode)
import Haskavel.Core.Lifecycle (ResourceScope)
import Haskavel.Driver.S3 (S3Config, newS3Storage, s3Extension)
import Haskavel.Driver.Smtp (SmtpConfig, newSmtpMailer, smtpExtension)
import Haskavel.Extension (Extension)
import Haskavel.Services (Logger, Mailer, Storage)

-- @SNIPPET_BODY@
