{-# LANGUAGE OverloadedStrings #-}

module ForgeOpaqueDomainFail where

import Domain.Accounts
import Domain.Posts

-- Intentionally fails GHC compilation: opaque domain newtypes hide their data constructors.
forgedTitle :: PostTitle
forgedTitle = PostTitle ""

forgedSlug :: PostSlug
forgedSlug = PostSlug "INVALID SLUG"

forgedSubtitle :: PostSubtitle
forgedSubtitle = PostSubtitle "   "

forgedBudget :: WordBudget
forgedBudget = WordBudget (-5)

forgedVersion :: ExpectedVersion
forgedVersion = ExpectedVersion 0

forgedEmail :: EmailAddress
forgedEmail = EmailAddress "not-an-email"
