---
type: "concept"
title: "OAuth sign-in identity"
tags: ["oauth", "oidc", "security"]
generated:
  by: "workflow:signin-gaps"
  at: "2027-01-01T00:00:00Z"
---

# OAuth sign-in identity

`oauth_identity` finds an account by the provider name and the subject ID. Both must therefore mean exactly one provider and one person. How a token is verified before that is in [OAuth ID token algorithms](oauth-id-token-algorithms.md).

Two configured providers must not have the same name. One would replace the other in the map and take its ID token settings with it, or both would use the same stored accounts. Names are compared after trimming and in lower case, as in URLs. `parseOAuthConfigForMode` compares the configured providers before it builds the map. `checkOAuthProviders` covers a configuration that code builds, and `defaultOAuthRuntime`, `oauthWaiMount`, and `oauthExtensionWithConfig` call it. A row does not contain the issuer, and a subject ID is unique only within its issuer. The current settings therefore cannot show that the rows of a name have one owner: a removed provider, or an earlier issuer, can have used the name too. If two providers have used one name, only a record of the first verified link, or control of both the local account and the provider account, shows who owns a row. A later sign-in log, a creation date, an email address, or a subject export does not: the lookup in 0.3.x could already give the account of another person. The upgrade page therefore keeps both providers off, and removes each unclear row so that the user links again. Do not weaken this to a guess. Sessions do not depend on the link, so all sessions of these accounts end before a provider returns, also when the owner is known. The same rules apply to an account that several users reached through one trimmed subject ID. A person in the wrong account could also add a link to another provider, because linking needs only a session. If the application lets a signed-in person change or add credentials, those of every affected account are unsafe, because they still work after the sessions end. The upgrade page therefore blocks all access to such an account until its owner is proven and its password, email address, API tokens, reset links, and other credentials are reset or revoked. If one account cannot be blocked, all sign-in routes stay off. The starter does not need this: its password changes only through a mailed reset link, and it does not have a page that changes the address, or API tokens. Check this again if the starter gets one.

A provider that `Map.fromList` already dropped cannot be found, so code should use `oauthProvidersFromList`. `oauthWaiApp` and `exchangeAuthorizationCode` do not check, and the guide says so.

An ID token is accepted only if `aud` contains the client ID and every other value is in the provider's `trustedAudiences` (OpenID Connect Core 1.0 section 3.1.3.7). The list is empty by default and exact. `OAUTH_GOOGLE_TRUSTED_AUDIENCES` and `OAUTH_OIDC_TRUSTED_AUDIENCES` set it, with the same startup rules as the algorithm allowlist. The `azp` rules are separate and come first: several audiences need an `azp` that is the client ID, and any other `azp` is refused. The error names the setting. It must not contain the audience, because that is token content. Camavel has the same contract, so change both together.

The subject ID is the exact `sub` of the ID token (OpenID Connect Core 1.0 section 2). Do not trim it, and do not fall back to a trimmed value, because that can select another person's account. An empty or whitespace-only `sub` is refused. This is our decision and not a rule of the standard. The callback logs `oauth.identity.subject_outer_whitespace` with the provider name for a `sub` with outer whitespace, because 0.3.x stored the trimmed value. The entry must not contain the ID. It is too late to protect an account, because a user whose exact ID is the trimmed text can sign in first.

The correction of trimmed rows needs a cutover: the provider is off on every instance, the rows change in one transaction with compare-and-set statements, and the provider returns only when every instance runs 0.4.0.0. An instance with 0.3.x reads and writes trimmed IDs. For a rollback the provider stays off until the rows are trimmed again, and for the whole time if two IDs of the provider are the same after trimming.

Haskavel does not call the UserInfo endpoint of an OIDC provider. If that is added, its `sub` must be compared exactly with the one from the ID token (section 5.3.2).
