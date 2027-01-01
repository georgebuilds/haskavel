---
description: How to upgrade a Haskavel application, with the steps from 0.3.x to 0.4.0.0, and a repeatable playbook for bumping Hackage index-state while preserving shared freeze parity, checking SQL migrations and drift, and verifying generated TypeScript contracts.
---

<script setup lang="ts">
import { data as pins } from '../.vitepress/toolchain.data'
</script>

# Upgrading and dependency pins

Haskavel separates dependency management into two explicit layers so upgrades stay predictable across developer laptops, CI runners, and production containers:

1. **Workspace pins (`cabal.project`):** Pins `with-compiler: ghc-{{ pins.ghc }}`, Hackage `index-state: {{ pins.indexState }}`, and either the matching framework git tag after publication or local `--framework-path` packages.
2. **Exact solve constraints (`cabal.project.freeze`):** Locks every transitive Hackage package version (`{{ pins.defaultFreezeCount }}` constraints in the default plan, and `{{ pins.driversFreezeCount }}` constraints in `cabal.project.drivers.freeze` when optional S3/SMTP drivers are enabled, sharing `{{ pins.defaultFreezeCount }}/{{ pins.defaultFreezeCount }}` exact versions).

**Do you upgrade from 0.3.x to 0.4.0.0?** Start with the [short check](#short-check). Most applications only need new version numbers.

Review [Compatibility and PVP policy](/reference/compatibility) and root `CHANGELOG.md` before starting an upgrade.

## 1. Upgrading a Haskavel application and reviewing `CHANGELOG.md`

Follow this sequence whenever you move an existing application to a newer patch or minor release, or across a major `A.B` release. The sections after it list what each major release needs:

1. **Inspect release notes:** Read root `CHANGELOG.md` and the per-package `packages/haskavel-*/CHANGELOG.md` files for any breaking changes (`A.B` bump), new environment variables, or schema updates.
2. **Update the framework pin in `cabal.project`:**
   - For standalone apps using `source-repository-package`, update `tag:` to the target release tag (for example `{{ pins.releaseTag }}`) and align `index-state:` with the release's tested baseline (`{{ pins.indexState }}`).
   - For apps tracking a local checkout via `--framework-path`, pull the updated framework checkout and copy its `cabal.project.freeze`.
3. **Update `.cabal` bounds if crossing a major `A.B` boundary:**
   - Patch (`0.4.0.x`) and minor (`0.4.x.0`) releases remain compatible with `haskavel-* >= 0.4 && < 0.5`.
   - Major `A.B` releases require updating your application's `.cabal` bounds to `>= A.B && < A.(B+1)`.
4. **Refresh the freeze file and run all verification gates:**

```sh
cabal update
rm -f cabal.project.freeze
cabal freeze
cabal build all --ghc-options="-Werror"
cabal test all --test-show-details=direct
```

5. **Verify migrations, schema drift, and generated TypeScript contracts:**

```sh
haskavel migrate:status --json
haskavel migrate --json
haskavel migrate:check-drift --json
haskavel contract:generate --check --json
npm ci && npm run typecheck && npm run build
```

If `contract:generate --check --json` reports drift after a contract type update, regenerate the TypeScript files with `haskavel contract:generate`, commit the updated `resources/js/generated/` files, and re-run `npm run typecheck && npm run build`.

`npm ci` needs a `package-lock.json`. A new application does not have one until you run `npm install`.

### Upgrading from `0.3.x` to `0.4.0.0`

#### Short check

Most applications only need new version numbers. List where your source and configuration use the optional OAuth package, its settings, and authenticator codes:

```sh
grep -rnE "haskavel-oauth|Haskavel\.OAuth|OAUTH_|Auth\.Totp" . \
  --include='*.cabal' --include='cabal.project*' --include='*.hs' --include='.env*' \
  --exclude-dir=dist-newstyle --exclude-dir=node_modules
```

The command reads only these files. Also look at the environment variables of your production servers.

| What you find | What to do |
| --- | --- |
| Nothing | [Change the version](#change-the-version). You are done after that |
| `Auth.Totp` | Change the version. Your existing calls continue to work. Read [Authenticator codes](#authenticator-codes) before you use the new enrolments |
| `haskavel-oauth`, `Haskavel.OAuth`, or `OAUTH_` | Do the steps in [Applications with OAuth sign-in](#applications-with-oauth-sign-in) first, and then change the version |

An application from `haskavel new` does not contain any of these, unless you added them.

The release does not have a new migration, and generated TypeScript files do not change. Existing sessions, passwords, encrypted fields, and authenticator secrets stay valid. The only exception is an application whose [stored OAuth accounts need a correction](#_6-correct-stored-oauth-accounts-for-0-4-0-0): that can end sessions.

#### Change the version

1. In `cabal.project`, set `tag: v0.4.0.0` and `index-state: 2026-12-22T11:11:33Z`. Keep `with-compiler: ghc-9.12.5`. An application from 0.3.0.1 or earlier must [change the compiler](/guide/getting-started#_1-prerequisites) too.
2. In your `.cabal` file, change each bound `>= 0.3 && < 0.4` of a `haskavel-*` package to `>= 0.4 && < 0.5`. Do not change the same bound of another package, for example `monad-logger`.

   If each dependency has its own line, as in an application from `haskavel new`, this command does it. It does not touch a line with more than one dependency, and it keeps a copy of the file that ends in `.bak`:

   ```sh
   sed -i.bak -E 's/^([ ,]*(build-depends:)? *haskavel-[a-z0-9-]+ *)>= *0\.3( *)&& *< *0\.4([ ,]*)$/\1>= 0.4\3\&\& < 0.5\4/' *.cabal
   ```

   Then read every bound, and change by hand what the command left:

   ```sh
   grep -nE 'haskavel-|0\.3|0\.4' *.cabal
   ```

   The `version:` at the top of the file is the version of your own application. A new application starts with the version of Haskavel there, and you do not need to change it.

3. If you have a `cabal.project.freeze`, delete it and create it again after step 2. An old one holds crypton 2.3.3, and 0.4.0.0 needs 2.3.6.
4. [Install the `haskavel` CLI](/guide/public-distribution) of version 0.4.0.0, and then run the [commands that check an upgrade](#_1-upgrading-a-haskavel-application-and-reviewing-changelog-md). `migrate:status` must not show a pending migration.

To roll back, restore these files and deploy the old build. The release does not change the database, so an application without OAuth and without the new enrolments does not need anything else. Otherwise:

- If you gave providers [separate names](#two-providers-with-the-same-name), keep these names in the settings of the old build too. Do not restore the shared name, because the stored accounts use the new one.
- If you corrected [subject IDs](#subject-ids-that-were-trimmed), turn that provider off and read the rollback instructions there before you start the old build.
- If you store the new [authenticator enrolments](#authenticator-codes), the old build must be able to read them.

#### Applications with OAuth sign-in

Do these steps before you deploy 0.4.0.0:

1. **Find out if stored accounts need a correction.** A stored account contains the name of the provider and the ID of the user, but not the issuer. Your current settings cannot answer these two questions. Use your deployment history, and ask the provider:

   - **Has a provider name ever belonged to another provider or another issuer?** Look at providers that you removed, at issuer addresses that changed, and at providers that your code builds. Ignore upper and lower case and spaces around the name: `Google` and `google` are the same. If the answer is yes, or you do not know, follow [Two providers with the same name](#two-providers-with-the-same-name). Do this also if only one provider has the name today and the application starts without an error.
   - **Does a Google or OIDC provider use subject IDs with whitespace at the start or end?** Most providers do not. The provider must confirm it for all its users, for example with its documented ID format. An incomplete list of IDs does not show that there are none. If the answer is yes, or you cannot find out, follow [Subject IDs that were trimmed](#subject-ids-that-were-trimmed).

   If both apply, do [both corrections](#if-you-need-both-corrections), and keep sign-in with these providers off until both are complete.

   0.4.0.0 does not start if two configured providers have the same name now, for example if `OAUTH_OIDC_PROVIDER_NAME` is `google` and Google is configured too. Do not only change the name, because stored accounts use it.
2. **Remove OIDC settings from GitHub.** Delete `OAUTH_GITHUB_ISSUER`, `OAUTH_GITHUB_JWKS_URL`, `OAUTH_GITHUB_ID_TOKEN_ALGORITHMS`, and `OAUTH_GITHUB_TRUSTED_AUDIENCES` if you set them. They did not have any effect before, and now they stop the application at startup when GitHub sign-in is configured.
3. **Check the audiences of Google and OIDC tokens.** Look at the `aud` claim of a token, or at the settings of your client at the provider. A token that names only your client ID is not affected. If there are other audiences and you trust them, list all of them in [`OAUTH_GOOGLE_TRUSTED_AUDIENCES` or `OAUTH_OIDC_TRUSTED_AUDIENCES`](/guide/oauth-social-login#trusted-audiences). You can set the variable before the upgrade, because 0.3.x ignores it. Without it, 0.4.0.0 refuses the sign-in with HTTP `400` and the log text `id_token names an untrusted audience`.
4. **Change code that builds the configuration itself.** Applications that use `parseOAuthConfig` can skip this. Set the two new fields of `OAuthProviderConfig`:

   ```haskell
   import Haskavel.OAuth (OAuthProviderConfig (..), defaultIdTokenPolicy)

   withDefaults :: OAuthProviderConfig -> OAuthProviderConfig
   withDefaults provider =
     provider {idTokenPolicy = defaultIdTokenPolicy, trustedAudiences = []}
   ```

   Build the `oauthProviders` map with `oauthProvidersFromList`. `Map.fromList` drops a provider with a repeated name without an error. For an `OAuthProviderGitHub` configuration, use these two values, leave `jwksUri` and `expectedIssuer` as `Nothing`, and remove the `openid` scope. Other values are refused, because GitHub sign-in does not verify an ID token.
5. **Change code that uses provider keys directly.** See [Code that uses provider keys](#code-that-uses-provider-keys). Most applications do not have such code.

Then [change the version](#change-the-version). If you build against the tag, `packages/haskavel-oauth` in `subdir:` stays the same.

After you deploy, sign in once with each provider, and look at the log:

- `oauth.identity.subject_outer_whitespace` names a provider whose user has an ID with whitespace. It does not show the ID. Turn the provider off, and [correct the stored accounts](#subject-ids-that-were-trimmed).
- If a monitor matches the whole log text `id_token signature is invalid`, allow for more text after it. If a provider publishes several keys with the same `kid`, 0.4.0.0 tries [up to four of them](/guide/oauth-social-login#keys-with-the-same-id), and the text says how many.
- Each HTTP request to a provider now has a limit of 10 seconds that includes the response body. Only a slow DNS lookup can take longer.

You can also [restrict the ID token algorithms](/guide/oauth-social-login#restrict-the-algorithms-of-a-provider) of each provider. This is optional.

#### Code that uses provider keys

- Set the new field `jwkPublicKey = Nothing` where your code builds a `Jwk` with all its fields. It holds the `pub` value of an `AKP` key.
- Decode key set bytes from a provider with `decodeJwkSet`. The `FromJSON` instance of `JwkSet` now skips malformed keys instead of failing, so its result can be empty, and it cannot detect duplicate members. Decoding a `Jwk` now fails for a `null` in `kid`, `alg`, `use`, or `key_ops`, and for a `key_ops` that does not allow verification.
- Call `closeJwksCache` after the last sign-in if you [create a cache or run a server yourself](/guide/oauth-social-login#provider-keys). `defaultOAuthRuntime` does this when Haskavel's server shuts down.
- `lookupJwksCache` now also measures elapsed time. A test that passes a fixed time can get `Nothing` after the maximum age has passed. Create the cache with `newJwksCacheWithClock` and a test `Clock` to control that time. A supplied time before the stored time no longer gives `Nothing` by itself.
- `exchangeAuthorizationCode` now reads the clock of the cache for the age of the keys, and not its time argument. A test that stores keys with a fixed time and then signs in needs a cache from `newJwksCacheWithClock` with the same fixed `Clock`. The actions of that clock must return promptly and must not wait for anything.

#### Authenticator codes

If your application stores TOTP secrets, its existing calls continue to work with the stored secrets. You only need to act if you want to record the algorithm of each enrolment with the new `TotpEnrolment`:

- Before you read stored secrets with `totpEnrolmentFromText`, check how you stored them. Base32 text that you verified with `defaultTotpConfig` does not need a migration. If you used another algorithm, digits, or period, [keep those settings for the existing rows](/guide/authentication-and-sessions#secrets-with-other-settings), or those users cannot sign in. If you stored raw bytes, [mark the format of each row](/guide/authentication-and-sessions#secrets-stored-as-raw-bytes), because the content of a row does not show it.
- Deploy the new reader to every server [before you store the new form](/guide/authentication-and-sessions#deploy-the-reader-before-the-writer), and keep it in every release that you can roll back to.

### Upgrading from `0.2.x` to `0.3.0.0`

- Update internal `haskavel-*` bounds to `>= 0.3 && < 0.4` and use `tag: v0.3.0.0` in standalone `cabal.project` files.
- Handle `RunStarted` in exhaustive matches on `ScheduleRunStatus`. Use `scheduleRunStatusCountsAsCompleted` to count terminal runs.
- Update direct `PageWith` construction for the added `pageShell` field, or use the page helper functions.
- Set `OAUTH_OIDC_JWKS_URL` for generic OIDC providers and handle `OAuthUnknownIdTokenKey` in exhaustive OAuth error matches.
- Pass a `JwksCache` to `exchangeAuthorizationCode` and provide `jwksUri` when constructing `OAuthProviderConfig` directly.

### Upgrading from `0.1.0.0` to `0.2.0.0`

- Update internal `haskavel-*` bounds in your application `.cabal` file from `>= 0.1 && < 0.2` to `>= 0.2 && < 0.3` and update `tag: v0.2.0.0` in standalone `cabal.project` files.
- If your code constructs `NewOptions` or `NewProjectResult` from `Haskavel.Cli.New`, set the new `newFrontend :: FrontendPreset` (`FrontendVue` or `FrontendReact`) and `resFrontend :: FrontendPreset` fields.
- Existing `haskavel-core`, `haskavel-inertia`, `haskavel-test`, `haskavel-driver-s3`, and `haskavel-driver-smtp` application code compiles unchanged on `0.2.0.0`.

## 2. Bumping Hackage `index-state` and preserving freeze parity

When bumping `index-state` in the framework workspace (or in an application that enables the optional `cabal.project.drivers` overlay), both `cabal.project.freeze` and `cabal.project.drivers.freeze` MUST stay at 100% shared version parity (`0` mismatches across all `{{ pins.defaultFreezeCount }}` shared packages) and keep cloud/SMTP/copyleft packages out of the default plan.

Run the following ordered sequence from the repository root:

```sh
# 1. Update index-state in cabal.project (and Haskavel.Cli.New when maintaining the monorepo)
cabal update

# 2. Regenerate default freeze file first
rm -f cabal.project.freeze cabal.project.drivers.freeze
cabal freeze

# 3. Regenerate drivers freeze file constrained by the default freeze pins
#    so every shared package retains exact 1-to-1 version parity
cabal freeze --project-file=cabal.project.drivers

# 4. Verify 100% shared freeze parity and clean license/cloud-SDK audit
cabal build all --ghc-options="-Werror"
python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json
cabal build all --project-file=cabal.project.drivers --builddir=dist-newstyle-drivers
python3 scripts/audit-plan.py --plan dist-newstyle-drivers/cache/plan.json --allow-cloud --allow-mpl
python3 scripts/audit-plan.py --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze

# 5. Verify PVP bounds still cover every frozen version, plus migrations and TS contracts
python3 scripts/check-pvp.py
python3 scripts/check-release-plan.py
cabal run -v0 exe:haskavel -- migrate:status --json
cabal run -v0 exe:haskavel -- migrate:check-drift --json
cabal run -v0 exe:starter-cli -- contract:generate --check --json
npm --prefix starter ci && npm --prefix starter run typecheck && npm --prefix starter run build
cabal test all --test-show-details=direct
```

### Recovering from freeze-parity mismatches

If `scripts/audit-plan.py --check-freeze-parity` reports version drift on one or more shared packages because `cabal freeze --project-file=cabal.project.drivers` solved a different version than `cabal.project.freeze`:

1. Inspect the reported package name and the two conflicting versions printed on `stderr`.
2. Pass the shared default constraints explicitly during the drivers freeze pass (or narrow the conflicting upper/lower bound in the driver `.cabal` file so both solvers agree on the same version).
3. Re-run `cabal build all --project-file=cabal.project.drivers --builddir=dist-newstyle-drivers` and `python3 scripts/audit-plan.py --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze` until it prints `Freeze parity: OK (0 mismatches)`.
4. Re-run `python3 scripts/check-pvp.py` to confirm every frozen package version still falls inside the declared PVP bounds of the nine native framework `.cabal` files.

## 3. Verifying SQL migrations and schema drift after an upgrade

Haskavel does not mutate production schemas automatically on boot. After any dependency or framework upgrade:

1. Run `haskavel migrate:status --json` against your staging database to verify every previously applied migration's SHA-256 checksum matches the repository SQL files.
2. Run `haskavel migrate --json` to apply any new numbered SQL migrations inside a PostgreSQL advisory lock.
3. Run `haskavel migrate:check-drift --json` and confirm it exits `0` with `"findingCount": 0` (exit code `4` signals unmapped tables, missing columns, or type mismatches between Persistent models and the live catalog).
4. For SQLite development databases, confirm companion files under `database/migrations/sqlite/` stay synchronized with `database/migrations/`.

## 4. Regenerating TypeScript contracts and checking frontend compatibility

Whenever a release changes a `HasContract` DTO, `Patch` helper, or `Routes.Web`/`Routes.Api` path:

```sh
cabal run -v0 exe:starter-cli -- contract:generate --check --json
```

If the command exits non-zero, regenerate the files and verify the Vue 3 + Vite `{{ pins.viteMajor }}` build:

```sh
cabal run -v0 exe:starter-cli -- contract:generate
npm --prefix starter ci
npm --prefix starter run typecheck
npm --prefix starter run build
```

When upgrading frontend packages (`vite`, `vue`, `@inertiajs/vue3`, `typescript`, `vue-tsc`), keep `starter/package.json` and `packages/haskavel-cli/src/Haskavel/Cli/New.hs` (`renderPackageJson`) synchronized; `scripts/check-release-plan.py` fails CI if they diverge.

## 5. Framework maintainer checklist for cutting a release

Before tagging a new version (for example `{{ pins.releaseTag }}`):

1. Align the ten framework manifests and changelogs, the starter and examples, CLI runtime and generated project pins, and root changelog to the target version. Replace each `YYYY-MM-DD` in the changelogs with the release date in the last commit before the tag.
2. Run `python3 scripts/check-pvp.py --write-baseline` if the exposed API changes intentionally under a minor `C` or major `A.B` bump. The native PVP check runs ten Cabal checks including the starter and builds nine native sdists including SMTP. The GitHub release supplies eight native archives and one Miso WASM archive. Test Miso with the separate WASM project and distribute SMTP through the repository overlay.
3. Run `python3 scripts/check-release-plan.py --cli-bin "$(cabal list-bin -v0 exe:haskavel)"` to confirm standalone `haskavel new`, `deploy/Dockerfile`, `docs/guide/getting-started.md`, and freeze parity all align.
4. Create the annotated git tag (`git tag -a {{ pins.releaseTag }} -m "Release {{ pins.releaseTag }}"`) and confirm `python3 scripts/check-release-plan.py --cli-bin "$(cabal list-bin -v0 exe:haskavel)" --require-git-tag` exits `0`. This also fails while a changelog still contains `YYYY-MM-DD`, or if the working files differ from the tag. Do this before the first upload, and do not push the tag yet.
5. Publish in the [documented order](/guide/public-distribution#registry-publication-order).
6. Before you publish the draft prerelease, download its nine release assets and `SHA256SUMS.txt` into an empty directory. Independently record the approved full source commit and run `python3 scripts/verify-release-assets.py --source-ref "$TAG" --expected-commit "$APPROVED_SHA" --archives "$DOWNLOAD_DIR"`. The verifier peels the tag, rebuilds native and WASM sdists from that Git object, and matches every asset to its declared and rebuilt SHA-256.

## 6. Correct stored OAuth accounts for 0.4.0.0

Most applications do not need this section. It is for applications that use `haskavel-oauth` and that the steps in [Applications with OAuth sign-in](#applications-with-oauth-sign-in) send here.

### If you need both corrections

Turn the providers off once, and turn them on again only after both corrections:

1. Get the exact subject IDs, as in step 1 of [Subject IDs that were trimmed](#subject-ids-that-were-trimmed).
2. Do steps 1 to 8 of [Two providers with the same name](#two-providers-with-the-same-name). Do not do step 9 yet.
3. Do steps 3 to 6 of [Subject IDs that were trimmed](#subject-ids-that-were-trimmed) for each provider that needs it. Use the new name of the provider in the queries.
4. Complete the steps in [Credentials of affected accounts](#credentials-of-affected-accounts), if they apply to your application.
5. Start every instance with the settings of the providers and their new names.

### Credentials of affected accounts

This applies to each of the two corrections if a person who is signed in to your application can change or add a credential: a password, an email address, an API token, a second factor, or anything else that gives access. It does not apply to the starter. A signed-in person cannot change the password or the address there, and it does not have API tokens.

An affected account is each account whose sessions you must end in the steps below. The wrong person could have set its credentials, and these still work after you end the sessions and remove the link. Treat all of them as unsafe:

1. Before you end the sessions, block all access to every affected account: each way to sign in, password resets, and API tokens. If your application cannot block one account, turn off all its sign-in routes and its API token access.
2. Before you turn sign-in on again, reset the password of each affected account to one that nobody knows. Revoke its API tokens, its reset links, and every other credential. Restore an email address that is proven to belong to the owner, for example the address from before the name was shared.
3. Keep each account blocked until its owner is [proven](#two-providers-with-the-same-name) and step 2 is complete for it. The owner can then set a new password. If you cannot block one account, all sign-in routes and the API token access stay off until this is done for every affected account.

### Two providers with the same name

If `OAUTH_OIDC_PROVIDER_NAME` is the name of another configured provider, 0.3.x uses only the generic OIDC provider. The Google or GitHub configuration does not have any effect. 0.4.0.0 refuses this configuration at startup.

The same problem can exist without an error, if the name had another owner earlier: a provider that you removed, or another issuer. In the steps below, "the other provider" is then that earlier one. Its settings are already gone, and you do not need its rows unless you want to use it again.

The rows in `oauth_identity` contain the provider name and the subject ID, but not the issuer. A subject ID is unique only within its issuer, so the same ID can belong to one person at Google and to another person at the OIDC provider. If both providers have used the name at some time, a row does not show whose account it is. 0.3.x can also have signed a person in to the account of someone else through such a row.

**If only the OIDC provider has ever handled sign-ins with this name, and always with the same issuer**, all rows belong to it. Your deployment history must show this. To remove the other provider, you only need to remove its settings. To keep both, do the steps below, and move every row. No session is at risk, because nobody else could reach these accounts, so you can skip step 4.

**Otherwise, decide who owns each row.** Do this also if you only remove the other provider, because the OIDC provider keeps using all rows with the shared name. One of these is proof:

- A record from the moment when the link was first made. It must show the issuer, the subject ID, and that the person owned the account, for example because the sign-in created it.
- The same person controls both the local account and the provider account. A new link shows this, so the simplest way is to remove the row, and the user links again.

A later sign-in log is only a hint, also if it contains the issuer and the subject ID. 0.3.x looked up the account by the shared name, so the log can show the right provider account next to the account of someone else. The creation date, the email address, and a list of subject IDs are also only hints. A row without proof is unclear, and step 6 removes it.

**Before a user links again,** they must prove that the local account is theirs without the shared provider. The local password or a password reset mail to the verified address is sufficient in the starter, because a person who is signed in to the wrong account cannot change either there. If your application has pages that change the address or the password, use a value from before the name was shared, or another proof, and follow [Credentials of affected accounts](#credentials-of-affected-accounts). A link to another provider is not proof, because a person in the wrong account could add one.

**Change the rows.** Keep both providers off until no row is unclear:

1. Remove the settings of both providers from every instance, and restart all of them. This stops sign-in, callbacks, linking, and unlinking for these providers. Wait until every old process has ended.
2. If you keep both providers, choose a new name for the OIDC provider. Check that it is not in use. If the result is not `0`, choose another name:

   ```sql
   SELECT COUNT(*) FROM oauth_identity WHERE provider = :new_name;
   ```

   Register the new callback address at the OIDC provider, for example `/auth/oauth/acme/callback`, and change your links to `/auth/oauth/acme/redirect`.
3. Read the rows, and write down the owner of each one. The second query shows the other links of these accounts. They need the same proof:

   ```sql
   SELECT id, account_id, provider_subject, provider_email, created_at
   FROM oauth_identity
   WHERE provider = :shared_name
   ORDER BY id;

   SELECT id, account_id, provider, provider_subject, created_at
   FROM oauth_identity
   WHERE provider <> :shared_name
     AND account_id IN (
       SELECT account_id FROM oauth_identity WHERE provider = :shared_name
     )
   ORDER BY id;
   ```

4. If signed-in users can change or add credentials, first [block the affected accounts](#credentials-of-affected-accounts). Then start a transaction, and end all sessions of every account with the shared name, also if its owner is known and the link stays. Another person can still be signed in to it, and a session does not depend on the link:

   ```sql
   DELETE FROM auth_session
   WHERE account_id IN (
     SELECT account_id FROM oauth_identity WHERE provider = :shared_name
   );
   ```

   An account whose link was removed earlier is not in this list. If that is possible, end the sessions of all users.

   If your sessions are in Redis, call `env.sessionStore.revokeAccountSessions accountId Nothing` for each `account_id` from step 3. Do this before step 9. It is not part of the transaction, but you can repeat it.
5. If you keep both providers, run this statement for each row that belongs to the OIDC provider. Rows that belong to the other provider keep the name:

   ```sql
   UPDATE oauth_identity
   SET provider = :new_name
   WHERE id = :identity_id
     AND account_id = :account_id
     AND provider = :shared_name
     AND provider_subject = :provider_subject;
   ```

6. Remove each unclear row, including the other links from step 3. If you do not need the other provider, also remove the rows that belong to it. `:provider` is the name in the row:

   ```sql
   DELETE FROM oauth_identity
   WHERE id = :identity_id
     AND account_id = :account_id
     AND provider = :provider
     AND provider_subject = :provider_subject;
   ```

7. Remove the sign-ins that were in progress, and repeat the first query of step 3. Use the same name twice if you do not change it:

   ```sql
   DELETE FROM oauth_login_attempt
   WHERE provider IN (:shared_name, :new_name);
   ```

8. Commit only if every `UPDATE` and every `DELETE` from `oauth_identity` changed exactly one row, and the query shows only rows with a known owner. Otherwise roll back and start again at step 3.
9. If you blocked accounts in step 4, [make their credentials safe](#credentials-of-affected-accounts) first. Then start every instance with the new settings. Do not use the shared name for two providers again, also after a rollback to 0.3.x.

### Subject IDs that were trimmed

0.3.x removed whitespace at the start and end of the `sub` claim before it stored it in `oauth_identity.provider_subject`. 0.4.0.0 uses the exact value and does not look for a trimmed one. Only Google and generic OIDC sign-in are affected, and only for a provider whose IDs have such whitespace.

Until the row is corrected, an affected user does not reach the old account. What happens depends on the email address in the token:

- If a local account has that address, the sign-in gets HTTP `409`. The exception is `OAUTH_LINKING_POLICY=verified_email_clear_password`, if the address is verified on both sides. Haskavel then links the account again under the exact ID, removes its local password, and ends its other sessions. The old row stays.
- If no local account has that address, Haskavel creates a new, empty account.
- If the token does not contain an address, the sign-in gets HTTP `400`.

The old row is also a risk. Another user whose exact ID is the trimmed text would sign in to that account, and this can happen before the affected user signs in. The warning in the log is therefore too late to protect the account. Correct the rows while the provider is off:

1. Ask the provider for the exact subject IDs of all its users, also of deleted ones. The stored value does not show that it was trimmed. Note each ID that starts or ends with whitespace, which includes tabs, line breaks, and Unicode spaces. If there are none, you can stop here.
2. Remove the settings of the provider from every instance, and restart all of them. This stops sign-in, callbacks, linking, and unlinking for it. Wait until every old process has ended. An instance with 0.3.x that still has the settings can store trimmed IDs again.
3. Start a transaction. For each ID from step 1, read the rows with the exact and the trimmed value:

   ```sql
   SELECT id, account_id, provider_subject, provider_email, created_at
   FROM oauth_identity
   WHERE provider = :provider
     AND provider_subject IN (:exact_subject, :trimmed_subject);
   ```

4. Decide what to do with them. If only one user has an ID with this trimmed value, nobody else could reach the account, so its sessions can stay. If several users have such an ID, which includes a user whose exact ID is the trimmed value, first end all sessions of the accounts in both rows. Do this also if the owner is known and the rows stay. If signed-in users can change or add credentials, [block these accounts](#credentials-of-affected-accounts) before you end the sessions:

   ```sql
   DELETE FROM auth_session
   WHERE account_id IN (
     SELECT account_id FROM oauth_identity
     WHERE provider = :provider
       AND provider_subject IN (:exact_subject, :trimmed_subject)
   );
   ```

   For sessions in Redis, call `env.sessionStore.revokeAccountSessions accountId Nothing` for each of these accounts before step 7. An account whose link was removed earlier is not found here either. If that is possible, end the sessions of all users.

   Other links of these shared accounts need [proof](#two-providers-with-the-same-name) too, because the wrong person could add them.

   | Rows | Action |
   | --- | --- |
   | Only the trimmed value, and only one user has an ID with this trimmed value | Correct the row |
   | Only the trimmed value, and several users have such an ID | They shared one account. Find the owner with the same [kinds of proof](#two-providers-with-the-same-name). A sign-in log is not proof here either. Correct the row if the owner's ID has whitespace, and leave it if not. If the owner is unclear, remove the row |
   | Both values, for the same account | Remove the row with the trimmed value, unless another user's exact ID is that value. Then the account was shared, and you must find its owner in the same way |
   | Both values, for different accounts of the same user | Choose the account to keep. To keep the one with the trimmed value, remove the other row first, and then correct this one. To keep the one with the exact value, remove the row with the trimmed value |
   | Both values, for different users | Leave both rows. They are correct |

   Correct a row with this statement:

   ```sql
   UPDATE oauth_identity
   SET provider_subject = :exact_subject
   WHERE id = :identity_id
     AND account_id = :account_id
     AND provider = :provider
     AND provider_subject = :trimmed_subject;
   ```

   Remove a row with this statement:

   ```sql
   DELETE FROM oauth_identity
   WHERE id = :identity_id
     AND account_id = :account_id
     AND provider = :provider
     AND provider_subject = :provider_subject;
   ```

5. Commit only if every `UPDATE` and every `DELETE` from `oauth_identity` changed exactly one row. Otherwise roll back and start again at step 3.
6. Start 0.4.0.0 on every instance, still without the provider. When the last instance with 0.3.x has ended, repeat the query of step 3. If it shows a row that you did not decide to keep, an old instance was still writing. Stop it, and start again at step 3.
7. If you blocked accounts in step 4, [make their credentials safe](#credentials-of-affected-accounts) first. Then add the settings of the provider again on every instance.

If you cannot get all subject IDs, you cannot find the affected rows. Keep the provider off until you have removed the rows of all users who could be affected, and ended the sessions of their accounts. If the provider cannot tell you which users these are, remove all rows with this provider name, and end the sessions of all their accounts. The rules for [credentials of affected accounts](#credentials-of-affected-accounts) apply to all of these accounts too. The users then [prove that the account is theirs](#two-providers-with-the-same-name) without this provider, and link it again. That stores the exact ID.

**Before you roll back to 0.3.x**, turn the provider off on every instance. 0.3.x looks for the trimmed value, so it does not find a corrected row. If another user's exact ID is that value, it signs the affected user in to the account of that other user. Turn the provider on again only if all IDs of the provider are still different after trimming, and after you changed the corrected rows back to the trimmed value in one transaction. If two IDs are the same after trimming, keep the provider off for as long as you use 0.3.x.

## Related pages

- [Compatibility and PVP policy](/reference/compatibility) lists the full tested toolchain matrix, OS tiers, PVP rules, and `vendor/smtp-mail-0.3.0.0/` policy.
- [Migrations and schema drift](/guide/migrations) details SQL migration locking, checksums, and drift recovery.
- [Production drivers (S3 and SMTP)](/guide/production-drivers) explains enabling `cabal.project.drivers` safely.
