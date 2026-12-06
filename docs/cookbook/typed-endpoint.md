---
description: Add a new JSON API route to the starter end to end, from a HasContract response type and a Servant route field to the handler, the generated TypeScript types and route helper, the CI drift check, and tests.
---

# Add a typed API endpoint

This recipe adds `GET /api/posts/:post/summary` to the starter. It returns a compact `PostSummaryDto` that a list view could use. Along the way you will touch every layer that keeps Haskell and TypeScript in agreement.

::: info Example code
The code on this page is a worked example that you add yourself. It is not in the repository. Every type, function, and command it uses is real, and you can follow along in a clean checkout.
:::

**You will change four Haskell modules**, regenerate five TypeScript/metadata files, and add two tests:

| Step | File |
| --- | --- |
| 1. Response contract | `starter/app/Http/Requests/StorePost.hs` |
| 2. Route declaration | `starter/app/Routes/Api.hs` |
| 3. Handler | `starter/app/Http/Controllers/Posts.hs` |
| 4. Wiring | `starter/app/Application.hs` |
| 5. TypeScript registration | `starter/app/Http/Requests/StorePost.hs` (`starterExtraDecls`) |
| 6. Generated output | `starter/resources/js/generated/*` |
| 7. Tests | `starter/test/` |

## 1. Define the response contract

Add the record next to the other request and response types. Its `HasContract` instance is the single source of truth for both the Aeson codecs and the TypeScript interface:

```haskell
-- starter/app/Http/Requests/StorePost.hs
data PostSummaryDto = PostSummaryDto
  { id :: !PostId
  , title :: !Text
  , status :: !PostStatus
  , hasSubtitle :: !Bool
  , wordBudget :: !Int64
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PostSummaryDto)

instance HasContract PostSummaryDto where
  contract =
    objectContract "PostSummaryDto" $
      PostSummaryDto
        <$> reqField "id" (.id) postIdContract
        <*> reqField "title" (.title) textContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "hasSubtitle" (.hasSubtitle) boolContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract

toPostSummaryDto :: DomainPost -> PostSummaryDto
toPostSummaryDto p =
  PostSummaryDto
    { id = p.postId
    , title = unPostTitle p.title
    , status = p.status
    , hasSubtitle = maybe False (not . T.null . unPostSubtitle) p.subtitle
    , wordBudget = unWordBudget p.wordBudget
    }
```

Add `PostSummaryDto (..)` and `toPostSummaryDto` to the module's export list, and import `boolContract` from `Haskavel.Contract`.

Choosing combinators is the important design step. `wordBudget` is an `Int64`, so `int64DecimalContract` sends it as a string and refuses raw JSON numbers. `id` uses the existing branded `postIdContract`. See [Type-safe contracts](/concepts/type-safe-contracts) for the full list.

::: tip New modules need a Cabal entry
If you put the DTO in a new module, such as `Http.Resources.PostSummary`, add it to `exposed-modules` in `starter/application.cabal`. Cabal does not discover modules automatically, and the reload supervisor restarts GHCi when the `.cabal` file changes.
:::

## 2. Declare the route

Add a field to `PostsApiRoutes`. Route modules import types only, never controllers:

```haskell
-- starter/app/Routes/Api.hs
data PostsApiRoutes mode = PostsApiRoutes
  { show ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> Get '[JSON] (ViaContract PostDto)
  , summary ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> "summary"
          :> Get '[JSON] (ViaContract PostSummaryDto)
  , patch ::
      mode
        :- Access 'VerifiedAccess
          :> Capture "post" PostId
          :> ReqBody '[JSON] (ViaContract UpdatePostInput)
          :> Patch '[JSON] (ViaContract PostDto)
  , publish ::
      mode
        :- Access ('RoleAccess "editor")
          :> Capture "post" PostId
          :> "publish"
          :> Post '[JSON] (ViaContract PostDto)
  , destroy ::
      mode
        :- Access 'VerifiedAccess
          :> Capture "post" PostId
          :> DeleteNoContent
  }
  deriving stock (Generic)
```

Import `PostSummaryDto` from `Http.Requests.StorePost`. Because `apiLinks = allFieldLinks' renderRelativeLink` is derived from the record, `apiLinks.posts.summary :: PostId -> Text` exists immediately, and `apiRouteInventory` picks up the new route with the name `api.posts.summary`.

## 3. Write the handler

API handlers in the starter run in `WebM` so they can enforce session authentication and resource policies via `requireAuthenticatedApi` and `authorizePolicyWeb`. Signal a missing post with `NotFoundError`, which the hoisting layer turns into a `404` JSON response:

```haskell
-- starter/app/Http/Controllers/Posts.hs
apiSummary :: PostStore -> PostId -> WebM (ViaContract PostSummaryDto)
apiSummary postStore pid = do
  principal <- requireAuthenticatedApi
  mDom <- liftApp (loadDomainPostService postStore pid)
  domPost <- case mDom of
    Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
    Just dp -> pure dp
  authorizePolicyWeb (canViewPost principal domPost)
  pure (ViaContract (toPostSummaryDto domPost))
```

Export `apiSummary` from the module.

::: info Database and in-memory fallback
`loadDomainPostService` queries the configured SQLite or PostgreSQL pool inside `transaction` whenever `dbPool` is present, and falls back to the in-memory `PostStore` in unit tests without a database. See [AppM, WebM, and TxM](/concepts/appm-webm-txm).
:::

## 4. Wire the handler in the composition root

`Application.hs` is the only module that connects routes to controllers:

```haskell
-- starter/app/Application.hs
apiRoutesServer :: PostsController.PostStore -> ApiRoutes (AsServerT WebM)
apiRoutesServer postStore =
  ApiRoutes
    { auth =
        AuthApiRoutes
          { me = AuthController.apiMe
          , login = AuthController.apiLogin
          }
    , posts =
        PostsApiRoutes
          { show = PostsController.apiShow postStore
          , summary = PostsController.apiSummary postStore
          , patch = PostsController.apiPatch postStore
          , publish = PostsController.apiPublish postStore
          , destroy = PostsController.apiDestroy postStore
          }
    }
```

::: warning Build with -Werror
A missing field in this record is a `-Wmissing-fields` warning in plain GHC, and it would fail at runtime if ignored. The workspace and CI build with `--ghc-options="-Werror"`, which turns it into a compile error. Keep it that way.
:::

If the handler's type does not match the route, for example if it returns `PostDto` instead of `PostSummaryDto`, GHC rejects the field assignment and points at this line.

## 5. Register the contract for TypeScript

Inertia page props are discovered from the route tree automatically. API payloads are registered explicitly in the starter's extra declarations:

```haskell
-- starter/app/Http/Requests/StorePost.hs
starterExtraDecls :: [TsDecl]
starterExtraDecls =
  concat
    [ contractDeclsOf (Proxy @TeamSlug)
    , contractDeclsOf (Proxy @PostDto)
    , contractDeclsOf (Proxy @PostSummaryDto)
    , contractDeclsOf (Proxy @UpdatePostInput)
    , contractDeclsOf (Proxy @ExternalPermalink)
    ]
```

`contractDeclsOf` collects the declaration and everything it references, such as `PostId` and `PostStatus`. Duplicates are normalized away, and a conflicting definition under the same name stops generation with `ConflictingDeclDefinition`.

## 6. Build, inspect, and regenerate

From the repository root:

```sh
cabal build all --ghc-options="-Werror"
cabal run -v0 exe:haskavel -- route:list
```

The table now includes the new row:

```text
GET     /api/posts/:post/summary   api.posts.summary   api:json   auth   -> PostSummaryDto
```

Regenerate the TypeScript and confirm that CI will pass:

```sh
cabal run -v0 exe:haskavel -- contract:generate
cabal run -v0 exe:haskavel -- contract:generate --check   # exit 0 means up to date
npm --prefix starter run typecheck
```

`types.ts` gains the interface, and `routes.ts` gains a helper:

```ts
// starter/resources/js/generated/types.ts
export interface PostSummaryDto {
  readonly id: PostId;
  readonly title: string;
  readonly status: PostStatus;
  readonly hasSubtitle: boolean;
  readonly wordBudget: DecimalIntString;
}

// starter/resources/js/generated/routes.ts (inside routes.api.posts)
summary: (params: { readonly post: PostId }): RouteTarget<"get"> => ({ method: "get", url: `/api/posts/${encodeURIComponent(String(params.post))}/summary` }),
```

Commit the regenerated files with the Haskell change. If you forget, `contract:generate --check` exits `3` and lists the stale files.

## 7. Call it from TypeScript

The generated helper and type make the client call checked end to end:

```ts snippet=ts-02-typed-endpoint
import { routes } from "@/generated/routes";
import type { PostId, PostSummaryDto } from "@/generated/types";
import { parseDecimalBigInt } from "@/generated/scalars";

export async function loadSummary(post: PostId): Promise<PostSummaryDto> {
  const target = routes.api.posts.summary({ post });
  const response = await fetch(target.url, { method: target.method.toUpperCase() });
  if (!response.ok) throw new Error(`Summary request failed: ${response.status}`);
  return (await response.json()) as PostSummaryDto;
}

export async function remainingBudget(post: PostId, used: bigint): Promise<bigint> {
  const summary = await loadSummary(post);
  // wordBudget arrives as a string, so convert it explicitly before doing arithmetic.
  return parseDecimalBigInt(summary.wordBudget) - used;
}
```

Passing a `UserId` where `post` expects a `PostId` is a TypeScript error, because both are branded string types. The `@/generated` path alias is illustrative. Use whatever import path your frontend build configures.

## 8. Test it

Add a contract round-trip property next to the existing ones in `starter/test/Properties/ContractPropertySpec.hs`. Build a `genPostSummaryDto` generator from the helpers that file already defines, such as `genSafeText` and `genPostStatus`, and follow `genPostDto` for IDs and `Int64` boundary values:

```haskell
it "round-trips PostSummaryDto" $
  property $
    forAll genPostSummaryDto assertContractRoundTrip
```

Add an authenticated HTTP smoke test against the real WAI application, using `actingAsPrincipal` from `Haskavel.Test`:

```haskell
describe "Post summary API" $ do
  it "returns 200 for the seeded post when authenticated and 404 for an unknown post" $ do
    (baseEnv, _) <- mkTestAppEnv
    (authedEnv, authCookie, _) <- actingAsPrincipal testAuthorPrincipal baseEnv
    app <- mkStarterWaiApp authedEnv
    rOk <- sendReq app methodGet "/api/posts/9007199254740993/summary" [(hCookie, authCookie)] ""
    simpleStatus rOk `shouldBe` status200
    rMissing <- sendReq app methodGet "/api/posts/1/summary" [(hCookie, authCookie)] ""
    simpleStatus rMissing `shouldBe` status404
```

Run the non-PostgreSQL suite:

```sh
cabal test application-test --test-show-details=direct --test-option='--skip=Postgres'
```

## Checklist

- [ ] The response type has a `HasContract` instance and derives `ToJSON` and `FromJSON` via `ViaContract`.
- [ ] The route lives in `Routes.Api` and does not import a controller.
- [ ] The handler is wired in `Application.hs`, and the build passes with `-Werror`.
- [ ] The contract is listed in `starterExtraDecls`.
- [ ] `contract:generate --check` exits `0` and `npm --prefix starter run typecheck` passes.
- [ ] A round-trip property and an HTTP test cover the endpoint.

## Related pages

- [Routing and contracts](/guide/routing-and-contracts) explains `InertiaGet`, `BrowserForm`, and `MountedWai` for browser routes.
- [Errors and status codes](/reference/error-handling) lists every `AppHttpError` and its response.
- [haskavel CLI](/reference/cli) documents `route:list` and `contract:generate` output and exit codes.
