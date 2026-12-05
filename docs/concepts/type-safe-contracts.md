---
description: How one HasContract instance drives Aeson encoding, decoding, and the generated TypeScript types, including Patch (Keep, Clear, Set), nullable versus optional fields, tagged unions, Int64 values beyond JavaScript's safe range, deterministic codegen, and verified manual overrides.
---

# Type-safe contracts

A Laravel application usually keeps three descriptions of the same payload: a PHP form request or API resource, a JSON shape on the wire, and a TypeScript interface someone wrote by hand. They drift. Laravel Haskell keeps one description, a `HasContract` instance, and derives the other two from it.

## One instance, three outputs

```haskell
-- starter/app/Http/Requests/StorePost.hs
data UpdatePostInput = UpdatePostInput
  { title :: !Text
  , subtitle :: !(Patch Text)
  , embargoDate :: !(Patch Day)
  , status :: !PostStatus
  , wordBudget :: !Int64
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract UpdatePostInput)

instance HasContract UpdatePostInput where
  contract =
    objectContract "UpdatePostInput" $
      UpdatePostInput
        <$> reqField "title" (.title) textContract
        <*> patchField "subtitle" (.subtitle) textContract
        <*> patchField "embargoDate" (.embargoDate) isoDateContract
        <*> reqField "status" (.status) postStatusContract
        <*> reqField "wordBudget" (.wordBudget) int64DecimalContract
```

From that single definition:

1. **Encoding.** `deriving ToJSON via ViaContract` serializes the record exactly as the contract describes.
2. **Decoding.** `deriving FromJSON via ViaContract` parses with the same field rules, so a client cannot send a shape the server would not itself produce.
3. **TypeScript.** `laravel-hs contract:generate` renders the declaration into `starter/resources/js/generated/types.ts`:

```ts
export interface UpdatePostInput {
  readonly title: string;
  readonly subtitle?: string | null;
  readonly embargoDate?: IsoDate | null;
  readonly status: PostStatus;
  readonly wordBudget: DecimalIntString;
}
```

There is no Template Haskell and no generic deriving magic. A contract is an ordinary applicative value, so it is easy to read, test, and extend.

## Field combinators and their wire semantics

The difference between "absent", "null", and "present" matters for partial updates, and JavaScript cannot express it without care. Each combinator picks one meaning explicitly:

| Combinator | Haskell field | Missing key | `null` | Value | TypeScript |
| --- | --- | --- | --- | --- | --- |
| `reqField` | `a` | Rejected | Rejected | `a` | `readonly f: T;` |
| `nullableField` | `Maybe a` | Rejected | `Nothing` | `Just a` | `readonly f: T \| null;` |
| `optField` | `Maybe a` | `Nothing` | Rejected | `Just a` | `readonly f?: T;` |
| `patchField` | `Patch a` | `Keep` | `Clear` | `Set a` | `readonly f?: T \| null;` |

On encode, `nullableField` always writes the key, `optField` omits the key for `Nothing`, and `patchField` omits the key for `Keep`. The generated TypeScript compiles under `exactOptionalPropertyTypes: true`, which is what makes `f?: T` and `f: T | undefined` different types.

## `Patch`: three states for partial updates

```haskell
data Patch a = Keep | Clear | Set a
```

A `PATCH` request often needs to say "leave this alone", "erase this", or "change this to X". `Maybe` has only two states, so APIs that use it cannot tell "leave alone" from "erase". `Patch` keeps all three, and the starter applies it with a three-line function:

```haskell
applyPatch :: Patch a -> Maybe a -> Maybe a
applyPatch Keep current = current
applyPatch Clear _ = Nothing
applyPatch (Set val) _ = Just val
```

| JSON body | Decoded `subtitle` | Result |
| --- | --- | --- |
| `{"title": "...", ...}` with no `subtitle` key | `Keep` | Existing subtitle stays |
| `{"subtitle": null, ...}` | `Clear` | Subtitle becomes `Nothing` |
| `{"subtitle": "New", ...}` | `Set "New"` | Subtitle becomes `Just "New"` |

`Patch` is re-exported by `Laravel.Prelude` because it appears in so many request types.

## Scalars that survive JavaScript

| Combinator | Haskell type | Wire format | TypeScript | Helper in `scalars.ts` |
| --- | --- | --- | --- | --- |
| `textContract` | `Text` | string | `string` | |
| `boolContract` | `Bool` | boolean | `boolean` | |
| `safeIntContract` | `Int` | number in `[-9007199254740991, 9007199254740991]` | `number` | |
| `int64DecimalContract` | `Int64` | canonical decimal string | `DecimalIntString` | `parseDecimalBigInt` |
| `integerDecimalContract` | `Integer` | canonical decimal string | `DecimalIntString` | `parseDecimalBigInt` |
| `isoDateContract` | `Day` | `"YYYY-MM-DD"` | `IsoDate` | `parseIsoDate` |
| `rfc3339UtcContract` | `UTCTime` | `"YYYY-MM-DDTHH:MM:SSZ"` | `Rfc3339Utc` | `parseRfc3339Utc` |
| `listContract c` | `[a]` | array | `readonly T[]` | |
| `mapTextContract c` | `Map Text a` | object | `Readonly<Record<string, T>>` | |

### The `Int64` boundary

JavaScript numbers are IEEE 754 doubles. Every integer above `2^53 - 1` (`9007199254740991`) loses precision when `JSON.parse` reads it. Database keys are `Int64`, and the starter's seeded post ID is `9007199254740993` precisely to prove this boundary holds:

- `int64DecimalContract` encodes as a decimal string and **rejects raw JSON numbers** on decode, so a client cannot send a value that was already rounded.
- `safeIntContract` accepts numbers but rejects anything outside the safe range.
- The generated `parseDecimalBigInt` turns a `DecimalIntString` into a `bigint` when the client genuinely needs arithmetic.

## Branded IDs

`idContract` encodes an ID newtype as a string and generates a branded TypeScript type, so a `UserId` cannot be passed where a `PostId` is expected:

```haskell
postIdContract :: ValueContract PostId
postIdContract =
  idContract
    "PostId"
    (\(PostId n) -> T.pack (show n))
    ( \t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | T.pack (show n) == t -> Right (PostId n)
          _ -> Left ("Invalid PostId string: " <> t)
    )
```

```ts
export type PostId = string & { readonly __brand: "PostId" };
```

The decoder requires the canonical form, so `"0042"` and `"42 "` are rejected rather than silently normalized.

## Tagged unions

Sum types become discriminated unions that TypeScript can narrow exhaustively:

```haskell
data PostStatus = Draft | Scheduled !UTCTime | Published !UTCTime !UserId

postStatusContract =
  taggedSumContract "PostStatus" "tag"
    [ emptyVariant "Draft" Draft (\s -> case s of Draft -> True; _ -> False)
    , variant "Scheduled" (\s -> case s of Scheduled ts -> Just ts; _ -> Nothing) Scheduled
        (reqField "scheduledFor" id rfc3339UtcContract)
    , variant "Published" (\s -> case s of Published ts rev -> Just (ts, rev); _ -> Nothing)
        (uncurry Published)
        ((,) <$> reqField "publishedAt" fst rfc3339UtcContract
             <*> reqField "reviewerId" snd userIdContract)
    ]
```

```ts
export type PostStatus =
  | { readonly tag: "Draft" }
  | { readonly tag: "Scheduled"; readonly scheduledFor: Rfc3339Utc }
  | { readonly tag: "Published"; readonly publishedAt: Rfc3339Utc; readonly reviewerId: UserId }
```

In a Vue component, `if (post.status.tag === "Published")` narrows the type so `post.status.reviewerId` is available only in that branch.

## Inertia page props get shared fields automatically

Records used as Inertia page props, such as `PostEditProps`, are discovered from the route tree by `pageRegistryFromApi`. When the generator renders a page-props interface, it appends the fields every Inertia response carries: `errors`, `flash` (with `success`, `notice`, `error`, and `oldInput`), and `csrfToken`. Your Haskell record declares only what the page needs.

## Deterministic generation and drift checks

`contract:generate` writes five files into `starter/resources/js/generated/`:

| File | Contents |
| --- | --- |
| `scalars.ts` | `IsoDate`, `Rfc3339Utc`, `DecimalIntString`, the parse helpers, and the `WireShape<T>` helper for checking raw JSON fixtures |
| `patch.ts` | Tri-state `Patch` helpers (`PatchFieldState`, `diffNullableField`, `applyPatchField`) for partial-update forms |
| `types.ts` | One declaration per contract, sorted, with a `DO NOT EDIT MANUALLY` banner |
| `routes.ts` | A typed `routes` object generated from `Routes.Web` and `Routes.Api` |
| `manifest.json` | Sorted-key metadata: each contract's kind, field or variant count, and `manualOverride` flag |

Output is byte-for-byte deterministic: declarations are normalized and sorted, and JSON keys are sorted. That property is what makes `contract:generate --check` a reliable CI gate. It writes nothing, exits `0` when every file matches, `2` on a validation or fixture error, and `3` with a list of missing or stale files. If two modules declare different definitions under the same TypeScript name, generation fails with `ConflictingDeclDefinition` instead of picking one.

::: info API payloads are registered explicitly
Page props are found automatically from `InertiaGet` routes. Request and response types used only by JSON API routes are added through the project's extra declarations list, `starterExtraDecls`, using `contractDeclsOf (Proxy @YourType)`. The [typed endpoint recipe](/cookbook/typed-endpoint) shows the full flow.
:::

## Manual overrides with golden fixtures

Sometimes a wire format cannot be expressed with the combinators, for example a string that must start with `https://`. `manualOverrideContract` accepts a hand-written encoder, decoder, and TypeScript definition, but only alongside proof:

```haskell
externalPermalinkMeta :: ManualContractMeta ExternalPermalink
externalPermalinkMeta =
  ManualContractMeta
    { tsTypeName = "ExternalPermalink"
    , tsDefinition = "`https://${string}`"
    , encodeManual = String . (.unExternalPermalink)
    , decodeManual = withText "ExternalPermalink" $ \t ->
        if "https://" `T.isPrefixOf` t && T.length t > 8
          then pure (ExternalPermalink t)
          else fail ("ExternalPermalink must start with https://, got: " <> T.unpack t)
    , fixtureRelPath = "test/Fixtures/Contracts/ExternalPermalink.json"
    , goldenSamples = [ExternalPermalink "https://example.test/posts/starter"]
    }
```

Before writing anything, `verifyManualFixtures` checks that every manual declaration is registered in the project's `[SomeManualContract]` list, that the fixture file exists, that `goldenSamples` is not empty, and that each sample round-trips through the fixture JSON. Any failure stops generation with exit `2`. The generated TypeScript carries a `// MANUAL CONTRACT OVERRIDE` banner, and `manifest.json` marks the entry with `"manualOverride": true`, so reviewers can find every hand-written format.

## Compile-time guarantees

The contract layer turns several runtime surprises into compile errors, each backed by a fixture in `starter/test/Fixtures/CompileFail/`:

| Mistake | Fixture | What stops it |
| --- | --- | --- |
| A route uses a prop record that lacks `HasContract` | `MissingHasContract.hs` | A custom `TypeError` naming the type and pointing at `instance HasContract`, `objectContract`, and `ViaContract` |
| A handler returns the wrong Inertia component | `MismatchedPageSymbol.hs` | `Page "Posts/Index"` does not match `InertiaGet "Posts/Edit"` |
| A handler returns the wrong props record | `MismatchedPageProps.hs` | `PostsIndexProps` does not match `PostEditProps` |
| A route gains a parameter but a Haskell caller does not | `StaleHaskellLink.hs` | The typed link now requires a `TeamSlug` |
| A TypeScript or Vue caller is stale | `ts/StaleRouteAndProps.ts`, `ts/StaleVuePage.vue` | `tsc` and `vue-tsc` report `TS2345`, `TS2322`, and related errors |

`Properties.ContractPropertySpec` adds QuickCheck properties for round-tripping and deterministic output.

## Related pages

- [Routing and contracts](/guide/routing-and-contracts) covers route declarations, `PageRegistry`, and the CLI commands.
- [Add a typed API endpoint](/cookbook/typed-endpoint) walks through a new route and contract.
- [Errors and status codes](/reference/error-handling) shows how decode failures and validation errors reach the client.
