---
description: Build list endpoints that run a fixed number of SQL queries, using composable QueryScope filters, signed cursor or bounded offset pagination, explicit batch relationship loading, and assertMaxQueries regression tests.
---

# N+1-free list queries

The classic N+1 bug loads a list of posts with one query and then runs one more query per post to fetch its author. Laravel solves it with `with('author')`, if you remember to call it. Laravel Haskell removes the trap instead: records never load relationships on access, so there is nothing to forget. You load related rows explicitly, in batches, and a test counts the queries.

This recipe builds a published-posts list with authors in exactly **two** SQL statements, whatever the page size.

## The building blocks

Everything below comes from `Laravel.Data` in `laravel-hs-core` and from the starter's `Models.Publishing`:

| Need | Function | SQL statements |
| --- | --- | --- |
| Reusable `WHERE` fragments | `QueryScope r`, `whereScopes` | None by themselves |
| Keyset pages | `paginateCursor` (wrapped by `listPostsCursor`) | 1 (fetches `limit + 1` rows, no `COUNT(*)`) |
| Numbered pages | `paginateOffset` (wrapped by `listPostsOffset`) | 2 (count and page, in one transaction) |
| Load parents by key | `batchLoadEntitiesByKey`, `batchLoadByKey` | 1 per batch, 0 for an empty input |
| Load children by foreign key | `batchLoadHasMany` | 1 per batch, 0 for an empty input |
| Prove the count | `assertMaxQueries`, `assertQueryCount` | Test only |

## 1. Express filters as scopes

A `QueryScope` wraps an Esqueleto predicate over one entity:

```haskell
newtype QueryScope r = QueryScope {runQueryScope :: SqlExpr (Entity r) -> SqlExpr (Value Bool)}
```

The starter defines four for posts:

```haskell
-- starter/app/Models/Publishing.hs
publishedPostsScope :: QueryScope PostRecord
publishedPostsScope = QueryScope $ \p -> p ^. PostRecordStatusTag ==. val "Published"

postsByAuthorScope :: AccountRecordId -> QueryScope PostRecord
postsByAuthorScope authorKey = QueryScope $ \p -> p ^. PostRecordAuthorId ==. val authorKey

postsWithStatusScope :: Text -> QueryScope PostRecord
postsWithStatusScope tag = QueryScope $ \p -> p ^. PostRecordStatusTag ==. val tag

postsWithMinWordBudgetScope :: Int64 -> QueryScope PostRecord
postsWithMinWordBudgetScope minWords = QueryScope $ \p -> p ^. PostRecordWordBudget >=. val minWords
```

Combine them with ordinary functions. `optionalScope` turns a `Maybe` filter into a scope that matches everything when the value is `Nothing`, which is exactly what query-string filters need:

```haskell
postFilters :: Maybe AccountRecordId -> Maybe Int64 -> [QueryScope PostRecord]
postFilters mAuthor mMinWords =
  [ publishedPostsScope
  , optionalScope mAuthor postsByAuthorScope
  , optionalScope mMinWords postsWithMinWordBudgetScope
  ]

draftsOrScheduled :: QueryScope PostRecord
draftsOrScheduled = postsWithStatusScope "Draft" `orScope` postsWithStatusScope "Scheduled"
```

The full set of combinators is `matchAll`, `andScope`, `orScope`, `notScope`, `optionalScope`, and `whereScopes`. Scopes are plain values, so they compose without a custom query language. You can still drop into raw Esqueleto at any point:

```haskell
recentPublished :: TxM [Entity PostRecord]
recentPublished =
  runSqlStrictList . select $ do
    p <- from $ table @PostRecord
    whereScopes [publishedPostsScope] p
    orderBy [desc (p ^. PostRecordUpdatedAt)]
    limit 10
    pure p
```

## 2. Paginate

### Cursor pagination

`listPostsCursor` sorts by `updated_at` descending with the row ID as a deterministic tie-breaker, so two posts with the same timestamp never swap places between pages:

```haskell
listPostsCursor ::
  CursorSigningKey ->
  [QueryScope PostRecord] ->
  CursorParams ->
  TxM (Either CursorError (CursorPage (Entity PostRecord)))
```

Cursor tokens are opaque to clients and signed:

- `deriveCursorSigningKey` derives an HMAC-SHA256 key from `SESSION_SECRET` with the domain prefix `laravel-hs:cursor:v1:`, so cursor signatures cannot be confused with session signatures.
- A tampered token fails with `Left InvalidCursorSignature`. Malformed tokens fail with `InvalidCursorEncoding` or `InvalidCursorPayload`. Signature checks run in constant time.
- `cursorLimit` is clamped into `[1, max 1 cursorMaxLimit]`. `defaultCursorParams` uses a limit of `20` and a maximum of `100`, so a client cannot request a million rows.
- The query fetches `limit + 1` rows to compute `hasMore` without a separate `COUNT(*)`.

### Offset pagination

When the interface needs page numbers and a total, `listPostsOffset` wraps `paginateOffset`. It clamps `offsetPage` to at least `1` and `offsetPerPage` into `[1, max 1 offsetMaxPerPage]`, then runs the filtered count and the page query inside the caller's transaction. The result carries `items`, `currentPage`, `perPage`, `totalCount`, `totalPages`, `hasNextPage`, and `hasPrevPage`.

::: tip Prefer cursors for feeds
Offset pagination re-scans skipped rows and can show duplicates when rows are inserted between requests. Use cursors for infinite scroll and API feeds, and offsets for admin tables that need "page 7 of 12".
:::

## 3. Load relationships in one batch

`loadAuthorsForPosts` collects every author and optional editor ID from the page and loads them with a single `WHERE id IN (...)` query:

```haskell
-- starter/app/Models/Publishing.hs
data PostWithAuthor = PostWithAuthor
  { postEntity :: !(Entity PostRecord)
  , postAuthor :: !(Entity AccountRecord)
  , postEditor :: !(Maybe (Entity AccountRecord))
  }

loadAuthorsForPosts :: [Entity PostRecord] -> TxM (Either AppHttpError [PostWithAuthor])
loadAuthorsForPosts [] = pure (Right [])
loadAuthorsForPosts posts = do
  let authorKeys = map (postRecordAuthorId . entityVal) posts
      editorKeys = mapMaybe (postRecordEditorId . entityVal) posts
  accountsById <- batchLoadEntitiesByKey AccountRecordId (authorKeys <> editorKeys)
  pure (traverse (attachAccount accountsById) posts)
```

The batch loaders deduplicate keys through a `Set` and skip the database entirely for an empty input. A required author that is missing becomes an explicit `Left (NotFoundError ...)` rather than a silent `Nothing`.

For the other direction, one parent to many children, use `batchLoadHasMany` with the foreign key column and its accessor:

```haskell
postsByAuthor :: [AccountRecordId] -> TxM (Map AccountRecordId [Entity PostRecord])
postsByAuthor = batchLoadHasMany PostRecordAuthorId postRecordAuthorId
```

## 4. Put it together in one transaction

The service below is an example to adapt. It returns one page of published posts with their authors, or an explicit error:

```haskell
data ListPostsError
  = BadCursor CursorError
  | MissingAuthor AppHttpError

listPublished :: Maybe CursorToken -> AppM (Either ListPostsError (CursorPage PostWithAuthor))
listPublished after = do
  cfg <- askConfig
  let signingKey = deriveCursorSigningKey cfg.sessionSecret
      params = defaultCursorParams {cursorAfter = after}
  transaction $ do
    pageResult <- listPostsCursor signingKey [publishedPostsScope] params   -- query 1
    case pageResult of
      Left err -> pure (Left (BadCursor err))
      Right pg -> do
        loaded <- loadAuthorsForPosts pg.items                            -- query 2
        pure $ case loaded of
          Left err -> Left (MissingAuthor err)
          Right rows ->
            Right
              CursorPage
                { items = rows
                , nextCursor = pg.nextCursor
                , hasMore = pg.hasMore
                , pageLimit = pg.pageLimit
                }
```

Both queries share one connection and one transaction, so the authors you load belong to the same consistent view as the posts. A handler maps `BadCursor` to a `422` and `MissingAuthor` to a `404` or a logged server error, depending on your policy.

::: warning Return strict data
`listPostsCursor` and the batch loaders use `runSqlStrictList`, so rows are fully evaluated before `transaction` returns the connection. Do the same in your own queries. A lazy list that escapes the transaction can try to read from a connection that is back in the pool.
:::

## 5. Lock the query count in a test

`laravel-hs-test` instruments every test pool. Each SQL statement Persistent logs is recorded in a `QueryCounter`, except transaction control (`BEGIN`, `COMMIT`, `ROLLBACK`, and `SAVEPOINT` statements). Wrap the code under test in `assertMaxQueries` or `assertQueryCount`:

```haskell
it "loads a page of posts with authors in two queries" $
  withIsolatedTestDb 2 $ \tenv -> do
    seedPublishedPosts tenv 50                    -- your factory calls
    result <-
      assertMaxQueries tenv.queryCounter 2 . runAppM tenv.appEnv $
        listPublished Nothing
    either (const (expectationFailure "expected a page")) (const (pure ())) result
```

The starter's `Feature.DataLayerSpec` proves this pattern for 5 posts and for 50 posts, and proves the empty case runs `0` queries. It also proves the assertion catches regressions: a naive loop that calls `get` once per post fails with a message like this, followed by a numbered dump of every statement:

```text
Expected at most 2 SQL queries, but executed 11:
  1. SELECT "post_record"."id", ...
  2. SELECT "account_record"."id", ...
  ...
```

Use `assertQueryCount` when the exact number matters, such as asserting that an empty input runs `0` queries.

## Related pages

- [Data layer and PostgreSQL testing](/guide/data-and-testing) documents every helper's signature and behavior.
- [Choose a testing strategy](/cookbook/testing-strategies) explains `withIsolatedTestDb` and its alternatives.
- [Laravel to Haskell](/concepts/laravel-to-haskell#why-models-are-plain-records) explains why records do not lazy-load relationships.
