---
name: models-and-queries
description: Use when adding Persistent models, Esqueleto queries, pagination, batch loaders, or seeders.
---

# Models and Queries

## Cohesive Persistent model groups
- Group closely related tables in cohesive modules under `app/Models/` (`app/Models/Accounts.hs` and `app/Models/Publishing.hs`).
- Combine all entity definitions into `allStarterEntityDefs` in `app/Application.hs` so schema drift checks and dev-mode schema fingerprints inspect every table.
- Use `laravel-hs make:model` to scaffold a new model group or emit a non-destructive `.draft.hs` snippet for an existing group.

## Queries, pagination, and N+1 prevention (`Laravel.Data`)
- Compose reusable predicates with `QueryScope` and convert missing lookups with `requireFound`.
- Use signed keyset cursor pagination or bounded offset pagination (`listPostsCursor`, `listPostsOffset`) rather than unbounded `selectList` calls.
- Preload associations in batches with `loadAuthorsForPosts` and `batchLoadEntitiesByKey` to avoid N+1 query loops.
- Keep `app/Views/` free of imports from `Models.Accounts` or `Models.Publishing`; pass view models from controllers instead.

## Seeders
- Keep idempotent local fixtures in `database/seeders/Database/Seeders/Starter.hs` (`Database.Seeders.Starter`).
