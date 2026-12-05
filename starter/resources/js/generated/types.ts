// Generated in resources/js/generated/types.ts by `laravel-hs contract:generate`
// DO NOT EDIT MANUALLY. Source of truth: Laravel.Contract definitions in app/.
import type { DecimalIntString, IsoDate, Rfc3339Utc } from "./scalars";

export type PostId = string & { readonly __brand: "PostId" };

export type TeamSlug = string & { readonly __brand: "TeamSlug" };

export type UserId = string & { readonly __brand: "UserId" };

export type PostStatus =
  | { readonly tag: "Draft" }
  | { readonly tag: "Scheduled"; readonly scheduledFor: Rfc3339Utc }
  | { readonly tag: "Published"; readonly publishedAt: Rfc3339Utc; readonly reviewerId: UserId }

export interface CreatePostInput {
  readonly title: string;
  readonly subtitle: string | null;
  readonly embargoDate: IsoDate | null;
  readonly body: string;
  readonly wordBudget: DecimalIntString;
}

export interface InertiaErrorProps {
  readonly status: number;
  readonly message: string;
}

export interface PaginationMetaDto {
  readonly currentPage: number;
  readonly perPage: number;
  readonly totalCount: DecimalIntString;
  readonly totalPages: number;
  readonly hasNextPage: boolean;
  readonly hasPrevPage: boolean;
}

export interface PostAuthorDto {
  readonly id: UserId;
  readonly displayName: string;
}

export interface PostCreateProps {
  readonly defaultWordBudget: DecimalIntString;
  readonly defaultStatus: PostStatus;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

export interface PostDto {
  readonly id: PostId;
  readonly authorId: UserId;
  readonly title: string;
  readonly subtitle: string | null;
  readonly embargoDate: IsoDate | null;
  readonly body: string;
  readonly status: PostStatus;
  readonly wordBudget: DecimalIntString;
  readonly updatedAt: Rfc3339Utc;
}

export interface PostEditProps {
  readonly post: PostDto;
  readonly submitUrl: string;
  readonly indexUrl: string;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

export interface PostsIndexFiltersDto {
  readonly search: string | null;
}

export interface PostsIndexItemDto {
  readonly id: PostId;
  readonly title: string;
  readonly subtitle: string | null;
  readonly authorName: string;
  readonly status: PostStatus;
  readonly wordBudget: DecimalIntString;
  readonly updatedAt: Rfc3339Utc;
}

export interface PostsIndexProps {
  readonly posts: readonly PostsIndexItemDto[];
  readonly pagination: PaginationMetaDto;
  readonly filters: PostsIndexFiltersDto;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

export interface UpdatePostInput {
  readonly title: string;
  readonly subtitle?: string | null;
  readonly embargoDate?: IsoDate | null;
  readonly status: PostStatus;
  readonly wordBudget: DecimalIntString;
  readonly body?: string | null;
}

// MANUAL CONTRACT OVERRIDE (verified by golden fixture: test/Fixtures/Contracts/ExternalPermalink.json)
export type ExternalPermalink = `https://${string}`;
