// Generated in resources/js/generated/types.ts by `laravel-hs contract:generate`
// DO NOT EDIT MANUALLY. Source of truth: Laravel.Contract definitions in app/.
import type { DecimalIntString, IsoDate, Rfc3339Utc } from "./scalars";

export type AttachmentId = string & { readonly __brand: "AttachmentId" };

export type PostId = string & { readonly __brand: "PostId" };

export type TeamSlug = string & { readonly __brand: "TeamSlug" };

export type UserId = string & { readonly __brand: "UserId" };

export type PostStatus =
  | { readonly tag: "Draft" }
  | { readonly tag: "Scheduled"; readonly scheduledFor: Rfc3339Utc }
  | { readonly tag: "Published"; readonly publishedAt: Rfc3339Utc; readonly reviewerId: UserId }

export interface AttachmentDto {
  readonly id: AttachmentId;
  readonly postId: PostId;
  readonly originalFilename: string;
  readonly contentType: string;
  readonly byteSize: DecimalIntString;
  readonly downloadUrl: string;
  readonly createdAt: Rfc3339Utc;
}

export interface CreatePostInput {
  readonly title: string;
  readonly subtitle: string | null;
  readonly embargoDate: IsoDate | null;
  readonly body: string;
  readonly wordBudget: DecimalIntString;
}

export interface CurrentUserDto {
  readonly id: string;
  readonly email: string | null;
  readonly displayName: string | null;
  readonly roles: readonly string[];
  readonly emailVerified: boolean;
}

export interface EmptyBody {
}

export interface ForgotPasswordInput {
  readonly email: string;
}

export interface ForgotPasswordProps {
  readonly submitUrl: string;
  readonly loginUrl: string;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

export interface InertiaErrorProps {
  readonly status: number;
  readonly message: string;
}

export interface LoginInput {
  readonly email: string;
  readonly password: string;
}

export interface LoginProps {
  readonly submitUrl: string;
  readonly registerUrl: string;
  readonly forgotPasswordUrl: string;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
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
  readonly slug: string;
  readonly title: string;
  readonly subtitle: string | null;
  readonly embargoDate: IsoDate | null;
  readonly body: string;
  readonly status: PostStatus;
  readonly wordBudget: DecimalIntString;
  readonly version: DecimalIntString;
  readonly updatedAt: Rfc3339Utc;
}

export interface PostEditProps {
  readonly post: PostDto;
  readonly submitUrl: string;
  readonly indexUrl: string;
  readonly attachments: readonly AttachmentDto[];
  readonly attachmentUploadUrl: string;
  readonly maxAttachmentBytes: DecimalIntString;
  readonly allowedAttachmentMimes: readonly string[];
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

export interface PostsIndexFiltersDto {
  readonly search: string | null;
}

export interface PostsIndexItemDto {
  readonly id: PostId;
  readonly slug: string;
  readonly title: string;
  readonly subtitle: string | null;
  readonly authorName: string;
  readonly status: PostStatus;
  readonly wordBudget: DecimalIntString;
  readonly version: DecimalIntString;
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

export interface RegisterInput {
  readonly email: string;
  readonly displayName: string;
  readonly password: string;
  readonly passwordConfirmation: string;
}

export interface RegisterProps {
  readonly submitUrl: string;
  readonly loginUrl: string;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

export interface ResetPasswordInput {
  readonly token: string;
  readonly password: string;
  readonly passwordConfirmation: string;
}

export interface ResetPasswordProps {
  readonly token: string;
  readonly submitUrl: string;
  readonly loginUrl: string;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

export interface UpdatePostInput {
  readonly slug: string;
  readonly title: string;
  readonly subtitle?: string | null;
  readonly embargoDate?: IsoDate | null;
  readonly status: PostStatus;
  readonly wordBudget: DecimalIntString;
  readonly expectedVersion: DecimalIntString;
  readonly body?: string | null;
}

export interface VerifyEmailProps {
  readonly email: string;
  readonly verified: boolean;
  readonly resendUrl: string;
  readonly logoutUrl: string;
  readonly errors: Readonly<Record<string, string>>;
  readonly flash: { readonly success: string | null; readonly notice: string | null; readonly error: string | null; readonly oldInput: Readonly<Record<string, string>> };
  readonly csrfToken: string;
}

// MANUAL CONTRACT OVERRIDE (verified by golden fixture: test/Fixtures/Contracts/ExternalPermalink.json)
export type ExternalPermalink = `https://${string}`;
