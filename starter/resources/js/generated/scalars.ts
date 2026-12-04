// Generated in resources/js/generated/scalars.ts by `laravel-hs contract:generate`
// DO NOT EDIT MANUALLY. Source of truth: Laravel.Contract.TypeScript.

export type IsoDate = string;
export type Rfc3339Utc = string;
export type DecimalIntString = string;

export interface CalendarDateParts {
  readonly year: number;
  readonly month: number;
  readonly day: number;
}

export function parseIsoDate(raw: IsoDate): CalendarDateParts {
  const match = /^(\d{4})-(\d{2})-(\d{2})$/.exec(raw);
  if (!match) {
    throw new Error(`Invalid ISO calendar date: ${raw}`);
  }
  return {
    year: Number(match[1]),
    month: Number(match[2]),
    day: Number(match[3]),
  };
}

export function parseRfc3339Utc(raw: Rfc3339Utc): Date {
  const parsed = new Date(raw);
  if (Number.isNaN(parsed.getTime())) {
    throw new Error(`Invalid RFC 3339 timestamp: ${raw}`);
  }
  return parsed;
}

export function parseDecimalBigInt(raw: DecimalIntString): bigint {
  return BigInt(raw);
}

// Unwraps nominal string brands (PostId, UserId, TeamSlug) when checking raw JSON literals.
export type WireShape<T> = T extends string & { readonly __brand: string }
  ? string
  : T extends readonly (infer U)[]
    ? readonly WireShape<U>[]
    : T extends object
      ? { readonly [K in keyof T]: WireShape<T[K]> }
      : T;
