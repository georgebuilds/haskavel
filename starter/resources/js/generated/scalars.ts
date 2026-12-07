// Generated in resources/js/generated/scalars.ts by `haskavel contract:generate`
// DO NOT EDIT MANUALLY. Source of truth: Haskavel.Contract.TypeScript.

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
  const year = Number(match[1]);
  const month = Number(match[2]);
  const day = Number(match[3]);
  const check = new Date(0);
  check.setUTCFullYear(year, month - 1, day);
  if (
    check.getUTCFullYear() !== year ||
    check.getUTCMonth() !== month - 1 ||
    check.getUTCDate() !== day
  ) {
    throw new Error(`Invalid ISO calendar date: ${raw}`);
  }
  return { year, month, day };
}

export function parseRfc3339Utc(raw: Rfc3339Utc): Date {
  const parsed = new Date(raw);
  if (Number.isNaN(parsed.getTime())) {
    throw new Error(`Invalid RFC 3339 timestamp: ${raw}`);
  }
  return parsed;
}

export function parseDecimalBigInt(raw: DecimalIntString): bigint {
  if (!/^-?(?:0|[1-9]\d*)$/.test(raw)) {
    throw new Error(`Invalid decimal integer string: ${raw}`);
  }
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
