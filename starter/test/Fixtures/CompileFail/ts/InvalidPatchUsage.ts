import type { UpdatePostInput } from "../../../../resources/js/generated/types";
import { applyPatchField, type PatchFieldState } from "../../../../resources/js/generated/patch";

// 1. Direct `undefined` assignment violates exactOptionalPropertyTypes (TS2375 / TS2322)
export const invalidUndefinedPatch: UpdatePostInput = {
  slug: "valid-slug",
  title: "Valid title",
  subtitle: undefined,
  status: { tag: "Draft" },
  wordBudget: "1000",
  expectedVersion: "1",
};

// 2. Numeric wordBudget violates DecimalIntString wire contract (TS2322)
export const invalidNumericBudget: UpdatePostInput = {
  slug: "valid-slug",
  title: "Valid title",
  status: { tag: "Draft" },
  wordBudget: 1000,
  expectedVersion: "1",
};

// 3. Invalid PatchFieldState tag rejected statically (TS2322)
const invalidState: PatchFieldState<string> = { tag: "unset" };
export function applyBrokenPatch(target: Record<string, unknown>): void {
  applyPatchField(target, "subtitle", invalidState);
}
