import type { DecimalIntString, IsoDate } from "../../generated/scalars";
import { diffNullableField, patchKeep, patchSet, type PatchFieldState } from "../../generated/patch";

// @SNIPPET_BODY@

export function buildPatchSample(input: UpdatePostInput): PatchFieldState<string> {
  const baseline: string | null = input.subtitle ?? null;
  if (baseline === null) {
    return patchKeep<string>();
  }
  const updated = patchSet<string>(input.title);
  return updated.tag === "set" ? diffNullableField(baseline, updated.value, false) : updated;
}
