// Generated in resources/js/generated/patch.ts by `laravel-hs contract:generate`
// DO NOT EDIT MANUALLY. Source of truth: Laravel.Contract.TypeScript.

export type PatchFieldState<T> =
  | { readonly tag: "keep" }
  | { readonly tag: "clear" }
  | { readonly tag: "set"; readonly value: T };

export function patchKeep<T>(): PatchFieldState<T> {
  return { tag: "keep" };
}

export function patchClear<T>(): PatchFieldState<T> {
  return { tag: "clear" };
}

export function patchSet<T>(value: T): PatchFieldState<T> {
  return { tag: "set", value };
}

/**
 * Computes a PatchFieldState from an initial server nullable value, a current
 * draft value, and an explicit user clear flag.
 */
export function diffNullableField<T>(
  initialValue: T | null,
  draftValue: T | null,
  explicitlyCleared: boolean,
): PatchFieldState<T> {
  if (explicitlyCleared) {
    return patchClear<T>();
  }
  if (draftValue === initialValue) {
    return patchKeep<T>();
  }
  if (draftValue === null) {
    return patchClear<T>();
  }
  return patchSet(draftValue);
}

/**
 * Assigns a PatchFieldState onto a mutable JSON payload object while respecting
 * exactOptionalPropertyTypes:
 *   * keep  -> omits key completely (does not write `undefined`)
 *   * clear -> assigns explicit `null`
 *   * set   -> assigns `state.value`
 */
export function applyPatchField<
  Obj extends Record<string, unknown>,
  Key extends string,
  T,
>(target: Obj, key: Key, state: PatchFieldState<T>): void {
  if (state.tag === "keep") {
    delete target[key];
  } else if (state.tag === "clear") {
    (target as Record<string, unknown>)[key] = null;
  } else {
    (target as Record<string, unknown>)[key] = state.value;
  }
}
