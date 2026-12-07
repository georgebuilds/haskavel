import { computed, reactive } from "vue";
import {
  applyPatchField,
  diffNullableField,
  type PatchFieldState,
} from "../generated/patch";

export interface PatchFieldControl<T> {
  readonly mode: "keep" | "clear" | "set";
  readonly draft: T | null;
  readonly isCleared: boolean;
}

export function usePatchForm<
  RequiredFields extends Record<string, unknown>,
  PatchFields extends Record<string, unknown>,
>(
  initialRequired: RequiredFields,
  initialPatchable: { readonly [K in keyof PatchFields]: PatchFields[K] | null },
) {
  const requiredBaseline = reactive({ ...initialRequired }) as Record<string, unknown>;
  const baseline = reactive({ ...initialPatchable }) as Record<string, unknown>;
  const requiredState = reactive({ ...initialRequired }) as RequiredFields;
  const draftState = reactive({ ...initialPatchable }) as Record<string, unknown>;
  const clearedFlags = reactive(
    Object.fromEntries(Object.keys(initialPatchable).map((k) => [k, false])),
  ) as Record<string, boolean>;

  function setPatchDraft<K extends keyof PatchFields & string>(
    key: K,
    value: PatchFields[K] | null,
  ): void {
    clearedFlags[key] = false;
    draftState[key] = value;
  }

  function clearPatchField<K extends keyof PatchFields & string>(key: K): void {
    clearedFlags[key] = true;
    draftState[key] = null;
  }

  function restorePatchField<K extends keyof PatchFields & string>(key: K): void {
    clearedFlags[key] = false;
    draftState[key] = baseline[key] ?? null;
  }

  function patchStateOf<K extends keyof PatchFields & string>(
    key: K,
  ): PatchFieldState<PatchFields[K]> {
    return diffNullableField(
      (baseline[key] ?? null) as PatchFields[K] | null,
      (draftState[key] ?? null) as PatchFields[K] | null,
      clearedFlags[key] === true,
    );
  }

  const isDirty = computed(() => {
    for (const key of Object.keys(requiredBaseline)) {
      if ((requiredState as Record<string, unknown>)[key] !== requiredBaseline[key]) {
        return true;
      }
    }
    for (const key of Object.keys(initialPatchable)) {
      if (patchStateOf(key as keyof PatchFields & string).tag !== "keep") {
        return true;
      }
    }
    return false;
  });

  /**
   * Produces a wire-accurate JSON payload matching generated UpdatePostInput:
   * untouched Patch fields are omitted, cleared fields are explicit null, and
   * changed fields carry their updated values.
   */
  function toPayload(): RequiredFields & {
    [K in keyof PatchFields]?: PatchFields[K] | null;
  } {
    const out: Record<string, unknown> = { ...requiredState };
    for (const key of Object.keys(initialPatchable)) {
      const state = patchStateOf(key as keyof PatchFields & string);
      applyPatchField(out, key, state);
    }
    return out as RequiredFields & {
      [K in keyof PatchFields]?: PatchFields[K] | null;
    };
  }

  function resetFromServer(
    nextRequired: RequiredFields,
    nextPatchable: { readonly [K in keyof PatchFields]: PatchFields[K] | null },
  ): void {
    Object.assign(requiredBaseline, nextRequired);
    Object.assign(requiredState, nextRequired);
    for (const key of Object.keys(nextPatchable)) {
      const val = nextPatchable[key as keyof PatchFields] ?? null;
      baseline[key] = val;
      draftState[key] = val;
      clearedFlags[key] = false;
    }
  }

  return {
    required: requiredState,
    drafts: draftState as { [K in keyof PatchFields]: PatchFields[K] | null },
    cleared: clearedFlags as Readonly<Record<keyof PatchFields & string, boolean>>,
    isDirty,
    setPatchDraft,
    clearPatchField,
    restorePatchField,
    patchStateOf,
    toPayload,
    resetFromServer,
  };
}
