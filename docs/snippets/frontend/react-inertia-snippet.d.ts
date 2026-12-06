// Minimal ambient declarations for smoke-checking React + Inertia TSX doc snippets
// without adding React packages to root starter/package.json.
// Full type-checking against real React 19 and @inertiajs/react packages runs in
// scripts/verify-react-starter.sh and the react-starter-check CI job.

declare namespace JSX {
  interface Element {
    readonly __jsxElementBrand?: unique symbol;
  }
  interface IntrinsicElements {
    [elemName: string]: Record<string, unknown>;
  }
}

declare module "react/jsx-runtime" {
  export function jsx(type: unknown, props: Record<string, unknown>, key?: unknown): JSX.Element;
  export function jsxs(type: unknown, props: Record<string, unknown>, key?: unknown): JSX.Element;
  export const Fragment: unique symbol;
}

declare module "react" {
  export type ReactNode = JSX.Element | string | number | boolean | null | undefined;
  export interface FormEvent<T = Element> {
    preventDefault(): void;
    readonly currentTarget: T;
  }
  export function useState<S>(initial: S | (() => S)): [S, (next: S | ((prev: S) => S)) => void];
  export function useCallback<T extends (...args: never[]) => unknown>(fn: T, deps: readonly unknown[]): T;
  export function useMemo<T>(factory: () => T, deps: readonly unknown[]): T;
}

declare module "@inertiajs/react" {
  import type { ReactNode } from "react";
  export function Head(props: { readonly title?: string | undefined }): JSX.Element;
  export function Link(props: {
    readonly href: string;
    readonly className?: string | undefined;
    readonly children?: ReactNode;
  }): JSX.Element;
  export const router: {
    put(
      url: string,
      data?: Record<string, unknown>,
      options?: { readonly onStart?: () => void; readonly onFinish?: () => void },
    ): void;
  };
}
