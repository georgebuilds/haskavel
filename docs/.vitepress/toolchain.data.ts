import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'

const rootCabalProject = fileURLToPath(new URL('../../cabal.project', import.meta.url))
const ciWorkflow = fileURLToPath(new URL('../../.github/workflows/ci.yml', import.meta.url))

export interface ToolchainPins {
  ghc: string
  cabal: string
  postgres: string
  node: string
}

declare const data: ToolchainPins
export { data }

function extractOrThrow(content: string, pattern: RegExp, label: string): string {
  const match = content.match(pattern)?.[1]
  if (!match) {
    throw new Error(`Expected ${label} pin in repository toolchain files`)
  }
  return match
}

export default {
  watch: [rootCabalProject, ciWorkflow],
  load(): ToolchainPins {
    const cabalText = readFileSync(rootCabalProject, 'utf8')
    const ciText = readFileSync(ciWorkflow, 'utf8')
    const compiler = extractOrThrow(cabalText, /^with-compiler:[ \t]*(\S+)/m, 'with-compiler')
    return {
      ghc: compiler.replace(/^ghc-/, ''),
      cabal: extractOrThrow(ciText, /cabal-version:[ \t]*["']?([^"'\s]+)["']?/m, 'cabal-version'),
      postgres: extractOrThrow(ciText, /image:[ \t]*postgres:([^\s]+)/m, 'postgres image'),
      node: extractOrThrow(ciText, /node-version:[ \t]*["']?([^"'\s]+)["']?/m, 'node-version'),
    }
  },
}
