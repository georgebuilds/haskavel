import { existsSync, readdirSync, readFileSync } from 'node:fs'
import { join } from 'node:path'
import { fileURLToPath } from 'node:url'

// Reads the root Cabal workspace so toolchain pins and the package map in the
// docs stay in sync with the files that CI actually builds.
const root = fileURLToPath(new URL('../../', import.meta.url))
const cabalProject = join(root, 'cabal.project')
const cabalProjectDrivers = join(root, 'cabal.project.drivers')
const cabalProjectWasm = join(root, 'cabal.project.wasm')
const cabalFreeze = join(root, 'cabal.project.freeze')
const ciWorkflow = join(root, '.github', 'workflows', 'ci.yml')

export interface WorkspacePackage {
  name: string
  path: string
  version: string
  license: string
  synopsis: string
  plan: 'Default' | 'Drivers overlay' | 'WASM overlay'
  modules: string[]
  executables: string[]
  testSuites: string[]
}

export interface WorkspaceData {
  compiler: string
  indexState: string
  cabalVersion: string
  fourmoluVersion: string
  nodeVersion: string
  freezeConstraintCount: number
  packages: WorkspacePackage[]
}

declare const data: WorkspaceData
export { data }

function read(file: string): string {
  return readFileSync(file, 'utf8').replace(/\r\n/g, '\n')
}

function required(value: string | undefined, what: string, file: string): string {
  if (!value) {
    throw new Error(`Expected ${what} in ${file.replace(root, '')}`)
  }
  return value
}

function field(src: string, name: string): string | undefined {
  return src.match(new RegExp(`^${name}:[ \\t]*(.+)$`, 'm'))?.[1].trim()
}

function exposedModules(src: string): string[] {
  const block = src.match(/^[ \t]+exposed-modules:[ \t]*\n((?:[ \t]+[A-Z][\w.]*[ \t]*\n)+)/m)?.[1]
  return block ? block.split('\n').map((line) => line.trim()).filter(Boolean) : []
}

function stanzaNames(src: string, kind: string): string[] {
  return [...src.matchAll(new RegExp(`^${kind}[ \\t]+(\\S+)`, 'gm'))].map((m) => m[1])
}

function projectPackageDirs(src: string): string[] {
  const block = src.match(/^packages:[ \t]*\n((?:[ \t]+\S+[ \t]*\n)+)/m)?.[1] ?? ''
  return block.split('\n').map((line) => line.trim()).filter(Boolean)
}

function cabalFileIn(dir: string): string {
  const name = readdirSync(join(root, dir)).find((entry) => entry.endsWith('.cabal'))
  return join(root, dir, required(name, 'a .cabal file', join(root, dir)))
}

function allPackageDirs(): { defaultDirs: string[]; driverDirs: string[]; allDirs: string[] } {
  const defaultDirs = projectPackageDirs(read(cabalProject))
  const driverDirs = existsSync(cabalProjectDrivers)
    ? projectPackageDirs(read(cabalProjectDrivers)).filter((dir) => !dir.startsWith('vendor/'))
    : []
  const wasmDirs = projectPackageDirs(read(cabalProjectWasm)).filter((dir) => dir.startsWith('packages/'))
  return { defaultDirs, driverDirs, allDirs: [...new Set([...defaultDirs, ...driverDirs, ...wasmDirs])] }
}

const watchedFiles = [
  cabalProject,
  cabalProjectDrivers,
  cabalProjectWasm,
  cabalFreeze,
  ciWorkflow,
  ...allPackageDirs().allDirs.map(cabalFileIn),
]

export default {
  watch: watchedFiles,
  load(): WorkspaceData {
    const project = read(cabalProject)
    const freeze = read(cabalFreeze)
    const ci = read(ciWorkflow)
    const { defaultDirs, driverDirs, allDirs } = allPackageDirs()

    const packages = allDirs.map<WorkspacePackage>((dir) => {
      const src = read(cabalFileIn(dir))
      return {
        name: required(field(src, 'name'), 'a name field', dir),
        path: dir,
        version: required(field(src, 'version'), 'a version field', dir),
        license: required(field(src, 'license'), 'a license field', dir),
        synopsis: field(src, 'synopsis') ?? '',
        plan: defaultDirs.includes(dir) ? 'Default' : driverDirs.includes(dir) ? 'Drivers overlay' : 'WASM overlay',
        modules: exposedModules(src),
        executables: stanzaNames(src, 'executable'),
        testSuites: stanzaNames(src, 'test-suite'),
      }
    })

    return {
      compiler: required(field(project, 'with-compiler'), 'a with-compiler pin', cabalProject),
      indexState: required(field(project, 'index-state'), 'an index-state pin', cabalProject),
      cabalVersion: required(ci.match(/cabal-version:[ \t]*"([^"]+)"/)?.[1], 'a cabal-version pin', ciWorkflow),
      fourmoluVersion: required(
        ci.match(/fourmolu\/releases\/download\/v([\d.]+)\//)?.[1],
        'a Fourmolu release pin',
        ciWorkflow,
      ),
      nodeVersion: required(ci.match(/node-version:[ \t]*"([^"]+)"/)?.[1], 'a node-version pin', ciWorkflow),
      freezeConstraintCount: (freeze.match(/any\.[\w-]+ ==/g) ?? []).length,
      packages,
    }
  },
}
