import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'

const cabalProject = fileURLToPath(new URL('../../spike/stage-0/cabal.project', import.meta.url))

declare const data: { compiler: string }
export { data }

export default {
  watch: [cabalProject],
  load() {
    const compiler = readFileSync(cabalProject, 'utf8').match(/^with-compiler:[ \t]*(\S+)/m)?.[1]
    if (!compiler) {
      throw new Error('Expected a with-compiler pin in spike/stage-0/cabal.project')
    }
    return { compiler }
  },
}
