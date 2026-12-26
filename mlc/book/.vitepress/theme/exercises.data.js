import { readFileSync } from 'node:fs'

export default {
  watch: ['../../[0-9].md'],
  load(files) {
    return files.sort().flatMap(file =>
      Array.from(readFileSync(file, 'utf8').matchAll(/^## (\d+[A-Z])\b(.*)$/gm),
        ([, id, title]) => ({ id, title: title.replace(/^\s*·\s*/, '').replaceAll('`', '') })))
  }
}
