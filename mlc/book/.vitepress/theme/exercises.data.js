import { readFileSync } from 'node:fs'

export default {
  watch: ['../../[0-9].md'],
  load(files) {
    return files.sort().flatMap(file => {
      const source = readFileSync(file, 'utf8')
      return Array.from(source.matchAll(/^## (\d+[A-Z]\d*)\b(.*)$/gm),
        ([, id, title]) => ({ id, title: title.replace(/^\s*·\s*/, '').replaceAll('`', ''),
          defense: source.includes(`<Defense exercise="${id}"`) }))
    })
  }
}
