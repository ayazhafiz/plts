import { defineConfig } from 'vitepress'
import { katex } from '@mdit/plugin-katex'

export default defineConfig({
  title: 'PLTS / ML Compilers',
  description: 'An OCaml workbook for compiling and training a language model.',
  themeConfig: {
    search: { provider: 'local' },
    sidebar: [
      { text: 'Course', items: [
        { text: 'Workbook', link: '/' },
        { text: '0 · Training by hand', link: '/0' },
        { text: '1 · Compiling gradients', link: '/1' },
        { text: '2 · Tensor programs', link: '/2' },
        { text: '3 · Loops and storage', link: '/3' },
        { text: '4 · Training on MNIST', link: '/4' },
        { text: '5 · Scheduling', link: '/5' },
        { text: '6 · Autotuning', link: '/6' },
        { text: '7 · From views to convolution', link: '/7' },
        { text: 'Office hours & review', link: '/review' }
      ] }
    ]
  },
  markdown: {
    config(md) {
      md.use(katex)
      // Exercise IDs survive heading edits. Both navigation and progress use them.
      md.core.ruler.before('inline', 'exercise-ids', ({ tokens }) => {
        tokens.forEach((token, i) => {
          if (token.type !== 'heading_open' || token.tag !== 'h2') return
          const id = tokens[i+1].content.match(/^(\d+[A-Z]\d*)\b/)?.[1]
          if (id) token.attrSet('id', id.toLowerCase())
        })
      })
      md.renderer.rules.heading_close = (tokens, i, options, env, renderer) => {
        const html = renderer.renderToken(tokens, i, options)
        const id = tokens[i-2].attrGet('id')
        return /^\d+[a-z]\d*$/.test(id) ? `${html}<Progress exercise="${id.toUpperCase()}" />\n` : html
      }
    }
  }
})
