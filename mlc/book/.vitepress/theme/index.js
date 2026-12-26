import DefaultTheme from 'vitepress/theme'
import Progress from './Progress.vue'
import 'katex/dist/katex.min.css'

export default {
  extends: DefaultTheme,
  enhanceApp({ app }) {
    app.component('Progress', Progress)
  }
}
