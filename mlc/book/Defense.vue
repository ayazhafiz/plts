<script setup>
import { computed, ref } from 'vue'
import { answers, busy, error, mark, marks, saveAnswer } from './.vitepress/theme/progress.js'

const props = defineProps({ exercise: String })
const draft = ref(null)
const saving = ref(false)
const failed = ref(false)
const saved = computed(() => answers.value[props.exercise] ?? '')
const text = computed({
  get: () => draft.value ?? saved.value,
  set: value => { draft.value = value; failed.value = false }
})
const dirty = computed(() => text.value.trim() !== saved.value)
const preview = import.meta.env.DEV

async function save() {
  saving.value = true
  try {
    await saveAnswer(props.exercise, text.value.trim())
    draft.value = null
    failed.value = false
  } catch {
    failed.value = true
  } finally {
    saving.value = false
  }
}
</script>

<template>
  <section class="defense" :id="`answer-${exercise.toLowerCase()}`">
    <strong>{{ exercise }} · Required answer</strong>
    <div :id="`question-${exercise}`"><slot /></div>
    <textarea v-model="text" :aria-labelledby="`question-${exercise}`" :disabled="saving"
      rows="4" maxlength="8000" placeholder="Explain your reasoning in your own words…" />
    <div class="actions">
      <button :disabled="busy || error || saving || !dirty || !text.trim()" @click="save">
        {{ saving ? 'Saving…' : saved ? 'Save changes' : 'Save answer' }}
      </button>
      <small role="status">
        <template v-if="error">Can’t load answers. <button @click="mark()">Retry</button></template>
        <template v-else-if="failed">Couldn’t save. Try again.</template>
        <template v-else-if="preview">Local preview only</template>
        <template v-else-if="dirty">Unsaved changes</template>
        <template v-else-if="saved">Saved in the shared workbook</template>
        <template v-else>Save before marking complete.</template>
      </small>
    </div>
    <label><input type="checkbox" :disabled="busy || error || saving || dirty || !saved"
      :checked="!!marks[exercise]" @click.prevent="mark(exercise, !marks[exercise])">
      I can explain {{ exercise }}
    </label>
  </section>
</template>

<style scoped>
.defense { margin: 28px 0; padding: 20px; border-radius: 10px; background: var(--vp-c-bg-soft); scroll-margin-top: 108px; }
strong { color: var(--vp-c-brand-1); }
textarea { display: block; width: 100%; font: inherit; line-height: 1.5; border: 1px solid var(--vp-c-divider); border-radius: 6px; background: var(--vp-c-bg); padding: 12px; resize: vertical; }
textarea:focus, button:focus-visible { outline: 2px solid var(--vp-c-brand-1); }
.actions { display: flex; align-items: center; flex-wrap: wrap; gap: 8px 14px; margin: 14px 0; }
.actions > button { background: var(--vp-c-brand-3); color: white; padding: 8px 14px; font-weight: 600; border-radius: 6px; font-size: 14px; }
button:disabled { opacity: .55; cursor: default; }
small { color: var(--vp-c-text-2); }
small button { text-decoration: underline; }
label { display: flex; align-items: center; gap: 8px; border-top: 1px solid var(--vp-c-divider); padding-top: 14px; }
input { appearance: auto; accent-color: var(--vp-c-brand-1); width: 18px; height: 18px; }
</style>
