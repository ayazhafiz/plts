<script setup>
import { computed, onMounted, onUnmounted } from 'vue'
import { withBase } from 'vitepress'
import { data } from './exercises.data.js'
import { marks, busy, error, refresh, mark } from './progress.js'

const props = defineProps({ exercise: String })
const defense = computed(() => data.find(item => item.id === props.exercise)?.defense)
const done = computed(() => data.filter(({ id }) => marks.value[id]).length)
const next = computed(() => data.find(({ id }) => !marks.value[id]))
onMounted(() => {
  refresh()
  window.addEventListener('focus', refresh)
})
onUnmounted(() => window.removeEventListener('focus', refresh))
</script>

<template>
  <div v-if="exercise" class="checkpoint">
    <a v-if="defense" :href="`#answer-${exercise.toLowerCase()}`">{{ marks[exercise] ? '✓ Completed' : 'Required answer' }} · {{ exercise }} ↓</a>
    <label v-else><input type="checkbox" :disabled="busy || error" :checked="!!marks[exercise]" @click.prevent="mark(exercise, !marks[exercise])"> I can explain {{ exercise }}</label>
    <code>dune exec mlc/check.exe -- test {{ exercise }}</code>
  </div>
  <section v-else-if="!error" class="resume">
    <span>{{ busy ? 'Loading progress…' : `Shared progress · ${done} of ${data.length} exercises` }}</span>
    <progress :value="done" :max="data.length || 1" aria-label="Exercises complete" />
    <a v-if="next" :href="withBase(`/${next.id[0]}.html#${next.id.toLowerCase()}`)">{{ done ? 'Continue' : 'Start' }} at {{ next.id }} · {{ next.title }} →</a>
    <a v-else :href="withBase('/review.html')">Prepare your chapter defense →</a>
  </section>
  <small v-if="error" role="alert">Couldn't confirm shared progress. <button @click="refresh()"><u>Reload progress</u></button></small>
</template>

<style>
:root { --vp-c-brand-1: #096856; --vp-c-brand-2: #178678; --vp-c-brand-3: #147767; }
.dark { --vp-c-brand-1: #71ddc7; --vp-c-brand-2: #57cbb2; }
.vp-doc .katex-display { overflow-x: auto; overflow-y: hidden; padding: .4em 0; }
.resume, .checkpoint { background: var(--vp-c-bg-soft); border-radius: 10px; padding: 16px 20px; font-size: 14px; }
.resume { display: grid; grid-template-columns: auto 1fr; align-items: center; gap: 8px 18px; }
.resume progress { accent-color: var(--vp-c-brand-1); height: 8px; width: 100%; }
.resume a { grid-column: 1 / -1; font-size: 17px; }
.checkpoint { display: flex; justify-content: space-between; flex-wrap: wrap; gap: 8px; margin-top: 16px; }
.checkpoint label { cursor: pointer; }
.checkpoint input { appearance: auto; accent-color: var(--vp-c-brand-1); margin-right: 6px; vertical-align: middle; width: 16px; height: 16px; }
</style>
