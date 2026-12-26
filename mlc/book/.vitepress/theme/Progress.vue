<script setup>
import { computed, onMounted, ref } from 'vue'
import { withBase } from 'vitepress'
import { data } from './exercises.data.js'

defineProps({ exercise: String })
const key = id => `plts:mlc:${id}`
const done = ref([])
const unavailable = ref(false)
const next = computed(() => data.find(({ id }) => !done.value.includes(id)))
onMounted(() => {
  try {
    done.value = data.filter(({ id }) => localStorage.getItem(key(id))).map(e => e.id)
  } catch { unavailable.value = true }
})
function mark(id, checked) {
  done.value = checked ? [...done.value, id] : done.value.filter(item => item !== id)
  try {
    if (checked) localStorage.setItem(key(id), '1')
    else localStorage.removeItem(key(id))
  } catch { unavailable.value = true }
}
</script>

<template>
  <div v-if="exercise" class="checkpoint">
    <label><input type="checkbox" :checked="done.includes(exercise)" @change="mark(exercise, $event.target.checked)"> I can explain {{ exercise }}</label>
    <code>dune exec mlc/check.exe -- test {{ exercise }}</code>
  </div>
  <section v-else class="resume">
    <span>{{ done.length }} of {{ data.length }} exercises</span>
    <progress :value="done.length" :max="data.length || 1" aria-label="Exercises complete" />
    <a v-if="next" :href="withBase(`/${next.id[0]}.html#${next.id.toLowerCase()}`)">{{ done.length ? 'Continue' : 'Start' }} at {{ next.id }} · {{ next.title }} →</a>
    <a v-else :href="withBase('/review.html')">Prepare your chapter defense →</a>
  </section>
  <small v-if="unavailable">Browser storage unavailable. Record progress in your notes.</small>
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
