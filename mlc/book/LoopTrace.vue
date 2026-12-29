<script setup>
import { computed, ref } from 'vue'

const mode = ref(0)
const step = ref(0)
const orders = ['i j k', 'i k j', '2 × 4 tile']
const cells = Array.from({ length: 96 }, (_, n) => {
  const i = Math.floor(n / 24), j = Math.floor(n / 3) % 8, k = n % 3
  return { i, j, k, offsets: [i * 3 + k, k * 8 + j, i * 8 + j] }
})
const trace = computed(() => {
  const rank = ({i, j, k}) => [
    i * 24 + j * 3 + k,
    i * 24 + k * 8 + j,
    Math.floor(i / 2) * 48 + Math.floor(j / 4) * 24 + k * 8 + (i % 2) * 4 + j % 4,
  ][mode.value]
  return [...cells].sort((a, b) => rank(a) - rank(b))
})
const here = computed(() => trace.value[step.value])
const arrays = [['X', 4, 3], ['W', 3, 8], ['C', 4, 8]]
function inTile(offset) {
  return Math.floor(offset / 16) === Math.floor(here.value.i / 2) &&
    Math.floor(offset % 8 / 4) === Math.floor(here.value.j / 4)
}
</script>

<template>
  <figure class="trace">
    <div class="controls">
      <button v-for="(name, n) in orders" :key="name" :aria-pressed="mode === n" @click="mode = n">{{ name }}</button>
    </div>
    <div class="matrices">
      <div v-for="([name, rows, cols], index) in arrays" :key="name">
        <strong>{{ name }} <small>{{ rows }} × {{ cols }}</small></strong>
        <div class="grid" :style="{gridTemplateColumns:`repeat(${cols}, 1fr)`}">
          <span v-for="n in rows * cols" :key="n" :class="{ tile: mode === 2 && index === 2 && inTile(n-1), active: here.offsets[index] === n-1 }">{{ n-1 }}</span>
        </div>
      </div>
    </div>
    <output aria-live="polite">C[{{ here.offsets[2] }}] += X[{{ here.offsets[0] }}] × W[{{ here.offsets[1] }}]</output>
    <div class="controls">
      <button aria-label="Previous multiply" :disabled="step === 0" @click="step--">←</button>
      <input type="range" min="0" max="95" v-model.number="step" aria-label="Multiply number, zero based" />
      <button aria-label="Next multiply" :disabled="step === 95" @click="step++">→</button>
    </div>
    <figcaption>Step {{ step + 1 }} / 96 · i = {{ here.i }}, j = {{ here.j }}, k = {{ here.k }}</figcaption>
  </figure>
</template>

<style scoped>
.trace { margin: 20px 0; padding: 16px; border: 1px solid var(--vp-c-divider); border-radius: 12px; text-align: center; font-size: 14px; }
.controls, .matrices { display: flex; align-items: center; justify-content: center; gap: 8px; }
.matrices { display: grid; grid-template-columns: 3fr 8fr 8fr; gap: 12px; margin: 16px 0; align-items: start; }
.grid { display: grid; gap: 2px; font: 12px/2.1 var(--vp-font-family-mono); margin-top: 6px; }
.grid span { background: var(--vp-c-bg-soft); border-radius: 3px; }
.grid .tile { background: var(--vp-c-brand-soft); }
button { padding: 6px 12px; border: 1px solid var(--vp-c-divider); border-radius: 7px; font-weight: 600; }
button:disabled { opacity: .4; }
button:hover:enabled { border-color: var(--vp-c-brand-1); }
.grid .active, button[aria-pressed=true] { color: white; background: var(--vp-c-brand-3); }
input { flex: 1; min-width: 0; accent-color: var(--vp-c-brand-1); }
output { display: block; font: 14px/2 var(--vp-font-family-mono); margin-bottom: 10px; }
small, figcaption { color: var(--vp-c-text-2); }
@media (max-width: 600px) {
  .matrices { grid-template-columns: 3fr 8fr; }
  .matrices > div:last-child { grid-column: 2; }
  button { padding: 6px 9px; }
  .trace { padding: 10px; }
}
</style>
