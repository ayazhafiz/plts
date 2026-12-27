<script setup>
import { computed, ref } from 'vue'

const values = [10, 20, 30, 40, 50, 60]
const selected = ref(4)
const row = computed(() => Math.floor(selected.value / 3))
const col = computed(() => selected.value % 3)
</script>

<template>
  <figure class="storage">
    <figcaption>Choose a cell <span>Shape [2, 3]</span></figcaption>
    <div class="matrix">
      <template v-for="(v, i) in values" :key="i">
        <small v-if="i % 3 === 0">row {{ i / 3 }}</small>
        <button :aria-pressed="i === selected" @click="selected = i">{{ v }}</button>
      </template>
    </div>
    <output aria-live="polite">[{{ row }}, {{ col }}] → {{ row }} × 3 + {{ col }} × 1 = <b>{{ selected }}</b></output>
    <figcaption>Same values in memory <span>Offsets below</span></figcaption>
    <div class="strip">
      <div v-for="(v, i) in values" :key="i">
        <strong :class="{ chosen: i === selected }">{{ v }}</strong>
        <small>{{ i }}</small>
      </div>
    </div>
  </figure>
</template>

<style scoped>
.storage { background: var(--vp-c-bg-soft); padding: 18px; border-radius: 12px; margin: 24px 0; }
figcaption { display: flex; justify-content: space-between; flex-wrap: wrap; font-size: 14px; font-weight: 600; }
span, small { color: var(--vp-c-text-2); font-weight: 400; font-size: 13px; }
.matrix, .strip { display: grid; gap: 5px; align-items: center; text-align: center; font-variant-numeric: tabular-nums; }
.matrix { grid-template-columns: 48px repeat(3, 1fr); max-width: 300px; margin: 16px auto; padding-right: 24px; }
.strip { grid-template-columns: repeat(6, 1fr); margin-top: 10px; }
button, strong { display: block; line-height: 44px; font-weight: 600; border-radius: 5px; background: var(--vp-c-bg); border: 1px solid var(--vp-c-divider); }
button:hover { border-color: var(--vp-c-brand-1); }
.chosen, button[aria-pressed=true] { color: white; background: #096856; }
output { display: block; text-align: center; font: 15px/2 var(--vp-font-family-mono); margin-bottom: 22px; }
b { color: var(--vp-c-brand-1); }
</style>
