<script setup>
const { rate } = defineProps({ rate: Number })
const points = [[1, 2], [2, 1], [4, 6]]
const weight = 1 + 14 * rate
const bias = 4 * rate
const predict = x => weight * x + bias
const loss = points.reduce((sum, [x, y]) => sum + (predict(x) - y) ** 2, 0)
const left = x => 32 + 68 * x
const top = y => 228 - 26 * y
</script>

<template>
  <figure>
    <figcaption>{{ rate ? `Learning rate ${rate}` : 'Starting line' }} · Loss {{ +loss.toFixed(4) }}</figcaption>
    <svg viewBox="0 0 344 260" role="img" :aria-label="`Predictions versus targets. Weight ${weight.toFixed(2)}, bias ${bias.toFixed(2)}. Vertical bars show errors.`">
      <g v-for="y in [0, 2, 4, 6, 8]" :key="y">
        <path :d="`M32 ${top(y)} h292`" stroke="currentColor" opacity=".15" />
        <text x="12" :y="top(y)+4">{{ y }}</text>
      </g>
      <text v-for="x in [0,1,2,3,4]" :key="x" :x="left(x)" y="248" text-anchor="middle">{{ x }}</text>
      <text x="32" y="13">y</text>
      <text x="324" y="248">x</text>
      <line v-if="rate" x1="32" y1="228" :x2="left(4.25)" :y2="top(4.25)" stroke="currentColor" opacity=".6" stroke-dasharray="5 4" />
      <line x1="32" :y1="top(bias)" :x2="left(4.25)" :y2="top(predict(4.25))" stroke="var(--vp-c-brand-1)" stroke-width="2.5" />
      <g v-for="[x, y] in points" :key="x" :transform="`translate(${left(x)},0)`">
        <line :y1="top(y)" :y2="top(predict(x))" stroke="#df803b" stroke-width="4" />
        <circle :cy="top(y)" r="5" stroke="currentColor" stroke-width="2" fill="none" />
      </g>
    </svg>
  </figure>
</template>

<style scoped>
figure { margin: 1em auto; width: 100%; max-width: 420px; font-size: 14px; }
figcaption { font-weight: 600; text-align: center; }
svg { width: 100%; fill: currentColor; }
</style>
