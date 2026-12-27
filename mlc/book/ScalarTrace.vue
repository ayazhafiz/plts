<script setup>
import { ref } from 'vue'

defineProps({ reverse: Boolean })
const step = ref(0)
const stages = [
  { title: 'Start at the loss', note: 'The slope of L with respect to itself is 1. The other nodes have no contributions yet.', totals: [0, 0, 0, 0, 1] },
  { title: 'Reverse L = b × b', note: 'Each operand contributes 1 × 8 to b. Both arrows end at the same node, so its total is 16.', totals: [0, 0, 0, 16, 1] },
  { title: 'Reverse b = a + x', note: 'Addition passes 16 to each operand. The total for x is still partial: a also used x.', totals: [16, 0, 16, 16, 1] },
  { title: 'Reverse a = x × y', note: 'Add 16 × 3 to the 16 already at x. Send 16 × 2 to y. The two input slopes are now complete.', totals: [64, 32, 16, 16, 1] }
]
const nodes = [['x', 2, 80, 29], ['y', 3, 258, 29], ['a', 6, 210, 119], ['b', 8, 160, 209], ['L', 64, 160, 299]]
// Paths start at the definition and end at one operand position of a user.
const edges = [
  [3, 'M103 53 L182 95', 137, 72, 48], [3, 'M258 53 L233 95', 258, 76, 32],
  [2, 'M60 53 Q34 133 130 185', 76, 131, 16], [2, 'M209 143 L178 185', 211, 168, 16],
  [1, 'M136 233 Q113 254 136 275', 104, 258, 8], [1, 'M184 233 Q207 254 184 275', 216, 258, 8]
]
</script>

<template>
  <figure class="trace">
    <figcaption>{{ reverse ? 'Backward · accumulated slopes' : 'Forward · values at x = 2, y = 3' }}</figcaption>
    <svg viewBox="0 0 320 332" role="img" :aria-label="reverse ? stages[step].note : 'x and y multiply to make a. Add x to a to make b. Both operands of the final multiply are b.'">
      <defs>
        <marker :id="reverse ? 'back' : 'ahead'" markerWidth="7" markerHeight="7" refX="6" refY="3.5" orient="auto-start-reverse">
          <path d="M0 0 L7 3.5 L0 7Z" fill="var(--vp-c-text-2)" />
        </marker>
      </defs>
      <g v-for="[stage,path,x,y,amount] in edges" :key="path" :opacity="reverse && step !== stage ? 0.22 : 1">
        <path :d="path" fill="none" stroke="var(--vp-c-text-2)" stroke-width="1.6"
          :marker-start="reverse ? 'url(#back)' : null" :marker-end="reverse ? null : 'url(#ahead)'" />
        <text v-if="reverse && stage === step" :x="x" :y="y" class="amount">+{{ amount }}</text>
      </g>
      <g v-for="([name,value,x,y],i) in nodes" :key="name" :transform="`translate(${x},${y})`">
        <rect x="-48" y="-22" width="96" height="44" rx="9" fill="var(--vp-c-bg)" :stroke="reverse && i === [4, 4, 3, 2][step] ? 'var(--vp-c-brand-1)' : 'var(--vp-c-divider)'" />
        <text :y="reverse ? -2 : 5">{{ name }} = {{ value }}</text>
        <text v-if="reverse" x="0" y="17" class="total">slope {{ stages[step].totals[i] }}</text>
      </g>
    </svg>
    <template v-if="reverse">
      <div class="controls">
        <button :disabled="step === 0" @click="step--">Back</button>
        <span>{{ step + 1 }} / {{ stages.length }}</span>
        <button @click="step = (step + 1) % stages.length">{{ step === 3 ? 'Reset' : 'Next' }}</button>
      </div>
      <div aria-live="polite"><strong>{{ stages[step].title }}</strong><br>{{ stages[step].note }}</div>
    </template>
  </figure>
</template>

<style scoped>
.trace { margin: 20px auto; max-width: 420px; padding: 14px; background: var(--vp-c-bg-soft); border-radius: 14px; font-size: 15px; line-height: 1.5; }
figcaption { text-align: center; font-weight: 600; }
svg { display: block; margin: 10px auto; max-width: 340px; width: 100%; text-anchor: middle; fill: currentColor; font-weight: 600; }
.total, .amount { fill: var(--vp-c-brand-1); }
.total { font-size: 11px; }
.amount { paint-order: stroke; stroke: var(--vp-c-bg-soft); stroke-width: 5px; }
.controls { display: flex; align-items: center; justify-content: space-between; margin-bottom: 10px; }
button { background: var(--vp-c-brand-3); color: white; border-radius: 8px; min-width: 76px; padding: 10px; font-weight: 600; }
button:disabled { opacity: .45; cursor: default; }
button:focus-visible { outline: 2px solid var(--vp-c-brand-1); outline-offset: 2px; }
</style>
