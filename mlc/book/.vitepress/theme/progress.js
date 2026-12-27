import { ref } from 'vue'
import { data } from './exercises.data.js'

export const marks = ref({})
export const answers = ref({})
export const busy = ref(true)
export const error = ref(false)

async function write(path, value, importing = false) {
  const headers = { 'Content-Type': 'application/json' }
  if (importing) headers['If-None-Match'] = '*'
  const response = await fetch(path, {
    method: 'PUT', headers, body: JSON.stringify(value)
  })
  if (!response.ok) throw new Error('Could not save progress')
}

export async function saveAnswer(id, text) {
  if (!import.meta.env.DEV) await write(`/answers/${id}`, text)
  answers.value[id] = text
}

export function refresh() {
  return mark()
}

let syncing = false
export async function mark(id, checked) {
  if (syncing) return
  syncing = true
  busy.value = true
  try {
    if (import.meta.env.DEV) {
      if (id) marks.value[id] = checked
      return
    }
    if (id) await write(`/progress/${id}`, checked)
    for (const exercise of data) {
      if (exercise.defense) continue
      const key = `plts:mlc:${exercise.id}`
      let local
      try { local = localStorage.getItem(key) } catch { break }
      if (local) {
        await write(`/progress/${exercise.id}`, true, true)
        localStorage.removeItem(key)
      }
    }
    const [progress, saved] = await Promise.all(['/progress', '/answers'].map(async path => {
      const response = await fetch(path, { cache: 'no-store' })
      if (!response.ok) throw new Error('Could not load progress')
      return response.json()
    }))
    marks.value = progress
    answers.value = saved
    error.value = false
  } catch {
    error.value = true
  } finally {
    syncing = false
    busy.value = false
  }
}
