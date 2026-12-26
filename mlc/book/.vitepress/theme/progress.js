import { ref } from 'vue'
import { data } from './exercises.data.js'

export const marks = ref({})
export const busy = ref(true)
export const error = ref(false)

async function write(id, checked, importing = false) {
  const headers = { 'Content-Type': 'application/json' }
  if (importing) headers['If-None-Match'] = '*'
  const response = await fetch(`/progress/${id}`, {
    method: 'PUT', headers, body: JSON.stringify(checked)
  })
  if (!response.ok) throw new Error('Could not save progress')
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
    if (id) await write(id, checked)
    for (const exercise of data) {
      const key = `plts:mlc:${exercise.id}`
      let local
      try { local = localStorage.getItem(key) } catch { break }
      if (local) {
        await write(exercise.id, true, true)
        localStorage.removeItem(key)
      }
    }
    const response = await fetch('/progress', { cache: 'no-store' })
    if (!response.ok) throw new Error('Could not load progress')
    marks.value = await response.json()
    error.value = false
  } catch {
    error.value = true
  } finally {
    syncing = false
    busy.value = false
  }
}
