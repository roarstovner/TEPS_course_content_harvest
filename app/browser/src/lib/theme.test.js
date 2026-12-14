import { afterEach, beforeEach, expect, it, vi } from 'vitest'

// a browser of the least kind: <html>'s dataset, localStorage and a system
// setting that can change
let store, system, listeners
beforeEach(() => {
  store = new Map()
  system = false
  listeners = new Set()
  vi.stubGlobal('document', { documentElement: { dataset: {} } })
  vi.stubGlobal('localStorage', {
    getItem: (k) => store.get(k) ?? null,
    setItem: (k, v) => store.set(k, String(v)),
    removeItem: (k) => store.delete(k),
  })
  vi.stubGlobal('matchMedia', () => ({
    get matches() { return system },
    addEventListener: (_, f) => listeners.add(f),
    removeEventListener: (_, f) => listeners.delete(f),
  }))
})
afterEach(() => vi.unstubAllGlobals())
const flip = (dark) => { system = dark; for (const f of listeners) f() }

it('follows the system until the visitor chooses, and forgets a choice equal to the system', async () => {
  const { KEY, theme, setTheme, watchTheme } = await import('./theme.svelte.js')
  const stop = watchTheme()
  const html = document.documentElement.dataset
  expect([html.theme, theme.dark]).toEqual(['light', false])
  flip(true)
  expect([html.theme, theme.dark]).toEqual(['dark', true])
  setTheme(false) // differs from the system: kept
  expect(store.get(KEY)).toBe('light')
  flip(false)
  flip(true) // a stored choice wins over the system
  expect(html.theme).toBe('light')
  setTheme(true) // the same as the system: forgotten
  expect(store.has(KEY)).toBe(false)
  flip(false)
  expect(html.theme).toBe('light')
  stop()
  expect(listeners.size).toBe(0)
})

it('works when storage is blocked', async () => {
  vi.stubGlobal('localStorage', { getItem() { throw new Error('blocked') }, setItem() { throw new Error('blocked') }, removeItem() { throw new Error('blocked') } })
  const { setTheme, watchTheme } = await import('./theme.svelte.js')
  system = true
  watchTheme()()
  expect(document.documentElement.dataset.theme).toBe('dark')
  setTheme(false)
  expect(document.documentElement.dataset.theme).toBe('light')
})
