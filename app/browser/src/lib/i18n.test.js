import { readdirSync, readFileSync } from 'node:fs'
import { afterEach, expect, it } from 'vitest'
import { num, pct } from './format.js'
import { REASONS, SHORTCUTS, reasonLabel, reasonNote, setLang, t, tParts } from './i18n.js'

afterEach(() => setLang('en'))

it('has every key the components use, in both languages', () => {
  const dir = new URL('.', import.meta.url)
  const src = readdirSync(dir)
    .filter((f) => f.endsWith('.svelte'))
    .map((f) => readFileSync(new URL(f, dir), 'utf8'))
    .concat(readFileSync(new URL('../App.svelte', dir), 'utf8'))
    .join('\n')
  const keys = new Set([...src.matchAll(/\btr?\('([\w.]+)'/g)].map((m) => m[1]))
  keys.add('app.title')
  for (const group of Object.values(SHORTCUTS)) for (const [, k] of group) keys.add(k)
  expect(keys.size).toBeGreaterThan(100)
  for (const lang of ['en', 'nb']) {
    setLang(lang)
    const missing = [...keys].filter((k) => t(k) === k)
    expect(missing, lang).toEqual([])
  }
})

it('fills in parameters and formats numbers in the language', () => {
  expect(t('r.hits', { n: 3 })).toBe('3 hits')
  setLang('nb')
  expect(t('r.hits', { n: 3 })).toBe('3 treff')
  expect(pct(1, 3)).toBe('33,3 %')
  expect(num(1234)).toBe((1234).toLocaleString('nb'))
})

it('labels every no-plan reason the pipeline sets, in both languages', () => {
  // the codes of plan_gaps() in R/pipeline.R: `~ "code"` in its case_when
  const r = readFileSync(new URL('../../../../R/pipeline.R', import.meta.url), 'utf8')
  const body = r.slice(r.indexOf('plan_gaps <- function'), r.indexOf('cy <- x'))
  const codes = [...body.matchAll(/~ "([^"]+)"/g)].map((m) => m[1]).filter((c) => c !== 'plan')
  expect(codes.length).toBeGreaterThanOrEqual(5)
  expect(Object.keys(REASONS).sort()).toEqual([...codes].sort())
  for (const lang of ['en', 'nb']) {
    setLang(lang)
    for (const c of codes) expect(reasonLabel(c), `${lang} ${c}`).not.toBe(c)
    // and says what each means (About the data)
    for (const c of [...codes, null]) expect(reasonNote(c), `${lang} ${c}`).toMatch(/^\p{Lu}.{20,}\.$/u)
  }
  setLang('nb')
  expect(reasonNote('404')).toBe('Nettstedet svarte at siden ikke finnes.')
})

it('labels each part of a combined reason, and falls back to an unknown code', () => {
  expect(reasonLabel('404 + page, no plan')).toBe('page not found + page without a plan')
  expect(reasonLabel('404 + some new code')).toBe('page not found + some new code')
  expect(reasonLabel(null)).toBe('not recorded')
  setLang('nb')
  expect(reasonLabel('no URL')).toBe('fant ingen nettadresse')
  expect(reasonLabel(null)).toBe('ikke registrert')
})

it('splits a string into parts with its bold parameters marked, in either word order', () => {
  const p = { p: '6.9%', m: '1,358', w: '19,778' }
  const parts = tParts('c.match', p, ['p'])
  expect(parts.map(([x]) => x).join('')).toBe(t('c.match', p))
  expect(parts.filter(([, b]) => b)).toEqual([['6.9%', true]])
  setLang('nb')
  expect(tParts('c.match', p, ['p']).map(([x]) => x).join('')).toBe(t('c.match', p))
})
