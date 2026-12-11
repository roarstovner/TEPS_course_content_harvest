// Number formatting and text marking for the components.

// the UI language's number format (i18n.js sets it): nb writes 1 234,5 %
let locale = 'en'
export const setNumberLocale = (l) => (locale = l)
const dec = (x) => (locale === 'nb' ? x.replace('.', ',') : x)

export const num = (n) => n.toLocaleString(locale)
export const pct = (a, b) => (b ? `${dec(((100 * a) / b).toFixed(1))}${locale === 'nb' ? '\u00a0' : ''}%` : '–')
// a size: MB, from 1 GB on GB (the memory of a large selection)
// a soft hyphen before "utdanning" in a long Norwegian compound
// ("grunnskolelærer-utdanning"), where browsers without a Norwegian
// hyphenation dictionary (Chromium on Linux) would otherwise break the word
// anywhere in the narrow filter pane (2026-12-11)
export const soft = (s) => s?.replace(/(?<=\p{Ll}{4})(utdanning)/gu, '\u00ad$1')
// a span of years, one year alone when they are the same ("2018", not "2018–2018")
export const yearSpan = (a, b) => (a === b ? `${a}` : `${a}–${b}`)
// the years a plan version was in force
export const years = (v) => yearSpan(v.year_from, v.year_to)
export const mb = (bytes) => (bytes >= 1e9 ? `${dec((bytes / 1e9).toFixed(1))} GB` : `${dec((bytes / 1e6).toFixed(1))} MB`)

/**
 * Split a text into plain and marked pieces.
 * @param {string} text
 * @param {{start: number, end: number, terms: number[]}[]} marks sorted, disjoint
 * @returns {{text: string, term: number}[]} term -1 for plain text
 */
export const segments = (text, marks) => segmentsIn(text, 0, text.length, marks)

/** `segments` of the range [start, end) of `text`; marks are clipped to it. */
export function segmentsIn(text, start, end, marks) {
  const out = []
  let pos = start
  for (const m of marks) {
    if (m.end <= start) continue
    if (m.start >= end) break
    const s = Math.max(m.start, start)
    const e = Math.min(m.end, end)
    if (s > pos) out.push({ text: text.slice(pos, s), term: -1 })
    out.push({ text: text.slice(s, e), term: m.terms[0] })
    pos = e
  }
  if (pos < end) out.push({ text: text.slice(pos, end), term: -1 })
  return out
}
