import { describe, expect, it } from 'vitest'
import { creditBin, filterValues, uncoveredInstitutions, valueLabel } from './filters.js'

describe('course filters', () => {
  it('bins credits and names the values', () => {
    expect([0, 2.5, 7.5, 9, 10, 15, 22.5, 30, 60, null].map(creditBin)).toEqual(['0', 'lt7.5', '7.5', '7.5', '10', '15', '20', '30', 'gt30', ''])
    expect(valueLabel('lvl', 'HN')).toBe('Higher degree')
    expect(valueLabel('lang', 'SME')).toBe('Northern Sami')
    expect(valueLabel('lang', 'XYZ')).toBe('XYZ')
    expect(valueLabel('subj', '')).toBe('(not given)')
  })
  it('orders credits by range and other values by courses', () => {
    const cs = [15, 30, 0, 15, 5].map((credits, i) => ({ credits, language_code: i ? 'NOR' : 'ENG' }))
    expect(filterValues(cs, 'cr')).toEqual(['0', 'lt7.5', '15', '30'])
    expect(filterValues(cs, 'lang')).toEqual(['NOR', 'ENG'])
  })
})

describe('uncoveredInstitutions', () => {
  const row = (study_type, institution_code, courses_current, year_last = 2026) => ({ study_type, institution_code, institution_name: institution_code, courses: 9, courses_current, year_last })
  const uncovered = { year: 2026, by_type: [row('JUS', 'a', 2), row('JUS', 'b', 4), row('JUS', 'old', 0, 2010), row('JUS', 'older', 0, 2005), row('LU', 'a', 5), row('LU', 'old', 0, 2012), row('MED', 'c', 7)] }
  it('lists each institution once, with its courses per type given', () => {
    const { current, former } = uncoveredInstitutions(uncovered, [{ code: 'JUS' }, { code: 'LU' }])
    expect(current.map((i) => [i.code, i.n, i.types.map(([t, n]) => `${t.code} ${n}`)])).toEqual([['a', 7, ['LU 5', 'JUS 2']], ['b', 4, ['JUS 4']]])
    expect(former.map((i) => [i.code, i.last])).toEqual([['old', 2012], ['older', 2005]])
  })
  it('is empty without types or without uncovered in the data', () => {
    for (const x of [uncoveredInstitutions(uncovered, []), uncoveredInstitutions(undefined, [{ code: 'JUS' }])]) expect(x).toEqual({ current: [], former: [] })
  })
})
