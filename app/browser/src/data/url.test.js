import { describe, expect, it } from 'vitest'
import { applyExample, decodeState, defaultState, encodeState, switchData } from './url.js'

describe('URL state', () => {
  it('writes only the view for the default list; the bare URL is the front page', () => {
    expect(encodeState(defaultState())).toBe('view=list')
    expect(decodeState('view=list')).toEqual(defaultState())
    expect(decodeState('')).toEqual({ ...defaultState(), view: 'home' })
    expect(decodeState('?')).toEqual({ ...defaultState(), view: 'home' })
  })

  it('opens the front page on the bare URL only; any parameter opens what it names', () => {
    // the front page writes nothing more than it must: the bare URL, or its view beside other state
    expect(encodeState({ ...defaultState(), view: 'home' })).toBe('')
    expect(encodeState({ ...defaultState(), view: 'home', q: 'samisk' })).toBe('q=samisk&view=home')
    expect(decodeState('q=samisk&view=home')).toEqual({ ...defaultState(), q: 'samisk', view: 'home' })
    // About the data (the bare URL until 2026-12-14) always names itself
    expect(encodeState({ ...defaultState(), view: 'about' })).toBe('view=about')
    expect(decodeState('view=about')).toEqual({ ...defaultState(), view: 'about' })
    expect(decodeState('data=all&view=about')).toMatchObject({ data: 'all', view: 'about', st: null })
    // permalinks and the guide's examples: the browser, as before
    expect(decodeState('q=samisk')).toEqual({ ...defaultState(), q: 'samisk' })
    expect(decodeState('q=samisk&view=trend&by=inst').view).toBe('trend')
    expect(decodeState('data=all').view).toBe('list')
    expect(decodeState('course=uio%3AA').view).toBe('list')
    expect(decodeState('from=2020').view).toBe('list')
    expect(decodeState('utm_source=x').view).toBe('list')
  })

  it('stays in the list when the search and filters are cleared inside the app', () => {
    const s = { ...defaultState(), q: 'samisk', inst: ['uit'], sec: ['practice'] }
    expect(encodeState(s)).toBe('q=samisk&inst=uit&sec=practice')
    const cleared = { ...s, q: '', inst: [], sec: [] }
    expect(encodeState(cleared)).toBe('view=list')
    expect(decodeState(encodeState(cleared)).view).toBe('list')
    // so does every view left with nothing else to write
    for (const view of ['trend', 'institutions', 'screen', 'compare', 'terms', 'help', 'about']) {
      expect(decodeState(encodeState({ ...defaultState(), view })).view, view).toBe(view)
    }
  })

  it('round-trips every field', () => {
    const s = {
      ...defaultState(),
      data: 'all',
      q: 'fremmedspråk* "ikt" outcomes:(a OR b)',
      scope: 'words',
      n: 5,
      excl: { 'fremmedspråk*': ['fremmedspråksenteret', 'a b'] },
      inst: ['uio', 'ntnu'],
      y0: 2018,
      y1: 2024,
      st: ['IMALU1-7'],
      subj: ['Norsk, nynorsk', 'Pedagogikk'],
      nus: ['22', '53'],
      lvl: ['LN', 'HN'],
      cr: ['lt7.5', '15'],
      lang: ['ENG'],
      sec: ['learning_outcomes', 'reading_list'],
      course: 'uio|EDU:1000',
      version: 'abcdef012345',
      tab: 'sections',
      view: 'trend',
      by: 'inst',
    }
    expect(decodeState(encodeState(s))).toEqual(s)
  })

  it('falls back to the teacher-ed data for an unknown data set', () => {
    expect(decodeState('?data=xyz').data).toBe('te')
    expect(encodeState({ ...defaultState(), data: 'all', st: null })).toBe('data=all')
  })

  it('tells an absent study type selection from an empty one in the sharded data', () => {
    // absent: null (App ticks every shard); present and empty: none
    expect(decodeState('data=all').st).toBeNull()
    expect(decodeState('data=all&st=').st).toEqual([])
    expect(decodeState('data=all&st=A,B').st).toEqual(['A', 'B'])
    // the teacher-ed data: empty = all, either way
    expect(decodeState('').st).toEqual([])
    expect(decodeState('st=').st).toEqual([])
    // an empty selection is written in the sharded data only
    expect(encodeState({ ...defaultState(), data: 'all' })).toBe('data=all&st=')
    expect(decodeState(encodeState({ ...defaultState(), data: 'all' })).st).toEqual([])
    expect(encodeState({ ...defaultState(), st: [] })).toBe('view=list')
  })

  it('links the other data set with an empty selection meaning all', () => {
    const te = { ...defaultState(), q: 'ikt', course: 'uio|A' }
    expect(encodeState(switchData(te, 'all'))).toBe('data=all&q=ikt')
    expect(decodeState(encodeState(switchData(te, 'all'))).st).toBeNull()
    expect(encodeState(switchData({ ...te, st: ['GLU1-7'] }, 'all'))).toBe('data=all&q=ikt&st=GLU1-7')
    const all = { ...defaultState(), data: 'all', q: 'ikt' }
    expect(encodeState(switchData(all, 'te'))).toBe('q=ikt')
    expect(encodeState(switchData({ ...all, st: null }, 'te'))).toBe('q=ikt')
  })

  it('keeps the compared version on the versions tab only', () => {
    const s = { ...defaultState(), course: 'uio|A', tab: 'versions', cmp: 'abc' }
    expect(decodeState(encodeState(s))).toEqual(s)
    expect(encodeState({ ...s, tab: 'source' })).toBe('course=uio%3AA&tab=source')
  })

  it('drops N outside the words scope, empty exclusions and the version without a course', () => {
    const s = { ...defaultState(), n: 4, excl: { a: [] }, version: 'x' }
    expect(encodeState(s)).toBe('view=list')
    expect(encodeState({ ...defaultState(), view: 'institutions', by: 'st' })).toBe('view=institutions')
    expect(encodeState({ ...defaultState(), sample: 20, seed: '42' })).toBe('view=list')
  })

  it('keeps the sample size and seed in the screening view', () => {
    const s = { ...defaultState(), q: 'ikt', view: 'screen', sample: 20, seed: '123456' }
    expect(encodeState(s)).toBe('q=ikt&view=screen&sample=20&seed=123456')
    expect(decodeState(encodeState(s))).toEqual(s)
  })

  it('keeps what is compared in the compare view', () => {
    const pair = { ...defaultState(), view: 'compare', ca: 'uio|EDU:1000@abcdef012345', cb: 'ntnu|MA1@0123456789ab', csec: 'learning_outcomes', diff: false }
    expect(encodeState(pair)).toBe('view=compare&ca=uio%3AEDU%3A1000%40abcdef012345&cb=ntnu%3AMA1%400123456789ab&diff=0&csec=learning_outcomes')
    expect(decodeState(encodeState(pair))).toEqual(pair)
    const across = { ...defaultState(), view: 'compare', cm: 'across', cyear: 2024, st: ['GLU1-7'] }
    expect(decodeState(encodeState(across))).toEqual(across)
    // the plans of the pair are not written across institutions, nor anything outside the view
    expect(encodeState({ ...across, ca: 'uio|A@x' })).toBe(encodeState(across))
    expect(encodeState({ ...pair, view: 'list' })).toBe('view=list')
    expect(decodeState('view=compare&ca=nocolon&cm=x&cyear=24').ca).toBeNull()
  })

  it('keeps the term list and heatmap settings in the term list view', () => {
    const s = { ...defaultState(), view: 'terms', tl: 'LK20 terms', trows: 'inst', tval: 'count', y0: 2015 }
    expect(encodeState(s)).toBe('from=2015&view=terms&tl=LK20+terms&trows=inst&tval=count')
    expect(decodeState(encodeState(s))).toEqual(s)
    expect(encodeState({ ...s, view: 'list' })).toBe('from=2015')
    expect(decodeState('view=terms&trows=x&tval=y')).toEqual({ ...defaultState(), view: 'terms' })
  })

  it('keeps the help view, and runs a guide example with the other filters kept', () => {
    const help = { ...defaultState(), view: 'help', q: 'samisk' }
    expect(encodeState(help)).toBe('q=samisk&view=help')
    expect(decodeState(encodeState(help))).toEqual(help)
    const s = { ...help, inst: ['uit'], sec: ['practice'], course: 'uit|EDU-1@x', scope: 'sentence' }
    applyExample(s, '?q=outcomes:samisk%20content:urfolk')
    expect(s).toMatchObject({ q: 'outcomes:samisk content:urfolk', scope: 'plan', sec: [], view: 'list', inst: ['uit'], course: 'uit|EDU-1@x' })
    applyExample(s, '?q=samisk&view=trend&by=inst&sec=learning_outcomes')
    expect(s).toMatchObject({ view: 'trend', by: 'inst', sec: ['learning_outcomes'] })
    // a link to About the data opens it and keeps the query and filters
    applyExample(s, '?view=about')
    expect(s).toMatchObject({ view: 'about', q: 'samisk', by: 'inst', sec: ['learning_outcomes'], inst: ['uit'] })
    // so does a link to the front page
    applyExample(s, '?view=home')
    expect(s).toMatchObject({ view: 'home', q: 'samisk', inst: ['uit'] })
  })

  it('keeps the section searched, by its name, in every view', () => {
    const s = { ...defaultState(), q: 'samisk', in: 'learning_outcomes' }
    expect(encodeState(s)).toBe('q=samisk&in=outcomes')
    expect(decodeState(encodeState(s))).toEqual(s)
    expect(decodeState(encodeState({ ...s, view: 'trend' }))).toEqual({ ...s, view: 'trend' })
    expect(decodeState('in=l%C3%A6ringsutbytte').in).toBe('learning_outcomes')
    expect(decodeState('in=reading_list').in).toBe('reading_list')
    expect(encodeState({ ...s, in: 'content_outcomes' })).toBe('q=samisk&in=content_outcomes')
    expect(decodeState('in=content_outcomes').in).toBe('content_outcomes')
    expect(decodeState('in=nonsense').in).toBeNull()
    expect(encodeState({ ...defaultState(), in: 'nonsense' })).toBe('view=list')
    // a guide example sets it (or clears it) like the scope
    const t = { ...s, inst: ['uit'] }
    applyExample(t, '?q=samisk&in=reading')
    expect(t).toMatchObject({ q: 'samisk', in: 'reading_list', inst: ['uit'] })
    applyExample(t, '?q=samisk')
    expect(t.in).toBeNull()
  })

  it('keeps the section coverage in the Institutions view', () => {
    const s = { ...defaultState(), view: 'institutions', cov: 'sections' }
    expect(encodeState(s)).toBe('view=institutions&cov=sections')
    expect(decodeState(encodeState(s))).toEqual(s)
    expect(encodeState({ ...s, view: 'list' })).toBe('view=list')
    expect(decodeState('view=institutions&cov=x').cov).toBe('plans')
    // the old name of the view (until 2026-12-14) has no alias: the list
    expect(decodeState('view=coverage').view).toBe('list')
  })

  it('falls back to defaults on invalid values', () => {
    const s = decodeState('scope=nonsense&n=-3&x=%7Bbroken&from=20x&course=nocolon&view=chart&by=x&sample=0&seed=a%20b&in=x&cov=y')
    expect(s).toEqual(defaultState())
  })
})
