import { describe, expect, it } from 'vitest'
import { WARN_BYTES, allTypes, bytesOf, mergeShard, planLoad, randomType, shardsFor, teTypes } from './shards.js'
import { buildModel } from './model.js'

const course = (code) => ({ institution: 'x', course_code: code })
const cy = (code, year, st) => ({ institution: 'x', course_code: code, year, programme_code: st, study_type: st })
const prog = (code) => ({ institution: 'x', programme_code: code })

describe('shards', () => {
  it('loads the shards of the ticked study types', () => {
    const meta = { shards: [{ code: 'GLU', dir: 'st/glu' }, { code: 'ØA', dir: 'st/oa' }] }
    expect(shardsFor(meta, [])).toEqual([])
    expect(shardsFor(meta, ['ØA', 'NONE'])).toEqual([{ code: 'ØA', dir: 'st/oa/' }])
  })

  it('holds a selection that passes a size step until it is accepted', () => {
    const M = WARN_BYTES / 30 // 1 MB at the 30 MB threshold
    const meta = { shards: ['A', 'B', 'C', 'D', 'E'].map((code, i) => ({ code, dir: `st/${code.toLowerCase()}`, bytes: [10, 15, 10, 3, 25][i] * M })) }
    const codes = (r) => [r.load.map((x) => x.code), r.hold.map((x) => x.code)]
    // under the threshold: loads at once
    expect(codes(planLoad(meta, ['A', 'B'], []))).toEqual([['A', 'B'], []])
    // crossing it: holds every new shard; those loaded count toward the total
    const r = planLoad(meta, ['A', 'B', 'C'], ['A', 'B'])
    expect(codes(r)).toEqual([[], ['C']])
    expect([r.bytes, r.more]).toEqual([35 * M, 10 * M])
    expect(codes(planLoad(meta, ['C', 'D'], ['A', 'B']))).toEqual([[], ['C', 'D']])
    // accepted at 35 MB: a small addition (38 MB) loads
    expect(codes(planLoad(meta, ['A', 'B', 'C', 'D'], ['A', 'B', 'C'], 35 * M))).toEqual([['D'], []])
    // the next step (63 MB) asks again
    expect(codes(planLoad(meta, ['E'], ['A', 'B', 'C', 'D'], 35 * M))).toEqual([[], ['E']])
    // nothing new: nothing to hold
    expect(codes(planLoad(meta, ['A'], ['A', 'B', 'C', 'D', 'E']))).toEqual([[], []])
  })

  it('knows the presets, their size and a random type by its plans', () => {
    const meta = {
      shards: [{ code: 'A', bytes: 5, plans: 1 }, { code: 'B', bytes: 7, plans: 0 }, { code: 'C', bytes: 11, plans: 3 }],
      study_types: [{ code: 'A', te_frame: true, courses: 2 }, { code: 'C', te_frame: false, courses: 1 }, { code: 'D', te_frame: true, courses: 0 }],
    }
    expect(allTypes(meta)).toEqual(['A', 'B', 'C'])
    expect(teTypes(meta)).toEqual(['A']) // D has no courses, so no shard
    expect(bytesOf(meta, ['A', 'C'])).toBe(16)
    expect([0, 0.24, 0.25, 0.99].map((u) => randomType(meta, u))).toEqual(['A', 'A', 'C', 'C'])
  })

  it('keeps the first copy of a course in several shards', () => {
    const empty = { courses: [], courseYears: [], programmes: [] }
    // B is in both shards, whole: its course-years of both types
    const glu = { courses: [course('A'), course('B')], courseYears: [cy('A', 2024, 'GLU'), cy('B', 2024, 'GLU'), cy('B', 2024, 'LEK')], programmes: [prog('GLU'), prog('LEK')] }
    const lek = { courses: [course('B'), course('C')], courseYears: [cy('B', 2024, 'GLU'), cy('B', 2024, 'LEK'), cy('C', 2025, 'LEK')], programmes: [prog('GLU'), prog('LEK')] }
    const acc = mergeShard(mergeShard(empty, glu), lek)
    expect(acc.courses.map((c) => c.course_code)).toEqual(['A', 'B', 'C'])
    expect(acc.courseYears).toHaveLength(4)
    expect(acc.programmes).toHaveLength(2)
    // several shards at once: as one after the other; the input is not changed
    expect(mergeShard(empty, glu, lek)).toEqual(acc)
    expect(mergeShard(mergeShard(empty, glu), lek, glu)).toEqual(acc)
    expect(empty.courses).toEqual([])
    const m = buildModel(acc)
    expect([...m.byKey.get('x|B').years.get(2024).studyTypes]).toEqual(['GLU', 'LEK'])
    expect([m.yearMin, m.yearMax]).toEqual([2024, 2025])
  })

  it('gives an empty model the year it is given', () => {
    const m = buildModel({ courses: [], courseYears: [], year: 2026 })
    expect([m.yearMin, m.yearMax, m.yearFrom]).toEqual([2026, 2026, 2026])
  })
})
