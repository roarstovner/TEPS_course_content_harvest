import { describe, expect, it } from 'vitest'
import { buildModel, filterView } from './model.js'
import { MAX_SERIES, OTHERS, coverage, sectionCoverage, trend } from './trend.js'
import { planKey } from './keys.js'

// A course-year has a row per programme and plan, as in course_years.parquet.
const courses = [
  { institution: 'uio', course_code: 'A1', level_code: 'HN' },
  { institution: 'uio', course_code: 'B2' },
  { institution: 'ntnu', course_code: 'N1' },
]
const cy = (institution, course_code, year, study_type, plan_content_id = null, no_plan_reason = null) => ({
  institution,
  course_code,
  year,
  study_type,
  plan_content_id,
  no_plan_reason,
})
const courseYears = [
  cy('uio', 'A1', 2020, 'GLU', 'p1'),
  cy('uio', 'A1', 2020, 'LEKTOR', 'p1'), // same course-year, second programme
  cy('uio', 'A1', 2021, 'GLU', 'p1'),
  cy('uio', 'A1', 2021, 'GLU', 'p2'), // a second plan that year
  cy('uio', 'A1', 2022, 'GLU', 'p2'),
  cy('uio', 'B2', 2021, 'LEKTOR', null, '404'),
  cy('uio', 'B2', 2022, 'LEKTOR', 'p1'), // same id as A1's p1, other course
  cy('ntnu', 'N1', 2018, 'GLU'), // before the first plan
  cy('ntnu', 'N1', 2021, 'GLU'), // no plan, no reason recorded
  cy('ntnu', 'N1', 2022, 'GLU', 'q1'),
]
const model = buildModel({ courses, courseYears })
const all = { inst: [], y0: null, y1: null, st: [] }
const m = (...keys) => new Map(keys.map((k) => [k, [1]]))
// points as [n, withPlan, matching]
const nums = (pts) => pts.map((p) => [p.n, p.withPlan, p.matching])
const byKey = (t) => Object.fromEntries(t.series.map((s) => [s.key, nums(s.points)]))

describe('trend', () => {
  it('starts at the first year with a plan and counts each course-year once', () => {
    expect([model.yearMin, model.yearFrom]).toEqual([2018, 2020])
    const t = trend(model, all, m('uio_A1_p2'))
    expect(t.years).toEqual([2020, 2021, 2022])
    expect(nums(t.total)).toEqual([
      [1, 1, 0],
      [3, 1, 1], // A1 matches through its second plan
      [3, 3, 1],
    ])
    expect(t.series).toEqual([])
    expect(trend(model, { ...all, y0: 2018 }, null).years[0]).toBe(2018)
  })

  it('matches a plan by course, not by its text id alone', () => {
    // B2's plan shares A1's p1 id; only A1's version matches
    expect(nums(trend(model, all, m('uio_A1_p1')).total).map((p) => p[2])).toEqual([1, 1, 0])
  })

  it('counts nothing as matching without a query', () => {
    expect(nums(trend(model, all, null).total).map((p) => p[2])).toEqual([0, 0, 0])
  })

  it('applies the Sections filter as the list does: the query and every ticked section', () => {
    // p1 of A1 and B2 has outcomes and practice, A1's p2 outcomes only, ntnu's q1 none
    const ps = new Map([
      ['uio_A1_p1', new Set(['outcomes', 'practice'])],
      ['uio_B2_p1', new Set(['outcomes', 'practice'])],
      ['uio_A1_p2', new Set(['outcomes'])],
    ])
    const sec = { ...all, sec: ['practice'] }
    const matching = (f, q) => nums(trend(model, f, q, 'all', ps).total).map((p) => p[2])
    // without a query: the course-years with a plan that has the section
    expect(matching(sec, null)).toEqual([1, 1, 1])
    // with a query: A1's p2 matches but lacks practice, B2's p1 has it but does not match
    expect(matching(sec, m('uio_A1_p2', 'uio_B2_p1'))).toEqual([0, 0, 1])
    expect(matching({ ...all, sec: ['outcomes', 'practice'] }, m('uio_A1_p1'))).toEqual([1, 1, 0])
    // the same total as the list's counts
    for (const [f, q] of [[sec, null], [sec, m('uio_A1_p2', 'uio_B2_p1')], [all, m('uio_A1_p2')]]) {
      const sum = matching(f, q).reduce((a, b) => a + b, 0)
      expect(sum).toBe(filterView(model, f, q, ps).counts.matching)
    }
    // no section ticked, or the sections not loaded: unchanged
    expect(matching(all, m('uio_A1_p2'))).toEqual([0, 1, 1])
    expect(nums(trend(model, sec, m('uio_A1_p2')).total)).toEqual(nums(trend(model, all, m('uio_A1_p2')).total))
    // by group too
    expect(byKey(trend(model, sec, null, 'inst', ps))).toEqual({
      ntnu: [[0, 0, 0], [1, 0, 0], [1, 1, 0]],
      uio: [[1, 1, 1], [2, 1, 1], [2, 2, 1]],
    })
  })

  it('groups by institution and by study type', () => {
    const q = m('uio_A1_p2')
    expect(byKey(trend(model, all, q, 'inst'))).toEqual({
      ntnu: [[0, 0, 0], [1, 0, 0], [1, 1, 0]],
      uio: [[1, 1, 0], [2, 1, 1], [2, 2, 1]],
    })
    expect(byKey(trend(model, all, q, 'st'))).toEqual({
      GLU: [[1, 1, 0], [2, 1, 1], [2, 2, 1]],
      LEKTOR: [[1, 1, 0], [1, 0, 0], [1, 1, 0]],
    })
  })

  it('applies the institution and study type filters', () => {
    expect(byKey(trend(model, { ...all, st: ['LEKTOR'] }, m('uio_A1_p2'), 'st'))).toEqual({
      LEKTOR: [[1, 1, 0], [1, 0, 0], [1, 1, 0]],
    })
    expect(nums(trend(model, { ...all, inst: ['ntnu'] }, null).total)).toEqual([
      [0, 0, 0],
      [1, 0, 0],
      [1, 1, 0],
    ])
    // a course filter (level): A1 only
    expect(nums(trend(model, { ...all, lvl: ['HN'] }, null).total).map((p) => p[0])).toEqual([1, 1, 1])
  })

  it(`folds groups past ${MAX_SERIES} into others, each course-year once`, () => {
    const n = MAX_SERIES + 2
    const cs = Array.from({ length: n }, (_, i) => ({ institution: `i${i}`, course_code: 'C' }))
    // institution i gets i + 1 course-years with a plan (2001..)
    const rows = cs.flatMap((c, i) => Array.from({ length: i + 1 }, (_, j) => cy(c.institution, 'C', 2001 + j, 'X', 'p')))
    const t = trend(buildModel({ courses: cs, courseYears: rows }), all, null, 'inst')
    expect(t.series).toHaveLength(MAX_SERIES)
    const others = t.series.at(-1)
    expect([others.key, others.other]).toEqual([OTHERS, true])
    // the three smallest (i0, i1, i2) in others: 3 course-years in 2001
    expect(others.points[0].n).toBe(3)
    expect(t.series.map((s) => s.key)).not.toContain('i0')
  })
})

describe('coverage', () => {
  it('counts course-years, those with a plan and the no-plan reasons per institution', () => {
    expect(coverage(model, all)).toEqual([
      { institution: 'ntnu', n: 2, withPlan: 1, matching: 0, reasons: [[null, 1]] },
      { institution: 'uio', n: 5, withPlan: 4, matching: 0, reasons: [['404', 1]] },
    ])
    expect(coverage(model, { ...all, y0: 2018 })[0].n).toBe(3)
  })

  it('counts the matching course-years per institution, summing to the trend total', () => {
    const q = m('uio_A1_p2', 'ntnu_N1_q1')
    const rows = coverage(model, all, q)
    expect(rows.map((r) => [r.institution, r.n, r.withPlan, r.matching])).toEqual([
      ['ntnu', 2, 1, 1],
      ['uio', 5, 4, 2], // A1 2021 and 2022 through p2; B2's p1 is another plan
    ])
    const tot = trend(model, all, q).total.reduce((a, p) => a + p.matching, 0)
    expect(rows.reduce((a, r) => a + r.matching, 0)).toBe(tot)
  })

  it('counts the Sections filter alone as a match test, and with the query', () => {
    const secs = new Map([
      ['uio_A1_p1', new Set(['practice'])],
      ['ntnu_N1_q1', new Set(['practice'])],
    ])
    const f = { ...all, sec: ['practice'] }
    const mt = (q) => coverage(model, f, q, secs).map((r) => r.matching)
    expect(mt(null)).toEqual([1, 2]) // A1 2020 and 2021 (p1); N1 2022
    expect(mt(m('uio_A1_p2', 'ntnu_N1_q1'))).toEqual([1, 0]) // A1's p2 lacks the section
    // until the sections load, the Sections filter waits
    expect(coverage(model, f, null, null).map((r) => r.matching)).toEqual([0, 0])
  })
})

describe('sectionCoverage', () => {
  // plan keys as model.js makes them (keys.js planKey)
  const pk = (institution, course_code, id) => planKey({ institution, course_code, plan_content_id: id })
  const has = new Map([
    [pk('uio', 'A1', 'p1'), new Set(['learning_outcomes', 'course_content'])],
    [pk('uio', 'A1', 'p2'), new Set(['learning_outcomes'])],
    [pk('uio', 'B2', 'p1'), new Set(['reading_list'])],
    // ntnu's q1 has no sections
  ])
  const counts = (r) => [r.plans, Object.fromEntries(r.has)]
  it('counts each plan version of the course-years in the filter once, per institution', () => {
    const { rows, total } = sectionCoverage(model, all, has)
    expect(counts(rows.get('uio'))).toEqual([3, { learning_outcomes: 2, course_content: 1, reading_list: 1 }])
    expect(counts(rows.get('ntnu'))).toEqual([1, {}])
    expect(counts(total)).toEqual([4, { learning_outcomes: 2, course_content: 1, reading_list: 1 }])
  })
  it('follows the years and study types of the filter', () => {
    expect(counts(sectionCoverage(model, { ...all, y0: 2022, y1: 2022 }, has).rows.get('uio'))).toEqual([
      2,
      { learning_outcomes: 1, reading_list: 1 },
    ])
    const { rows } = sectionCoverage(model, { ...all, st: ['LEKTOR'] }, has)
    expect([...rows.keys()]).toEqual(['uio'])
    expect(rows.get('uio').plans).toBe(2) // A1's p1 (2020) and B2's p1
  })
})
