// The data in shards (README "Data Contract", "Shards"): they are split by
// study type and a shard is loaded when its type is ticked. A course is whole
// in every shard of its study types, so the first copy loaded is kept and
// later ones are skipped.

import { courseKey } from './keys.js'

/** The data folder, relative to the page. */
export const DATA_DIR = 'data/'

/** The shards of the ticked study types, each {code, dir} (dir relative to
 *  the data folder, with a trailing slash). */
export function shardsFor(meta, st) {
  const on = new Set(st)
  return meta.shards.filter((s) => on.has(s.code)).map((s) => ({ code: s.code, dir: `${s.dir}/` }))
}

/** Shard data past which a selection asks first, and again at each further
 *  step of this size beyond the level last accepted (user 2026-11-28: a
 *  generic group is ~45 MB of shards and ~600 MB of tab memory). */
export const WARN_BYTES = 30e6
/** Tab memory per byte of shard data, roughly (the worker's heap and the
 *  page's model: ~600 MB for ~45 MB of shards; every shard, 152.5 MB, in
 *  Chromium 2026-11-29: 2.6 GB, worker 1.26 GB of heap, page 0.4). */
export const MEMORY_FACTOR = 16
/** The same once a search in the sections has read their text (every
 *  shard: 3.8 GB, the worker 2.28 GB of heap; 2026-11-29). */
export const SECTIONS_MEMORY_FACTOR = 24

/**
 * Which shards of the ticked study types to load now and which to hold for
 * confirmation: all new ones are held when the shards loaded plus these
 * reach a further `WARN_BYTES` step than `accepted` (the bytes last
 * accepted, 0 at first).
 * @param {object} meta
 * @param {string[]} st the ticked study types
 * @param {string[]} loaded codes of the shards loaded
 * @param {number} accepted
 * @returns {{load: {code, dir}[], hold: {code, dir}[], bytes: number, more: number}}
 *   bytes: all the selection would hold; more: those of the new shards
 */
export function planLoad(meta, st, loaded, accepted = 0) {
  const fresh = shardsFor(meta, st).filter((x) => !loaded.includes(x.code))
  const size = new Map(meta.shards.map((x) => [x.code, x.bytes ?? 0]))
  const sum = (codes) => codes.reduce((a, c) => a + (size.get(c) ?? 0), 0)
  const more = sum(fresh.map((x) => x.code))
  const bytes = sum(loaded) + more
  const step = (b) => Math.floor(b / WARN_BYTES)
  const warn = fresh.length > 0 && step(bytes) > step(accepted)
  return { load: warn ? [] : fresh, hold: warn ? fresh : [], bytes, more }
}

/** Every shard's study type. */
export const allTypes = (meta) => meta.shards.map((x) => x.code)

/** The study types of five-year teacher education: the preset in the
 *  study type filter and on arrival, and what an example searches while
 *  nothing is ticked. */
export const teTypes = (meta) => meta.study_types.filter((t) => t.te_frame && t.courses).map((t) => t.code)

/** The size in bytes of the shards of some study types. */
export const bytesOf = (meta, st) => meta.shards.reduce((a, x) => a + (st.includes(x.code) ? (x.bytes ?? 0) : 0), 0)

/** A study type drawn at random, each in proportion to its plan versions
 *  (the random course of a first visit). `u` in [0, 1). */
export function randomType(meta, u = Math.random()) {
  let k = u * meta.shards.reduce((a, x) => a + x.plans, 0)
  return meta.shards.find((x) => (k -= x.plans) < 0).code
}

const programmeKey = (p) => `${p.institution}|${p.programme_code}`

/**
 * The tables loaded so far plus those of one or more shards (in one pass, so
 * that loading every shard is not quadratic), without the courses (and their
 * course-years) or programmes already loaded: a course keeps the copy of the
 * first shard that has it.
 * @param {{courses, courseYears, programmes}} acc
 * @param {...{courses, courseYears, programmes}} shards
 */
export function mergeShard(acc, ...shards) {
  const seen = new Set(acc.courses.map(courseKey))
  const progs = new Set(acc.programmes.map(programmeKey))
  const out = { courses: acc.courses.slice(), courseYears: acc.courseYears.slice(), programmes: acc.programmes.slice() }
  for (const sh of shards) {
    const fresh = new Set()
    for (const c of sh.courses) {
      const k = courseKey(c)
      if (seen.has(k)) continue
      seen.add(k)
      fresh.add(k)
      out.courses.push(c)
    }
    for (const r of sh.courseYears) if (fresh.has(courseKey(r))) out.courseYears.push(r)
    for (const p of sh.programmes) {
      const k = programmeKey(p)
      if (progs.has(k)) continue
      progs.add(k)
      out.programmes.push(p)
    }
  }
  return out
}
