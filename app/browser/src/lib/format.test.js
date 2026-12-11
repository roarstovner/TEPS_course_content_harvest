import { expect, it } from 'vitest'
import { mb, pct, segments, segmentsIn, soft, yearSpan, years } from './format.js'

it('splits a text into plain and marked pieces', () => {
  const marks = [
    { start: 0, end: 2, terms: [1] },
    { start: 4, end: 5, terms: [0, 2] },
  ]
  expect(segments('abcdef', marks)).toEqual([
    { text: 'ab', term: 1 },
    { text: 'cd', term: -1 },
    { text: 'e', term: 0 },
    { text: 'f', term: -1 },
  ])
  expect(segments('abc', [])).toEqual([{ text: 'abc', term: -1 }])
})

it('formats shares', () => {
  expect(pct(1, 3)).toBe('33.3%')
  expect(pct(1, 0)).toBe('–')
})

it('clips marks to a range of the text', () => {
  const marks = [
    { start: 1, end: 4, terms: [0] },
    { start: 6, end: 7, terms: [1] },
  ]
  expect(segmentsIn('abcdefgh', 2, 7, marks)).toEqual([
    { text: 'cd', term: 0 },
    { text: 'ef', term: -1 },
    { text: 'g', term: 1 },
  ])
})

it('writes a size in MB, from 1 GB on in GB', () => {
  expect(mb(19265907)).toBe('19.3 MB')
  expect(mb(152.5e6 * 16)).toBe('2.4 GB')
})

it('collapses a span of one year and marks where a long compound may break', () => {
  expect(yearSpan(2018, 2018)).toBe('2018')
  expect(years({ year_from: 2018, year_to: 2020 })).toBe('2018–2020')
  expect(soft('Grunnskolelærerutdanning 1-7 trinn')).toBe('Grunnskolelærer­utdanning 1-7 trinn')
  expect(soft('Lærerutdanning')).toBe('Lærer­utdanning')
  expect(soft('Law')).toBe('Law')
})
