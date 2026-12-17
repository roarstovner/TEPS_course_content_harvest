<script>
  // About the data (2026-12-11; the page of the bare URL until 2026-12-14,
  // when the front page took that place and its search box). The facts of the
  // data as a whole, not of a selection, all from meta.json: what they hold
  // and their version, the coverage by year, the institutions harvested with
  // how their plan years are found, those not harvested, what the no-plan
  // reasons mean, and links. Coverage per selection stays in the browser
  // (Institutions, Trend).
  import { uncoveredInstitutions } from '../data/filters.js'
  import { allTypes, bytesOf } from '../data/shards.js'
  import { encodeState } from '../data/url.js'
  import { href } from './markdown.js'
  import { mb, num, pct } from './format.js'
  import { REASONS, local, reasonLabel, reasonNote, t } from './i18n.js'

  let { meta, s = $bindable(), onhelp } = $props()

  // a link to a page of this app: the URL, and in-app navigation on a plain click
  const url = (x) => {
    const qs = encodeState(x)
    return qs ? `?${qs}` : location.pathname
  }
  const go = (v) => (e) => {
    if (e.ctrlKey || e.metaKey || e.shiftKey || e.button) return
    e.preventDefault()
    s.view = v
  }

  // coverage of the whole data: the course-years from the first year with a
  // plan, as the list counts them on arrival
  const years = $derived(meta.coverage)
  const total = $derived(years.reduce((a, p) => ({ n: a.n + p.course_years, w: a.w + p.with_plan }), { n: 0, w: 0 }))
  // course-years without a plan by reason; a combined reason counts under each part
  const reasonCounts = $derived.by(() => {
    const m = new Map()
    for (const r of meta.no_plan_reasons) for (const c of r.reason?.split(' + ') ?? [null]) m.set(c, (m.get(c) ?? 0) + r.course_years)
    return m
  })
  const reasons = $derived(
    [...Object.keys(REASONS), null].sort((a, b) => (reasonCounts.get(b) ?? 0) - (reasonCounts.get(a) ?? 0)),
  )

  // the institutions by how their plan years are found (plan_year_basis)
  const BASIS = { url: ['cov.url', 'ab.urlNote'], current: ['cov.current', 'ab.currentNote'] }
  const bases = $derived.by(() => {
    const by = new Map()
    for (const i of meta.institutions) (by.get(i.plan_year_basis) ?? by.set(i.plan_year_basis, []).get(i.plan_year_basis)).push(i)
    return [...by].sort(([a], [b]) => (a in BASIS ? 0 : 1) - (b in BASIS ? 0 : 1))
  })
  // institutions not harvested with DBH courses of this data's study types
  const missing = $derived(uncoveredInstitutions(meta.uncovered, meta.study_types.filter((x) => x.courses)))
  const y = $derived(meta.uncovered?.year)

  const DOCS = [
    ['ab.files', '../../docs/data-files.md'],
    ['ab.notes', '../../data/data_notes.md'],
    ['ab.methods', '../../methods.md'],
  ]
</script>

<article class="about">
  <h2>{t('h.about')}</h2>
  <p class="lead">{t('ab.intro')}</p>

  <h3>{t('ab.data')}</h3>
  <p>
    {t('ab.holds', { c: num(meta.counts.courses), p: num(meta.counts.plans), i: num(meta.institutions.length), s: num(meta.study_types.filter((x) => x.courses).length) })}
    {t('ab.allLoad', { mb: mb(bytesOf(meta, allTypes(meta))) })}
  </p>
  <p>
    {t('ab.version')} <code>{meta.version}</code>{#if meta.built_at}, {t('ab.built', { b: meta.built_at.slice(0, 16).replace('T', ' ') })}{/if}.
    {t('ab.cite')}
  </p>

  <h3>{t('cov.title')}</h3>
  <p>
    {t('ab.covLine', { w: num(total.w), n: num(total.n), a: years[0].year, b: years.at(-1).year, p: pct(total.w, total.n) })}
    {t('ab.covDef')}
    {#if total.n < meta.counts.course_years}{t('ab.covFrom', { a: years[0].year })}{/if}
  </p>
  <table class="progs byyear">
    <caption class="note">{t('ab.byYear')}</caption>
    <thead>
      <tr><th scope="row">{t('t.year')}</th>{#each years as p (p.year)}<th class="num" scope="col">{p.year}</th>{/each}</tr>
    </thead>
    <tbody>
      <tr class="bars" aria-hidden="true">
        <td></td>{#each years as p (p.year)}<td><span><i style:height="{p.course_years ? (100 * p.with_plan) / p.course_years : 0}%"></i></span></td>{/each}
      </tr>
      <tr><th scope="row">{t('cov.title')}</th>{#each years as p (p.year)}<td class="num">{pct(p.with_plan, p.course_years)}</td>{/each}</tr>
      <tr><th scope="row">{t('cov.withPlan')}</th>{#each years as p (p.year)}<td class="num">{num(p.with_plan)}</td>{/each}</tr>
      <tr><th scope="row">{t('cov.cy')}</th>{#each years as p (p.year)}<td class="num">{num(p.course_years)}</td>{/each}</tr>
    </tbody>
  </table>
  <p class="note">
    {t('ab.covSel')}
    <a href={url({ ...s, view: 'institutions' })} onclick={go('institutions')}>{t('ab.covInst')}</a>,
    <a href={url({ ...s, view: 'trend' })} onclick={go('trend')}>{t('ab.covYear')}</a>.
  </p>

  <h3>{t('ab.insts')}</h3>
  <p>{t('ab.harvested', { n: meta.institutions.length })}</p>
  <table class="progs">
    <thead><tr><th>{t('cov.planYears')}</th><th>{t('ab.means')}</th><th>{t('ab.insts')}</th></tr></thead>
    <tbody>
      {#each bases as [b, insts] (b)}
        <tr>
          <th scope="row" title={b}>{BASIS[b] ? t(BASIS[b][0]) : b} <span class="note">({insts.length})</span></th>
          <td class="means">{BASIS[b] ? t(BASIS[b][1]) : ''}</td>
          <td class="insts">{insts.map((i) => `${i.institution_name} (${i.code.toUpperCase()})`).join(', ')}</td>
        </tr>
      {/each}
    </tbody>
  </table>

  <h4>{t('ab.notHarvested')}</h4>
  {#if missing.current.length}
    <p>{t('ab.uncIntro', { y })}</p>
    <table class="progs">
      <thead><tr><th>{t('cov.inst')}</th><th>{t('ab.uncTypes', { y })}</th></tr></thead>
      <tbody>
        {#each missing.current as i (i.code)}
          <tr>
            <td>{i.name}</td>
            <td class="insts">{#each i.types as [x, n], k (x.code)}{k ? ' · ' : ''}<span title={x.code}>{local(x, 'name')}</span> <span class="note">{num(n)}</span>{/each}</td>
          </tr>
        {/each}
      </tbody>
    </table>
  {:else}
    <p>{t('ab.uncNone', { y })}</p>
  {/if}
  {#if missing.former.length}
    <details class="former">
      <summary>{t('st.uncFormer', { n: missing.former.length, y })}</summary>
      <p class="note">{missing.former.map((i) => t('ab.uncFormerInst', { name: i.name, last: i.last })).join(', ')}</p>
    </details>
  {/if}
  <p class="note">{t('ab.uncTree')}</p>

  <h3>{t('ab.reasons')}</h3>
  <p>{t('ab.reasonsIntro')}</p>
  <table class="progs">
    <thead>
      <tr>
        <th>{t('ab.reason')}</th>
        <th>{t('ab.means')}</th>
        <th>{t('ab.code')}</th>
        <th class="num">{t('cov.cy')}</th>
      </tr>
    </thead>
    <tbody>
      {#each reasons as c (c)}
        <tr>
          <th scope="row">{reasonLabel(c)}</th>
          <td class="means">{reasonNote(c)}</td>
          <td>{#if c != null}<code>{c}</code>{/if}</td>
          <td class="num">{num(reasonCounts.get(c) ?? 0)}</td>
        </tr>
      {/each}
    </tbody>
  </table>
  <p class="note">
    {t('ab.reasonsBoth')} {t('ab.reasonsCounts', { a: years[0].year, b: years.at(-1).year })}
  </p>

  <h3>{t('ab.more')}</h3>
  <ul class="aboutlinks">
    <li>
      <a href={url({ ...s, view: 'help' })} onclick={(e) => !(e.ctrlKey || e.metaKey || e.shiftKey || e.button) && (e.preventDefault(), onhelp())}>{t('key.guide')}</a>
      <span class="note">{t('ab.guideNote')}</span>
    </li>
    {#each DOCS as [k, path] (k)}
      <li>
        <a href={href(path)} target="_blank" rel="noopener">{t(k)} ↗<span class="sr"> {t('cv.newTab')}</span></a>
        {#if t('ab.inEnglish')}<span class="note">{t('ab.inEnglish')}</span>{/if}
      </li>
    {/each}
  </ul>
</article>
