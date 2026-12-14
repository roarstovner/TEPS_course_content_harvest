<script>
  // About the data: the page of the bare URL (2026-12-11). The facts of the
  // data set as a whole, not of a selection: what it holds and its version,
  // the overall coverage (by year where the whole data are loaded, that is
  // the teacher-ed frame), the institutions harvested with how their plan
  // years are found, those not harvested, what the no-plan reasons mean, and
  // links. Coverage per selection stays in the browser (Institutions, Trend).
  import { untrack } from 'svelte'
  import { fetchMeta } from '../data/load.js'
  import { DATASETS } from '../data/shards.js'
  import { DATA, defaultState, encodeState } from '../data/url.js'
  import { coverage, trend } from '../data/trend.js'
  import { href } from './markdown.js'
  import { mb, num, pct } from './format.js'
  import { REASONS, local, reasonLabel, reasonNote, t } from './i18n.js'

  let { meta, model, datasets = [], s = $bindable(), input = $bindable(), onhelp } = $props()

  // the other data set's meta, for its size (when this site has both)
  let others = $state.raw({})
  const asked = new Set()
  $effect(() => {
    for (const d of datasets) {
      if (d === s.data || asked.has(d)) continue
      asked.add(d)
      fetchMeta(new URL(DATASETS[d], document.baseURI).href).then((m) => (others = { ...others, [d]: m }), () => {})
    }
  })
  const metaOf = (d) => (d === s.data ? meta : others[d])
  const sizes = (m) => [m.counts.courses, m.counts.plans, m.institutions.length, m.study_types.filter((x) => x.courses).length]
  const bytes = (m) => (m?.shards ?? []).reduce((a, x) => a + (x.bytes ?? 0), 0)
  // a link to a page of this app: the URL, and in-app navigation on a plain click
  const url = (x) => {
    const qs = encodeState(x)
    return qs ? `?${qs}` : location.pathname
  }
  const aboutOf = (d) => url({ ...defaultState(), data: d, st: d === 'all' ? null : [], view: 'about' })
  const go = (v) => (e) => {
    if (e.ctrlKey || e.metaKey || e.shiftKey || e.button) return
    e.preventDefault()
    s.view = v
  }

  let text = $state(untrack(() => s.q))
  function search(e) {
    e.preventDefault()
    s.q = text
    s.view = 'list'
  }

  // coverage of the whole data: the course-years from the first year with a
  // plan, as the list counts them on arrival (unsharded data only)
  const f = defaultState()
  const whole = $derived(!meta.shards && model?.courses.length ? model : null)
  const years = $derived(whole ? trend(whole, f, null).total : null)
  const total = $derived(years?.reduce((a, p) => ({ n: a.n + p.n, w: a.w + p.withPlan }), { n: 0, w: 0 }))
  // course-years without a plan by reason; a combined reason counts under each part
  const reasonCounts = $derived.by(() => {
    if (!whole) return null
    const m = new Map()
    for (const r of coverage(whole, f)) for (const [code, n] of r.reasons) for (const c of code?.split(' + ') ?? [null]) m.set(c, (m.get(c) ?? 0) + n)
    return m
  })
  const reasons = $derived(
    [...Object.keys(REASONS), null].sort((a, b) => (reasonCounts ? (reasonCounts.get(b) ?? 0) - (reasonCounts.get(a) ?? 0) : 0)),
  )

  // the institutions by how their plan years are found (plan_year_basis)
  const BASIS = { url: ['cov.url', 'ab.urlNote'], current: ['cov.current', 'ab.currentNote'] }
  const bases = $derived.by(() => {
    const by = new Map()
    for (const i of meta.institutions) (by.get(i.plan_year_basis) ?? by.set(i.plan_year_basis, []).get(i.plan_year_basis)).push(i)
    return [...by].sort(([a], [b]) => (a in BASIS ? 0 : 1) - (b in BASIS ? 0 : 1))
  })
  // institutions not harvested with DBH courses of this data's study types:
  // those with courses in the current year, by their courses per type; the
  // former ones by name and last year
  const typeOf = $derived(new Map(meta.study_types.filter((x) => x.courses).map((x) => [x.code, x])))
  const missing = $derived.by(() => {
    const by = new Map()
    for (const r of meta.uncovered?.by_type ?? []) {
      if (!typeOf.has(r.study_type)) continue
      let i = by.get(r.institution_code)
      if (!i) by.set(r.institution_code, (i = { code: r.institution_code, name: r.institution_name, types: [], n: 0, last: 0 }))
      if (r.courses_current > 0) {
        i.types.push([typeOf.get(r.study_type), r.courses_current])
        i.n += r.courses_current
      }
      i.last = Math.max(i.last, r.year_last ?? 0)
    }
    const all = [...by.values()]
    for (const i of all) i.types.sort((a, b) => b[1] - a[1])
    return {
      current: all.filter((i) => i.n).sort((a, b) => b.n - a.n),
      former: all.filter((i) => !i.n).sort((a, b) => b.last - a.last || a.name.localeCompare(b.name)),
    }
  })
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
  <form class="aboutsearch" role="search" onsubmit={search}>
    <input bind:this={input} bind:value={text} type="search" placeholder={t('h.placeholder')} aria-label={t('h.search')} spellcheck="false" autocomplete="off" />
    <button type="submit" class="dlbutton primary">{t('h.search')}</button>
    <a href={url({ ...s, view: 'list' })} onclick={go('list')}>{t('ab.browse')}</a>
  </form>

  <h3>{t('ab.data')}</h3>
  <table class="progs">
    <thead>
      <tr>
        <th></th>
        <th class="num">{t('ab.courses')}</th>
        <th class="num">{t('ab.plans')}</th>
        <th class="num">{t('ab.insts')}</th>
        <th class="num">{t('ab.types')}</th>
        <th>{t('ab.holds')}</th>
      </tr>
    </thead>
    <tbody>
      {#each DATA.filter((d) => datasets.includes(d)) as d (d)}
        {@const m = metaOf(d)}
        <tr aria-current={d === s.data ? 'true' : undefined}>
          <th scope="row">
            {#if d === s.data}{t(`f.data_${d}`)} <span class="note">{t('ab.shown')}</span>
            {:else}<a href={aboutOf(d)} title={t('ab.switch')}>{t(`f.data_${d}`)}</a>{/if}
          </th>
          {#each m ? sizes(m) : [null, null, null, null] as n, k (k)}<td class="num">{n == null ? '…' : num(n)}</td>{/each}
          <td>{t(`f.data_${d}_title`)}</td>
        </tr>
      {/each}
    </tbody>
  </table>
  {#if datasets.includes('all') && metaOf('all')}
    <p class="note">{t('ab.allLoad', { mb: mb(bytes(metaOf('all'))) })}</p>
  {/if}
  <p>
    {t('ab.version')} <code>{meta.version}</code>{#if meta.built_at}, {t('ab.built', { b: meta.built_at.slice(0, 16).replace('T', ' ') })}{/if}.
    {t('ab.cite')}
  </p>

  <h3>{t('cov.title')}</h3>
  {#if years}
    <p>
      {t('ab.covLine', { w: num(total.w), n: num(total.n), a: years[0].year, b: years.at(-1).year, p: pct(total.w, total.n) })}
      {t('ab.covDef')}
      {#if whole.yearMin < whole.yearFrom}{t('ab.covFrom', { a: whole.yearFrom })}{/if}
    </p>
    <table class="progs byyear">
      <caption class="note">{t('ab.byYear')}</caption>
      <thead>
        <tr><th scope="row">{t('t.year')}</th>{#each years as p (p.year)}<th class="num" scope="col">{p.year}</th>{/each}</tr>
      </thead>
      <tbody>
        <tr class="bars" aria-hidden="true">
          <td></td>{#each years as p (p.year)}<td><span><i style:height="{p.n ? (100 * p.withPlan) / p.n : 0}%"></i></span></td>{/each}
        </tr>
        <tr><th scope="row">{t('cov.title')}</th>{#each years as p (p.year)}<td class="num">{pct(p.withPlan, p.n)}</td>{/each}</tr>
        <tr><th scope="row">{t('cov.withPlan')}</th>{#each years as p (p.year)}<td class="num">{num(p.withPlan)}</td>{/each}</tr>
        <tr><th scope="row">{t('cov.cy')}</th>{#each years as p (p.year)}<td class="num">{num(p.n)}</td>{/each}</tr>
      </tbody>
    </table>
    <p class="note">
      {t('ab.covSel')}
      <a href={url({ ...s, view: 'institutions' })} onclick={go('institutions')}>{t('ab.covInst')}</a>,
      <a href={url({ ...s, view: 'trend' })} onclick={go('trend')}>{t('ab.covYear')}</a>.
    </p>
  {:else if meta.shards}
    <p>
      {t('ab.covLineAll', { w: num(meta.counts.course_years_with_plan), n: num(meta.counts.course_years), p: pct(meta.counts.course_years_with_plan, meta.counts.course_years) })}
      {t('ab.covDef')}
    </p>
    <p class="note">{t('ab.covShards')}</p>
  {:else}
    <p class="note">{t('app.loading')}</p>
  {/if}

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
        {#if reasonCounts}<th class="num">{t('cov.cy')}</th>{/if}
      </tr>
    </thead>
    <tbody>
      {#each reasons as c (c)}
        <tr>
          <th scope="row">{reasonLabel(c)}</th>
          <td class="means">{reasonNote(c)}</td>
          <td>{#if c != null}<code>{c}</code>{/if}</td>
          {#if reasonCounts}<td class="num">{num(reasonCounts.get(c) ?? 0)}</td>{/if}
        </tr>
      {/each}
    </tbody>
  </table>
  <p class="note">
    {t('ab.reasonsBoth')}{#if years}{' '}{t('ab.reasonsCounts', { a: years[0].year, b: years.at(-1).year })}{/if}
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
