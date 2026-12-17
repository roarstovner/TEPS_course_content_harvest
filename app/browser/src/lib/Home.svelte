<script>
  // The front page, the page of the bare URL (2026-12-14): a band in deep
  // heather with the question, the search box, example searches and a random
  // course, the data in one line with the coverage by year as a small strip;
  // below it the views of Search, a line each. The band and the search box
  // render at once; the facts take their reserved space when the data are in.
  // Its links are real links carrying the current state.
  import { untrack } from 'svelte'
  import SearchBox from './SearchBox.svelte'
  import { applyExample, encodeState } from '../data/url.js'
  import { teTypes } from '../data/shards.js'
  import { num, pct } from './format.js'
  import { t } from './i18n.js'

  let { meta, s = $bindable(), input = $bindable(), onrandom } = $props()

  // searches a teacher-education reader might try: assessment, digital
  // competence, inclusion, reading, Sami, research-based teaching, one in a
  // section and one with a wildcard (each with hits, checked 2026-12-14)
  const EXAMPLES = [
    '"vurdering for læring"',
    '"digital kompetanse"',
    'inkludering OR "tilpasset opplæring"',
    'leseopplæring',
    'samisk OR urfolk',
    'forskningsbasert*',
    'outcomes:dybdelæring',
    'flerspråklig*',
  ]
  const VIEWS = ['trend', 'institutions', 'compare', 'screen', 'terms']

  const url = (x) => {
    const qs = encodeState(x)
    return qs ? `?${qs}` : location.pathname
  }
  // an example as the guide's links run it: its query, the other filters
  // kept; in five-year teacher education while no study type is ticked
  const example = (q) => applyExample({ ...s }, `?${new URLSearchParams({ q })}`, meta ? teTypes(meta) : [])
  // a plain click navigates in the app; a modified one opens a new tab
  const go = (next) => (e) => {
    if (e.ctrlKey || e.metaKey || e.shiftKey || e.button) return
    e.preventDefault()
    Object.assign(s, next)
  }

  let text = $state(untrack(() => s.q))
  function search(e) {
    e.preventDefault()
    s.q = text
    s.view = 'list'
  }
  const version = $derived(meta?.version.match(/\d{4}-\d{2}-\d{2}/)?.[0] ?? meta?.version)
  // coverage as About the data counts it: the course-years from the first
  // year with a plan
  const years = $derived(meta?.coverage)
  const total = $derived(years?.reduce((a, p) => ({ n: a.n + p.course_years, w: a.w + p.with_plan }), { n: 0, w: 0 }))
  const share = (p) => (p.course_years ? p.with_plan / p.course_years : 0)
</script>

<article class="home">
  <div class="band">
    <div class="bandin">
      <div class="bandmain">
        <h2>{t('home.title')}</h2>
        <p class="lead">{t('home.lead')}</p>
        <form class="homesearch" role="search" onsubmit={search}>
          <SearchBox bind:value={text} bind:input placeholder={t('home.placeholder')} />
          <button type="submit" class="dlbutton primary">{t('h.search')}</button>
          <a href={url({ ...s, view: 'list' })} onclick={go({ view: 'list' })}>{t('ab.browse')}</a>
        </form>
        <ul class="examples" aria-label={t('home.try')}>
          {#each EXAMPLES as q (q)}<li><a class="pill" href={url(example(q))} onclick={go(example(q))}>{q}</a></li>{/each}
          <li><button type="button" class="pill random" title={t('home.randomTitle')} disabled={!meta} onclick={onrandom}>{t('home.random')}</button></li>
        </ul>
      </div>

      <!-- the data in a sentence, and the coverage by year; space kept while they load -->
      <div class="bandfacts">
        <p class="facts">
          {#if meta}
            {t('home.facts', { c: num(meta.counts.courses), p: num(meta.counts.plans), i: num(meta.institutions.length) })}
            {t('home.cov', { p: pct(total.w, total.n), a: years[0].year, b: years.at(-1).year })}
          {/if}
        </p>
        <figure class="yearcov">
          <figcaption>{t('home.byYear')}</figcaption>
          <div class="cells" role="img" aria-label={years ? t('home.byYearSr', { a: years[0].year, pa: pct(years[0].with_plan, years[0].course_years), b: years.at(-1).year, pb: pct(years.at(-1).with_plan, years.at(-1).course_years) }) : t('app.loading')}>
            {#each years ?? [] as p (p.year)}
              <span title={t('home.yearTitle', { y: p.year, p: pct(p.with_plan, p.course_years), w: num(p.with_plan), n: num(p.course_years) })}><i style:height="{100 * share(p)}%"></i></span>
            {/each}
          </div>
          <div class="ends" aria-hidden="true">{#if years}<span>{years[0].year}</span><span>{years.at(-1).year}</span>{/if}</div>
        </figure>
        <p class="note">
          <a href={url({ ...s, view: 'about' })} onclick={go({ view: 'about' })}>{t('home.more')}</a>
          {#if meta}<span title={t('h.versionTitle', { v: meta.version, b: meta.built_at?.slice(0, 16).replace('T', ' ') ?? '' })}>{t('h.version', { v: version })}</span>{/if}
        </p>
      </div>
    </div>
  </div>

  <div class="homebody">
    <h3>{t('home.views')}</h3>
    <dl class="homeviews">
      {#each VIEWS as v (v)}
        <dt><a href={url({ ...s, view: v })} onclick={go({ view: v })}>{t(`view.${v}`)}</a></dt>
        <dd>{t(`home.${v}`)}</dd>
      {/each}
    </dl>
    <p class="note">
      {t('home.about')} <a href={url({ ...s, view: 'about' })} onclick={go({ view: 'about' })}>{t('h.about')}</a>.
      {t('home.help')} <a href={url({ ...s, view: 'help' })} onclick={go({ view: 'help' })}>{t('h.help')}</a>.
    </p>
  </div>
</article>
