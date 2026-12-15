<script>
  // The app's name (a link to the front page), the pages (Front page | Search
  // | About the data | Help, real links with aria-current; 2026-12-14), the
  // language and the colour theme; below, on the views of Search only, the
  // search box, the search options (scope of AND, the section searched;
  // folded), Download, the word forms, the counts line and, on request, where
  // in the plans the matches are.
  import MatchPlaces from './MatchPlaces.svelte'
  import ThemeSwitch from './ThemeSwitch.svelte'
  import WordForms from './WordForms.svelte'
  import { mb, num, pct } from './format.js'
  import { local, other, t, tParts } from './i18n.js'
  import { PAGES, encodeState } from '../data/url.js'
  import { hasPlaces, parseQuery } from '../search/index.js'

  let {
    state: st = $bindable(), // the app state (`st`: `state` would hide the rune $state)
    input = $bindable(),
    parsed,
    result,
    rows, // the courses found (model.js filterView)
    worker,
    searching,
    counts,
    nothing, // sharded data, no study type loaded
    latest,
    queryOn,
    waiting,
    progress,
    plansReady,
    sectionsLoaded,
    sectionsLoading,
    sections, // meta.sections: {code, query, label_en, label_no}
    error,
    ondownload,
    dlWait, // why Download is disabled (an i18n key), or null
    searchView, // the view of Search used last (the Search link returns to it)
    ongo, // a plain click on a page link: (view) => void
    onlang,
  } = $props()

  const SCOPES = ['plan', 'section', 'paragraph', 'sentence', 'words']
  const FILES = ['courses', 'course_years', 'programmes', 'plans', 'sections']
  const loading = $derived(FILES.filter((f) => progress[f] && progress[f].loaded < progress[f].total))
  const err = $derived(parsed.error)

  const page = $derived(PAGES.includes(st.view))
  // the pages: [id, view, label, title]; Search is current on any of its views
  const NAV = $derived([
    ['home', 'home', 'nav.home', 'nav.homeTitle'],
    ['search', searchView, 'nav.search', 'nav.searchTitle'],
    ['about', 'about', 'h.about', 'h.aboutTitle'],
    ['help', 'help', 'h.help', 'h.helpTitle'],
  ])
  const current = $derived(page ? st.view : 'search')
  const href = (view) => {
    const qs = encodeState({ ...st, view })
    return qs ? `?${qs}` : location.pathname
  }
  // a plain click navigates in the app; a modified one opens a new tab
  function go(e, view) {
    if (e.ctrlKey || e.metaKey || e.shiftKey || e.button) return
    e.preventDefault()
    ongo(view)
  }

  // the search options, folded; the button says what is set when it is not the default
  let optsOpen = $state(false)
  const inSec = $derived(st.in === 'content_outcomes' ? t('h.inBoth') : local(sections.find((x) => x.code === st.in) ?? {}, 'label')?.toLowerCase())
  const optsOn = $derived(
    [
      st.scope === 'words' ? t('h.optWords', { n: st.n }) : st.scope !== 'plan' ? t('h.optSame', { s: t(`scope.${st.scope}`) }) : null,
      inSec ? `${t('h.in')} ${inSec}` : null,
    ].filter(Boolean),
  )

  // where the matches are: for a search of the full plan, on request (it reads
  // the sections' text); the result's own query, so that it fits the counts
  let placesOpen = $state(false)
  const places = $derived(queryOn && !!result && !!rows?.length && hasPlaces(parseQuery(result.q)))
  let optsBtn = $state()
  // search content and outcomes only: the panel goes, the focus to the button that now says so
  function searchBoth() {
    st.in = 'content_outcomes'
    optsBtn.focus()
  }

  function toggleForm(key, form, on) {
    const cur = new Set(st.excl[key] ?? [])
    if (on) cur.delete(form)
    else cur.add(form)
    st.excl = { ...st.excl, [key]: [...cur] }
  }
</script>

<!-- a failed load: the page again, which takes the files already loaded
     from the browser's cache and fetches only the rest (2026-12-11) -->
<!-- a string with its `bold` parameters in <strong> (i18n.js tParts) -->
{#snippet parts(key, params, bold)}{#each tParts(key, params, bold) as [x, b], i (i)}{#if b}<strong>{x}</strong>{:else}{x}{/if}{/each}{/snippet}
{#snippet retry()}<button type="button" class="dlbutton retry" title={t('c.retryTitle')} onclick={() => location.reload()}>{t('c.retry')}</button>{/snippet}

<header class="header">
  <div class="masthead">
    <h1><a href={href('home')} onclick={(e) => go(e, 'home')} title={t('nav.homeTitle')}>{t('app.title')}</a></h1>
    <nav class="pagenav" aria-label={t('nav.label')}>
      {#each NAV as [id, view, label, title] (id)}
        <a href={href(view)} onclick={(e) => go(e, view)} aria-current={current === id ? 'page' : undefined} {title}>{t(label)}</a>
      {/each}
    </nav>
    <span class="headlinks">
      <button type="button" class="dlbutton langbtn" id="lang-toggle" onclick={onlang} lang={t('h.lang') === 'Norsk' ? 'nb' : 'en'} title={t('h.langTitle')} aria-label={t('h.langTitle')}>{t('h.lang')}</button>
      <ThemeSwitch />
    </span>
  </div>

  {#if page}
    {#if error}<p class="fail" role="alert" title={error}>{t('c.failed')} {@render retry()}</p>{/if}
  {:else}
    <div class="searchrow">
      <input
        bind:this={input}
        bind:value={st.q}
        type="search"
        placeholder={t('h.placeholder')}
        aria-label={t('h.search')}
        aria-invalid={!!err}
        aria-describedby={err ? 'qerror' : undefined}
        spellcheck="false"
        autocomplete="off"
      />
      <button
        bind:this={optsBtn}
        type="button"
        class="dlbutton optsbtn"
        class:on={optsOn.length}
        aria-expanded={optsOpen}
        aria-controls="searchopts"
        title={t('h.optionsTitle')}
        onclick={() => (optsOpen = !optsOpen)}>{optsOn.length ? t('h.optionsOn', { o: optsOn.join(', ') }) : t('h.options')}</button
      >
      <button type="button" class="dlbutton primary" onclick={ondownload} disabled={!ondownload} title={t(dlWait ?? 'h.downloadTitle')}>{t('h.download')}</button>
    </div>
    <div class="searchopts" id="searchopts" hidden={!optsOpen}>
      <label>
        {t('h.scope')}
        <select bind:value={st.scope} aria-label={t('h.scopeAria')}>
          {#each SCOPES as v (v)}<option value={v}>{t(`scope.${v}`)}</option>{/each}
        </select>
      </label>
      {#if st.scope === 'words'}
        <label>N <input class="n" type="number" min="1" max="1000" bind:value={st.n} /></label>
      {/if}
      <label title={t('h.inTitle')}>
        {t('h.in')}
        <select bind:value={st.in} aria-label={t('h.inAria')} class:on={!!st.in}>
          <option value={null}>{t('h.full')}</option>
          <option value="content_outcomes" title="content_outcomes:">{t('h.inBoth')}</option>
          {#each sections as x (x.code)}<option value={x.code} title="{other(x, 'label')} ({x.query}:)">{local(x, 'label').toLowerCase()}</option>{/each}
        </select>
      </label>
    </div>

    {#if err}
      <div class="qerror" id="qerror" role="alert">
        <code
          >{st.q.slice(0, err.start)}<mark>{st.q.slice(err.start, err.end) || ' '}</mark>{st.q.slice(err.end)}</code
        >
        <span>{err.message}</span>
      </div>
    {/if}

    {#if queryOn && result?.forms.length}
      <WordForms forms={result.forms} excl={st.excl} ontoggle={toggleForm} />
    {/if}

    <div class="counts" title={queryOn && result ? t('c.ms', { n: Math.round(result.ms) }) : undefined}>
      <!-- the counts are announced; the loading notes are not. Two groups
           (2026-12-11): the result, then the coverage it rests on; each a
           sentence or two (2026-12-14) -->
      <span class="cgroups" aria-live="polite" aria-atomic="true">
        {#if counts}
          {@const match = (queryOn && result) || (!queryOn && latest)}
          {@const one = counts.courses === 1}
          <span
            >{@render parts(match ? (one ? 'c.courseMatches' : 'c.coursesMatch') : one ? 'c.course' : 'c.courses', { n: num(counts.courses) }, ['n'])}{#if plansReady}{@render parts(
                match ? 'c.versionsMatch' : 'c.versions',
                { n: num(counts.versions) },
                ['n'],
              )}{/if}{#if match}{@render parts('c.match', { p: pct(counts.matching, counts.withPlan), m: num(counts.matching), w: num(counts.withPlan) }, ['p'])}{/if}.</span
          >
          <span class="cctx"
            ><span title={t('c.covTitle')}>{t('c.coverage', { p: pct(counts.withPlan, counts.courseYears), n: num(counts.courseYears) })}</span
            >{#if match && latest?.withPlan}{' '}<span title={t('c.latestTitle')}
                >{t('c.latest', { p: pct(latest.matching, latest.withPlan), y: latest.year, c: pct(latest.withPlan, latest.n) })}</span
              >{/if}</span
          >
        {:else if nothing}{t('c.nothing')}
        {/if}
      </span>
      {#if places}<button
          type="button"
          class="link placesbtn"
          aria-expanded={placesOpen}
          aria-controls={placesOpen ? 'places' : undefined}
          title={t('mp.title')}
          onclick={() => (placesOpen = !placesOpen)}>{t(placesOpen ? 'mp.hide' : 'mp.show')}</button
        >{/if}
      {#if waiting}<span class="note">{t('c.waiting')}</span>
      {:else if searching}<span class="note">{t('c.searching')}</span>
      {/if}
      {#each loading as f (f)}
        <span class="note">{t('c.loading', { f: t(`c.f.${f}`), a: mb(progress[f].loaded), b: mb(progress[f].total) })}</span>
      {/each}
      {#if progress.plans && !loading.length && !plansReady}<span class="note">{t('c.preparing')}</span>{/if}
      {#if !plansReady && !waiting && !st.q && (loading.length || progress.plans)}<span class="note">{t('c.typeAhead')}</span>{/if}
      {#if sectionsLoading && !sectionsLoaded}<span class="note">{t('c.sections')}</span>{/if}
      <!-- the technical detail in the tooltip (and the console, App.svelte `fail`) -->
      {#if error}<span class="fail" role="alert" title={error}>{t('c.failed')} {@render retry()}</span>{/if}
    </div>
    {#if places && placesOpen}<MatchPlaces {rows} {worker} q={result.q} excl={result.excl} onsearch={searchBoth} />{/if}
  {/if}
</header>
