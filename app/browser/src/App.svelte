<script>
  // The app shell: loads the data, keeps the state (mirrored in the URL),
  // sends searches to the worker and lays out the panes (README "Layout").
  import { onMount, tick, untrack } from 'svelte'
  import { inSection, parseQuery } from './search/index.js'
  import { fetchCached, fetchMeta, readParquet } from './data/load.js'
  import { startWorker } from './data/client.js'
  import { addPlans, buildModel, filterView, pickVersion } from './data/model.js'
  import { DATASETS, allTypes, mergeShard, planLoad } from './data/shards.js'
  import { PAGES, SEARCH_VIEWS, applyExample, decodeState, encodeState } from './data/url.js'
  import { versionId } from './data/keys.js'
  import Header from './lib/Header.svelte'
  import Filters from './lib/Filters.svelte'
  import Results from './lib/Results.svelte'
  import CourseView from './lib/CourseView.svelte'
  import Download from './lib/Download.svelte'
  import Trend from './lib/Trend.svelte'
  import Institutions from './lib/Institutions.svelte'
  import Screen from './lib/Screen.svelte'
  import Compare from './lib/Compare.svelte'
  import TermLists from './lib/TermLists.svelte'
  import Help from './lib/Help.svelte'
  import About from './lib/About.svelte'
  import Home from './lib/Home.svelte'
  import StudyTypeChoice from './lib/StudyTypeChoice.svelte'
  import Shortcuts from './lib/Shortcuts.svelte'
  import { initialLang, setLang, t } from './lib/i18n.js'
  import { planRef } from './data/compare.js'
  import { trend } from './data/trend.js'

  let s = $state(decodeState(location.search))
  // the data set: the teacher-ed frame, or all courses (sharded, data/shards.js)
  const base = new URL(DATASETS[untrack(() => s.data)], document.baseURI).href
  let datasets = $state([untrack(() => s.data)]) // those this site has
  let meta = $state.raw(null)
  let baseModel = $state.raw(null)
  let plansMeta = $state.raw(null)
  let plansPending = $state(0) // shards whose plans the worker is reading
  let loaded = $state.raw([]) // codes of the shards loaded (sharded data)
  let accepted = $state(0) // shard bytes the user last accepted loading
  let held = $state.raw(null) // a large selection's new shards, until accepted or undone
  let sectionsLoaded = $state(false)
  let sectionsLoading = $state(false) // the worker reads the sections' text (on first need)
  let planSections = $state.raw(null) // plan key -> Set of its sections
  let progress = $state({}) // file -> {loaded, total}
  let error = $state(null)
  // a failed load or search: the header says so in plain words, with the
  // technical detail in its tooltip and the console (2026-12-11)
  function fail(e) {
    console.error(e)
    error = String(e?.message ?? e)
  }
  let result = $state.raw(null) // {q, excl, matches: Map, ms, forms}
  let searching = $state(false)
  let active = $state(0) // keyboard cursor in the results
  let worker = $state.raw(null)
  let searchBox = $state()
  let downloadOpen = $state(false)
  let keysOpen = $state(false) // the shortcuts overlay
  let resultsPane = $state()

  // the UI language: the page re-renders under {#key lang} when it changes
  let lang = $state(initialLang())
  setLang(untrack(() => lang))
  async function switchLang() {
    const l = lang === 'nb' ? 'en' : 'nb'
    setLang(l, true)
    lang = l
    await tick()
    document.getElementById('lang-toggle')?.focus()
  }

  onMount(async () => {
    // the other data set, when this site has it (a link in the filters)
    const other = s.data === 'te' ? 'all' : 'te'
    fetch(new URL(`${DATASETS[other]}meta.json`, document.baseURI), { method: 'HEAD', cache: 'no-cache' }).then(
      (r) => r.ok && r.headers.get('content-type')?.includes('json') && (datasets = ['te', 'all']),
      () => {},
    )
    try {
      meta = await fetchMeta(base)
      // no `st` in the URL of the sharded data: every type, held (README "Decisions")
      if (s.st === null) s.st = allTypes(meta)
      worker = startWorker(onEvent)
      if (meta.shards) {
        // nothing loaded until a study type is ticked
        baseModel = { ...buildModel({ courses: [], courseYears: [], year: meta.uncovered?.year }), programmes: [] }
        plansMeta = []
      }
    } catch (e) {
      fail(e)
    }
  })

  // the shards of the ticked study types (all of unsharded data), each once:
  // the worker reads its plans, the page its courses, merged with those loaded.
  // A selection past a size step is held until accepted (shards.js planLoad).
  // Every change of the model rebuilds the view, so the shards of a selection
  // are applied together, not one at a time (64 rebuilds made loading every
  // shard take 26 s instead of 15, 2026-11-29): their courses in one merge,
  // their plans and their section lists each when the last shard's is in.
  let tables = { courses: [], courseYears: [], programmes: [] }
  let queue = Promise.resolve()
  let plansIn = [] // plans of the shards read so far, until the last
  let indexIn = [] // their section lists
  let indexPending = 0
  $effect(() => {
    if (!meta || !worker) return
    const p = planLoad(meta, s.st, untrack(() => loaded), accepted)
    untrack(() => {
      held = p.hold.length ? p : null
      if (!p.load.length) return
      const get = (sh, f) =>
        fetchCached(new URL(`${sh.dir}${f}.parquet`, base).href, meta.version, (l, total) => (progress[f] = { loaded: l, total })).then((buf) =>
          readParquet(buf),
        )
      const reads = p.load.map((sh) => Promise.all(['courses', 'course_years', 'programmes'].map((f) => get(sh, f))))
      for (const sh of p.load) {
        loaded = [...loaded, sh.code]
        plansPending++
        indexPending++
        worker.load(base, meta.version, sh.dir)
      }
      queue = queue
        .then(async () => {
          const shards = (await Promise.all(reads)).map(([courses, courseYears, programmes]) => ({ courses, courseYears, programmes }))
          tables = mergeShard(tables, ...shards)
          baseModel = { ...buildModel({ ...tables, year: meta.uncovered?.year }), programmes: tables.programmes }
        })
        .catch(fail)
    })
  })

  function onEvent(e) {
    if (e.type === 'progress') progress[e.file] = { loaded: e.loaded, total: e.total }
    else if (e.type === 'plans') {
      plansIn = plansIn.concat(e.plans)
      if (plansPending > 1) plansPending--
      else {
        plansMeta = plansMeta ? plansMeta.concat(plansIn) : plansIn
        plansIn = []
        plansPending = 0
      }
    } else if (e.type === 'sectionIndex') {
      indexIn = indexIn.concat(e.has)
      if (--indexPending > 0) return
      planSections = new Map([...(planSections ?? []), ...indexIn.map(([k, codes]) => [k, new Set(codes)])])
      indexIn = []
      indexPending = 0
    } else if (e.type === 'sectionsLoading') [sectionsLoading, sectionsLoaded] = [true, false]
    else if (e.type === 'sections') sectionsLoaded = true
    else if (e.type === 'error') fail(e.message)
  }

  // versions are attached once the worker has sent the plans' metadata
  const model = $derived(baseModel && plansMeta ? addPlans(baseModel, plansMeta) : baseModel)
  // the plans of every shard asked for are in the worker
  const plansReady = $derived(!!plansMeta && !plansPending)

  // the query as run: in the section of the header's control, when one is
  // chosen (a term's own prefix wins; search/parse.js `inSection`)
  const query = $derived(inSection(s.q, s.in))
  const parsed = $derived(parseQuery(query))
  const queryOn = $derived(!!parsed.ast && !parsed.error)
  // excluded forms of the terms in the query (others stay in `s.excl`, so
  // that retyping a term brings them back, but are not applied or written)
  const excl = $derived(
    Object.fromEntries(parsed.terms.filter((t) => s.excl[t.key]?.length).map((t) => [t.key, [...s.excl[t.key]]])),
  )

  let timer
  let searchId = 0
  $effect(() => {
    const { scope, n } = s
    const q = query
    const ex = excl
    const on = queryOn && plansReady
    clearTimeout(timer)
    if (!queryOn) {
      worker?.call('cancel') // stop a running search
      searchId++
      result = null
      searching = false
      return
    }
    if (!on) return
    timer = setTimeout(async () => {
      const id = ++searchId
      searching = true
      try {
        const r = await worker.call('search', { q, scope, n, excl: ex })
        if (id !== searchId || r.superseded) return
        searching = false
        // the word forms do not depend on the excluded forms or the scope
        const forms = q === result?.q ? result.forms : []
        result = r.error ? null : { q, excl: ex, matches: new Map(r.matches), ms: r.ms, forms }
      } catch (e) {
        if (id === searchId) {
          searching = false
          fail(e)
        }
      }
    }, 150)
  })

  // the word forms of the terms over the plans in the filters (asked after
  // the search, so that the results show first; again when the filters change)
  const formKeys = $derived(
    model && plansReady && queryOn ? filterView(model, s, null, planSections).rows.flatMap((r) => r.versions.map((v) => v.key)) : null,
  )
  let formsFor = null // {q, keys} of the forms in `result`
  let formsId = 0
  $effect(() => {
    const q = result?.q
    const keys = formKeys
    if (!q || !keys || (formsFor?.q === q && formsFor.keys === keys)) return
    const id = ++formsId
    worker.call('forms', { q, keys }).then(
      (f) => {
        if (id !== formsId || !f || result?.q !== q) return
        formsFor = { q, keys }
        result = { ...result, forms: f }
      },
      () => {},
    )
  })

  const matches = $derived(queryOn ? (result?.matches ?? null) : null)
  const view = $derived(model ? filterView(model, s, matches, planSections) : null)
  // the latest year of the filter, for the counts line: matching is the
  // query and the Sections filter, as in the list (model.js `planTest`)
  const secOn = $derived(!!(s.sec?.length && planSections))
  const latest = $derived(model && (queryOn ? matches : secOn) ? trend(model, s, matches, 'all', planSections).total.at(-1) : null)
  const y0 = $derived(s.y0 ?? model?.yearFrom)
  const y1 = $derived(s.y1 ?? model?.yearMax)
  const selected = $derived(model && s.course ? (model.byKey.get(s.course) ?? null) : null)
  const selectedRow = $derived(selected && view ? view.rows.find((r) => r.course === selected) : null)
  const version = $derived(selected ? pickVersion(selected, selectedRow, s.version, versionId) : null)
  // why Download is not available yet (its tooltip), or null
  const dlWait = $derived(
    !model || !plansReady ? 'h.dlLoading' : meta?.shards && !loaded.length ? 'h.dlNothing' : searching || (queryOn && !result) ? 'h.dlSearching' : null,
  )
  // the plan pane takes room only when it shows a plan (list view, a course open)
  const showCourse = $derived(!!selected && s.view === 'list')

  // a new result list starts the cursor at the top
  $effect(() => {
    view?.rows
    active = 0
  })

  // the pages (front page, About the data, Help) take the whole width; the
  // views of Search have the filters and tabs (2026-12-14)
  const page = $derived(PAGES.includes(s.view))
  const pageOf = (v) => (PAGES.includes(v) ? v : 'search')
  // the view of Search used last, to which the Search link returns
  let searchView = $state(SEARCH_VIEWS.includes(untrack(() => s.view)) ? untrack(() => s.view) : 'list')
  $effect(() => {
    if (SEARCH_VIEWS.includes(s.view)) searchView = s.view
  })

  // state -> URL: replace while typing, push when a course is opened or
  // closed and on going to another page (Back returns to it)
  let urlCourse = untrack(() => s.course)
  let urlPage = untrack(() => pageOf(s.view))
  $effect(() => {
    const qs = encodeState({ ...s, excl })
    if (`?${qs}` === location.search || (!qs && !location.search)) return
    const url = qs ? `?${qs}` : location.pathname
    const pg = pageOf(s.view)
    if (s.course !== urlCourse || pg !== urlPage) history.pushState(null, '', url)
    else history.replaceState(null, '', url)
    urlCourse = s.course
    urlPage = pg
  })
  function onPopState() {
    const d = decodeState(location.search)
    if (d.st === null && meta) d.st = allTypes(meta)
    urlCourse = d.course
    urlPage = pageOf(d.view)
    Object.assign(s, d)
  }

  function open(course) {
    s.version = null
    s.course = course.key
  }
  // a number in the Trend or Institutions view: its courses in the list
  function pick({ y0, y1, inst, st }) {
    if (y0 != null) [s.y0, s.y1] = [y0, y1]
    if (inst) s.inst = [inst]
    if (st) s.st = [st]
    s.view = 'list'
  }
  // a cell of the term heatmap: the term as the query, its courses in the list
  function pickTerm({ q, inst, y }) {
    s.q = q
    s.course = null
    pick({ y0: y, y1: y, inst })
  }
  // a hit in the screening view: its plan version in the list view
  function openHit(h) {
    s.course = `${h.institution}|${h.course_code}`
    s.version = versionId(h)
    s.tab = 'plan'
    s.view = 'list'
  }
  // a plan in the compare view: its version in the list view
  function openPlan(course, version) {
    s.course = course.key
    s.version = versionId(version)
    s.tab = 'plan'
    s.view = 'list'
  }
  // the shown plan to the compare view: side A, or B when A holds another plan
  function compare(course, version) {
    const ref = planRef(course, version)
    if (!s.ca || s.ca === ref) s.ca = ref
    else s.cb = ref
    s.cm = 'pair'
    s.view = 'compare'
  }
  // the focus goes back to the course's row (the pane it was in is gone)
  async function close() {
    const key = s.course
    s.course = null
    s.version = null
    await tick()
    const f = document.activeElement
    if (key && (!f || f === document.body)) resultsPane?.querySelector(`.row[data-key="${CSS.escape(key)}"]`)?.focus()
  }
  // all courses, nothing loaded: every study type at once, accepted (the
  // choice in the middle pane says the size first)
  function loadAll() {
    s.st = allTypes(meta)
    accepted = meta.shards.reduce((a, x) => a + (x.bytes ?? 0), 0)
  }
  // the user guide: opened from the header or the shortcuts, closed (Esc)
  // back to the view it was opened from
  let helpFrom = 'list'
  function toggleHelp() {
    if (s.view === 'help') s.view = helpFrom
    else [helpFrom, s.view] = [s.view, 'help']
  }
  // a page link of the header
  const go = (v) => (v === 'help' ? s.view !== 'help' && toggleHelp() : (s.view = v))

  // j/k: the cursor moves and the row takes the focus (screen readers follow)
  async function move(i) {
    active = i
    await tick()
    resultsPane?.querySelector(`.row[data-i="${i}"]`)?.focus()
  }

  function onKey(e) {
    const el = e.target
    // a dialog (download, shortcuts) keeps its own keys; Esc closes it
    if (keysOpen || downloadOpen || (el instanceof Element && el.closest('dialog'))) return
    const typing = el instanceof HTMLElement && (el.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(el.tagName))
    if (e.key === 'Escape') {
      if (typing) {
        // Chromium empties a search field on Esc, here without the app
        // noticing: the results kept the query (2026-12-17)
        if (el.type === 'search') e.preventDefault()
        el.blur()
      }
      else if (s.view === 'help') toggleHelp()
      else if (s.course) close()
      return
    }
    if (typing || e.ctrlKey || e.metaKey || e.altKey) return
    if (e.key === '?') {
      e.preventDefault()
      keysOpen = true
      return
    }
    if (e.key === '/' && searchBox) {
      e.preventDefault()
      searchBox.focus()
      return
    }
    if (!view) return
    const n = view.rows.length
    const row = el instanceof Element ? el.closest('.row') : null
    const onRow = !!row
    const cur = row ? Number(row.dataset.i) : active
    if (s.view === 'screen') return // the screening view has its own keys
    else if (s.view !== 'list') return
    else if ((e.key === 'j' || (e.key === 'ArrowDown' && onRow)) && n) move(Math.min(n - 1, cur + 1))
    else if ((e.key === 'k' || (e.key === 'ArrowUp' && onRow)) && n) move(Math.max(0, cur - 1))
    else if (e.key === 'Enter' && n && s.view === 'list' && !(el instanceof Element && el.closest('button, a, summary'))) open(view.rows[active].course)
    else return
    e.preventDefault()
  }
</script>

<svelte:window onkeydown={onKey} onpopstate={onPopState} />

{#key lang}
<a class="skip" href="#results" onclick={(e) => (e.preventDefault(), resultsPane?.focus())}>{t(page ? 'app.skipPage' : 'app.skip')}</a>
<div class="app" class:withcourse={showCourse} class:page>
  <Header
    bind:state={s}
    bind:input={searchBox}
    {parsed}
    {result}
    rows={view?.rows}
    {worker}
    {searching}
    counts={meta?.shards && !loaded.length ? null : view?.counts}
    nothing={!!meta?.shards && !loaded.length}
    {latest}
    {queryOn}
    waiting={queryOn && !plansReady}
    {progress}
    {plansReady}
    {sectionsLoaded}
    {sectionsLoading}
    sections={meta?.sections ?? []}
    {error}
    {searchView}
    ongo={go}
    onlang={switchLang}
    {dlWait}
    ondownload={dlWait ? null : () => (downloadOpen = true)}
  />
  {#if downloadOpen && model && plansReady}
    <Download bind:open={downloadOpen} {model} {view} {s} {query} {excl} {matches} {planSections} {meta} shards={meta.shards ? loaded : null} {worker} />
  {/if}
  {#if keysOpen}
    <Shortcuts bind:open={keysOpen} onguide={() => s.view !== 'help' && toggleHelp()} />
  {/if}
  {#if page}
    <main class="pagepane" id="results" tabindex="-1" bind:this={resultsPane}>
      {#if s.view === 'home'}
        <Home {meta} {model} {view} bind:s bind:input={searchBox} />
      {:else if s.view === 'help'}
        <Help onexample={(h) => applyExample(s, h)} onkeys={() => (keysOpen = true)} />
      {:else if meta}
        <About {meta} {model} {datasets} bind:s onhelp={toggleHelp} />
      {:else if !error}
        <p class="loading" role="status">{t('app.loading')}</p>
      {/if}
    </main>
  {:else if model}
    <aside class="filters" aria-label={t('f.label')}>
      <Filters
        bind:state={s}
        {meta}
        {model}
        facets={view.facets}
        sectionsReady={!!planSections}
        {datasets}
        {loaded}
        {held}
        onaccept={() => (accepted = held.bytes)}
        onundo={() => (s.st = loaded.length ? s.st.filter((c) => !held.hold.some((x) => x.code === c)) : [])}
      />
    </aside>
    <main class="results" id="results" tabindex="-1" bind:this={resultsPane}>
      <nav class="viewtabs" aria-label={t('app.views')}>
        {#each SEARCH_VIEWS as v (v)}
          <!-- Term lists is a tool, not a view of the selection: set apart (2026-12-11) -->
          {#if v === 'terms'}<span class="tabsep" aria-hidden="true"></span>{/if}
          <button class:current={s.view === v} aria-pressed={s.view === v} onclick={() => (s.view = v)}>{t(`view.${v}`)}</button>
        {/each}
      </nav>
      {#if s.view === 'trend'}
        <Trend {model} f={s} {matches} {planSections} {queryOn} q={result?.q} {meta} bind:by={s.by} onpick={pick} />
      {:else if s.view === 'institutions'}
        <Institutions {model} bind:f={s} {meta} {planSections} {matches} {queryOn} onpick={pick} />
      {:else if s.view === 'screen'}
        <Screen {model} {view} bind:s q={matches ? result.q : ''} excl={result?.excl ?? {}} {matches} {planSections} {meta} {worker} onopen={openHit} />
      {:else if s.view === 'compare'}
        <Compare {model} {view} bind:s {y0} {y1} {meta} {worker} q={queryOn ? (result?.q ?? '') : ''} excl={result?.excl} onopen={openPlan} />
      {:else if s.view === 'terms'}
        <TermLists {model} bind:s {meta} {worker} {plansReady} {planSections} onpick={pickTerm} />
      {:else if meta.shards && !model.courses.length}
        <!-- all courses, nothing loaded: the study types to choose from (a shard on its way: loading) -->
        {#if loaded.length}<p class="hint" role="status">{t('app.loading')}</p>
        {:else}<StudyTypeChoice {meta} onpick={(code) => (s.st = [code])} onall={loadAll} />{/if}
      {:else}
        <Results
          rows={view.rows}
          {y0}
          {y1}
          {matches}
          {active}
          selectedKey={s.course}
          {worker}
          q={queryOn ? result?.q : null}
          excl={result?.excl}
          onopen={open}
        />
      {/if}
    </main>
    {#if showCourse}
      <section class="course" aria-label={selected.course_code}>
        <CourseView
          course={selected}
          {version}
          matched={selectedRow?.versions ?? []}
          {worker}
          q={queryOn ? (result?.q ?? '') : ''}
          excl={result?.excl}
          {plansReady}
          {sectionsLoaded}
          sectionsMeta={meta.sections}
          {model}
          studyTypes={meta.study_types}
          bind:tab={s.tab}
          bind:cmp={s.cmp}
          onversion={(v) => (s.version = versionId(v))}
          onopen={(c, v) => ((s.course = c.key), (s.version = versionId(v)))}
          oncompare={(v) => compare(selected, v)}
          onclose={close}
        />
      </section>
    {/if}
  {:else if !error}
    <!-- the courses on their way: the panes as they will be, rows in outline -->
    <aside class="filters" aria-hidden="true"></aside>
    <main class="results" id="results" tabindex="-1" bind:this={resultsPane}>
      <p class="loading" role="status">{t('app.loading')}</p>
      {#each [62, 48, 70, 55, 66, 44] as w (w)}<div class="ghost" aria-hidden="true"><i style:width="{w}%"></i><i></i><i></i></div>{/each}
    </main>
  {/if}
</div>
{/key}
