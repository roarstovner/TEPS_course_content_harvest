<script>
  // The app's name (a link to About the data), the data set and its version,
  // the links About / Help / Keys / language and the colour theme; below, on every view but
  // About, the search box, scope of AND, the section searched, word forms
  // and the counts line.
  import ThemeSwitch from './ThemeSwitch.svelte'
  import WordForms from './WordForms.svelte'
  import { mb, num, pct } from './format.js'
  import { local, other, t, tParts } from './i18n.js'
  import { encodeState } from '../data/url.js'

  let {
    state = $bindable(),
    input = $bindable(),
    parsed,
    result,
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
    meta,
    ondownload,
    dlWait, // why Download is disabled (an i18n key), or null
    onabout,
    onhelp,
    onkeys,
    onlang,
  } = $props()

  const SCOPES = ['plan', 'section', 'paragraph', 'sentence', 'words']
  const FILES = ['courses', 'course_years', 'programmes', 'plans', 'sections']
  const loading = $derived(FILES.filter((f) => progress[f] && progress[f].loaded < progress[f].total))
  const err = $derived(parsed.error)

  const about = $derived(state.view === 'about')
  const aboutHref = $derived.by(() => {
    const qs = encodeState({ ...state, view: 'about' })
    return qs ? `?${qs}` : location.pathname
  })
  function goAbout(e) {
    if (e.ctrlKey || e.metaKey || e.shiftKey || e.button) return
    e.preventDefault()
    onabout()
  }

  function toggleForm(key, form, on) {
    const cur = new Set(state.excl[key] ?? [])
    if (on) cur.delete(form)
    else cur.add(form)
    state.excl = { ...state.excl, [key]: [...cur] }
  }
</script>

<!-- a failed load: the page again, which takes the files already loaded
     from the browser's cache and fetches only the rest (2026-12-11) -->
<!-- a string with its `bold` parameters in <strong> (i18n.js tParts) -->
{#snippet parts(key, params, bold)}{#each tParts(key, params, bold) as [x, b], i (i)}{#if b}<strong>{x}</strong>{:else}{x}{/if}{/each}{/snippet}
{#snippet retry()}<button type="button" class="dlbutton retry" title={t('c.retryTitle')} onclick={() => location.reload()}>{t('c.retry')}</button>{/snippet}

<header class="header">
  <div class="masthead">
    <h1><a href={aboutHref} onclick={goAbout} title={t('h.aboutTitle')}>{t('app.title')}</a></h1>
    {#if meta}
      <span class="dataver" title={t('h.versionTitle', { v: meta.version, b: meta.built_at?.slice(0, 16).replace('T', ' ') ?? '' })}
        >{t(`f.data_${state.data}`)} · {t('h.version', { v: meta.version.match(/\d{4}-\d{2}-\d{2}/)?.[0] ?? meta.version })}</span
      >
    {/if}
    <span class="headlinks">
      <a class="dlbutton" href={aboutHref} onclick={goAbout} aria-current={about ? 'page' : undefined} title={t('h.aboutTitle')}>{t('h.about')}</a>
      <button type="button" class="dlbutton" aria-pressed={state.view === 'help'} onclick={onhelp} title={t('h.helpTitle')}>{t('h.help')}</button>
      <button type="button" class="dlbutton" onclick={onkeys} title={t('h.keysTitle')} aria-keyshortcuts="?">{t('h.keys')}</button>
      <button type="button" class="dlbutton langbtn" id="lang-toggle" onclick={onlang} lang={t('h.lang') === 'Norsk' ? 'nb' : 'en'} title={t('h.langTitle')} aria-label={t('h.langTitle')}>{t('h.lang')}</button>
      <ThemeSwitch />
    </span>
  </div>

  {#if about}
    {#if error}<p class="fail" role="alert" title={error}>{t('c.failed')} {@render retry()}</p>{/if}
  {:else}
    <div class="searchrow">
      <input
        bind:this={input}
        bind:value={state.q}
        type="search"
        placeholder={t('h.placeholder')}
        aria-label={t('h.search')}
        aria-invalid={!!err}
        aria-describedby={err ? 'qerror' : undefined}
        spellcheck="false"
        autocomplete="off"
      />
      <label>
        {t('h.scope')}
        <select bind:value={state.scope} aria-label={t('h.scopeAria')}>
          {#each SCOPES as v (v)}<option value={v}>{t(`scope.${v}`)}</option>{/each}
        </select>
      </label>
      {#if state.scope === 'words'}
        <label>N <input class="n" type="number" min="1" max="1000" bind:value={state.n} /></label>
      {/if}
      <label title={t('h.inTitle')}>
        {t('h.in')}
        <select bind:value={state.in} aria-label={t('h.inAria')} class:on={!!state.in}>
          <option value={null}>{t('h.full')}</option>
          {#each sections as x (x.code)}<option value={x.code} title="{other(x, 'label')} ({x.query}:)">{local(x, 'label').toLowerCase()}</option>{/each}
        </select>
      </label>
      <button type="button" class="dlbutton primary" onclick={ondownload} disabled={!ondownload} title={t(dlWait ?? 'h.downloadTitle')}>{t('h.download')}</button>
    </div>

    {#if err}
      <div class="qerror" id="qerror" role="alert">
        <code
          >{state.q.slice(0, err.start)}<mark>{state.q.slice(err.start, err.end) || ' '}</mark>{state.q.slice(err.end)}</code
        >
        <span>{err.message}</span>
      </div>
    {/if}

    {#if queryOn && result?.forms.length}
      <WordForms forms={result.forms} excl={state.excl} ontoggle={toggleForm} />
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
      {#if waiting}<span class="note">{t('c.waiting')}</span>
      {:else if searching}<span class="note">{t('c.searching')}</span>
      {/if}
      {#each loading as f (f)}
        <span class="note">{t('c.loading', { f: t(`c.f.${f}`), a: mb(progress[f].loaded), b: mb(progress[f].total) })}</span>
      {/each}
      {#if progress.plans && !loading.length && !plansReady}<span class="note">{t('c.preparing')}</span>{/if}
      {#if !plansReady && !waiting && !state.q && (loading.length || progress.plans)}<span class="note">{t('c.typeAhead')}</span>{/if}
      {#if sectionsLoading && !sectionsLoaded}<span class="note">{t('c.sections')}</span>{/if}
      <!-- the technical detail in the tooltip (and the console, App.svelte `fail`) -->
      {#if error}<span class="fail" role="alert" title={error}>{t('c.failed')} {@render retry()}</span>{/if}
    </div>
  {/if}
</header>
