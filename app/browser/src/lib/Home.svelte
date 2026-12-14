<script>
  // The front page, the page of the bare URL (2026-12-14): a heading, the
  // search box (submitting shows the list), the data in one line with a link
  // to About the data, example searches, and the views of Search with what
  // each shows. Its links are real links carrying the current state.
  import { untrack } from 'svelte'
  import { applyExample, encodeState } from '../data/url.js'
  import { num, pct } from './format.js'
  import { t } from './i18n.js'

  let { meta, s = $bindable(), input = $bindable() } = $props()

  // queries of the guide's and the query syntax's examples, terms of teacher-education plans
  const EXAMPLES = ['samisk OR urfolk', '"samisk kultur"', 'outcomes:samisk', '(samisk OR urfolk) lesing', 'fremmedspråk* morsmål*', 'outcomes:dybdelæring']
  const VIEWS = ['trend', 'institutions', 'compare', 'terms']

  const url = (x) => {
    const qs = encodeState(x)
    return qs ? `?${qs}` : location.pathname
  }
  // an example as the guide's links run it: its query, the other filters kept
  const example = (q) => applyExample({ ...s }, `?${new URLSearchParams({ q })}`)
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
</script>

<article class="home">
  <h2>{t('home.title')}</h2>
  <p class="lead">{t('home.lead')}</p>
  <form class="homesearch" role="search" onsubmit={search}>
    <input bind:this={input} bind:value={text} type="search" placeholder={t('h.placeholder')} aria-label={t('h.search')} spellcheck="false" autocomplete="off" />
    <button type="submit" class="dlbutton primary">{t('h.search')}</button>
    <a href={url({ ...s, view: 'list' })} onclick={go({ view: 'list' })}>{t('ab.browse')}</a>
  </form>

  <div class="examples">
    <span class="note">{t('home.try')}</span>
    <ul>
      {#each EXAMPLES as q (q)}<li><a class="pill" href={url(example(q))} onclick={go(example(q))}>{q}</a></li>{/each}
    </ul>
  </div>

  {#if meta}
    <p class="facts">
      {t('home.facts', {
        d: t(`f.data_${s.data}`),
        c: num(meta.counts.courses),
        p: num(meta.counts.plans),
        i: num(meta.institutions.length),
        pc: pct(meta.counts.course_years_with_plan, meta.counts.course_years),
      })}
      <a href={url({ ...s, view: 'about' })} onclick={go({ view: 'about' })}>{t('home.more')}</a>
      <span class="note" title={t('h.versionTitle', { v: meta.version, b: meta.built_at?.slice(0, 16).replace('T', ' ') ?? '' })}>{t('h.version', { v: version })}</span>
    </p>
  {/if}

  <h3>{t('home.views')}</h3>
  <dl class="homeviews">
    {#each VIEWS as v (v)}
      <dt><a href={url({ ...s, view: v })} onclick={go({ view: v })}>{t(`view.${v}`)}</a></dt>
      <dd>{t(`home.${v}`)}</dd>
    {/each}
  </dl>
</article>
