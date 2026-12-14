<script>
  // Help, a page (2026-12-14; a view in the middle pane before): the user
  // guide (GUIDE.md, the one source, also read on GitHub) and a button to the
  // keyboard shortcuts. An example link (`?q=...`) runs its query in the app,
  // with the filters kept; a `#...` link scrolls to that heading.
  import guide from '../../GUIDE.md?raw'
  import { renderMarkdown } from './markdown.js'
  import { t } from './i18n.js'

  let { onexample, onkeys } = $props()

  // the guide's headings one level down: its title is this view's h2 under
  // the app's h1 (2026-12-11, UI audit: no skipped or second h1)
  const md = renderMarkdown(guide)
  const html = md.html.replace(/<(\/?)h([1-5])\b/g, (m, s, n) => `<${s}h${+n + 1}`)
  const toc = md.toc
  let box = $state()

  const go = (id) => box?.querySelector(`#${CSS.escape(id)}`)?.scrollIntoView({ block: 'start' })

  function onclick(e) {
    const a = e.target instanceof Element ? e.target.closest('a') : null
    const h = a?.getAttribute('href')
    if (!h || e.ctrlKey || e.metaKey || e.shiftKey || e.button) return
    if (h.startsWith('?')) {
      e.preventDefault()
      onexample(h)
    } else if (h.startsWith('#')) {
      e.preventDefault()
      go(decodeURIComponent(h.slice(1)))
    }
  }
</script>

<div class="help" bind:this={box}>
  {#if t('help.enOnly')}<p class="note" lang="nb">{t('help.enOnly')}</p>{/if}
  <div class="helphead">
    <nav class="helptoc" aria-label={t('help.toc')}>
      {#each toc as t (t.id)}<button class="link" onclick={() => go(t.id)}>{t.text}</button>{/each}
    </nav>
    <button type="button" class="dlbutton" onclick={onkeys} title={t('h.keysTitle')} aria-keyshortcuts="?">{t('key.title')}</button>
  </div>
  <!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_noninteractive_element_interactions (the links inside take the keys) -->
  <article class="guide" lang="en" {onclick}>{@html html}</article>
</div>
