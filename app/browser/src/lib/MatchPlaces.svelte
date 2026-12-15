<script>
  // Where in the plans the matches are (2026-12-15): of the plan versions
  // found, those with a match in course content or learning outcomes, else in
  // assessment or coursework requirements, else in another section, else in
  // none (search.js `matchPlaces`). Counted in the worker while shown, which
  // reads the sections' text the first time; the first line offers the search
  // in content and learning outcomes only.
  import { num, pct } from './format.js'
  import { t } from './i18n.js'

  let { rows, worker, q, excl, onsearch } = $props()

  const keys = $derived(rows.flatMap((r) => r.versions.map((v) => v.key)))
  let counts = $state.raw(null) // per line; null while counting
  let reqId = 0
  $effect(() => {
    const id = ++reqId
    counts = null
    worker.call('places', { q, excl, keys }).then(
      (c) => id === reqId && (counts = c),
      () => {}, // the worker reports a failed load of the sections itself
    )
  })
</script>

<div class="places" id="places" aria-live="polite" aria-busy={!counts}>
  <p>{t(keys.length === 1 ? 'mp.head1' : 'mp.head', { n: num(keys.length) })}</p>
  <ul>
    {#each ['both', 'exam', 'other', 'none'] as k, i (k)}
      <li>
        {#if k === 'both' && counts?.[0]}<button type="button" class="link" title={t('mp.searchTitle')} onclick={onsearch}>{t('mp.both')}</button>
        {:else}<span title={k === 'none' ? t('mp.noneTitle') : undefined}>{t(`mp.${k}`)}</span>{/if}
        <span class="num">{counts ? num(counts[i]) : ''}</span>
        <span class="num">{counts ? pct(counts[i], keys.length) : ''}</span>
        <i aria-hidden="true"><b style:width="{counts ? (100 * counts[i]) / keys.length : 0}%"></b></i>
      </li>
    {/each}
  </ul>
</div>
