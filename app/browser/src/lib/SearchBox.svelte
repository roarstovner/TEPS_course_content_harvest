<script>
  // The search field of Search and of the front page, with a button that
  // clears its text (not the filters or search options) and keeps the focus
  // in it. In place of the browser's own cross, which shows only on hover or
  // focus, cannot be reached by keyboard and is not in every browser
  // (2026-12-17).
  import { t } from './i18n.js'

  let { value = $bindable(), input = $bindable(), ...rest } = $props()

  function clear() {
    value = ''
    input.focus()
  }
</script>

<span class="qbox">
  <input bind:this={input} bind:value type="search" aria-label={t('h.search')} spellcheck="false" autocomplete="off" {...rest} />
  {#if value}<button type="button" class="qclear" aria-label={t('h.clear')} title={t('h.clear')} onclick={clear}>✕</button>{/if}
</span>
