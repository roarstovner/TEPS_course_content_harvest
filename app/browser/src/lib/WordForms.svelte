<script>
  // The word forms each term matched: one line per term (its forms, their
  // matches, how many are left out), the checkboxes folded behind a button
  // per term (2026-12-14); unticking a form excludes it.
  import { num } from './format.js'
  import { t as tr } from './i18n.js'

  let { forms, excl, ontoggle } = $props()
  let open = $state({}) // term key -> its forms shown
</script>

<div class="forms">
  {#each forms as t, i (t.id)}
    {@const off = t.forms.filter((f) => excl[t.key]?.includes(f.form)).length}
    {@const c = t.forms.reduce((a, f) => a + f.count, 0)}
    <div class="term" role="group" aria-label={tr('wf.label', { t: t.key })}>
      <div class="termline">
        <code class="key">{t.key}</code>
        {#if !t.forms.length}<span class="note">{tr('wf.none')}</span>
        {:else}
          <span class="note">{tr(t.forms.length === 1 ? 'wf.line1' : 'wf.line', { f: num(t.forms.length), c: num(c) })}</span>
          {#if off}<strong class="warn">{tr('wf.off', { n: num(off) })}</strong>{/if}
          <button class="link" aria-expanded={!!open[t.key]} aria-controls="wf-{i}" onclick={() => (open[t.key] = !open[t.key])}>
            {open[t.key] ? tr('wf.hide') : tr('wf.show')}
          </button>
        {/if}
      </div>
      {#if t.forms.length}
        <div class="chips" id="wf-{i}" hidden={!open[t.key]}>
          {#each t.forms as f (f.form)}
            {@const on = !excl[t.key]?.includes(f.form)}
            <label class="chip" class:off={!on} title={tr('wf.title', { c: num(f.count), p: num(f.plans) })}>
              <input type="checkbox" checked={on} onchange={(e) => ontoggle(t.key, f.form, e.currentTarget.checked)} />
              {f.form} <small>{num(f.plans)}</small>
            </label>
          {/each}
        </div>
      {/if}
    </div>
  {/each}
</div>
