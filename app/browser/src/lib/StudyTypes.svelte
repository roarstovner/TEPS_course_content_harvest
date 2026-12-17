<script>
  // Study type filter: DBH's study types grouped as in data/study_types.csv
  // (meta.study_types), each with the courses matching the query and the
  // other filters and the coverage of its course-years. A course-year belongs
  // to a type when DBH lists it under a programme of that type that year.
  // Types without courses in this data are greyed and folded in their group.
  // Below the tree, one line on the institutions with DBH courses of the ticked
  // types that are not harvested (meta.uncovered); a click lists them, those
  // with courses in the current year first. In sharded data (all courses) a
  // type's courses are loaded when it is ticked: until then it shows the
  // courses of the whole data (meta) and the size of its shard. A selection
  // past a size step (`held`, App.svelte) waits above the tree for "load
  // anyway" or "undo"; the preset "All study types" ticks every shard (the
  // search over all courses, README "Decisions"), as does arriving without a
  // selection. While held with nothing loaded, a click picks only the type or
  // group clicked ("undo" clears; shards.js clickTypes).
  import { untrack } from 'svelte'
  import { uncoveredInstitutions } from '../data/filters.js'
  import { mb, num, pct, soft } from './format.js'
  import { local, other, t as tr } from './i18n.js'
  import { MEMORY_FACTOR, SECTIONS_MEMORY_FACTOR, clickTypes } from '../data/shards.js'

  let { types, selected = $bindable(), counts, uncovered, shards = null, loaded = [], held = null, onaccept, onundo } = $props()
  const shardOf = $derived(new Map((shards ?? []).map((x) => [x.code, x])))
  const allBytes = $derived((shards ?? []).reduce((a, x) => a + (x.bytes ?? 0), 0))

  let text = $state('')
  // folded at start, as every filter (2026-12-17)
  let isOpen = $state(false)
  // open groups: those with only some types ticked, which their box cannot
  // show (all courses arrive with every type ticked: none)
  let open = $state(
    untrack(() => {
      const on = (t) => selected.includes(t.code)
      const some = types.filter((t) => t.courses && on(t)).map((t) => t.group)
      return new Set(some.filter((g) => types.some((t) => t.group === g && t.courses && !on(t))))
    }),
  )
  let openAbsent = $state(new Set())

  const groups = $derived.by(() => {
    const q = text.trim().toLowerCase()
    const by = new Map()
    for (const t of types) {
      if (q && ![t.code, t.name_en, t.name_no].some((s) => s?.toLowerCase().includes(q))) continue
      const g = by.get(t.group) ?? by.set(t.group, { code: t.group, label: local(t, 'group_label'), title: other(t, 'group_label'), items: [], absent: [] }).get(t.group)
      ;(t.courses ? g.items : g.absent).push(t)
    }
    return [...by.values()]
  })
  const searching = $derived(!!text.trim())
  const te = $derived(types.filter((t) => t.te_frame).map((t) => t.code))

  // nothing loaded yet and a selection held: a click picks only what it is on
  const first = $derived(!!held && !loaded.length)
  const toggle = (codes, el) => {
    selected = clickTypes(selected, codes, el.checked, first)
    // a picked box that was ticked stays ticked (the browser has unticked it)
    el.checked = codes.every((c) => selected.includes(c))
  }
  const flip = (set, k) => {
    const s = new Set(set)
    s.has(k) ? s.delete(k) : s.add(k)
    return s
  }
  const ticked = (g) => g.items.filter((t) => selected.includes(t.code)).length
  // institutions not harvested with courses of the ticked types
  const missing = $derived(uncoveredInstitutions(uncovered, types.filter((t) => selected.includes(t.code))))
  const indeterminate = (n) => (el) => {
    el.indeterminate = n
  }
</script>

<!-- not on arrival with every type held: the middle pane offers the choice
     and its size then (StudyTypeChoice, 2026-12-11) -->
{#if held && !(first && held.hold.length === shards?.length)}
  {@const codes = held.hold.map((x) => x.code).join(', ')}
  <div class="bigload" role="alert">
    <p>{tr('st.big', { more: mb(held.more), all: mb(held.bytes), mem: mb(held.bytes * MEMORY_FACTOR), memSec: mb(held.bytes * SECTIONS_MEMORY_FACTOR) })}{#if first}{' '}{tr('st.bigFirst')}{/if}</p>
    <div class="presets">
      <button onclick={onaccept}>{tr('st.bigLoad')}</button>
      <button onclick={() => { if (first) isOpen = true; onundo() }} title={first ? undefined : codes}>{tr(first ? 'st.bigPick' : 'st.bigUndo')}</button>
    </div>
  </div>
{/if}
<details class="filter" bind:open={isOpen}>
  <summary>{tr('st.title')} {#if selected.length}<span class="badge">{selected.length}</span>{/if}</summary>
  <div class="presets">
    <button class="link" onclick={() => (selected = [...te])} title={te.join(', ')}>{tr('st.te')}</button>
    {#if shards}<button class="link" onclick={() => (selected = shards.map((x) => x.code))} title={tr('st.allTitle', { mb: mb(allBytes) })}>{tr('st.all')}</button>{/if}
    {#if selected.length}<button class="link" onclick={() => (selected = [])}>{tr('f.clear')}</button>{/if}
  </div>
  <input class="ffilter" type="search" placeholder={tr('st.filter', { n: types.length })} aria-label={tr('st.filterAria')} bind:value={text} />
  <!-- the heads of the two numbers beside each type (2026-12-11, UI audit) -->
  <div class="treehead" aria-hidden="true"><span>{tr('st.headCourses')}<br />{tr(shards ? 'st.headCovSize' : 'st.headCov')}</span></div>
  <ul class="tree">
    {#each groups as g (g.code)}
      {@const n = ticked(g)}
      {@const isOpen = searching || open.has(g.code)}
      <li>
        <div class="group">
          <button class="twist" aria-expanded={isOpen} aria-label={tr(isOpen ? 'st.collapse' : 'st.expand', { g: g.label })} onclick={() => (open = flip(open, g.code))}>{isOpen ? '▾' : '▸'}</button>
          <label class="check" title={g.title}>
            <input
              type="checkbox"
              disabled={!g.items.length}
              checked={g.items.length > 0 && n === g.items.length}
              {@attach indeterminate(n > 0 && n < g.items.length)}
              onchange={(e) => toggle(g.items.map((t) => t.code), e.currentTarget)}
            />
            <span>{g.label}</span>
            <small title={tr('st.groupCount', { a: g.items.length, b: g.items.length + g.absent.length })}>{g.items.length}/{g.items.length + g.absent.length}</small>
          </label>
        </div>
        {#if isOpen}
          <ul>
            {#each g.items as t (t.code)}
              {@const c = counts?.get(t.code)}
              {@const sh = shardOf.get(t.code)}
              <li>
                <label class="check" title="{other(t, 'name')} ({t.code})">
                  <input type="checkbox" checked={selected.includes(t.code)} onchange={(e) => toggle([t.code], e.currentTarget)} />
                  <span>{soft(local(t, 'name'))}</span>
                  {#if sh && !loaded.includes(t.code)}
                    {@const why = tr('st.unloaded', { c: num(t.courses), mb: mb(sh.bytes) })}
                    <small class="unloaded" title={why}><span aria-hidden="true">{num(t.courses)}<br />{mb(sh.bytes)}</span><span class="sr">{why}</span></small>
                  {:else}
                    {@const why = tr('st.count', { c: num(c?.courses ?? 0), w: num(c?.withPlan ?? 0), n: num(c?.courseYears ?? 0) })}
                    <small title={why}><span aria-hidden="true">{num(c?.courses ?? 0)}<br />{pct(c?.withPlan ?? 0, c?.courseYears ?? 0)}</span><span class="sr">{why}</span></small>
                  {/if}
                </label>
              </li>
            {/each}
            {#if g.absent.length}
              {@const absOpen = searching || openAbsent.has(g.code)}
              <li>
                <button class="link absent-toggle" aria-expanded={absOpen} onclick={() => (openAbsent = flip(openAbsent, g.code))}
                  >{absOpen ? '▾' : '▸'} {tr('st.absent', { n: g.absent.length })}</button
                >
              </li>
              {#if absOpen}
                {#each g.absent as t (t.code)}
                  <li>
                    <label class="check absent" title={tr('st.absentTitle', { name: other(t, 'name'), code: t.code })}>
                      <input type="checkbox" disabled checked={selected.includes(t.code)} />
                      <span>{local(t, 'name')}</span>
                    </label>
                  </li>
                {/each}
              {/if}
            {/if}
          </ul>
        {/if}
      </li>
    {:else}
      <li><small>{tr('st.none')}</small></li>
    {/each}
  </ul>
  <!-- one line, the list folded: it was longer than the filters (2026-12-17) -->
  {#if selected.length && uncovered}
    {@const y = uncovered.year}
    {@const n = missing.current.length}
    {@const f = missing.former.length}
    {#if n || f}
      <details class="uncovered">
        <summary>{n ? tr(n === 1 ? 'st.unc1' : 'st.unc', { n, y }) : tr(f === 1 ? 'st.uncOnlyFormer1' : 'st.uncOnlyFormer', { n: f, y })}</summary>
        {#if n}
          <p>{tr('st.uncIntro', { y })}</p>
          <ul>
            {#each missing.current as i (i.code)}
              <li>{i.name}: {#each i.types as [t, c], k (t.code)}{k ? ' · ' : ''}<span title={t.code}>{local(t, 'name')}</span> {num(c)}{/each}</li>
            {/each}
          </ul>
        {/if}
        {#if f}
          <details class="former" open={!n}>
            <summary>{tr('st.uncFormer', { n: f, y })}</summary>
            <p>{missing.former.map((i) => tr('ab.uncFormerInst', { name: i.name, last: i.last })).join(', ')}</p>
          </details>
        {/if}
      </details>
    {:else}
      <p class="uncovered">{tr('st.uncAll')}</p>
    {/if}
  {/if}
</details>
