<script>
  // Middle pane of Search while no study type is ticked (2026-12-11; of every
  // view since 2026-12-17): five-year teacher education or every study type
  // with a button, or one type from the tables by group with their courses,
  // plan versions and download size.
  import { MEMORY_FACTOR, allTypes, bytesOf, teTypes } from '../data/shards.js'
  import { mb, num } from './format.js'
  import { local, other, t } from './i18n.js'

  let { meta, onpick, onall } = $props()

  const typeOf = $derived(new Map(meta.study_types.map((x) => [x.code, x])))
  // the shards in the order of the tree, by group
  const groups = $derived.by(() => {
    const by = new Map()
    for (const sh of meta.shards) {
      const x = typeOf.get(sh.code) ?? { code: sh.code, group: 'other' }
      let g = by.get(x.group)
      if (!g) by.set(x.group, (g = { code: x.group, label: local(x, 'group_label') ?? x.group, items: [] }))
      g.items.push({ ...sh, x })
    }
    return [...by.values()]
  })
  const te = $derived(teTypes(meta))
  const bytes = $derived(bytesOf(meta, allTypes(meta)))
</script>

<div class="trend pick">
  <div class="viewhead"><h2>{t('pick.title')}</h2></div>
  <p class="sub">{t('pick.intro', { c: num(meta.counts.courses), n: meta.shards.length, mb: mb(bytes) })}</p>
  <p class="sub">
    <button class="dlbutton primary" onclick={() => onpick(te)}>{t('st.te')}</button>
    <span class="note">{t('pick.teNote', { n: te.length, mb: mb(bytesOf(meta, te)) })}</span>
  </p>
  <p class="sub">
    <button class="dlbutton" onclick={onall}>{t('pick.all')}</button>
    <span class="note">{t('pick.allNote', { mb: mb(bytes), mem: mb(bytes * MEMORY_FACTOR) })}</span>
  </p>
  <div class="pickgroups">
    {#each groups as g (g.code)}
      <table class="progs">
        <thead>
          <tr>
            <th>{g.label}</th>
            <th class="num">{t('ab.courses')}</th>
            <th class="num">{t('ab.plans')}</th>
            <th class="num">{t('pick.size')}</th>
          </tr>
        </thead>
        <tbody>
          {#each g.items as it (it.code)}
            <tr>
              <td>
                <button class="link" title={t('pick.loadTitle', { name: other(it.x, 'name') ?? it.code, code: it.code })} onclick={() => onpick([it.code])}
                  >{local(it.x, 'name') ?? it.code}</button
                >
              </td>
              <td class="num">{num(it.courses ?? 0)}</td>
              <td class="num">{num(it.plans ?? 0)}</td>
              <td class="num">{mb(it.bytes ?? 0)}</td>
            </tr>
          {/each}
        </tbody>
      </table>
    {/each}
  </div>
</div>
