<script>
  // Middle pane, coverage view: per institution in the filter, the
  // course-years, those with a plan, how the plan years were assigned, and
  // the most common reasons for a missing plan; with a query or ticked
  // sections, also the course-years that match (their total is the counts
  // line's); or the share of the plan versions that have each section (what a
  // section search can see; not the search). Counts list their courses; while
  // a match test is on the list shows only matching courses, so then only the
  // matching counts are links (2026-12-11).
  import { coverage, sectionCoverage } from '../data/trend.js'
  import { num, pct } from './format.js'
  import { local, reasonLabel, t } from './i18n.js'

  let { model, f = $bindable(), meta, planSections, matches, queryOn, onpick } = $props()

  const bySection = $derived(f.cov === 'sections')
  // the query or the Sections filter (model.js `planTest`); while a search
  // runs, nothing matches yet
  const matchOn = $derived(queryOn ? !!matches : !!(f.sec?.length && planSections))
  // once per change of the filters (not of the query), when shown
  const secs = $derived(bySection && planSections ? sectionCoverage(model, f, planSections) : null)
  // a section share: its courses (institution and the sections filter) in the
  // list; not a link with a query, which the list would also apply
  function pickSection(institution, code) {
    f.sec = [code]
    onpick({ inst: institution })
  }

  const inst = $derived(new Map(meta.institutions.map((i) => [i.code, i])))
  const rows = $derived(coverage(model, f, queryOn ? matches : null, planSections))
  const total = $derived(
    rows.reduce((t, r) => ({ n: t.n + r.n, withPlan: t.withPlan + r.withPlan, matching: t.matching + r.matching }), { n: 0, withPlan: 0, matching: 0 }),
  )
  // plan_year_basis (data/codes.csv): label and tooltip
  const BASIS = { url: ['cov.url', 'cov.urlTitle'], current: ['cov.current', 'cov.currentTitle'] }
  const secName = (x) => local(x, 'label')
</script>

<div class="trend">
  <h3>{t('cov.title')}</h3>
  <p class="note sub">
    {matchOn && !bySection ? t('cov.introQ') : t('cov.intro')}{matchOn ? '' : ` ${t('cov.click')}`}
    <label><input type="radio" bind:group={f.cov} value="plans" /> {t('cov.reasons')}</label>
    <label><input type="radio" bind:group={f.cov} value="sections" /> {t('cov.bySection')}</label>
  </p>
  {#if bySection}
    <p class="note sub">
      {t('cov.sec1')}
      (<em>{t('cov.in')}{#if f.in}{' '}{secName(meta.sections.find((x) => x.code === f.in) ?? {}).toLowerCase()}{/if}</em>
      {t('cov.above')}, {t('cov.orPrefix')} <code>outcomes:</code>) {t('cov.sec2')}{#if !planSections}{' '}{t('cv.loadingSections')}{/if}
      {queryOn ? '' : t('cov.secClick')}
      {t('cov.noSearch')}
    </p>
  {/if}
  <table class="progs cov">
    <thead>
      <tr>
        <th>{t('cov.inst')}</th>
        <th class="num">{t('cov.cy')}</th>
        <th class="num">{t('cov.withPlan')}</th>
        <th class="num">{t('cov.share')}</th>
        {#if matchOn && !bySection}
          <th class="num" title={t('cov.matchingTitle')}>{t('cov.matching')}</th>
          <th class="num" title={t('cov.matchShareTitle')}>{t('cov.matchShare')}</th>
        {/if}
        {#if bySection}
          <th class="num" title={t('cov.versionsTitle')}>{t('cov.versions')}</th>
          {#each meta.sections as x (x.code)}
            <th class="num" class:cur={f.in === x.code} title="{secName(x)} ({x.query}:)">{secName(x)}</th>
          {/each}
        {:else}
          <th title={t('cov.planYearsTitle')}>{t('cov.planYears')}</th>
          <th>{t('cov.common')}</th>
        {/if}
      </tr>
    </thead>
    <tbody>
      {#each rows as r (r.institution)}
        {@const i = inst.get(r.institution)}
        <tr>
          <td title={i?.institution_name}>{r.institution.toUpperCase()}</td>
          {#each [r.n, r.withPlan] as k, j (j)}
            <td class="num">
              {#if matchOn}{num(k)}{:else}<button class="link" onclick={() => onpick({ inst: r.institution })}>{num(k)}</button>{/if}
            </td>
          {/each}
          <td class="num">{pct(r.withPlan, r.n)}</td>
          {#if matchOn && !bySection}
            <td class="num">{#if r.matching}<button class="link" onclick={() => onpick({ inst: r.institution })}>{num(r.matching)}</button>{:else}0{/if}</td>
            <td class="num">{pct(r.matching, r.withPlan)}</td>
          {/if}
          {#if bySection}
            {@const sc = secs?.rows.get(r.institution)}
            <td class="num">{sc ? num(sc.plans) : ''}</td>
            {#each meta.sections as x (x.code)}
              {@const k = sc?.has.get(x.code) ?? 0}
              <td class="num" class:cur={f.in === x.code} class:low={sc?.plans && k < sc.plans / 2}>
                {#if sc?.plans && queryOn}{pct(k, sc.plans)}{:else if sc?.plans}<button
                    class="link"
                    title={t('cov.cellTitle', { k: num(k), n: num(sc.plans), s: secName(x).toLowerCase() })}
                    onclick={() => pickSection(r.institution, x.code)}>{pct(k, sc.plans)}</button
                  >{/if}
              </td>
            {/each}
          {:else}
            {@const b = BASIS[i?.plan_year_basis]}
            <td class:flag={i?.plan_year_basis === 'current'} title={b ? `${t(b[1])} (${i.plan_year_basis})` : undefined}
              >{b ? t(b[0]) : (i?.plan_year_basis ?? '')}{i?.plan_year_basis === 'current' ? '*' : ''}</td
            >
            <td class="reasons">
              {#each r.reasons.slice(0, 3) as [reason, n], k (reason)}{k ? ' · ' : ''}<span title={reason ?? undefined}
                  >{reasonLabel(reason)} <span class="note">{num(n)}</span></span
                >{/each}{#if r.reasons.length > 3}{' · …'}{/if}
            </td>
          {/if}
        </tr>
      {/each}
    </tbody>
    <tfoot>
      <tr>
        <th>{t('cov.all')}</th>
        <th class="num">{num(total.n)}</th>
        <th class="num">{num(total.withPlan)}</th>
        <th class="num">{pct(total.withPlan, total.n)}</th>
        {#if matchOn && !bySection}
          <th class="num">{num(total.matching)}</th>
          <th class="num">{pct(total.matching, total.withPlan)}</th>
        {/if}
        {#if bySection}
          <th class="num">{secs ? num(secs.total.plans) : ''}</th>
          {#each meta.sections as x (x.code)}
            <th class="num" class:cur={f.in === x.code}
              >{secs ? pct(secs.total.has.get(x.code) ?? 0, secs.total.plans) : ''}</th
            >
          {/each}
        {:else}
          <th colspan="2"></th>
        {/if}
      </tr>
    </tfoot>
  </table>
  {#if !bySection && rows.some((r) => inst.get(r.institution)?.plan_year_basis === 'current')}
    <p class="note sub">{t('cov.foot')}</p>
  {/if}
</div>
