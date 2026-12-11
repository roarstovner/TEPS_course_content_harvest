<script>
  // A setting of a view as segmented buttons with a visible label: radio
  // inputs (one tab stop, the arrow keys move) styled as a row of buttons
  // (app.css `.seg`; the view header pattern, 2026-12-11).
  let { label, name, options, value = $bindable() } = $props() // options: [[value, text, title?], ...]
</script>

<span class="seg" role="radiogroup" aria-label={label}>
  <span aria-hidden="true">{label}</span>
  {#each options as [v, text, title] (v)}
    <label {title}><input class="sr" type="radio" {name} value={v} bind:group={value} /><span>{text}</span></label>
  {/each}
</span>
