<script module lang="ts">
  // Shared by the dots and the compare page's tooltips: one entry per clause
  // of the survey files' "1 · ½† · 0 · ?" strings.
  const WORD: Record<string, string> = {
    '1': 'met',
    '½': 'halfway',
    '0': 'not met',
    '?': 'open, scored 0',
    '—': 'not applicable'
  }
  export interface Clause {
    v: string // '1' | '½' | '0' | '?' | '—'
    route?: string // a ½ names the half-credit condition it takes: '½(contracts)'
    word: string // the state in words, the ½ route and † qualifier spelled out
  }
  /// A clause definition reads `(a) **short label** — full criterion`; split it.
  export function splitClause(text: string): { key: string; label: string; detail: string } {
    const m = text.match(/^\((\w)\)\s*\*\*(.+?)\*\*\s*—\s*(.*)$/)
    return m ? { key: `(${m[1]})`, label: m[2], detail: m[3] } : { key: '', label: text, detail: '' }
  }

  export function parseClauses(clauses: string): Clause[] {
    return clauses
      .split('·')
      .map((t) => t.trim())
      .filter(Boolean)
      .map((t) => {
        const knowledge = t.includes('†')
        const m = t.replace('†', '').trim().match(/^(.+?)(?:\(([^)]+)\))?$/)
        const v = m?.[1].trim() ?? t
        const route = m?.[2]
        const word =
          (WORD[v] ?? v) + (route ? ` (${route})` : '') + (knowledge ? ' (from general knowledge)' : '')
        return { v, route, word }
      })
  }
</script>

<script lang="ts">
  // One dot per grading clause, so a glance shows how much of an axis is met
  // and a hover shows which clause is missing. Input is the survey files'
  // clause string ("1 · ½† · 0 · ?"): filled = met, half-filled = halfway,
  // empty = not met, dashed = open (?, scored 0), a dash = not applicable.
  interface Props {
    clauses: string
    labels?: string[] // the axis's clause definitions, one native tooltip each
    size?: number // dot diameter in px
    titles?: boolean // off where a custom tooltip already covers the figure
  }
  let { clauses, labels = [], size = 9, titles = true }: Props = $props()

  const dots = $derived(
    parseClauses(clauses).map((c, i) => ({
      ...c,
      cls: c.v === '1' ? 'met' : c.v === '½' ? 'half' : c.v === '?' ? 'open' : c.v === '—' ? 'na' : 'no',
      title: titles ? (labels[i] ? `${splitClause(labels[i]).label} — ${c.word}` : c.word) : undefined
    }))
  )
  const summary = $derived(`clauses: ${dots.map((d) => WORD[d.v] ?? d.v).join(', ')}`)
</script>

<span class="clause-dots" style:--dot-sz="{size}px" role="img" aria-label={summary}>
  {#each dots as d, i (i)}
    <i class="dot {d.cls}" title={d.title}></i>
  {/each}
</span>

<style>
  .clause-dots {
    display: inline-flex;
    align-items: center;
    gap: calc(var(--dot-sz, 9px) * 0.32);
    vertical-align: middle;
    line-height: 0;
  }
  .dot {
    display: inline-block;
    width: var(--dot-sz, 9px);
    height: var(--dot-sz, 9px);
    box-sizing: border-box;
    border-radius: 50%;
    border: 1.4px solid var(--fg-faint);
    flex: none;
  }
  .dot.met {
    background: var(--accent);
    border-color: var(--accent);
  }
  .dot.half {
    border-color: var(--accent);
    background: linear-gradient(90deg, var(--accent) 50%, transparent 50%);
  }
  .dot.open {
    border-style: dashed;
  }
  .dot.na {
    border: 0;
    border-radius: 1px;
    height: 1.5px;
    background: var(--fg-faint);
  }
</style>
