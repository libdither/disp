<script lang="ts">
  import WheelPicker from '$lib/components/WheelPicker.svelte'
  import { SYNTAX_VIEWS, SYNTAX_VIEW_ORDER, type SyntaxViewId } from '$lib/editor/syntax-options'

  interface Props {
    value: SyntaxViewId
    views?: readonly SyntaxViewId[]
    onScrubStart?: () => boolean | void
    onScrub?: (position: number) => void
    onScrubEnd?: (target: SyntaxViewId) => void
    onSelect: (target: SyntaxViewId) => void
  }

  let { value, views = SYNTAX_VIEW_ORDER, onScrubStart, onScrub, onScrubEnd, onSelect }: Props = $props()
  const items = $derived(views.map(id => {
    const meta = SYNTAX_VIEWS.find(v => v.id === id)!
    return {
      id,
      label: `${meta.group === 'skin' ? 'Skin' : 'View'}: ${meta.label}`,
      summary: meta.summary,
      group: meta.group
    }
  }))
</script>

<WheelPicker
  {value}
  {items}
  ariaLabel="Syntax view"
  chipTitle="Switch syntax view (click to expand · drag or scroll)"
  accented={value !== 'disp'}
  compact
  stayOpen
  {onScrubStart}
  {onScrub}
  {onScrubEnd}
  {onSelect}
/>
