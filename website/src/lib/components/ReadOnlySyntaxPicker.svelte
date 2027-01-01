<script lang="ts">
  import SyntaxWheelChip from '$lib/playground/SyntaxWheelChip.svelte'
  import type { SyntaxViewId } from '$lib/editor/syntax-options'

  let { source, onChange }: { source: string; onChange: (text: string | null, syntaxId?: SyntaxViewId) => void } = $props()
  let syntax = $state<SyntaxViewId>('disp')
  let fallback = $state(false)

  $effect(() => {
    const id = syntax
    const original = source
    fallback = false
    onChange(null, 'disp')
    if (id === 'disp') return
    let cancelled = false
    void import('$lib/editor/syntax-view').then(({ projectDispToView }) => {
      if (cancelled) return
      const view = projectDispToView(original, id)
      fallback = view.fallback
      if (!fallback) onChange(view.text, id)
    }).catch(() => {
      if (!cancelled) fallback = true
    })
    return () => { cancelled = true }
  })
</script>

<SyntaxWheelChip value={syntax} onSelect={id => syntax = id} />
{#if fallback}<span role="status">View unavailable. Showing Disp.</span>{/if}
