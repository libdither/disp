<script lang="ts">
  import { onMount } from 'svelte'

  let seconds = $state(0)
  onMount(() => {
    const start = performance.now()
    const timer = setInterval(() => seconds = Math.floor((performance.now() - start) / 1000), 1000)
    return () => clearInterval(timer)
  })
</script>

<span>{seconds}s</span>
