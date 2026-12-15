<script lang="ts">
  import type { TestResult } from '$lib/disp/protocol'
  let { test }: { test: TestResult } = $props()
</script>

<details>
  <summary>Show tree values</summary>
  <div>Left <code>{test.lhs ?? '?'}</code></div>
  <div>Right <code>{test.rhs ?? '?'}</code></div>
</details>

<style>
  details { font-size: 0.8rem; color: var(--fg-muted); overflow-wrap: anywhere; }
  summary { cursor: pointer; padding-block: 0.35rem; }
  code { white-space: pre-wrap; }
  div { margin-bottom: 0.4rem; }
</style>
