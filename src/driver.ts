/// Impure host driver (`src/driver.ts`) — thin Node-default facade over Disp's general
/// cross-platform IO executor (`src/io/executor.ts` + `src/io/node.ts`).
///
/// Preserves the exact static + operational soundness contract:
///   - `main` must carry a verified `Eff` annotation (`main : Eff io_row X := ...`)
///   - every performed op's effect must be in the declared row (`label_in_row`)
///   - every op argument must be closed (`is_closed`)
///   - every performed op must be permitted by the active `IoHost` / `IoCapabilities`

import type { Tree } from "./eval/eager.js"
import type { Session } from "./eval/types.js"
import type { Decl } from "./compile.js"
import {
  DEFAULT_STDIO_CAPS,
  executeDispMain,
  findMainDecl,
  type DispEffExecOptions,
  type DispIoResult,
  type IoCapabilities,
  type IoHost,
} from "./io/index.js"
import { createNodeIoHost } from "./io/node.js"

export type DriveResult = DispIoResult

export interface DriveMainOptions {
  /** Custom cross-platform `IoHost` (e.g. `MemoryIoHost`, `RecordingIoHost`, `ReplayIoHost`). */
  host?: IoHost
  /** Capability policy when using the default `NodeIoHost` (defaults to `DEFAULT_STDIO_CAPS`). */
  capabilities?: IoCapabilities
  /** Allow driving an unannotated `main` built with `lib/io.disp` (default: false — requires verified `Eff`). */
  allowUntypedMain?: boolean
  /** Safety cap on total performed IO operations. */
  maxOps?: number
  /** Optional custom `(effect/op)` handlers (e.g. `Runtime/read_profile`). */
  extraOps?: DispEffExecOptions["extraOps"]
}

export function findMain(decls: Decl[]): Extract<Decl, { kind: "Def" }> | undefined {
  return findMainDecl(decls)
}

export async function driveMain(
  session: Session<Tree>,
  decls: Decl[],
  opts: DriveMainOptions = {},
): Promise<DriveResult> {
  const host = opts.host ?? createNodeIoHost(opts.capabilities ?? DEFAULT_STDIO_CAPS)
  return executeDispMain(session, decls, host, {
    allowUntypedMain: opts.allowUntypedMain,
    maxOps: opts.maxOps,
    extraOps: opts.extraOps,
  })
}
