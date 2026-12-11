/// Browser-safe barrel exports for Disp's cross-platform IO executor (`src/io/`).
/// Node.js callers needing `NodeIoHost` / `createNodeIoHost` import `./node.js`.

export {
  CapabilityGuardedHost,
  DEFAULT_STDIO_CAPS,
  ALL_IO_CAPS,
  IoExitSignal,
  IoCapabilityError,
  normalizeVirtualPath,
  isPathWithinRoots,
  type IoPlatform,
  type IoFileStat,
  type IoHttpResponse,
  type IoExecResult,
  type IoCapabilities,
  type IoHost,
} from "./host.js"

export { MemoryIoHost, type MemoryIoHostOptions } from "./memory.js"
export { RecordingIoHost, ReplayIoHost, type IoTraceEntry } from "./replay.js"
export {
  executeDispEffTree,
  executeDispMain,
  executeWasmWithIo,
  findMainDecl,
  type DispIoResult,
  type DispEffExecOptions,
  type DispTreeCodec,
  type WasmIoResult,
} from "./executor.js"
