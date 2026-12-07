// Unified T_0-rooted provenance model shared across:
//   - module typechecking (`src/elab/verify-cache.ts`, `src/elab/driver.ts`)
//   - runtime Wasm morphism registration (`src/eval/wasm-eval.ts`)
//   - persisted refinement views (`src/opt/store.ts`)
//
// Every artifact carries a `TrustTier` ordered from strongest (`t0-root`) to
// weakest (`unverified`), plus an optional `ProvenanceRecord` anchoring its
// Merkle certification chain back to a pinned hash in `core/kernel.lock.json`.

/// Canonical trust level for any verification or refinement artifact in Disp.
export type TrustTier =
  | "t0-root"      // directly checked by a Lean 4 + Rocq 9 pinned tree in `core/kernel.lock.json`
  | "t1-certified" // checked by a Disp checker or refinement whose soundness proof verified back to `t0-root`
  | "ts-validated" // validated by a host TypeScript checker/replay pass (not pure-kernel end-to-end)
  | "bounded"      // bounded / fuzz / differential testing only
  | "unverified"   // no verified soundness chain to `t0-root`

/// Sub-lattice used for module verification records.
export type ModuleProvenanceTier = "t0-root" | "t1-certified" | "unverified"

/// Legacy / refinement-store certification kind (maps 1-to-1 into `TrustTier`).
export type CertKind = "kernel-certified" | "ts-validated" | "bounded-exhaustive"

/// A single pinned algebraic-effect handler layer in `core/kernel.lock.json`.
export interface HandlerEntry {
  name: string
  hash: string
}

/// Composed handler stack manifest anchored in `core/kernel.lock.json`.
export interface HandlerStackProvenance {
  /// Named stack (`"H_PURE"` | `"H_BASE"` | `"H_IND"` | `"H_FULL"` | `"custom"`).
  name: string
  /// Merkle SHA-256 of the composed handler tree executed by `check_module_eff`.
  stackHash: string
  /// Ordered individual handler layers (outermost -> `h_fail`), each pinned in `core/kernel.lock.json`.
  handlers: HandlerEntry[]
  /// Pinned `stack_of_row` SHA-256 from `core/kernel.lock.json` when `name === "custom"`.
  stackOfRowHash?: string
}

/// Canonical provenance record anchoring an artifact back to `core/kernel.lock.json`.
export interface ProvenanceRecord {
  tier: TrustTier
  /// Ordered Merkle SHA-256 chain from the pinned `t0` root to the executed checker/view:
  /// `[t0RootHash, ...intermediateCertHashes, targetHash]`. Empty when `unverified`.
  certChain: string[]
  /// Pinned `core/kernel.lock.json` hash anchoring `certChain[0]` (present iff `isKernelTrusted(tier)`).
  rootLockHash?: string
  /// Pinned algebraic-effect handler stack verified by `check_module_eff` (when checked via effect core).
  handlerStack?: HandlerStackProvenance
  /// Informational SHA-256 of the UNTRUSTED cert-generator that synthesized the `Eff` proofs (NOT in TCB).
  certGeneratorHash?: string
}

/// True iff `tier` is backed by a formal proof chain rooted at `core/kernel.lock.json`.
export function isKernelTrusted(tier: TrustTier): boolean {
  return tier === "t0-root" || tier === "t1-certified"
}

/// Numeric rank for comparing trust tiers (higher = stronger trust).
export function trustTierRank(tier: TrustTier): number {
  switch (tier) {
    case "t0-root": return 4
    case "t1-certified": return 3
    case "ts-validated": return 2
    case "bounded": return 1
    case "unverified": return 0
  }
}

/// Map a refinement/Wasm `CertKind` into the unified `TrustTier`.
/// When `kernelTrusted` is false (e.g. stale or missing `verifiedByKernelHash`), a
/// `"kernel-certified"` claim downgrades to `"unverified"`.
export function trustTierOfCertKind(kind: CertKind, kernelTrusted = true): TrustTier {
  if (kind === "kernel-certified") return kernelTrusted ? "t1-certified" : "unverified"
  if (kind === "ts-validated") return "ts-validated"
  return "bounded"
}

/// Map a unified `TrustTier` back to the refinement/Wasm `CertKind` vocabulary.
export function certKindOfTrustTier(tier: TrustTier): CertKind {
  if (tier === "t0-root" || tier === "t1-certified") return "kernel-certified"
  if (tier === "ts-validated") return "ts-validated"
  return "bounded-exhaustive"
}

/// Build a unified `ProvenanceRecord` from a refinement view's `CertKind` and kernel hash.
export function provenanceFromCertKind(
  kind: CertKind,
  targetHash: string,
  verifiedByKernelHash?: string,
  expectedKernelHash?: string,
): ProvenanceRecord {
  const kernelOk = kind === "kernel-certified"
    && verifiedByKernelHash != null
    && (expectedKernelHash == null || verifiedByKernelHash === expectedKernelHash)
  const tier = trustTierOfCertKind(kind, kernelOk)
  if (isKernelTrusted(tier) && verifiedByKernelHash) {
    return {
      tier,
      certChain: [verifiedByKernelHash, targetHash],
      rootLockHash: verifiedByKernelHash,
    }
  }
  return { tier, certChain: [] }
}
