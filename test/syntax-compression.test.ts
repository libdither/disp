import { resolve } from "node:path"
import { describe, expect, it } from "vitest"
import { runFile } from "../src/run.js"
import {
  canonicalAstJson,
  compressCompact,
  compressDense,
  decompressCompact,
  decompressDense,
  decompressDenseWithMeta,
  estimateBpeTokens,
  runCorpusBenchmark,
} from "../scripts/bench-syntax-compression.js"

const REPO_ROOT = resolve(__dirname, "..")

describe("Reversible Compact & LLM-Dense .disp Dialects + Corpus Compression", () => {
  it("runs lib/syntax/vm.test.disp (CST equivalence + FNoNewline + FPeekBalanced + FOptLit + 5-dialect BiSyn ring)", () => {
    const res = runFile(resolve(REPO_ROOT, "lib/syntax/vm.test.disp"))
    expect(res.tests).toBeGreaterThanOrEqual(44)
    expect(res.failed).toEqual([])
  }, 120_000)

  it("round-trips Human-Compact projection (#raw header, elided : Tree, \\x -> b, if c ? t : e)", () => {
    const sample = [
      "// sample module",
      "raw id : Tree := {x} => x",
      "raw pick :: {a : Tree, b : Tree} -> Tree :=> if (a == 0) { b } else { a }",
      "raw pair_swap := {x, y} => pair(y, x)",
    ].join("\n")

    const cmp = compressCompact(sample)
    expect(cmp.startsWith("#raw\n")).toBe(true)
    expect(cmp).toContain("\\x ->")
    expect(cmp).toContain("\\x, y ->")
    expect(cmp).toContain("if a == 0 ? b : a")
    expect(cmp).not.toContain(": Tree")
    expect(cmp.length).toBeLessThan(sample.length)

    const back = decompressCompact(cmp)
    expect(canonicalAstJson(back, "compact-back")).toBe(canonicalAstJson(sample, "sample"))
  })

  it("round-trips LLM-Dense projection (sigils + repeated-ident aliases + @id item markers)", () => {
    const sample = [
      "raw helper_long_name := {arg_val} => if (arg_val == 0) { 1 } else { helper_long_name(arg_val) }",
      "raw caller_long_name := {arg_val} => helper_long_name(helper_long_name(arg_val))",
      "raw test_entry := caller_long_name(helper_long_name(0))",
    ].join("\n")

    const dns = compressDense(sample, { retainItemIds: false, useAliases: true })
    expect(dns).toContain("#raw\n")
    expect(dns).toContain("@a ")
    expect(dns.length).toBeLessThan(sample.length * 0.7)
    expect(estimateBpeTokens(dns)).toBeLessThan(estimateBpeTokens(sample))
    expect(canonicalAstJson(decompressDense(dns), "dense-back")).toBe(canonicalAstJson(sample, "sample"))

    const dnsId = compressDense(sample, { retainItemIds: true, useAliases: true })
    const res = decompressDenseWithMeta(dnsId)
    expect(res.itemIds).toEqual([0, 1, 2])
    expect(res.aliasCount).toBeGreaterThanOrEqual(1)
    expect(canonicalAstJson(res.source, "dense-id-back")).toBe(canonicalAstJson(sample, "sample"))
  })

  it("achieves 100% lossless AST round-trip and substantial compression across the entire core/ + lib/ corpus", () => {
    const summary = runCorpusBenchmark(REPO_ROOT)
    const { totals, fileCount } = summary

    expect(fileCount).toBeGreaterThanOrEqual(100)
    expect(totals.compactPassCount).toBe(fileCount)
    expect(totals.densePassCount).toBe(fileCount)
    expect(totals.denseIdPassCount).toBe(fileCount)

    // Measured byte & BPE token savings
    const compactByteSave = (totals.rawBytes - totals.compactBytes) / totals.rawBytes
    const compactTokSave = (totals.rawTokens - totals.compactTokens) / totals.rawTokens
    const denseByteSave = (totals.rawBytes - totals.denseBytes) / totals.rawBytes
    const denseTokSave = (totals.rawTokens - totals.denseTokens) / totals.rawTokens
    const denseIdByteSave = (totals.rawBytes - totals.denseIdBytes) / totals.rawBytes
    const gzipSave = (totals.rawGzipCorpus - totals.compactGzipCorpus) / totals.rawGzipCorpus

    expect(compactByteSave).toBeGreaterThan(0.2)
    expect(compactTokSave).toBeGreaterThan(0.2)
    expect(denseByteSave).toBeGreaterThan(0.45)
    expect(denseTokSave).toBeGreaterThan(0.25)
    expect(denseIdByteSave).toBeGreaterThan(0.45)
    expect(gzipSave).toBeGreaterThan(0.25)
  }, 120_000)
})
