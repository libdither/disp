/// The raw record is also the input to the Status builder. Durations are in µs and RSS in KiB.
export type Sample = [wallUs: number, peakRssKiB: number, cpuUs: number]
export interface Workload {
  key: string
  name: string
  category: "startup" | "numeric" | "allocation" | "text-io"
  isClbg: boolean
  sourceFile: string
  params: string
  cliArg: string
  workers: number
  cWorkers?: number
  cEntry?: string
}

export interface NativeRecord extends Workload {
  sourceSha256: string
  binarySha256: string
  cBinarySha256?: string
  stdinSha256?: string
  stdoutSha256: string
  dispGzBytes: number
  elfBytes: number
  sampleOutput: string
  samples: Sample[]
  cSamples?: Sample[]
}

export interface NativeRun {
  version: 2
  recordedAt: string
  revision: string
  harnessSha256: string
  compilerSha256: string
  machine: {
    cpu: string
    logicalCpus: number
    cThreads?: number
    system: string
    compiler: string
    flags: string[]
    node: string
  }
  warmups: number
  order: "alternating, Disp first"
  units: "wall us, peak RSS KiB, CPU us"
  records: NativeRecord[]
}

export const tasks = [
  "helloworld", "fannkuchredux", "pidigits", "mandelbrot", "spectralnorm",
  "nbody", "fasta", "binarytrees", "revcomp", "knucleotide", "regexredux",
]

function sorted(xs: number[]) {
  return [...xs].sort((a, b) => a - b)
}

function median(xs: number[]) {
  const values = sorted(xs)
  return (values[Math.floor((values.length - 1) / 2)]! + values[Math.floor(values.length / 2)]!) / 2
}

function percentile(ordered: number[], fraction: number) {
  return ordered[Math.ceil(ordered.length * fraction) - 1]!
}

/// Deterministic paired bootstrap. Resample the same index on both sides to preserve shared load.
function ratioInterval(disp: number[], c: number[]): [number, number] {
  let seed = 1
  const ratios: number[] = []
  for (let i = 0; i < 2000; i++) {
    const indices = disp.map(() => {
      seed = (seed * 48271) % 2147483647
      return Math.floor(seed / 2147483647 * disp.length)
    })
    ratios.push(median(indices.map(j => disp[j]!)) / median(indices.map(j => c[j]!)))
  }
  const ordered = sorted(ratios)
  return [percentile(ordered, 0.025), percentile(ordered, 0.975)].map(x => +x.toFixed(3)) as [number, number]
}

function stats(samples: Sample[]) {
  if (!samples.length || samples.some(s => s.length !== 3 || !s.every(v => Number.isSafeInteger(v) && v >= 0) || !s[0])) {
    throw new Error("Invalid native sample")
  }
  const times = samples.map(s => s[0] / 1000)
  const ordered = sorted(times)
  const maxRssKb = Math.max(...samples.map(s => s[1]))
  return {
    times,
    medianMs: +median(times).toFixed(4),
    minMs: ordered[0]!,
    p90Ms: percentile(ordered, 0.9),
    maxRssKb,
    maxRssMb: +(maxRssKb / 1024).toFixed(2),
  }
}

export function summarize(record: NativeRecord) {
  const { samples, cSamples, sourceSha256, binarySha256, cBinarySha256, stdinSha256, stdoutSha256, ...meta } = record
  const hashes = [sourceSha256, binarySha256, stdoutSha256]
  if (cSamples) hashes.push(cBinarySha256 ?? "")
  if (["revcomp", "knucleotide", "regexredux"].includes(meta.key)) hashes.push(stdinSha256 ?? "")
  if (!hashes.every(h => /^[a-f0-9]{64}$/.test(h)) || (cSamples && cSamples.length !== samples.length)) {
    throw new Error(`Missing verification or unpaired samples for ${record.key}`)
  }
  const { times, ...disp } = stats(samples)
  const c = cSamples && stats(cSamples)
  return {
    ...meta, reps: samples.length, verified: true, ...disp,
    ...(c && {
      cMedianMs: c.medianMs, cMinMs: c.minMs, cP90Ms: c.p90Ms, cMaxRssMb: c.maxRssMb,
      ratioVsC: +(disp.medianMs / c.medianMs).toFixed(4),
      ratio95: ratioInterval(times, c.times),
    }),
  }
}

export function matchedResults(run: NativeRun) {
  if (run.version !== 2 || run.records.length !== tasks.length || !run.recordedAt || !run.machine?.compiler ||
      !/^[a-f0-9]{40}$/.test(run.revision) || ![run.harnessSha256, run.compilerSha256].every(h => /^[a-f0-9]{64}$/.test(h))) throw new Error("Incomplete native run")
  return tasks.map(key => {
    const record = run.records.find(r => r.key === key)
    if (!record?.cSamples || record.samples.length < 30 || record.isClbg !== (key !== "helloworld")) {
      throw new Error(`Missing matched native measurements for ${key}`)
    }
    return summarize(record)
  })
}

/// The timer prints samples in execution order. Restore the pairs before resampling.
export function parseSamples(output: string, reps: number, paired: boolean) {
  const rows = output.trim().split("\n")
  if (rows.length !== reps * (paired ? 2 : 1)) throw new Error("Unexpected sample count")
  const samples: Sample[] = []
  const cSamples: Sample[] | undefined = paired ? [] : undefined
  for (const [i, row] of rows.entries()) {
    const fields = row.split(" ").map(Number)
    if (fields.length !== 3 || !fields.every(x => Number.isSafeInteger(x) && x >= 0) || !fields[0]) {
      throw new Error("Invalid timer output")
    }
    const [ns, rss, cpu] = fields
    const isC = i % 4 === 1 || i % 4 === 2
    const target = cSamples && isC ? cSamples : samples
    target.push([Math.round(ns! / 1000), rss!, cpu!])
  }
  return { samples, cSamples }
}
