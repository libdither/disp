#!/usr/bin/env tsx
/// Extracts the real 2-Category of Disp from `core/` and `lib/` using Disp's parser
/// (`website/src/lib/editor/parse.ts`) plus verified `.opt.disp` rewrites and native compiler refinements.
/// Writes `website/src/lib/status/category-data.json`.

import fs from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { parseItems } from '../src/lib/editor/parse.ts'

const __dirname = path.dirname(fileURLToPath(import.meta.url))
const REPO_ROOT = path.resolve(__dirname, '../..')
const OUT_FILE = path.resolve(__dirname, '../src/lib/status/category-data.json')
const COUNTS_FILE = path.resolve(__dirname, '../src/lib/status/status-counts.json')
const GRAPH_FILE = path.resolve(__dirname, '../src/lib/status/graph-data.json')

type ObjKind = 'ground' | 'repr' | 'functor' | 'effect' | 'proof' | 'machine' | 'hub'
type MorphKind = 'equiv' | 'opt' | 'functor' | 'fn'

export interface CatObject {
  id: string
  kind: ObjKind
  stratum: number
  file: string
  equivClass: string | null
  degree: number
  inCore: boolean
}

export interface CatMorphism {
  name: string
  dom: string
  cod: string
  kind: MorphKind
  file: string
  typeSig: string
  twoCellIds: string[]
}

export interface CatHomBundle {
  id: string
  dom: string
  cod: string
  kind: MorphKind
  count: number
  label: string
  morphisms: { name: string; file: string; typeSig: string }[]
  twoCellIds: string[]
}

export interface CatTwoCell {
  id: string
  name: string
  category: 'repr-codec' | 'opt-rewrite' | 'equiv-transport' | 'jit-refinement' | 'eq-law'
  dom: string
  cod: string
  trust: 'PROVED' | 'TESTED'
  speedup: string
  witness: string
  file: string
  square: {
    tl: string
    tr: string
    bl: string
    br: string
    top: string
    bot: string
    left: string
    right: string
  }
  specCode: string
  optCode: string
}

function walkDisp(dir: string): string[] {
  const full = path.join(REPO_ROOT, dir)
  const out: string[] = []
  const visit = (d: string) => {
    for (const e of fs.readdirSync(d, { withFileTypes: true })) {
      const p = path.join(d, e.name)
      if (e.isDirectory()) visit(p)
      else if (e.name.endsWith('.disp') && !e.name.endsWith('.test.disp')) {
        out.push(path.relative(REPO_ROOT, p).replace(/\\/g, '/'))
      }
    }
  }
  if (fs.existsSync(full)) visit(full)
  return out.sort()
}

function headName(e: any): string | null {
  if (!e) return null
  if (e.tag === 'var') return e.name
  if (e.tag === 'proj') {
    const t = headName(e.target)
    return t ? `${t}.${e.field}` : e.field
  }
  if (e.tag === 'app') return headName(e.f)
  if (e.tag === 'type') return `Type_${e.level ?? 0}`
  return null
}

function exprShort(e: any, depth = 0): string {
  if (!e || depth > 5) return '…'
  switch (e.tag) {
    case 'var': return e.name
    case 'leaf': return '()'
    case 'nat': return String(e.value)
    case 'str': return `"${e.value}"`
    case 'type': return `Type_${e.level ?? 0}`
    case 'proj': return `${exprShort(e.target, depth + 1)}.${e.field}`
    case 'app': {
      if (e.f?.tag === 'var' && e.f.name === 'Implicit' && e.x?.tag === 'binder') {
        const ps = (e.x.params ?? []).map((p: any) => p.name ?? '_').join(', ')
        return `[${ps}] ${exprShort(e.x.body, depth + 1)}`
      }
      return `${exprShort(e.f, depth + 1)}(${exprShort(e.x, depth + 1)})`
    }
    case 'binder': {
      const ps = (e.params ?? []).map((p: any) =>
        p.type ? (p.name ? `(${p.name}: ${exprShort(p.type, depth + 1)})` : exprShort(p.type, depth + 1)) : (p.name ?? '_')
      )
      return `${ps.join(' -> ')} -> ${exprShort(e.body, depth + 1)}`
    }
    default: return e.tag ?? '?'
  }
}

function unwrapBinder(e: any): { implicits: string[]; doms: string[]; cod: string; codNode: any } {
  const implicits: string[] = []
  const doms: string[] = []
  let cur = e
  while (cur) {
    if (cur.tag === 'app' && cur.f?.tag === 'var' && cur.f.name === 'Implicit' && cur.x?.tag === 'binder') {
      for (const p of cur.x.params ?? []) implicits.push(p.name ?? '_')
      cur = cur.x.body
      continue
    }
    if (cur.tag === 'binder') {
      for (const p of cur.params ?? []) {
        const dt = p.type ? (headName(p.type) ?? p.type.tag) : (p.name ?? 'Type')
        doms.push(dt)
      }
      cur = cur.body
      continue
    }
    break
  }
  return { implicits, doms, cod: headName(cur) ?? cur?.tag ?? '?', codNode: cur }
}

function cleanObjName(raw: string | null): string | null {
  if (!raw) return null
  if (raw === 'binder' || raw === 'app' || raw === 'leaf' || raw === '?' || raw === 'Any' || raw === 'A' || raw === 'B' || raw === 'C' || raw === 'M' || raw === 'F' || raw === 'X' || raw === 'Y' || raw === 'S' || raw === 'T' || raw === 'E' || raw === 'R') return null
  if (raw.startsWith('Type') || raw.startsWith('SetType') || raw.startsWith('K.')) return null
  if (raw.includes('.')) {
    const last = raw.split('.').pop()!
    if (/^[A-Z]/.test(last)) return last
    return null
  }
  if (!/^[A-Z][A-Za-z0-9_]*$/.test(raw)) return null
  return raw
}

const REPR_SET = new Set(['BinNat', 'U64', 'SnocList', 'DiffList'])
const FUNCTOR_SET = new Set(['List', 'Option', 'OptionT', 'Result', 'Either', 'EitherT', 'Pair', 'NonEmpty', 'Stream', 'WList', 'BTree'])
const EFFECT_SET = new Set(['Early', 'Free', 'Effect', 'Handler', 'Lens', 'Prism', 'Equiv', 'Path', 'Verdict', 'Claim', 'Ending'])
const MACHINE_SET = new Set(['Machine', 'WInstr', 'Step', 'Poll', 'Syn', 'Val', 'RunMachine', 'MFrame', 'CST', 'ModuleAST'])
const GROUND_SET = new Set(['Nat', 'Bool', 'Str', 'Ordering', 'Unit'])

function classifyObj(id: string): { kind: ObjKind; stratum: number } {
  if (id === 'Tree') return { kind: 'hub', stratum: 3 }
  if (REPR_SET.has(id)) return { kind: 'repr', stratum: 0 }
  if (GROUND_SET.has(id)) return { kind: 'ground', stratum: 0 }
  if (FUNCTOR_SET.has(id)) return { kind: 'functor', stratum: 1 }
  if (EFFECT_SET.has(id)) return { kind: 'effect', stratum: 2 }
  if (MACHINE_SET.has(id)) return { kind: 'machine', stratum: 3 }
  if (id.startsWith('T_') || id.endsWith('Law') || id.startsWith('Is')) return { kind: 'proof', stratum: 2 }
  return { kind: 'ground', stratum: 1 }
}

function main() {
  const checkOnly = process.argv.includes('--check')
  const files = [...walkDisp('core'), ...walkDisp('lib')]
  const rawObjects = new Map<string, { file: string }>()
  const morphisms: CatMorphism[] = []
  const optEntries: { name: string; file: string; line: number; snippet: string }[] = []
  let eqProofCount = 0
  let optProofCount = 0

  const parseErrors: { file: string; message: string }[] = []
  for (const file of files) {
    const src = fs.readFileSync(path.join(REPO_ROOT, file), 'utf8')
    const lines = src.split('\n')
    const isOpt = file.endsWith('.opt.disp')
    let items: any[]
    try {
      items = parseItems(src, file) as any[]
    } catch (err) {
      parseErrors.push({ file, message: err instanceof Error ? err.message : String(err) })
      continue
    }

    for (const it of items) {
      if (it.tag !== 'field' || !it.name) continue
      const nm: string = it.name
      const ty = it.type
      const val = it.value

      if (isOpt) {
        if (nm.includes('.') || nm === 'sizes_upto' || nm === 'all_zero' || nm === 'degree') {
          const ln = (it.line ?? 1) - 1
          const snippet = lines.slice(Math.max(0, ln), Math.min(lines.length, ln + 3)).join('\n').trim()
          optEntries.push({ name: nm, file, line: it.line ?? 1, snippet })
        } else if (nm.startsWith('pf_') || nm.startsWith('T_')) {
          optProofCount++
        }
        continue
      }

      const vh = headName(val)
      if (vh?.startsWith('Enum.') || vh === 'enum_adt' || vh?.startsWith('Record.') || vh?.startsWith('Effect.')) {
        const cn = cleanObjName(nm)
        if (cn && !rawObjects.has(cn)) rawObjects.set(cn, { file })
      }
      if (!ty) continue

      const u = unwrapBinder(ty)
      const ch = headName(u.codNode)
      const sig = exprShort(ty)

      if (ch === 'Type' || ch?.startsWith('Type_')) {
        const cn = cleanObjName(nm)
        if (cn && !rawObjects.has(cn)) rawObjects.set(cn, { file })
        continue
      }

      if (ch === 'Equiv' || ch === 'QuotMap' || ch === 'Prism' || ch === 'Lens' || ch === 'Iso') {
        let a: string | null = null
        let b: string | null = null
        if (u.codNode?.tag === 'app' && u.codNode.f?.tag === 'app') {
          a = cleanObjName(headName(u.codNode.f.x))
          b = cleanObjName(headName(u.codNode.x))
        }
        if (a && b) {
          morphisms.push({
            name: nm,
            dom: a,
            cod: b,
            kind: ch === 'Equiv' || ch === 'Iso' || ch === 'QuotMap' ? 'equiv' : 'functor',
            file,
            typeSig: sig,
            twoCellIds: [],
          })
          if (!rawObjects.has(a)) rawObjects.set(a, { file })
          if (!rawObjects.has(b)) rawObjects.set(b, { file })
        }
        continue
      }

      if (ch === 'Eq' || ch === 'Path' || nm.startsWith('pf_') || nm.startsWith('thm_') || nm.startsWith('T_')) {
        eqProofCount++
        continue
      }

      if (u.doms.length > 0) {
        const dom = u.doms.map(cleanObjName).find(Boolean) ?? null
        const cod = cleanObjName(u.cod)
        if (dom && cod) {
          const isFunctorMap =
            (FUNCTOR_SET.has(dom) || EFFECT_SET.has(dom)) &&
            (FUNCTOR_SET.has(cod) || EFFECT_SET.has(cod)) &&
            (u.implicits.length > 0 || nm.includes('.and_then') || nm.includes('.map') || nm.includes('.bimap') || nm.includes('.ok_or') || nm.includes('.filter') || nm.includes('.or') || nm.includes('Early.'))
          morphisms.push({
            name: nm,
            dom,
            cod,
            kind: isFunctorMap ? 'functor' : 'fn',
            file,
            typeSig: sig,
            twoCellIds: [],
          })
          if (!rawObjects.has(dom)) rawObjects.set(dom, { file })
          if (!rawObjects.has(cod)) rawObjects.set(cod, { file })
        }
      }
    }
  }

  // Ensure key GraphStore / representation / effect objects exist
  for (const [id, file] of [
    ['U64', 'lib/wasm/u64.disp'],
    ['DiffList', 'lib/search/repr_difflist.disp'],
    ['Early', 'lib/early.disp'],
    ['Option', 'lib/option.disp'],
    ['Result', 'lib/result.disp'],
    ['Either', 'lib/either.disp'],
    ['List', 'lib/list.disp'],
    ['Nat', 'lib/nat.disp'],
    ['Bool', 'lib/bool.disp'],
    ['Machine', 'lib/meta/machine.disp'],
    ['Verdict', 'lib/meta/verdict.disp'],
    ['ModuleAST', 'core/kernel.disp'],
  ] as const) {
    if (!rawObjects.has(id)) rawObjects.set(id, { file })
  }

  // Curated verified 2-cells (real `.opt.disp` rewrites + representation codecs + Cranelift refinements)
  const twoCells: CatTwoCell[] = [
    {
      id: 'tc:nat-u64',
      name: 'Nat.add ⇒ Wasm.add_checked',
      category: 'repr-codec',
      dom: 'Nat',
      cod: 'U64',
      trust: 'PROVED',
      speedup: '7,500×–1.6M× (6 ns)',
      witness: 'certify_u64_codec (lib/wasm/proofs.disp)',
      file: 'lib/wasm/proofs.disp',
      square: {
        tl: 'Nat × Nat', tr: 'Nat', bl: 'U64 × U64', br: 'U64',
        top: 'Nat.add (Peano spec)', bot: 'Wasm.add_checked (ovf trap)',
        left: 'nat_to_u64 ≃', right: 'u64_to_nat ≃',
      },
      specCode: 'rec add : Nat -> Nat -> Nat := {a, b} => if (is_zero(a)) { b } else { succ(add(nat_pred(a), b)) }',
      optCode: 'WInstr.AddU64 (Cranelift native JIT) with overflow trap → exact Peano fallback',
    },
    {
      id: 'tc:nat-opt',
      name: 'Nat.opt (add · dbl · sat_sub · chk_sub)',
      category: 'opt-rewrite',
      dom: 'Nat',
      cod: 'Nat',
      trust: 'PROVED',
      speedup: '4 verified .opt.disp rewrites',
      witness: 'pf_nat_add · pf_nat_dbl · pf_nat_sat_sub · pf_nat_chk_sub',
      file: 'lib/nat.opt.disp',
      square: {
        tl: 'Nat × Nat', tr: 'Nat', bl: 'Nat × Nat', br: 'Nat',
        top: 'Nat.{add, dbl, sub} (spec)', bot: 'nat_*_fast (lib/nat.opt.disp)',
        left: 'id', right: 'id',
      },
      specCode: 'lib/nat.disp :: Nat.add, Nat.dbl, Nat.saturating_sub, Nat.checked_sub',
      optCode: 'lib/nat.opt.disp :: guard-checked verified replacements (pf_nat_add, pf_nat_dbl, …)',
    },
    {
      id: 'tc:nat-binnat',
      name: 'Nat ≃ BinNat Transport',
      category: 'equiv-transport',
      dom: 'Nat',
      cod: 'BinNat',
      trust: 'PROVED',
      speedup: 'O(n) → O(log n) arithmetic',
      witness: 'bin_equiv : Equiv(Nat, BinNat)',
      file: 'lib/search/repr_binnat.disp',
      square: {
        tl: 'Nat', tr: 'Nat', bl: 'BinNat', br: 'BinNat',
        top: 'Nat.dbl (unary O(n))', bot: 'bin_dbl (bit-shift O(1))',
        left: 'to_bin ≃', right: 'from_bin ≃',
      },
      specCode: 'bin_equiv : Equiv(Nat, BinNat)   // lib/search/repr_binnat.disp',
      optCode: 'conjugate(bin_equiv, bin_dbl) == Nat.dbl  (transported across isomorphism)',
    },
    {
      id: 'tc:list-difflist',
      name: 'List.rev ⇒ DiffList / rev_acc',
      category: 'repr-codec',
      dom: 'List',
      cod: 'DiffList',
      trust: 'PROVED',
      speedup: '11.8×–581× (O(n²) → O(n))',
      witness: 'T_dl_append_equiv · pf_rev (lib/list.opt.disp)',
      file: 'lib/search/laws.disp',
      square: {
        tl: 'List(A)', tr: 'List(A)', bl: 'DiffList(A)', br: 'List(A)',
        top: 'List.rev (append spec)', bot: 'rev_acc / DiffList (O(n))',
        left: 'dl_from ≃', right: 'dl_to ≃',
      },
      specCode: 'rec rev : List(Nat) -> List(Nat) := {xs} => if (xs.is_nil) { [] } else { List.append(rev(xs.tail), [xs.head]) }  // O(n²)',
      optCode: 'rev_fast(xs) = rev_acc(xs, [])  [proved via pf_rev + T_rev_inv + e-graph DiffList]',
    },
    {
      id: 'tc:list-snoc',
      name: 'List ≃ SnocList Isomorphism',
      category: 'equiv-transport',
      dom: 'List',
      cod: 'SnocList',
      trust: 'PROVED',
      speedup: 'O(n) → O(1) snoc append',
      witness: 'snoc_equiv : Equiv(List(Nat), SnocList)',
      file: 'lib/search/repr_difflist.disp',
      square: {
        tl: 'List(Nat)', tr: 'List(Nat)', bl: 'SnocList', br: 'SnocList',
        top: 'List.snoc (O(n) traversal)', bot: 'Snoc(xs, x) (O(1) ctor)',
        left: 'list_to_snoc ≃', right: 'snoc_to_list ≃',
      },
      specCode: 'snoc_equiv : Equiv(List(Nat), SnocList)  // lib/search/repr_difflist.disp',
      optCode: 'snoc_to_list(Snoc(xs, x)) == List.append(snoc_to_list(xs), [x])',
    },
    {
      id: 'tc:list-opt',
      name: 'List.opt (10 verified rewrites)',
      category: 'opt-rewrite',
      dom: 'List',
      cod: 'List',
      trust: 'PROVED',
      speedup: '10 guard-verified .opt.disp rewrites',
      witness: 'pf_rev · pf_map · pf_filter · pf_app · pf_flatten · pf_len',
      file: 'lib/list.opt.disp',
      square: {
        tl: 'List(A)', tr: 'List(B)', bl: 'List(A)', br: 'List(B)',
        top: 'List.{map, filter, append, rev, flatten}', bot: '*_fast (lib/list.opt.disp)',
        left: 'id', right: 'id',
      },
      specCode: 'lib/list.disp :: declarative structural recursion specs',
      optCode: 'lib/list.opt.disp :: 10 guard-proved fast implementations (all, any, contains, rev, …)',
    },
    {
      id: 'tc:growth-opt',
      name: 'Growth.opt (sizes_upto · degree · all_zero)',
      category: 'opt-rewrite',
      dom: 'List',
      cod: 'Nat',
      trust: 'PROVED',
      speedup: '3 accumulator-fused rewrites',
      witness: 'pf_sizes · pf_degree · pf_all_zero (lib/meta/growth.opt.disp)',
      file: 'lib/meta/growth.opt.disp',
      square: {
        tl: 'List(Nat)', tr: 'Nat', bl: 'List(Nat)', br: 'Nat',
        top: 'degree / sizes_upto (spec)', bot: 'degree_fast / sizes_fast',
        left: 'id', right: 'id',
      },
      specCode: 'lib/meta/growth.disp :: polynomial degree & growth-size specs',
      optCode: 'lib/meta/growth.opt.disp :: accumulator-passing fast versions + T_sizes_inv proof',
    },
    {
      id: 'tc:x86-elf64',
      name: 'U64 / FO IR ⇒ Native x86-64 ELF64',
      category: 'jit-refinement',
      dom: 'U64',
      cod: 'Machine',
      trust: 'PROVED',
      speedup: 'Zero-libc ELF64 · certified U64/F64 across 10 pure-Disp CLBG tasks',
      witness: 'lib/x86/verify.disp & lib/x86/proofs_tv.disp',
      file: 'lib/x86/elf64.disp',
      square: {
        tl: 'FO IR (Disp AST)', tr: 'U64 / Bytes', bl: 'x86-64 Machine', br: 'ELF64 Binary',
        top: 'x86/eval.disp (ISA spec)', bot: 'lib/x86/elf64.disp (native encoder)',
        left: 'x86/lower.disp', right: 'verify.disp',
      },
      specCode: 'lib/x86/eval.disp :: reference x86-64 semantics & lowering proofs',
      optCode: 'lib/x86/elf64.disp :: zero-libc x86-64 ELF64 lowering + translation validation',
    },
    {
      id: 'tc:kernel-cache',
      name: 'check_cert ⇒ Verified Module Cache (.disp-cache)',
      category: 'jit-refinement',
      dom: 'ModuleAST',
      cod: 'Verdict',
      trust: 'PROVED',
      speedup: 'Persistent content-addressed ModArt cache',
      witness: 'Merkle SHA-256 + core/kernel.lock.json',
      file: 'core/kernel.disp',
      square: {
        tl: 'ModuleAST', tr: 'Verdict', bl: 'Cached ModArt', br: 'Verified Verdict',
        top: 'check_cert (core/kernel.disp)', bot: 'lib/frontend/mod_cache.disp',
        left: 'hash_deps', right: 'seal_batch',
      },
      specCode: 'core/kernel.disp :: check_cert (751-LOC Lean/Rocq-proved kernel)',
      optCode: 'lib/frontend/mod_cache.disp :: content-addressed verified module cache',
    },
    {
      id: 'tc:sym-machine',
      name: 'm_advance ⇒ Native disp-boot Accelerator',
      category: 'jit-refinement',
      dom: 'Tree',
      cod: 'Machine',
      trust: 'TESTED',
      speedup: 'Native register-stack dispatch in disp-boot',
      witness: 'disp:Machine.advance ~ boot/disp-boot/src/machine.rs',
      file: 'core/sym_machine.disp',
      square: {
        tl: 'Tree (Env × Term)', tr: 'Machine (Val)', bl: 'Arena Handle', br: 'Hash-Consed Val',
        top: 'lib/meta/machine.disp :: m_advance', bot: 'boot/disp-boot/src/machine.rs',
        left: 'recognize_machine', right: 'intern_result',
      },
      specCode: 'core/sym_machine.disp & lib/meta/machine.disp :: symbolic tree machine',
      optCode: 'boot/disp-boot/src/machine.rs :: native m_advance step loop over hash-consed arena',
    },
    {
      id: 'tc:early-unify',
      name: 'Option / Result ⇒ Early Effect Unification',
      category: 'eq-law',
      dom: 'Result',
      cod: 'Early',
      trust: 'PROVED',
      speedup: 'Unified let? / unless / scoped return',
      witness: 'Prism lifting + Handler composition (lib/early.disp)',
      file: 'lib/early.disp',
      square: {
        tl: 'Option(A) / Result(A, E)', tr: 'Option(B) / Result(B, E)', bl: 'Free(Early, A)', br: 'Free(Early, B)',
        top: 'opt_and_then / result_and_then', bot: 'Early.run (handle + Prism lift)',
        left: 'Early.ret / lift', right: 'Early.handler',
      },
      specCode: 'lib/option.disp & lib/result.disp :: nested match / and_then chains',
      optCode: 'lib/early.disp :: algebraic Early effect with `+` union & Prism lifting',
    },
  ]

  // Inject the structural equivalence / opt / JIT arrows into the morphism table so they appear cleanly as filterable edges
  const syntheticMorphs: CatMorphism[] = [
    { name: 'u64_codec', dom: 'Nat', cod: 'U64', kind: 'equiv', file: 'lib/wasm/u64.disp', typeSig: 'Codec(Nat, U64)', twoCellIds: ['tc:nat-u64'] },
    { name: 'dl_equiv', dom: 'List', cod: 'DiffList', kind: 'equiv', file: 'lib/search/laws.disp', typeSig: 'Equiv(List(A), DiffList(A))', twoCellIds: ['tc:list-difflist'] },
    { name: 'Nat.opt (4)', dom: 'Nat', cod: 'Nat', kind: 'opt', file: 'lib/nat.opt.disp', typeSig: 'Nat.add · dbl · sat_sub · chk_sub', twoCellIds: ['tc:nat-opt'] },
    { name: 'List.opt (10)', dom: 'List', cod: 'List', kind: 'opt', file: 'lib/list.opt.disp', typeSig: 'List.rev · map · filter · append · …', twoCellIds: ['tc:list-opt'] },
    { name: 'Growth.opt (3)', dom: 'List', cod: 'Nat', kind: 'opt', file: 'lib/meta/growth.opt.disp', typeSig: 'sizes_upto · degree · all_zero', twoCellIds: ['tc:growth-opt'] },
    { name: 'x86-64 ELF64', dom: 'U64', cod: 'Machine', kind: 'opt', file: 'lib/x86/elf64.disp', typeSig: 'FO IR -> x86-64 ELF64 (verified)', twoCellIds: ['tc:x86-elf64'] },
    { name: 'check_cert', dom: 'ModuleAST', cod: 'Verdict', kind: 'opt', file: 'core/kernel.disp', typeSig: 'ModuleAST -> Verdict (cached)', twoCellIds: ['tc:kernel-cache'] },
    { name: 'm_advance', dom: 'Tree', cod: 'Machine', kind: 'opt', file: 'boot/disp-boot/src/machine.rs', typeSig: 'Tree -> Machine (native step loop)', twoCellIds: ['tc:sym-machine'] },
    { name: 'Option.ok_or', dom: 'Option', cod: 'Result', kind: 'functor', file: 'lib/result.disp', typeSig: 'Option(A) -> E -> Result(A, E)', twoCellIds: ['tc:early-unify'] },
    { name: 'Early.lift', dom: 'Result', cod: 'Early', kind: 'functor', file: 'lib/early.disp', typeSig: 'Result(A, E) -> Early(A)', twoCellIds: ['tc:early-unify'] },
    { name: 'Either.to_result', dom: 'Either', cod: 'Result', kind: 'functor', file: 'lib/either.disp', typeSig: 'Either(L, R) -> Result(R, L)', twoCellIds: ['tc:early-unify'] },
  ]

  // Link parsed `bin_equiv` & `snoc_equiv` to their 2-cells
  for (const m of morphisms) {
    if (m.name === 'bin_equiv') m.twoCellIds.push('tc:nat-binnat')
    if (m.name === 'snoc_equiv') m.twoCellIds.push('tc:list-snoc')
  }

  const allMorphisms = [...morphisms, ...syntheticMorphs]

  // Build Equivalence classes via union-find over `equiv` edges
  const parent = new Map<string, string>()
  const find = (x: string): string => {
    let r = x
    while (parent.has(r) && parent.get(r) !== r) r = parent.get(r)!
    return r
  }
  const union = (a: string, b: string) => {
    const ra = find(a), rb = find(b)
    if (ra !== rb) parent.set(rb, ra)
  }
  for (const m of allMorphisms) {
    if (m.kind === 'equiv' && m.dom !== m.cod) {
      if (!parent.has(m.dom)) parent.set(m.dom, m.dom)
      if (!parent.has(m.cod)) parent.set(m.cod, m.cod)
      union(m.dom, m.cod)
    }
  }
  const eqSizes = new Map<string, number>()
  for (const k of parent.keys()) {
    const r = find(k)
    eqSizes.set(r, (eqSizes.get(r) ?? 0) + 1)
  }

  // Compute degree & bundle hom-sets by (dom, cod, kind)
  const degree = new Map<string, number>()
  const bundleMap = new Map<string, CatHomBundle>()

  for (const m of allMorphisms) {
    degree.set(m.dom, (degree.get(m.dom) ?? 0) + 1)
    degree.set(m.cod, (degree.get(m.cod) ?? 0) + 1)
    const key = `${m.dom}|${m.cod}|${m.kind}`
    let b = bundleMap.get(key)
    if (!b) {
      b = {
        id: `hom:${m.dom}:${m.cod}:${m.kind}`,
        dom: m.dom,
        cod: m.cod,
        kind: m.kind,
        count: 0,
        label: '',
        morphisms: [],
        twoCellIds: [],
      }
      bundleMap.set(key, b)
    }
    b.count++
    if (b.morphisms.length < 24) {
      b.morphisms.push({ name: m.name, file: m.file, typeSig: m.typeSig })
    }
    for (const tc of m.twoCellIds) {
      if (!b.twoCellIds.includes(tc)) b.twoCellIds.push(tc)
    }
  }

  for (const b of bundleMap.values()) {
    if (b.kind === 'equiv') {
      b.label = `${b.morphisms[0]?.name ?? 'equiv'} (≃)`
    } else if (b.kind === 'opt') {
      b.label = b.morphisms[0]?.name ?? `opt (${b.count})`
    } else if (b.count === 1) {
      b.label = b.morphisms[0]!.name
    } else {
      const sample = b.morphisms.slice(0, 2).map(x => x.name.replace(/^[A-Z][a-z]+\./, '')).join(', ')
      b.label = `${sample} (${b.count})`
    }
  }

  const CORE_OBJ_IDS = new Set([
    'Nat', 'BinNat', 'U64', 'Bool', 'Str', 'Ordering',
    'List', 'SnocList', 'DiffList', 'Option', 'Result', 'Either', 'Pair', 'Stream',
    'Early', 'Verdict', 'Equiv', 'Path',
    'Machine', 'ModuleAST', 'Syn', 'Step', 'Poll', 'Tree',
  ])

  const objects: CatObject[] = []
  for (const [id, info] of rawObjects.entries()) {
    const deg = degree.get(id) ?? 0
    if (deg === 0 && !CORE_OBJ_IDS.has(id)) continue
    const cls = classifyObj(id)
    const root = parent.has(id) ? find(id) : null
    const eqClass = root && (eqSizes.get(root) ?? 0) > 1 ? `eq:${root}` : null
    objects.push({
      id,
      kind: cls.kind,
      stratum: cls.stratum,
      file: info.file,
      equivClass: eqClass,
      degree: deg,
      inCore: CORE_OBJ_IDS.has(id),
    })
  }
  objects.sort((a, b) => a.stratum - b.stratum || b.degree - a.degree || a.id.localeCompare(b.id))

  const homBundles = [...bundleMap.values()].sort((a, b) => b.count - a.count || a.id.localeCompare(b.id))

  const out = {
    generatedAt: new Date().toISOString(),
    stats: {
      filesParsed: files.length,
      totalObjects: objects.length,
      coreObjects: objects.filter(o => o.inCore).length,
      totalMorphisms: allMorphisms.length,
      homBundles: homBundles.length,
      optRewrites: optEntries.length,
      optProofs: optProofCount,
      eqProofs: eqProofCount,
      twoCells: twoCells.length,
    },
    objects,
    homBundles,
    twoCells,
    optEntries: optEntries.map(({ name, file, line }) => ({ name, file, line })),
  }

  const curatedFiles = [...new Set([...twoCells.map(c => c.file), ...syntheticMorphs.map(m => m.file)])]
  const missingCurated = curatedFiles.filter(f => !fs.existsSync(path.join(REPO_ROOT, f)))

  if (parseErrors.length > 0 || missingCurated.length > 0) {
    for (const e of parseErrors) {
      console.error(`category-data: editor parser failed on ${e.file}: ${e.message}`)
    }
    for (const f of missingCurated) {
      console.error(`category-data: curated repo path missing on disk: ${f}`)
    }
    process.exit(1)
  }

  if (checkOnly) {
    console.log(
      `category-data check ok: ${files.length} files parsed (0 skipped), ${curatedFiles.length} curated paths verified ` +
      `(${out.stats.totalObjects} objects, ${out.stats.totalMorphisms} morphisms)`
    )
    return
  }

  fs.mkdirSync(path.dirname(OUT_FILE), { recursive: true })
  fs.writeFileSync(OUT_FILE, JSON.stringify(out, null, 2) + '\n')
  const graph = JSON.parse(fs.readFileSync(GRAPH_FILE, 'utf8')) as { nodes?: { kind?: string }[] }
  const checkerCount = (graph.nodes ?? []).filter(n => n.kind === 'checker').length
  fs.writeFileSync(
    COUNTS_FILE,
    JSON.stringify({ checkerCount, categoryObjects: out.stats.totalObjects }, null, 2) + '\n',
  )
  console.log(
    `wrote ${path.relative(REPO_ROOT, OUT_FILE)}: ${out.stats.totalObjects} objects (${out.stats.coreObjects} core), ` +
    `${out.stats.totalMorphisms} morphisms in ${out.stats.homBundles} hom-bundles, ${out.stats.twoCells} featured 2-cells ` +
    `(${out.stats.optRewrites} .opt rewrites, ${out.stats.optProofs} opt proofs, ${out.stats.eqProofs} eq proofs)`
  )
}

main()
