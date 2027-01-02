/// Lightweight, zero-dependency syntax highlighter for benchmark source viewers.
/// Uses a strictly O(n) scanner for non-Disp languages and delegates canonical `.disp`
/// files (up to `MAX_DISP_HIGHLIGHT_CHARS`) to `highlightDisp`, styled with global `.hl-*` classes (`app.css`).

import { highlightDisp } from '../editor/highlight'
import type { SyntaxViewId } from '../editor/syntax-options'

export type HighlightClass =
  | 'comment'
  | 'string'
  | 'number'
  | 'kw'
  | 'op'
  | 'punct'
  | 'atom'
  | 'type'
  | 'fn'
  | 'var'

export interface HighlightToken {
  cls: HighlightClass | null
  text: string
}

interface LangSpec {
  lineComment?: string | string[]
  blockComment?: [string, string]
  nestedBlock?: boolean
  hashDirective?: boolean
  tripleStrings?: boolean
  backtickStrings?: boolean
  zigMultilineStrings?: boolean
  rustRawStrings?: boolean
  singleQuoteString?: boolean
  charOrLifetime?: 'rust' | 'ml' | 'char'
  colonAtoms?: boolean
  atAnnotations?: boolean
  identPrime?: boolean
  identBang?: boolean
  lispIdent?: boolean
  caseInsensitive?: boolean
  pascalTypes?: boolean
  keywords: Set<string>
  types: Set<string>
  atoms: Set<string>
}

const MAX_HIGHLIGHT_CHARS = 150_000
const MAX_DISP_HIGHLIGHT_CHARS = 30_000

const wordSet = (s: string) => new Set(s.trim().split(/\s+/).filter(Boolean))

const C_LIKE_ATOMS = wordSet('true false null nullptr nil NULL None Some Ok Err self Self this super')
const NUM_RE = /(?:0[xX][0-9a-fA-F_]+|0[bB][01_]+|0[oO][0-7_]+|[0-9][0-9_]*(?:\.[0-9][0-9_]*)?(?:[eE][+-]?[0-9_]+)?)(?:[uUiIfF](?:8|16|32|64|128|size)|[uUlLfFdDmM]+)?/y
const WS_RE = /[ \t\r\n]+/y
const IDENT_STD_RE = /[A-Za-z_][A-Za-z0-9_]*/y
const IDENT_PRIME_RE = /[A-Za-z_][A-Za-z0-9_']*/y
const IDENT_BANG_RE = /[A-Za-z_][A-Za-z0-9_]*[!?]?/y
const IDENT_LISP_RE = /[A-Za-z_+\-*/<>=!?&:$%][A-Za-z0-9_+\-*/<>=!?&:$%.]*/y
const MULTI_OP_RE = /===|!==|<<=|>>=|\.\.=|\.\.\.|\.\.|::|=>|->|<-|<=|>=|==|!=|&&|\|\||:=|\+=|-=|\*=|\/=|%=|&=|\|=|\^=|<<|>>|\|>|\*\*|\/\/|>>%|\*%/y

const LANG_RUST: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  nestedBlock: true,
  rustRawStrings: true,
  charOrLifetime: 'rust',
  identBang: true,
  keywords: wordSet(
    'as async await break const continue crate dyn else enum extern fn for if impl in let loop match mod move mut pub ref return static struct trait type unsafe use where while yield machine reaches ensures requires invariant',
  ),
  types: wordSet('bool char str i8 i16 i32 i64 i128 isize u8 u16 u32 u64 u128 usize f32 f64 Vec String Box Option Result HashMap HashSet BTreeMap Slice'),
  atoms: C_LIKE_ATOMS,
}

const LANG_C: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  hashDirective: true,
  charOrLifetime: 'char',
  keywords: wordSet(
    'alignas alignof auto break case catch class concept const consteval constexpr constinit continue co_await co_return co_yield decltype default delete do else enum explicit export extern final for friend goto if inline mutable namespace new noexcept operator override private protected public register requires restrict return sizeof static static_assert static_cast dynamic_cast reinterpret_cast const_cast struct switch template typename typedef typeid union unsigned using virtual volatile while __global__ __device__ __host__ __shared__ __constant__ __forceinline__ __launch_bounds__ blockIdx blockDim threadIdx gridDim',
  ),
  types: wordSet(
    'void bool char short int long float double signed unsigned size_t ssize_t ptrdiff_t int8_t int16_t int32_t int64_t uint8_t uint16_t uint32_t uint64_t intptr_t uintptr_t FILE std string vector array span map unordered_map',
  ),
  atoms: C_LIKE_ATOMS,
}

const LANG_GO: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  backtickStrings: true,
  charOrLifetime: 'char',
  keywords: wordSet(
    'break case chan const continue default defer else fallthrough for func go goto if import interface map package range return select struct switch type var',
  ),
  types: wordSet(
    'any bool byte comparable complex64 complex128 error float32 float64 int int8 int16 int32 int64 rune string uint uint8 uint16 uint32 uint64 uintptr',
  ),
  atoms: wordSet('true false nil iota'),
}

const LANG_ZIG: LangSpec = {
  lineComment: '//',
  zigMultilineStrings: true,
  charOrLifetime: 'char',
  atAnnotations: true,
  keywords: wordSet(
    'addrspace align allowzero and asm async await break callconv catch comptime const continue defer else enum errdefer error export extern fn for if inline linksection noalias noinline nosuspend opaque or orelse packed pub resume return struct suspend switch test threadlocal try union unreachable usingnamespace var volatile while',
  ),
  types: wordSet(
    'bool void noreturn type anyerror anyframe anyopaque anytype comptime_int comptime_float c_char c_short c_ushort c_int c_uint c_long c_ulong c_longlong c_ulonglong f16 f32 f64 f80 f128 i8 i16 i32 i64 i128 isize u8 u16 u32 u64 u128 usize',
  ),
  atoms: wordSet('true false null undefined'),
}

const LANG_CSHARP: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  hashDirective: true,
  tripleStrings: true,
  charOrLifetime: 'char',
  keywords: wordSet(
    'abstract as async await base break case catch checked class const continue default delegate do else enum event explicit extern finally fixed for foreach goto if implicit in interface internal is lock namespace new operator out override params private protected public readonly record ref return sealed sizeof stackalloc static struct switch throw try typeof unchecked unsafe using var virtual volatile when where while yield',
  ),
  types: wordSet('bool byte sbyte char decimal double float int uint nint nuint long ulong short ushort object string void dynamic Task ValueTask Span ReadOnlySpan Memory List Dictionary'),
  atoms: C_LIKE_ATOMS,
}

const LANG_JAVA: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  tripleStrings: true,
  charOrLifetime: 'char',
  atAnnotations: true,
  keywords: wordSet(
    'abstract assert break case catch class const continue default do else enum extends final finally for goto if implements import instanceof interface native new package private protected public record return sealed static strictfp super switch synchronized this throw throws transient try var void volatile while yield when permits',
  ),
  types: wordSet('boolean byte char short int long float double void String Object Integer Long Double List Map Set ArrayList HashMap'),
  atoms: wordSet('true false null this super'),
}

const LANG_KOTLIN: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  nestedBlock: true,
  tripleStrings: true,
  charOrLifetime: 'char',
  atAnnotations: true,
  keywords: wordSet(
    'abstract actual annotation as break by catch class companion const constructor continue crossinline data do else enum expect external final finally for fun get if import in infix init inline inner interface internal is lateinit noinline object open operator out override package private protected public reified return sealed set super suspend tailrec this throw try typealias val var vararg when where while',
  ),
  types: wordSet('Any Boolean Byte Char Double Float Int Long Short String Unit Nothing Array IntArray DoubleArray ByteArray List MutableList Map HashMap'),
  atoms: wordSet('true false null this super'),
}

const LANG_JS: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  backtickStrings: true,
  singleQuoteString: true,
  keywords: wordSet(
    'abstract as async await break case catch class const continue debugger declare default delete do else enum export extends finally for from function get if implements import in instanceof interface keyof let module namespace new of override private protected public readonly return satisfies set static super switch this throw try type typeof var void while with yield',
  ),
  types: wordSet(
    'any bigint boolean never number object string symbol undefined unknown void Array Map Set Promise Record Float64Array Int32Array Uint8Array Uint32Array BigInt64Array Buffer',
  ),
  atoms: wordSet('true false null undefined NaN Infinity this super'),
}

const LANG_SWIFT: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  nestedBlock: true,
  tripleStrings: true,
  atAnnotations: true,
  keywords: wordSet(
    'actor as associatedtype async await break case catch class continue default defer deinit do else enum extension fallthrough fileprivate final for func guard if import in indirect infix init inout internal is lazy let mutating nonmutating open operator optional override precedencegroup prefix private protocol public repeat rethrows return self Self static struct subscript super switch throw throws try typealias unowned var weak where while',
  ),
  types: wordSet('Bool Character Double Float Float32 Float64 Int Int8 Int16 Int32 Int64 UInt UInt8 UInt16 UInt32 UInt64 String Void Any Array Dictionary Set UnsafeMutableBufferPointer'),
  atoms: wordSet('true false nil self Self super'),
}

const LANG_DART: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  tripleStrings: true,
  singleQuoteString: true,
  atAnnotations: true,
  keywords: wordSet(
    'abstract as assert async await base break case catch class const continue covariant default deferred do dynamic else enum export extends extension external factory final finally for get hide if implements import in interface is late library mixin new on operator part required rethrow return sealed set show static super switch sync this throw try typedef var void when while with yield',
  ),
  types: wordSet('bool double int num String Object dynamic void List Map Set Iterable Future Stream Uint8List Int32List Float64List'),
  atoms: wordSet('true false null this super'),
}

const LANG_D: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  nestedBlock: true,
  hashDirective: true,
  backtickStrings: true,
  charOrLifetime: 'char',
  atAnnotations: true,
  keywords: wordSet(
    'abstract alias align asm assert auto body break case cast catch class const continue debug default delegate delete deprecated do else enum export extern final finally for foreach foreach_reverse function goto if immutable import in inout interface invariant is lazy macro mixin module new nothrow out override package pragma private protected public pure ref return scope shared static struct super switch synchronized template this throw try typedef typeid typeof union unittest version volatile while with',
  ),
  types: wordSet('void bool byte ubyte short ushort int uint long ulong cent ucent float double real char wchar dchar string size_t ptrdiff_t'),
  atoms: wordSet('true false null this super'),
}

const LANG_ODIN: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  nestedBlock: true,
  backtickStrings: true,
  charOrLifetime: 'char',
  atAnnotations: true,
  keywords: wordSet(
    'align_of asm auto_cast bit_set break case cast context continue defer distinct do dynamic else enum fallthrough for foreign if import in map matrix not_in offset_of or_break or_continue or_else or_return package proc return size_of struct switch transmute type_of typeid union using when where',
  ),
  types: wordSet('bool b8 b16 b32 b64 i8 i16 i32 i64 i128 int u8 u16 u32 u64 u128 uint uintptr f16 f32 f64 rune string cstring rawptr any'),
  atoms: wordSet('true false nil'),
}

const LANG_BLOOD: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  nestedBlock: true,
  charOrLifetime: 'char',
  keywords: wordSet(
    'as async await break const continue deep effect else enum extern fn for handle handler if impl in let linear loop match mod module move mut op perform pub ref region resume return shallow static struct trait type unsafe use where while with',
  ),
  types: wordSet('bool char str i8 i16 i32 i64 i128 isize u8 u16 u32 u64 u128 usize f32 f64 Vec String Option Result'),
  atoms: C_LIKE_ATOMS,
}

const LANG_GLEAM: LangSpec = {
  lineComment: '//',
  keywords: wordSet('as assert case const echo else fn if import let opaque panic pub todo type use'),
  types: wordSet('Int Float String Bool BitArray List Result Option Nil'),
  atoms: wordSet('True False Ok Error Nil Some None'),
}

const LANG_DAFNY: LangSpec = {
  lineComment: '//',
  blockComment: ['/*', '*/'],
  charOrLifetime: 'char',
  keywords: wordSet(
    'abstract as assert assume by calc case class codatatype const constructor datatype decreases else ensures exists expect export extends forall fresh function ghost if import in include invariant is label lemma match method modifies module new old opaque open predicate reads refines returns requires reveal static then trait twin type var while witness yields',
  ),
  types: wordSet('bool char int nat real bv8 bv16 bv32 bv64 string seq set multiset map imap array object'),
  atoms: wordSet('true false null this'),
}

const LANG_PYTHON: LangSpec = {
  lineComment: '#',
  tripleStrings: true,
  singleQuoteString: true,
  atAnnotations: true,
  keywords: wordSet(
    'and as assert async await break case class continue def del elif else except finally for from global if import in is lambda match nonlocal not or pass raise return try while with yield',
  ),
  types: wordSet('int float str bool bytes bytearray list tuple dict set frozenset object type range slice memoryview'),
  atoms: wordSet('True False None self cls Ellipsis NotImplemented'),
}

const LANG_RUBY: LangSpec = {
  lineComment: '#',
  singleQuoteString: true,
  colonAtoms: true,
  identBang: true,
  keywords: wordSet(
    'abstract alias and begin break case class def defined? do else elsif end ensure enum extend for if in include lib macro module next not of or out pointerof private protected raise redo rescue require require_relative return select self struct super then type typeof union uninitialized unless until verbatim when while with yield',
  ),
  types: wordSet('Int Int8 Int16 Int32 Int64 UInt8 UInt16 UInt32 UInt64 Float32 Float64 Bool Char String Array Hash Slice Pointer Nil Void'),
  atoms: wordSet('true false nil self super'),
}

const LANG_ELIXIR: LangSpec = {
  lineComment: '#',
  tripleStrings: true,
  singleQuoteString: true,
  colonAtoms: true,
  identBang: true,
  keywords: wordSet(
    'after alias and case catch cond def defdelegate defexception defimpl defmacro defmacrop defmodule defoverridable defp defprotocol defstruct do else end fn for if import in not or quote raise receive require rescue try unless unquote use when with',
  ),
  types: wordSet('Enum Map List Tuple Kernel Stream Task Agent GenServer Binary Bitwise IO File System'),
  atoms: wordSet('true false nil ok error'),
}

const LANG_JULIA: LangSpec = {
  lineComment: '#',
  blockComment: ['#=', '=#'],
  nestedBlock: true,
  tripleStrings: true,
  charOrLifetime: 'char',
  atAnnotations: true,
  identBang: true,
  keywords: wordSet(
    'abstract baremodule begin break catch const continue do else elseif end export finally for function global if import in isa let local macro module mutable outer primitive quote return struct try type using where while',
  ),
  types: wordSet('Any Bool Char Int Int8 Int16 Int32 Int64 UInt UInt8 UInt16 UInt32 UInt64 Float32 Float64 String Vector Matrix Array Dict Set Tuple Ref Nothing Missing'),
  atoms: wordSet('true false nothing missing Inf NaN'),
}

const LANG_NIM: LangSpec = {
  lineComment: '#',
  blockComment: ['#[', ']#'],
  nestedBlock: true,
  tripleStrings: true,
  charOrLifetime: 'char',
  keywords: wordSet(
    'addr and as asm bind block break case cast concept const continue converter defer discard distinct div do elif else end enum except export finally for from func if import in include interface is isnot iterator let macro method mixin mod not notin object of or out proc ptr raise ref return shl shr static template try tuple type using var when while xor yield',
  ),
  types: wordSet('bool char string cstring int int8 int16 int32 int64 uint uint8 uint16 uint32 uint64 float float32 float64 byte seq array openArray pointer void'),
  atoms: wordSet('true false nil result'),
}

const LANG_PHP: LangSpec = {
  lineComment: ['//', '#'],
  blockComment: ['/*', '*/'],
  singleQuoteString: true,
  keywords: wordSet(
    'abstract and array as break callable case catch class clone const continue declare default do echo else elseif empty enddeclare endfor endforeach endif endswitch endwhile enum eval exit extends final finally fn for foreach function global goto if implements include include_once instanceof insteadof interface isset list match namespace new or print private protected public readonly require require_once return static switch throw trait try unset use var while xor yield',
  ),
  types: wordSet('int float string bool array object callable iterable mixed void never self parent static'),
  atoms: wordSet('true false null TRUE FALSE NULL'),
}

const LANG_PERL: LangSpec = {
  lineComment: '#',
  singleQuoteString: true,
  keywords: wordSet(
    'and cmp continue CORE do else elsif eq eval for foreach ge goto gt if last le local lt my ne next no or our package print redo ref require return say state sub unless until use wantarray while xor',
  ),
  types: wordSet('strict warnings utf8 integer bytes'),
  atoms: wordSet('undef true false'),
}

const LANG_SHELL: LangSpec = {
  lineComment: '#',
  singleQuoteString: true,
  backtickStrings: true,
  keywords: wordSet('case do done elif else esac fi for function if in local readonly return select then until while export source unset'),
  types: wordSet(''),
  atoms: wordSet('true false'),
}

const LANG_HASKELL: LangSpec = {
  lineComment: '--',
  blockComment: ['{-', '-}'],
  nestedBlock: true,
  charOrLifetime: 'char',
  identPrime: true,
  keywords: wordSet(
    'as case class data default deriving do else forall foreign hiding if import in infix infixl infixr instance let mdo module newtype of proc qualified rec then type where',
  ),
  types: wordSet('Int Int8 Int16 Int32 Int64 Word Word8 Word16 Word32 Word64 Integer Float Double Char Bool String ByteString Text Maybe Either IO ST Vector'),
  atoms: wordSet('True False Nothing Just Left Right EQ LT GT'),
}

const LANG_LEAN: LangSpec = {
  lineComment: '--',
  blockComment: ['/-', '-/'],
  nestedBlock: true,
  charOrLifetime: 'char',
  identPrime: true,
  keywords: wordSet(
    'abbrev axiom by calc class def deriving do else end example extends for fun have if import in inductive infix infixl infixr instance let match mutual namespace nomatch noncomputable open partial private protected return section set_option show structure syntax termination_by then theorem universe variable where with',
  ),
  types: wordSet('Nat Int Int8 Int16 Int32 Int64 UInt8 UInt16 UInt32 UInt64 USize Float Bool Char String ByteArray Array List Option IO Type Prop Sort'),
  atoms: wordSet('true false none some unit rfl'),
}

const LANG_LUA: LangSpec = {
  lineComment: '--',
  blockComment: ['--[[', ']]'],
  singleQuoteString: true,
  keywords: wordSet('and break do else elseif end for function goto if in local not or repeat return then until while'),
  types: wordSet('table string math io os bit jit ffi'),
  atoms: wordSet('true false nil'),
}

const LANG_ADA: LangSpec = {
  lineComment: '--',
  charOrLifetime: 'char',
  caseInsensitive: true,
  pascalTypes: false,
  keywords: wordSet(
    'abort abs abstract accept access aliased all and array at begin body case constant declare delay delta digits do else elsif end entry exception exit for function generic goto if in interface is limited loop mod new not of or others out overriding package pragma private procedure protected raise range record rem renames requeue return reverse select separate some subtype synchronized tagged task terminate then type until use when while with xor',
  ),
  types: wordSet('integer natural positive float long_float boolean character string duration unsigned_8 unsigned_16 unsigned_32 unsigned_64 integer_64'),
  atoms: wordSet('true false null'),
}

const LANG_ML: LangSpec = {
  lineComment: '//',
  blockComment: ['(*', '*)'],
  nestedBlock: true,
  charOrLifetime: 'ml',
  identPrime: true,
  keywords: wordSet(
    'and as assert asr begin class constraint do done downto else end exception external for fun function functor if in include inherit initializer land lazy let lor lsl lsr lxor match member method mod module mutable new nonrec object of open or override private rec ref sig struct then to try type val virtual when while with yield use seq',
  ),
  types: wordSet('int int32 int64 uint32 uint64 float double bool char byte string bytes unit list array option ref seq obj'),
  atoms: wordSet('true false None Some Ok Error null'),
}

const LANG_LISP: LangSpec = {
  lineComment: ';',
  blockComment: ['#|', '|#'],
  nestedBlock: true,
  lispIdent: true,
  caseInsensitive: true,
  pascalTypes: false,
  keywords: wordSet(
    'and begin case cond declare defconstant defmacro defparameter defstruct defun defvar define define-syntax do dotimes dolist else flet if labels lambda let let* letrec loop or progn prog1 quote set! setf setq the unless values when with-open-file import library module require provide struct for for/fold',
  ),
  types: wordSet('fixnum integer single-float double-float simple-array simple-vector string boolean cons list vector flonum fxvector'),
  atoms: wordSet('t nil #t #f true false'),
}

const LANG_FORTRAN: LangSpec = {
  lineComment: '!',
  singleQuoteString: true,
  caseInsensitive: true,
  pascalTypes: false,
  keywords: wordSet(
    'allocatable allocate assign associate block call case class close common contains continue cycle data deallocate do elemental else elseif elsewhere end enddo endif endmodule endprogram endsubroutine endfunction entry equivalence exit external forall format function go goto if implicit import in include inout intent interface intrinsic module namelist nullify only open operator optional out parameter pointer print private procedure program public pure read recursive result return rewind save select sequence stop subroutine target then to type use value volatile where while write',
  ),
  types: wordSet('integer real double precision complex logical character int8 int16 int32 int64 real32 real64 c_int c_double'),
  atoms: wordSet('.true. .false. .and. .or. .not. .eq. .ne. .lt. .le. .gt. .ge.'),
}

const LANG_ERLANG: LangSpec = {
  lineComment: '%',
  singleQuoteString: true,
  keywords: wordSet(
    'after and andalso band begin bnot bor bsl bsr bxor case catch cond div end fun if let maybe not of or orelse receive rem try when xor module export import compile record',
  ),
  types: wordSet('integer float atom binary bitstring list map tuple pid ref'),
  atoms: wordSet('true false ok error undefined'),
}

const LANG_BEND: LangSpec = {
  lineComment: '#',
  charOrLifetime: 'char',
  atAnnotations: true,
  keywords: wordSet(
    'as assert case def do else fork fold if import in is lambda let match open return try type with',
  ),
  types: wordSet(
    'Array Bool Char Data File IO List Maybe Nat Pair Result String Type U32 Unit',
  ),
  atoms: wordSet('True False Nil Con SNil SCon Done Fail None Some'),
}

const EXT_MAP: Record<string, LangSpec> = {
  '.rs': LANG_RUST,
  '.omg': LANG_RUST,
  '.rt': LANG_RUST,
  '.c': LANG_C,
  '.h': LANG_C,
  '.cc': LANG_C,
  '.cpp': LANG_C,
  '.cxx': LANG_C,
  '.hpp': LANG_C,
  '.go': LANG_GO,
  '.zig': LANG_ZIG,
  '.cs': LANG_CSHARP,
  '.java': LANG_JAVA,
  '.kt': LANG_KOTLIN,
  '.js': LANG_JS,
  '.mjs': LANG_JS,
  '.cjs': LANG_JS,
  '.jsx': LANG_JS,
  '.ts': LANG_JS,
  '.tsx': LANG_JS,
  '.swift': LANG_SWIFT,
  '.dart': LANG_DART,
  '.d': LANG_D,
  '.odin': LANG_ODIN,
  '.blood': LANG_BLOOD,
  '.bl': LANG_BLOOD,
  '.gleam': LANG_GLEAM,
  '.dfy': LANG_DAFNY,
  '.py': LANG_PYTHON,
  '.rb': LANG_RUBY,
  '.cr': LANG_RUBY,
  '.ex': LANG_ELIXIR,
  '.exs': LANG_ELIXIR,
  '.jl': LANG_JULIA,
  '.nim': LANG_NIM,
  '.php': LANG_PHP,
  '.pl': LANG_PERL,
  '.sh': LANG_SHELL,
  '.hs': LANG_HASKELL,
  '.lean': LANG_LEAN,
  '.lua': LANG_LUA,
  '.adb': LANG_ADA,
  '.ads': LANG_ADA,
  '.ml': LANG_ML,
  '.mli': LANG_ML,
  '.sml': LANG_ML,
  '.cml': LANG_ML,
  '.fs': LANG_ML,
  '.lisp': LANG_LISP,
  '.ss': LANG_LISP,
  '.scm': LANG_LISP,
  '.rkt': LANG_LISP,
  '.f90': LANG_FORTRAN,
  '.f95': LANG_FORTRAN,
  '.erl': LANG_ERLANG,
  '.bend': LANG_BEND,
  '.chpl': LANG_C,
  '.cu': LANG_C,
}

const SYNTAX_VIEW_MAP: Partial<Record<SyntaxViewId, LangSpec>> = {
  haskell: LANG_HASKELL,
  rust: LANG_RUST,
  python: LANG_PYTHON,
  scheme: LANG_LISP,
  elixir: LANG_ELIXIR,
  shell: LANG_SHELL,
}

const escHtml = (s: string): string =>
  s
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&#39;')

function resolveSpec(filename: string, syntaxHint?: SyntaxViewId | null): 'disp' | LangSpec | null {
  if (syntaxHint) {
    if (syntaxHint === 'disp') return 'disp'
    return SYNTAX_VIEW_MAP[syntaxHint] ?? null
  }
  const dot = filename.lastIndexOf('.')
  if (dot < 0) return null
  const ext = filename.slice(dot).toLowerCase()
  if (ext === '.disp') return 'disp'
  return EXT_MAP[ext] ?? null
}

function scanBlockComment(code: string, start: number, open: string, close: string, nested: boolean): number {
  const n = code.length
  let i = start + open.length
  let depth = 1
  while (i < n && depth > 0) {
    if (nested && code.startsWith(open, i)) {
      depth++
      i += open.length
    } else if (code.startsWith(close, i)) {
      depth--
      i += close.length
    } else {
      i++
    }
  }
  return i
}

function scanQuoted(code: string, start: number, quote: string, multiline: boolean): number {
  const n = code.length
  let i = start + 1
  while (i < n) {
    const ch = code[i]
    if (ch === '\\' && i + 1 < n) {
      i += 2
      continue
    }
    if (ch === quote) return i + 1
    if (!multiline && ch === '\n') return i
    i++
  }
  return n
}

function scanTripleQuoted(code: string, start: number, delim: string): number {
  const n = code.length
  let i = start + delim.length
  while (i < n) {
    if (code[i] === '\\' && i + 1 < n) {
      i += 2
      continue
    }
    if (code.startsWith(delim, i)) return i + delim.length
    i++
  }
  return n
}

function scanRustRawString(code: string, start: number): number | null {
  const n = code.length
  let i = start
  if (code[i] === 'b' && i + 1 < n && code[i + 1] === 'r') i += 2
  else if (code[i] === 'r') i += 1
  else return null
  let hashes = 0
  while (i < n && code[i] === '#') {
    hashes++
    i++
  }
  if (i >= n || code[i] !== '"') return null
  i++
  const close = '"' + '#'.repeat(hashes)
  const end = code.indexOf(close, i)
  return end < 0 ? n : end + close.length
}

function matchLineComment(code: string, i: number, lineComment: string | string[] | undefined): boolean {
  if (!lineComment) return false
  if (typeof lineComment === 'string') return code.startsWith(lineComment, i)
  return lineComment.some(prefix => code.startsWith(prefix, i))
}

function isWordBoundaryBefore(code: string, i: number): boolean {
  if (i <= 0) return true
  const prev = code.charCodeAt(i - 1)
  return !(
    (prev >= 65 && prev <= 90) ||
    (prev >= 97 && prev <= 122) ||
    (prev >= 48 && prev <= 57) ||
    prev === 95 ||
    prev === 58
  )
}

export function tokenizeCode(
  code: string,
  filename: string,
  syntaxHint?: SyntaxViewId | null,
): HighlightToken[] {
  const resolved = resolveSpec(filename, syntaxHint)
  if (!resolved || resolved === 'disp' || code.length === 0) {
    return code ? [{ cls: null, text: code }] : []
  }
  const spec = resolved
  const tokens: HighlightToken[] = []
  const n = code.length
  const identRe = spec.lispIdent
    ? IDENT_LISP_RE
    : spec.identPrime
      ? IDENT_PRIME_RE
      : spec.identBang
        ? IDENT_BANG_RE
        : IDENT_STD_RE

  const push = (cls: HighlightClass | null, text: string) => {
    if (!text) return
    const prev = tokens[tokens.length - 1]
    if (prev && prev.cls === cls) prev.text += text
    else tokens.push({ cls, text })
  }

  let i = 0
  let lineStart = true
  while (i < n) {
    const ch = code[i]!

    // Whitespace
    if (ch === ' ' || ch === '\t' || ch === '\r' || ch === '\n') {
      WS_RE.lastIndex = i
      const m = WS_RE.exec(code)!
      const text = m[0]
      push(null, text)
      if (text.includes('\n')) lineStart = true
      i += text.length
      continue
    }

    // Block comment (checked before line comment for e.g. Lua `--[[` vs `--` and Julia `#=` vs `#`).
    // In ML/F#, `(*)` is the multiply operator rather than a block comment opener.
    if (spec.blockComment && code.startsWith(spec.blockComment[0], i) && !(spec === LANG_ML && code.startsWith('(*)', i))) {
      const end = scanBlockComment(code, i, spec.blockComment[0], spec.blockComment[1], Boolean(spec.nestedBlock))
      push('comment', code.slice(i, end))
      lineStart = false
      i = end
      continue
    }

    // Perl `$#array` last-index sigil (must not trigger `#` line comments)
    if (spec === LANG_PERL && ch === '$' && code[i + 1] === '#') {
      IDENT_STD_RE.lastIndex = i + 2
      const pm = IDENT_STD_RE.exec(code)
      const end = pm ? i + 2 + pm[0].length : i + 2
      push('var', code.slice(i, end))
      lineStart = false
      i = end
      continue
    }

    // Lisp/Scheme character literals (`#\"`, `#\Space`, `#\(`, etc.) before quote scanning
    if (spec.lispIdent && ch === '#' && code[i + 1] === '\\' && i + 2 < n) {
      let end = i + 3
      if (/[A-Za-z]/.test(code[i + 2]!)) {
        IDENT_STD_RE.lastIndex = i + 2
        const cm = IDENT_STD_RE.exec(code)
        if (cm) end = i + 2 + cm[0].length
      }
      push('string', code.slice(i, end))
      lineStart = false
      i = end
      continue
    }

    // Line comment
    if (matchLineComment(code, i, spec.lineComment)) {
      const nl = code.indexOf('\n', i)
      const end = nl < 0 ? n : nl
      push('comment', code.slice(i, end))
      i = end
      continue
    }

    // C/C++/C#/D preprocessor directive keyword at start of line
    if (spec.hashDirective && lineStart && ch === '#') {
      let j = i + 1
      while (j < n && (code[j] === ' ' || code[j] === '\t')) j++
      IDENT_STD_RE.lastIndex = j
      const dm = IDENT_STD_RE.exec(code)
      if (dm) {
        push('kw', code.slice(i, j + dm[0].length))
        i = j + dm[0].length
        lineStart = false
        continue
      }
    }

    lineStart = false

    // Zig multiline string `\\...`
    if (spec.zigMultilineStrings && ch === '\\' && code[i + 1] === '\\') {
      const nl = code.indexOf('\n', i)
      const end = nl < 0 ? n : nl
      push('string', code.slice(i, end))
      i = end
      continue
    }

    // Rust raw strings `r#"..."#` / `br#"..."#`
    if (spec.rustRawStrings && (ch === 'r' || ch === 'b')) {
      const end = scanRustRawString(code, i)
      if (end != null) {
        push('string', code.slice(i, end))
        i = end
        continue
      }
    }

    // Triple-quoted strings
    if (spec.tripleStrings && (code.startsWith('"""', i) || (spec.singleQuoteString && code.startsWith("'''", i)))) {
      const delim = code.slice(i, i + 3)
      const end = scanTripleQuoted(code, i, delim)
      push('string', code.slice(i, end))
      i = end
      continue
    }

    // Double-quoted strings
    if (ch === '"') {
      const end = scanQuoted(code, i, '"', false)
      push('string', code.slice(i, end))
      i = end
      continue
    }

    // Backtick raw / template strings
    if (spec.backtickStrings && ch === '`') {
      const end = scanQuoted(code, i, '`', true)
      push('string', code.slice(i, end))
      i = end
      continue
    }

    // Single-quoted strings, char literals, or lifetimes/type vars
    if (ch === "'") {
      if (spec.singleQuoteString) {
        const end = scanQuoted(code, i, "'", false)
        push('string', code.slice(i, end))
        i = end
        continue
      }
      if (spec.charOrLifetime) {
        if (code[i + 1] === '\\' && i + 2 < n && code[i + 2] !== '\n') {
          let close = -1
          const lim = Math.min(n, i + 13)
          for (let j = i + 3; j < lim; j++) {
            const cj = code[j]
            if (cj === '\n') break
            if (cj === "'") {
              close = j
              break
            }
          }
          if (close > i + 2) {
            push('string', code.slice(i, close + 1))
            i = close + 1
            continue
          }
        } else if (i + 2 < n && code[i + 1] !== '\n' && code[i + 1] !== "'" && code[i + 2] === "'") {
          push('string', code.slice(i, i + 3))
          i += 3
          continue
        }
        if (spec.charOrLifetime === 'rust' || spec.charOrLifetime === 'ml') {
          IDENT_STD_RE.lastIndex = i + 1
          const lm = IDENT_STD_RE.exec(code)
          if (lm) {
            push('type', code.slice(i, i + 1 + lm[0].length))
            i += 1 + lm[0].length
            continue
          }
        }
      }
      push('punct', ch)
      i++
      continue
    }

    // @annotations / Zig @builtins
    if (spec.atAnnotations && ch === '@') {
      IDENT_STD_RE.lastIndex = i + 1
      const am = IDENT_STD_RE.exec(code)
      if (am) {
        push('fn', code.slice(i, i + 1 + am[0].length))
        i += 1 + am[0].length
        continue
      }
    }

    // Ruby/Crystal/Elixir :atom symbols
    if (spec.colonAtoms && ch === ':' && isWordBoundaryBefore(code, i)) {
      IDENT_STD_RE.lastIndex = i + 1
      const sm = IDENT_STD_RE.exec(code)
      if (sm) {
        push('atom', code.slice(i, i + 1 + sm[0].length))
        i += 1 + sm[0].length
        continue
      }
    }

    // Numbers
    if (ch >= '0' && ch <= '9') {
      NUM_RE.lastIndex = i
      const nm = NUM_RE.exec(code)
      if (nm) {
        push('number', nm[0])
        i += nm[0].length
        continue
      }
    }

    // Lisp boolean literals #t / #f
    if (spec.lispIdent && ch === '#' && (code[i + 1] === 't' || code[i + 1] === 'f' || code[i + 1] === 'T' || code[i + 1] === 'F')) {
      push('atom', code.slice(i, i + 2))
      i += 2
      continue
    }

    // Fortran dotted logical/comparison literals (.true., .false., .and., ...)
    if (spec === LANG_FORTRAN && ch === '.') {
      const dm = /^\.[A-Za-z]+\./.exec(code.slice(i, i + 12))
      if (dm && spec.atoms.has(dm[0].toLowerCase())) {
        push('atom', dm[0])
        i += dm[0].length
        continue
      }
    }

    // Identifiers, keywords, types, atoms, call sites
    identRe.lastIndex = i
    const im = identRe.exec(code)
    if (im) {
      const word = im[0]
      const end = i + word.length
      const lookup = spec.caseInsensitive ? word.toLowerCase() : word
      let cls: HighlightClass = 'var'
      if (spec.keywords.has(lookup)) {
        cls = 'kw'
      } else if (spec.atoms.has(lookup)) {
        cls = 'atom'
      } else if (spec.types.has(lookup)) {
        cls = 'type'
      } else if (spec.identBang && word.endsWith('!')) {
        cls = 'fn'
      } else {
        let j = end
        while (j < n && (code[j] === ' ' || code[j] === '\t')) j++
        if (code[j] === '(') {
          cls = 'fn'
        } else if (spec.pascalTypes !== false && /^[A-Z][A-Za-z0-9_]*$/.test(word) && /[a-z]/.test(word)) {
          cls = 'type'
        }
      }
      push(cls, word)
      i = end
      continue
    }

    // Multi-char operators
    MULTI_OP_RE.lastIndex = i
    const om = MULTI_OP_RE.exec(code)
    if (om) {
      push('op', om[0])
      i += om[0].length
      continue
    }

    // Punctuation vs single-char operators
    if ('()[]{},;'.includes(ch)) {
      push('punct', ch)
    } else if ('+-*/%=<>!&|^~?:.@#'.includes(ch)) {
      push('op', ch)
    } else {
      push(null, ch)
    }
    i++
  }

  return tokens
}

const MAX_HIGHLIGHT_CACHE = 32
const MAX_CACHED_SOURCE_CHARS = 50_000
const highlightCache = new Map<string, string>()

/// Render `code` as safe syntax-highlighted HTML using global `.hl-*` classes.
export function highlightCode(
  code: string,
  filename: string,
  syntaxHint?: SyntaxViewId | null,
): string {
  if (!code) return ''
  if (code.length > MAX_HIGHLIGHT_CHARS) return escHtml(code)
  const cacheable = code.length <= MAX_CACHED_SOURCE_CHARS
  const cacheKey = cacheable ? `${filename}\0${syntaxHint ?? ''}\0${code}` : ''
  if (cacheable) {
    const cached = highlightCache.get(cacheKey)
    if (cached !== undefined) {
      highlightCache.delete(cacheKey)
      highlightCache.set(cacheKey, cached)
      return cached
    }
  }
  const resolved = resolveSpec(filename, syntaxHint)
  let out: string
  if (resolved === 'disp') {
    out = code.length > MAX_DISP_HIGHLIGHT_CHARS ? escHtml(code) : highlightDisp(code)
  } else if (!resolved) {
    out = escHtml(code)
  } else {
    const tokens = tokenizeCode(code, filename, syntaxHint)
    out = ''
    for (const t of tokens) {
      out += t.cls ? `<span class="hl-${t.cls}">${escHtml(t.text)}</span>` : escHtml(t.text)
    }
  }
  if (cacheable) {
    highlightCache.set(cacheKey, out)
    if (highlightCache.size > MAX_HIGHLIGHT_CACHE) {
      const oldest = highlightCache.keys().next().value
      if (oldest !== undefined) highlightCache.delete(oldest)
    }
  }
  return out
}
