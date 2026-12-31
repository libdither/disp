pub type Atom

pub type Charlist

pub type IoChunk

@external(erlang, "erlang", "binary_to_atom")
pub fn atom(s: String) -> Atom

@external(erlang, "erlang", "binary_to_list")
pub fn to_charlist(s: String) -> Charlist

@external(erlang, "erlang", "list_to_binary")
pub fn from_charlist(cl: Charlist) -> String

@external(erlang, "os", "getenv")
fn os_getenv(name: Charlist, default: Charlist) -> Charlist

@external(erlang, "erlang", "binary_to_integer")
pub fn str_to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
pub fn int_to_str(x: Int) -> String

@external(erlang, "erlang", "integer_to_binary")
pub fn int_to_base(x: Int, base: Int) -> String

@external(erlang, "string", "lowercase")
pub fn lowercase(s: String) -> String

@external(erlang, "erlang", "float_to_binary")
fn float_to_binary(val: Float, opts: List(#(Atom, Int))) -> String

@external(erlang, "erlang", "monotonic_time")
fn monotonic_time(unit: Atom) -> Int

@external(erlang, "io", "put_chars")
pub fn put_str(s: String) -> Nil

@external(erlang, "file", "write")
fn file_write(dev: Atom, b: BitArray) -> Atom

pub fn put_bits(b: BitArray) -> Nil {
  let _ = file_write(atom("standard_io"), b)
  Nil
}

@external(erlang, "io", "put_chars")
fn put_dev(dev: Atom, s: String) -> Nil

@external(erlang, "io", "get_chars")
fn io_get_chars(prompt: String, count: Int) -> IoChunk

@external(erlang, "erlang", "is_binary")
fn is_binary(x: IoChunk) -> Bool

@external(erlang, "erlang", "iolist_to_binary")
pub fn iolist_to_bits(xs: List(BitArray)) -> BitArray

@external(erlang, "erlang", "iolist_to_binary")
fn chunks_to_bits(xs: List(IoChunk)) -> BitArray

@external(erlang, "lists", "reverse")
pub fn reverse(xs: List(a)) -> List(a)

@external(erlang, "erlang", "byte_size")
pub fn str_byte_size(s: String) -> Int

@external(erlang, "erlang", "byte_size")
pub fn bit_size_bytes(b: BitArray) -> Int

@external(erlang, "binary", "at")
pub fn byte_at(b: BitArray, idx: Int) -> Int

@external(erlang, "binary", "part")
pub fn bit_part(b: BitArray, pos: Int, len: Int) -> BitArray

@external(erlang, "erlang", "band")
pub fn band(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bor")
pub fn bor(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bxor")
pub fn bxor(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsl")
pub fn bsl(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsr")
pub fn bsr(a: Int, b: Int) -> Int

@external(erlang, "math", "sqrt")
pub fn sqrt(x: Float) -> Float

@external(erlang, "erlang", "float")
pub fn int_to_float(x: Int) -> Float

@external(erlang, "erlang", "trunc")
pub fn float_trunc(x: Float) -> Int

pub fn arg_int(args: List(String), default: Int) -> Int {
  case args {
    [a, ..] -> str_to_int(a)
    [] -> default
  }
}

pub fn fmt_fixed9(val: Float) -> String {
  float_to_binary(val, [#(atom("decimals"), 9)])
}

fn pad_left(s: String, width: Int, ch: String) -> String {
  case str_byte_size(s) < width {
    True -> pad_left(ch <> s, width, ch)
    False -> s
  }
}

pub fn hex16(n: Int) -> String {
  pad_left(lowercase(int_to_base(n, 16)), 16, "0")
}

pub fn pad_zero(s: String, width: Int) -> String {
  pad_left(s, width, "0")
}

fn read_stdin_loop(acc: List(IoChunk)) -> BitArray {
  let chunk = io_get_chars("", 65536)
  case is_binary(chunk) {
    True -> read_stdin_loop([chunk, ..acc])
    False -> chunks_to_bits(reverse(acc))
  }
}

pub fn read_stdin() -> BitArray {
  read_stdin_loop([])
}

fn get_bench_iters() -> Int {
  let raw = from_charlist(os_getenv(to_charlist("BENCH_ITERS"), to_charlist("0")))
  case raw {
    "" -> 0
    s -> str_to_int(s)
  }
}

fn run_loop(i: Int, total: Int, iters: Int, unit: Atom, stderr: Atom, solve: fn() -> BitArray) -> Nil {
  let t0 = monotonic_time(unit)
  let out = solve()
  let dt = monotonic_time(unit) - t0
  case iters > 0 {
    True -> put_dev(stderr, "ITER_NS " <> int_to_str(dt) <> "\n")
    False -> Nil
  }
  case i >= total {
    True -> put_bits(out)
    False -> run_loop(i + 1, total, iters, unit, stderr, solve)
  }
}

pub fn run(solve: fn() -> BitArray) -> Nil {
  let iters = get_bench_iters()
  let total = case iters > 1 {
    True -> iters
    False -> 1
  }
  run_loop(1, total, iters, atom("nanosecond"), atom("standard_error"), solve)
}

@external(erlang, "erlang", "iolist_to_binary")
pub fn str_to_bits(s: String) -> BitArray
