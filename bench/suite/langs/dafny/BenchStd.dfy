module {:extern "BenchIO"} BenchIO {
  method {:extern "ReadStdinBytes"} {:axiom} ReadStdinBytes() returns (buf: array<bv8>)

  method {:extern "WriteStdoutBytes"} WriteStdoutBytes(buf: array<bv8>, len: int)
    requires 0 <= len <= buf.Length

  method {:extern "WriteStdoutString"} WriteStdoutString(s: string)
}

module {:extern "BenchF64"} BenchF64 {
  type {:extern "F64"} F64(0)

  function {:extern "Zero"} Zero(): F64
  function {:extern "FromInt"} FromInt(x: int): F64
  function {:extern "FromU64"} FromU64(x: bv64): F64
  function {:extern "FromBits"} FromBits(bits: bv64): F64
  function {:extern "Parse"} Parse(s: string): F64
  function {:extern "Add"} Add(a: F64, b: F64): F64
  function {:extern "Sub"} Sub(a: F64, b: F64): F64
  function {:extern "Mul"} Mul(a: F64, b: F64): F64
  function {:extern "Div"} Div(a: F64, b: F64): F64
  function {:extern "Neg"} Neg(a: F64): F64
  function {:extern "Sqrt"} Sqrt(a: F64): F64
  function {:extern "Lt"} Lt(a: F64, b: F64): bool
  function {:extern "Le"} Le(a: F64, b: F64): bool
  function {:extern "Gt"} Gt(a: F64, b: F64): bool
  function {:extern "Ge"} Ge(a: F64, b: F64): bool
  function {:extern "ToInt"} ToInt(a: F64): int
  function {:extern "ToFixed9"} ToFixed9(a: F64): string
}
