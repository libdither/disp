import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def u64_lit(val: int, mask: int, hex_format: bool = False) -> str:
    v = val & M64
    if not mask:
        return f"uint(z'{v:x}',8)" if hex_format else f"{v}u_8"
    return f"ieor(uint(z'{v ^ mask:016x}',8),uint(z'{mask:016x}',8))"


def emit(kind="funcs"):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, default=4)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()
    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n, m = max(1, args.funcs), max(1, args.modules)
    out = args.out_dir.resolve()
    out.mkdir(parents=True, exist_ok=True)
    files = generate(kind, n, m, args.edit, seed)
    for name, text in files.items():
        path = out / name
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
    print(json.dumps({
        "entry": str(out / "main.f90"),
        "sources": [str(out / name) for name in files],
        "funcs": n, "modules": m,
        "loc": sum(1 for text in files.values() for line in text.splitlines() if line.strip()),
    }))


def generate(kind, n, m, edit, seed=0):
    c = 0xbf58476d1ce4e5b9 if edit == "shared" else 0x9e3779b97f4a7c15
    if kind == "generics":
        c = 0x2545f4914f6cdd1d if edit == "shared" else 0x94d049bb133111eb
    helpers = {
        "funcs": f"""  unsigned(8) function shared_mix(x,k)
    unsigned(8), intent(in) :: x,k
    unsigned(8) :: a,b
    a = ieor(x,shiftr(x,13)) + k + uint(z'{c:x}',8)
    b = ieor(a,shiftl(a,7)) + k*3u_8 + 1u_8
    shared_mix = ieor(b,shiftr(b,17))
  end function""",
        "generics": f"""  unsigned(8) function mix(x,s)
    unsigned(8), intent(in) :: x,s
    unsigned(8) :: a,b
    a = ieor(x,shiftr(x,13)) + s + uint(z'{c:x}',8)
    b = ieor(a,shiftl(a,7))*ior(s,1u_8)
    mix = ieor(b,shiftr(b,17))
  end function""",
        "types": f"""  type(base) function combine(x,k)
    type(base), intent(in) :: x
    unsigned(8), intent(in) :: k
    unsigned(8) :: a,b
    a = ieor(x%a,shiftr(x%b,11)) + k + uint(z'{c:x}',8)
    b = ieor(x%b,shiftl(a,5)) + k*3u_8 + 1u_8
    combine = base(ieor(a,shiftr(a,17)),ieor(b,shiftr(b,19)))
  end function""",
    }
    files = {}
    main = ["program main", *(f"  use mod_{i}" for i in range(m)), """  implicit none
  unsigned(8) :: seed = 1u_8, acc
  character(32) :: arg
  character(16) :: hex
  character(*), parameter :: digits = '0123456789abcdef'
  integer :: j,k"""]
    calls = ["""  if (command_argument_count() > 0) then
    call get_command_argument(1, arg)
    read(arg,*) seed
  end if""", "  acc = 0u_8" if kind == "types" else "  acc = seed"]
    previous = 0
    for mod in range(m):
        lo, hi = mod*n//m, (mod+1)*n//m
        lines = [f"module mod_{mod}"]
        if mod:
            lines.append("  use mod_0")
        if kind == "types" and previous and lo < hi:
            lines.append(f"  use mod_{previous}, only: rec_{lo-1}")
        lines.append("  implicit none")
        bodies = []
        if mod == 0:
            bodies.append(helpers[kind])
            if kind == "types":
                lines.append("  type :: base\n    unsigned(8) :: a,b\n  end type")
        for i in range(lo, hi):
            bad = edit == "bad" and i == n-1
            extra = int(edit == "leaf" and i == n-1)
            mask = seed_mask(seed, i)
            k = u64_lit(17*i+3+extra, mask)
            if kind == "types":
                previous = mod
                lines.append(f"  type :: rec_{i}\n    type(base) :: inner\n  end type")
                arg = f"type(rec_{i-1})" if i else "unsigned(8)"
                val = "x%inner" if i else "base(x,ieor(x,uint(z'5555555555555555',8)))"
                result = f"combine({val},{k})"
                if not bad:
                    result = f"rec_{i}({result})"
                bodies.append(f"""  type(rec_{i}) function lift_{i}(x)
    {arg}, intent(in) :: x
    lift_{i} = {result}
  end function""")
                main.append(f"  type(rec_{i}) :: r_{i}")
                prev = f"r_{i-1}" if i else "seed"
                calls.append(f"  r_{i} = lift_{i}({prev})")
                calls.append(f"  acc = ieor(ishftc(acc,3),ieor(r_{i}%inner%a,shiftl(r_{i}%inner%b,1)+{i}u_8))")
                continue
            if kind == "generics":
                salt = (i*0x9e3779b97f4a7c15 + 0xbf58476d1ce4e5b9 + extra) % 2**64
                field = "missing" if bad else "salt"
                lines.append(f"""  type :: tag_{i}
    unsigned(8) :: {field} = {u64_lit(salt, mask, hex_format=True)}
  end type
  interface step
    module procedure step_{i}
  end interface""")
                bodies.append(f"""  unsigned(8) function step_{i}(tag,x)
    type(tag_{i}), intent(in) :: tag
    unsigned(8), intent(in) :: x
    step_{i} = mix(x,tag%salt)
  end function""")
                call = f"step(tag_{i}(),acc)"
            else:
                bodies.append(f"""  unsigned(8) function fn_{i}(x)
    unsigned(8), intent(in) :: x
    unsigned(8) :: v,a,b
    v = shared_mix(x,{'.false.' if bad else k})
    a = ieor(v,shiftr(v,11)) + {31*i+7}u_8
    if (btest(a,0)) then
      b = ieor(a,{29*i+11}u_8) + shiftr(a,3)
    else
      b = ieor(a+{13*i+5}u_8,shiftl(a,5))
    end if
    fn_{i} = ieor(b,shiftr(b,19))
  end function""")
                call = f"fn_{i}(acc)"
            calls.append(f"  acc = ieor({call},shiftl(acc,1)+{i}u_8)")
        lines.extend(["contains", *bodies, "end module"])
        files[f"mod_{mod}.f90"] = "\n".join(lines) + "\n"
    main.extend(calls)
    main.append("""  do j = 1, 16
    k = int(ibits(acc,64-4*j,4))+1
    hex(j:j) = digits(k:k)
  end do
  print '(a)', hex
end program""")
    files["main.f90"] = "\n".join(main) + "\n"
    return files


if __name__ == "__main__":
    emit()
