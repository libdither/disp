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


def u64_lit(val: int, mask: int, type_name: str = "Unsigned_64", hex_format: bool = False) -> str:
    v = val & M64
    if not mask:
        return f"16#{v:x}#" if hex_format else str(v)
    return f"({type_name}'(16#{v ^ mask:016x}#) xor 16#{mask:016x}#)"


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
        if path.exists() and path.read_text() == text:
            continue
        previous = int(path.stat().st_mtime) if path.exists() else 0
        path.write_text(text)
        # GNAT treats dependency timestamps up to two seconds apart as equal.
        if int(path.stat().st_mtime) < previous + 3:
            os.utime(path, (previous + 3, previous + 3))
    print(json.dumps({
        "entry": str(out / "main.adb"),
        "sources": [str(out / name) for name in files],
        "funcs": n, "modules": m,
        "loc": sum(1 for text in files.values() for line in text.splitlines() if line.strip()),
    }))


def generate(kind, n, m, edit, seed=0):
    c = 0xbf58476d1ce4e5b9 if edit == "shared" else 0x9e3779b97f4a7c15
    if kind == "generics":
        c = 0x2545f4914f6cdd1d if edit == "shared" else 0x94d049bb133111eb
    helpers = {
        "funcs": f"""   function Shared_Mix (X, K : Unsigned_64) return Unsigned_64 is
     (declare
         A : constant Unsigned_64 := (X xor Shift_Right (X, 13)) + K + 16#{c:x}#;
         B : constant Unsigned_64 := (A xor Shift_Left (A, 7)) + K * 3 + 1;
      begin B xor Shift_Right (B, 17));""",
        "generics": f"""   generic
      type Tag is mod <>;
      Salt : Tag;
   package Step is
      function Apply (X : Unsigned_64) return Unsigned_64 is
        (declare
            S : constant Unsigned_64 := Unsigned_64 (Salt);
            A : constant Unsigned_64 := (X xor Shift_Right (X, 13)) + S + 16#{c:x}#;
            B : constant Unsigned_64 := (A xor Shift_Left (A, 7)) * (S or 1);
         begin B xor Shift_Right (B, 17));
   end Step;""",
        "types": f"""   type Node_Base is record
      A, B : Unsigned_64;
   end record;
   function Combine (X : Node_Base; K : Unsigned_64) return Node_Base is
     (declare
         A : constant Unsigned_64 := (X.A xor Shift_Right (X.B, 11)) + K + 16#{c:x}#;
         B : constant Unsigned_64 := (X.B xor Shift_Left (A, 5)) + K * 3 + 1;
      begin (A xor Shift_Right (A, 17), B xor Shift_Right (B, 19)));""",
    }
    files = {}
    context = "with Interfaces; use Interfaces;"
    main = [context, "with Ada.Text_IO; use Ada.Text_IO;", "with Ada.Command_Line; use Ada.Command_Line;"]
    main.extend(f"with Mod_{i}; use Mod_{i};" for i in range(m))
    main.append("""procedure Main is
   Seed : constant Unsigned_64 := (if Argument_Count = 0 then 1 else Unsigned_64'Value (Argument (1)));
   Symbols : constant String := "0123456789abcdef";
   Hex : String (1 .. 16);""")
    main.append("   Acc : Unsigned_64 := " + ("0;" if kind == "types" else "Seed;"))
    calls = ["begin"]
    previous = 0
    for mod in range(m):
        lo, hi = mod*n//m, (mod+1)*n//m
        lines = [context]
        if mod:
            lines.append("with Mod_0; use Mod_0;")
        if kind == "types" and previous and lo < hi:
            lines.append(f"with Mod_{previous}; use Mod_{previous};")
        lines.append(f"package Mod_{mod} is")
        if mod == 0:
            lines.append(helpers[kind])
        for i in range(lo, hi):
            bad = edit == "bad" and i == n-1
            extra = int(edit == "leaf" and i == n-1)
            mask = seed_mask(seed, i)
            k = 17*i+3+extra
            if kind == "types":
                previous = mod
                arg = f"Rec_{i-1}" if i else "Unsigned_64"
                val = "X.Inner" if i else "(X, X xor 16#5555555555555555#)"
                result = f"Combine ({val}, {u64_lit(k, mask)})"
                if not bad:
                    result = f"(Inner => {result})"
                lines.append(f"""   type Rec_{i} is record
      Inner : Node_Base;
   end record;
   function Lift_{i} (X : {arg}) return Rec_{i} is ({result});""")
                prev = f"R_{i-1}" if i else "Seed"
                main.append(f"   R_{i} : constant Rec_{i} := Lift_{i} ({prev});")
                calls.append(f"   Acc := Rotate_Left (Acc, 3) xor R_{i}.Inner.A xor (Shift_Left (R_{i}.Inner.B, 1) + {i});")
                continue
            if kind == "generics":
                salt = (i*0x9e3779b97f4a7c15 + 0xbf58476d1ce4e5b9 + extra) % 2**64
                value = "False" if bad else u64_lit(salt, mask, type_name=f"Tag_{i}", hex_format=True)
                lines.append(f"""   type Tag_{i} is new Unsigned_64;
   package Step_{i} is new Step (Tag_{i}, {value});""")
                call = f"Step_{i}.Apply (Acc)"
            else:
                lines.append(f"""   function Fn_{i} (X : Unsigned_64) return Unsigned_64 is
     (declare
         V : constant Unsigned_64 := Shared_Mix (X, {'False' if bad else u64_lit(k, mask)});
         A : constant Unsigned_64 := (V xor Shift_Right (V, 11)) + {31*i+7};
         B : constant Unsigned_64 :=
           (if (A and 1) = 0 then (A + {13*i+5}) xor Shift_Left (A, 5)
            else (A xor {29*i+11}) + Shift_Right (A, 3));
      begin B xor Shift_Right (B, 19));""")
                call = f"Fn_{i} (Acc)"
            calls.append(f"   Acc := {call} xor (Shift_Left (Acc, 1) + {i});")
        lines.append(f"end Mod_{mod};")
        files[f"mod_{mod}.ads"] = "\n".join(lines) + "\n"
    main.extend(calls)
    main.append("""   for I in reverse Hex'Range loop
      Hex (I) := Symbols (1 + Integer (Acc and 15));
      Acc := Shift_Right (Acc, 4);
   end loop;
   Put_Line (Hex);
end Main;""")
    files["main.adb"] = "\n".join(main) + "\n"
    return files


if __name__ == "__main__":
    emit()
