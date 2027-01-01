newtype I = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

method Main(args: seq<string>) {
  var n := 1000;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  var size := n as I;
  var alu := "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";
  var headers := [">ONE Homo sapiens alu\n", ">TWO IUB ambiguity codes\n", ">THREE Homo sapiens frequency\n"];
  var bases := [alu, "acgtBDHKMNRSVWY", "acgt"];
  // Exclusive seed cutoffs for the cumulative frequencies, scaled by 139968.
  var limits := [[], [37792, 54588, 71384, 109176, 111975, 114774, 117574, 120373, 123172, 125972, 128771, 131570, 134370, 137169, 139968],
                     [42404, 70117, 97767, 139968]];
  var lengths := [2*size, 3*size, 5*size];
  var out := new bv8[11*size + 100];
  var pos: I, seed: I := 0, 42;
  for section := 0 to 3 {
    var header := headers[section];
    for i := 0 to |header| {
      out[pos] := header[i] as bv8;
      pos := pos+1;
    }
    var chars, count := bases[section], lengths[section];
    var table := new bv8[139968];
    var start: I := 0;
    for i := 0 to |chars| {
      var end := if section == 0 then start+1 else limits[section][i] as I;
      var c := chars[i] as bv8;
      for j: I := start to end { table[j] := c; }
      start := end;
    }
    var k: I, remaining := 0, count;
    while remaining > 0 {
      var width := if remaining < 60 then remaining else 60;
      if section == 0 {
        for j: I := 0 to width {
          out[pos+j] := table[k];
          k := if k+1 == start then 0 else k+1;
        }
      } else {
        for j: I := 0 to width {
          seed := (3877*seed + 29573) % 139968;
          out[pos+j] := table[seed];
        }
      }
      out[pos+width] := 10;
      pos, remaining := pos+width+1, remaining-width;
    }
  }
  BenchIO.WriteStdoutBytes(out, pos as int);
}
