method Main(args: seq<string>) {
  var n := 1000;
  if |args| > 1 && |args[1]| > 0 {
    n := 0;
    for i := 0 to |args[1]| {
      n := 10*n + (args[1][i] as int - 48);
    }
  }
  var alu := "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
  "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
  "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
  "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";
  var headers := [">ONE Homo sapiens alu\n", ">TWO IUB ambiguity codes\n", ">THREE Homo sapiens frequency\n"];
  var bases := [alu, "acgtBDHKMNRSVWY", "acgt"];
  // Exclusive seed cutoffs for the cumulative frequencies, scaled by 139968.
  var limits := [[], [37792, 54588, 71384, 109176, 111975, 114774, 117574, 120373, 123172, 125972, 128771, 131570, 134370, 137169, 139968],
                     [42404, 70117, 97767, 139968]];
  var lengths := [2*n, 3*n, 5*n];
  var out := new bv8[11*n + 100];
  var pos, seed := 0, 42;
  for section := 0 to 3 {
    var header := headers[section];
    for i := 0 to |header| {
      out[pos] := header[i] as bv8;
      pos := pos+1;
    }
    var chars, count := bases[section], lengths[section];
    for i := 0 to count {
      var k := i % |chars|;
      if section != 0 {
        seed := (3877*seed + 29573) % 139968;
        k := 0;
        while seed >= limits[section][k] { k := k+1; }
      }
      out[pos] := chars[k] as bv8;
      pos := pos+1;
      if i%60 == 59 || i+1 == count {
        out[pos] := 10;
        pos := pos+1;
      }
    }
  }
  BenchIO.WriteStdoutBytes(out, pos as int);
}
