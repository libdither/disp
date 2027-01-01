newtype I = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

method Main() {
  var data := BenchIO.ReadStdinBytes();
  var n := data.Length as I;
  var out := new bv8[n + n/60 + 1];
  var table := new bv8[256](i => i as bv8);
  var bases, pairs := "ABCDGHKMNRSTUVWY", "TVGHCDMKNYSAABWR";
  for i := 0 to |bases| {
    var c := bases[i] as int;
    table[c], table[c+32] := pairs[i] as bv8, pairs[i] as bv8;
  }
  var start: I, pos: I, i: I := 0, 0, 0;
  while i <= n {
    if i == n || (data[i] == 62 && (i == 0 || data[i-1] == 10 || data[i-1] == 13)) {
      var col: I := 0;
      for j: I := i downto start {
        var c := data[j];
        if c != 10 && c != 13 {
          out[pos] := table[c as I];
          pos, col := pos+1, col+1;
          if col == 60 {
            out[pos] := 10;
            pos, col := pos+1, 0;
          }
        }
      }
      if col != 0 {
        out[pos] := 10;
        pos := pos+1;
      }
      if i == n { break; }
      while i < n && data[i] != 10 && data[i] != 13 {
        out[pos] := data[i];
        i, pos := i+1, pos+1;
      }
      if i < n && data[i] == 13 {
        out[pos] := 13;
        i, pos := i+1, pos+1;
      }
      if i < n && data[i] == 10 {
        out[pos] := 10;
        i, pos := i+1, pos+1;
      }
      start := i;
    } else {
      i := i+1;
    }
  }
  BenchIO.WriteStdoutBytes(out, pos as int);
}
