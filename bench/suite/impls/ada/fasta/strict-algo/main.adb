with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 1000);
   Alu : constant String := "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" &
      "TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" &
      "GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" &
      "AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" &
      "TCAAAAA";
   Letters : constant String := "acgtBDHKMNRSVWY";
   type Probabilities is array (Positive range <>) of Long_Float;
   Iub : constant Probabilities (1 .. 15) := (0.27, 0.12, 0.12, 0.27, others => 0.02);
   Human : constant Probabilities := (0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008);
   Seed : Natural := 42;
   Line : String (1 .. 60);
   Used : Natural := 0;

   procedure Emit (C : Character; Last : Boolean) is
   begin
      Used := Used + 1;
      Line (Used) := C;
      if Used = 60 or Last then
         Put_Line (Line (1 .. Used));
         Used := 0;
      end if;
   end Emit;

   procedure Random_Lines (Length : Natural; Prob : Probabilities) is
      Cum : Probabilities := Prob;
      R : Long_Float;
   begin
      for J in 2 .. Cum'Last loop
         Cum (J) := Cum (J) + Cum (J - 1);
      end loop;
      for I in 1 .. Length loop
         Seed := (Seed * 3877 + 29573) mod 139968;
         R := Long_Float (Seed) / 139968.0;
         for J in Cum'Range loop
            if R < Cum (J) then
               Emit (Letters (J), I = Length);
               exit;
            end if;
         end loop;
      end loop;
   end Random_Lines;
begin
   Put_Line (">ONE Homo sapiens alu");
   for I in 1 .. 2 * N loop
      Emit (Alu (1 + (I - 1) mod Alu'Length), I = 2 * N);
   end loop;
   Put_Line (">TWO IUB ambiguity codes");
   Random_Lines (3 * N, Iub);
   Put_Line (">THREE Homo sapiens frequency");
   Random_Lines (5 * N, Human);
end Main;
