with Ada.Text_IO, Ada.Command_Line;
use Ada.Text_IO, Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 1000);
   Alu : constant String :=
     "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" &
     "TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" &
     "GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" &
     "AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" &
     "TCAAAAA";
   Abc : constant String := "acgtBDHKMNRSVWY";
   type Probs is array (Positive range <>) of Long_Float;
   Seed : Natural := 42;
   Line : String (1 .. 60);

   procedure Emit (Hdr : String; Len : Natural; P : Probs) is
      Cum : Probs := P;
      R : Long_Float;
      Off, M : Natural := 0;
   begin
      Put_Line (Hdr);
      for J in 2 .. Cum'Last loop Cum (J) := Cum (J) + Cum (J - 1); end loop;
      while Off < Len loop
         M := Natural'Min (60, Len - Off);
         for I in 1 .. M loop
            if P'Length = 0 then
               Line (I) := Alu (1 + (Off + I - 1) mod Alu'Length);
            else
               Seed := (Seed * 3877 + 29573) mod 139968;
               R := Long_Float (Seed) / 139968.0;
               for J in Cum'Range loop
                  if R < Cum (J) then Line (I) := Abc (J); exit; end if;
               end loop;
            end if;
         end loop;
         Put_Line (Line (1 .. M));
         Off := Off + M;
      end loop;
   end Emit;
begin
   Emit (">ONE Homo sapiens alu", 2 * N, (1 .. 0 => 0.0));
   Emit (">TWO IUB ambiguity codes", 3 * N, (1 | 4 => 0.27, 2 | 3 => 0.12, 5 .. 15 => 0.02));
   Emit (">THREE Homo sapiens frequency", 5 * N, (0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008));
end Main;
