with Ada.Text_IO, Ada.Text_IO.Text_Streams, Ada.Command_Line, Ada.Unchecked_Deallocation;
use Ada.Text_IO, Ada.Text_IO.Text_Streams, Ada.Command_Line;

procedure Main is
   pragma Suppress (All_Checks);
   IM : constant := 139968;
   IA : constant := 3877;
   IC : constant := 29573;

   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 1000);
   Alu : constant String :=
     "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" &
     "TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" &
     "GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" &
     "AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" &
     "TCAAAAA";
   Alu_Ext : constant String := Alu & Alu (1 .. 60);
   type Probs is array (Positive range <>) of Long_Float;
   Iub : constant Probs (1 .. 15) := (0.27, 0.12, 0.12, 0.27, others => 0.02);
   Hs : constant Probs := (0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008);

   type Lut_Arr is array (0 .. IM - 1) of Character;
   type Lut_Ptr is access Lut_Arr;
   procedure Free_Lut is new Ada.Unchecked_Deallocation (Lut_Arr, Lut_Ptr);

   Outp : constant Stream_Access := Stream (Standard_Output);
   Buf : String (1 .. 65536);
   Used : Natural := 0;
   Seed : Natural := 42;
   Lut : Lut_Ptr := new Lut_Arr;

   procedure Flush is
   begin
      if Used > 0 then
         String'Write (Outp, Buf (1 .. Used));
         Used := 0;
      end if;
   end Flush;

   procedure Write_Str (S : String) is
   begin
      if Used + S'Length > Buf'Length then Flush; end if;
      Buf (Used + 1 .. Used + S'Length) := S;
      Used := Used + S'Length;
   end Write_Str;

   procedure Write_Repeat (Count : Natural) is
      Pos : Natural := 1;
      Rem_N : Natural := Count;
      M : Natural;
   begin
      while Rem_N > 0 loop
         M := Natural'Min (60, Rem_N);
         if Used + M + 1 > Buf'Length then Flush; end if;
         Buf (Used + 1 .. Used + M) := Alu_Ext (Pos .. Pos + M - 1);
         Buf (Used + M + 1) := ASCII.LF;
         Used := Used + M + 1;
         Pos := Pos + M;
         if Pos > Alu'Length then Pos := Pos - Alu'Length; end if;
         Rem_N := Rem_N - M;
      end loop;
   end Write_Repeat;

   procedure Build_Lut (Letters : String; P : Probs) is
      Cum : Long_Float := 0.0;
      Lo, Hi : Natural := 0;
   begin
      for J in P'Range loop
         Cum := Cum + P (J);
         if J = P'Last then
            Hi := IM;
         else
            Hi := Natural (Long_Float'Floor (Cum * Long_Float (IM)));
            while Hi < IM and then Long_Float (Hi) / Long_Float (IM) < Cum loop Hi := Hi + 1; end loop;
            while Hi > 0 and then Long_Float (Hi - 1) / Long_Float (IM) >= Cum loop Hi := Hi - 1; end loop;
         end if;
         if Lo < Hi then
            Lut (Lo .. Hi - 1) := (others => Letters (J));
         end if;
         Lo := Hi;
      end loop;
   end Build_Lut;

   procedure Write_Random (Count : Natural) is
      S : Natural := Seed;
      Rem_N : Natural := Count;
      M, Base : Natural;
   begin
      while Rem_N > 0 loop
         M := Natural'Min (60, Rem_N);
         if Used + M + 1 > Buf'Length then Flush; end if;
         Base := Used;
         for I in 1 .. M loop
            S := (S * IA + IC) mod IM;
            Buf (Base + I) := Lut (S);
         end loop;
         Buf (Base + M + 1) := ASCII.LF;
         Used := Base + M + 1;
         Rem_N := Rem_N - M;
      end loop;
      Seed := S;
   end Write_Random;
begin
   Write_Str (">ONE Homo sapiens alu" & ASCII.LF);
   Write_Repeat (2 * N);
   Write_Str (">TWO IUB ambiguity codes" & ASCII.LF);
   Build_Lut ("acgtBDHKMNRSVWY", Iub);
   Write_Random (3 * N);
   Write_Str (">THREE Homo sapiens frequency" & ASCII.LF);
   Build_Lut ("acgt", Hs);
   Write_Random (5 * N);
   Flush;
   Free_Lut (Lut);
end Main;
