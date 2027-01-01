with Ada.Text_IO, Ada.Command_Line, Ada.Numerics.Long_Elementary_Functions, Ada.Long_Float_Text_IO;
use Ada.Text_IO, Ada.Command_Line, Ada.Numerics.Long_Elementary_Functions, Ada.Long_Float_Text_IO;

procedure Main is
   subtype I64 is Long_Long_Integer;
   N : constant I64 := (if Argument_Count > 0 then I64'Value (Argument (1)) else 100);
   type Vec is array (0 .. N - 1) of Long_Float;
   U : Vec := (others => 1.0);
   V, T : Vec;
   UV, VV : Long_Float := 0.0;

   procedure Mul (A : Vec; B : out Vec; Tr : Boolean) is
      S : Long_Float;
   begin
      for I in B'Range loop
         S := 0.0;
         for J in A'Range loop
            S := S + A (J) / Long_Float ((I + J) * (I + J + 1) / 2 + (if Tr then J else I) + 1);
         end loop;
         B (I) := S;
      end loop;
   end Mul;
begin
   for K in 1 .. 10 loop
      Mul (U, T, False); Mul (T, V, True);
      Mul (V, T, False); Mul (T, U, True);
   end loop;
   for I in U'Range loop UV := UV + U (I) * V (I); VV := VV + V (I) * V (I); end loop;
   Put (Sqrt (UV / VV), 1, 9, 0); New_Line;
end Main;
