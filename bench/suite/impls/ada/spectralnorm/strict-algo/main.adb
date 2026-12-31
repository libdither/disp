with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Numerics.Long_Elementary_Functions; use Ada.Numerics.Long_Elementary_Functions;
with Ada.Long_Float_Text_IO; use Ada.Long_Float_Text_IO;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 100);
   subtype Int is Long_Long_Integer;
   type Vector is array (0 .. Int (N) - 1) of Long_Float;
   U : Vector := (others => 1.0);
   V, Tmp : Vector;
   UV, VV : Long_Float := 0.0;

   procedure Mul (Src : Vector; Dst : out Vector; Transpose : Boolean) is
      K, Denom : Int;
      S : Long_Float;
   begin
      for I in Dst'Range loop
         S := 0.0;
         for J in Src'Range loop
            K := I + J;
            Denom := K * (K + 1) / 2 + (if Transpose then J else I) + 1;
            S := S + (1.0 / Long_Float (Denom)) * Src (J);
         end loop;
         Dst (I) := S;
      end loop;
   end Mul;
begin
   for I in 1 .. 10 loop
      Mul (U, Tmp, False);
      Mul (Tmp, V, True);
      Mul (V, Tmp, False);
      Mul (Tmp, U, True);
   end loop;
   for I in U'Range loop
      UV := UV + U (I) * V (I);
      VV := VV + V (I) * V (I);
   end loop;
   Put (Sqrt (UV / VV), Fore => 1, Aft => 9, Exp => 0);
   New_Line;
end Main;
