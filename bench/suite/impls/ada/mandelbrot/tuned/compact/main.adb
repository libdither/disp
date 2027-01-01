with Ada.Text_IO.Text_Streams, Ada.Text_IO, Ada.Command_Line;
use Ada.Text_IO.Text_Streams, Ada.Text_IO, Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 200);
   S : constant String := N'Image;
   O : constant Stream_Access := Stream (Standard_Output);
   Row : String (1 .. (N + 7) / 8);
   Inv : constant Long_Float := 2.0 / Long_Float (N);
   Cr, Ci, Zr, Zi, Tr, Ti : Long_Float;
   B : Natural;
begin
   String'Write (O, "P4" & ASCII.LF & S (2 .. S'Last) & S & ASCII.LF);
   for Y in 0 .. N - 1 loop
      Ci := Long_Float (Y) * Inv - 1.0;
      for Bx in Row'Range loop
         B := 0;
         for Bit in 0 .. Natural'Min (7, N - 1 - (Bx - 1) * 8) loop
            Cr := Long_Float ((Bx - 1) * 8 + Bit) * Inv - 1.5;
            Zr := Cr; Zi := Ci;
            for K in 1 .. 50 loop
               Tr := Zr * Zr; Ti := Zi * Zi;
               exit when Tr + Ti > 4.0;
               Zi := (Zr + Zr) * Zi + Ci;
               Zr := Tr - Ti + Cr;
               if K = 50 then B := B + 2 ** (7 - Bit); end if;
            end loop;
         end loop;
         Row (Bx) := Character'Val (B);
      end loop;
      String'Write (O, Row);
   end loop;
end Main;
