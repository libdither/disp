with Ada.Text_IO.Text_Streams; use Ada.Text_IO.Text_Streams;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 200);
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;
   Out_File : constant Stream_Access := Stream (Standard_Output);
   Row : String (1 .. (N + 7) / 8);
   Inv : constant Long_Float := 2.0 / Long_Float (N);
   Cr, Ci, Zr, Zi, Tr, Ti : Long_Float;
   Inside : Boolean;
   J : Positive;
begin
   String'Write (Out_File, "P4" & ASCII.LF & Image (N) & " " & Image (N) & ASCII.LF);
   for Y in 0 .. N - 1 loop
      Ci := Long_Float (Y) * Inv - 1.0;
      Row := (others => ASCII.NUL);
      for X in 0 .. N - 1 loop
         Cr := Long_Float (X) * Inv - 1.5;
         Zr := Cr;
         Zi := Ci;
         Inside := True;
         for K in 1 .. 50 loop
            Tr := Zr * Zr;
            Ti := Zi * Zi;
            if Tr + Ti > 4.0 then
               Inside := False;
               exit;
            end if;
            Zi := (Zr + Zr) * Zi + Ci;
            Zr := Tr - Ti + Cr;
         end loop;
         if Inside then
            J := X / 8 + 1;
            Row (J) := Character'Val (Character'Pos (Row (J)) + 2 ** (7 - X mod 8));
         end if;
      end loop;
      String'Write (Out_File, Row);
   end loop;
end Main;
