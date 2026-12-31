with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 7);
   type Permutation is array (0 .. N - 1) of Natural;
   P, Work, Counts : Permutation;
   K, R, First, Temp, Flips, Best : Natural := 0;
   Checksum : Integer := 0;
   Sign : Integer := 1;
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;
begin
   for I in P'Range loop
      P (I) := I;
      Counts (I) := I + 1;
   end loop;
   loop
      Work := P;
      Flips := 0;
      while Work (0) /= 0 loop
         K := Work (0);
         for I in 0 .. (K - 1) / 2 loop
            Temp := Work (I);
            Work (I) := Work (K - I);
            Work (K - I) := Temp;
         end loop;
         Flips := Flips + 1;
      end loop;
      Best := Integer'Max (Best, Flips);
      Checksum := Checksum + Sign * Flips;
      Sign := -Sign;
      R := 1;
      while R < N loop
         First := P (0);
         P (0 .. R - 1) := P (1 .. R);
         P (R) := First;
         Counts (R) := Counts (R) - 1;
         exit when Counts (R) > 0;
         Counts (R) := R + 1;
         R := R + 1;
      end loop;
      exit when R = N;
   end loop;
   Put_Line (Image (Checksum));
   Put_Line ("Pfannkuchen(" & Image (N) & ") = " & Image (Best));
end Main;
