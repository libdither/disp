with Ada.Text_IO, Ada.Integer_Text_IO, Ada.Command_Line;
use Ada.Text_IO, Ada.Integer_Text_IO, Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 7);
   type Perm is array (0 .. N - 1) of Natural;
   P, W, C : Perm;
   K, R, T, F, Best : Natural := 0;
   Sum : Integer := 0;
   Sign : Integer := 1;
begin
   for I in P'Range loop P (I) := I; C (I) := I + 1; end loop;
   loop
      W := P; F := 0;
      while W (0) /= 0 loop
         K := W (0);
         for I in 0 .. (K - 1) / 2 loop T := W (I); W (I) := W (K - I); W (K - I) := T; end loop;
         F := F + 1;
      end loop;
      Best := Natural'Max (Best, F); Sum := Sum + Sign * F; Sign := -Sign;
      R := 1;
      while R < N loop
         T := P (0); P (0 .. R - 1) := P (1 .. R); P (R) := T;
         C (R) := C (R) - 1;
         exit when C (R) > 0;
         C (R) := R + 1; R := R + 1;
      end loop;
      exit when R = N;
   end loop;
   Put (Sum, 0); New_Line;
   Put ("Pfannkuchen("); Put (N, 0); Put (") = "); Put (Best, 0); New_Line;
end Main;
