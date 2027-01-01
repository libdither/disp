with Ada.Text_IO, Ada.Command_Line, Ada.Numerics.Long_Elementary_Functions, Ada.Long_Float_Text_IO;
use Ada.Text_IO, Ada.Command_Line, Ada.Numerics.Long_Elementary_Functions, Ada.Long_Float_Text_IO;

procedure Main is
   pragma Suppress (All_Checks);
   subtype F is Long_Float;
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 1000);
   Px : array (1 .. 5) of F := (0.0, 4.841431442464721, 8.34336671824458, 12.894369562139131, 15.379697114850917);
   Py : array (1 .. 5) of F := (0.0, -1.1603200440274284, 4.124798564124305, -15.111151401698631, -25.919314609987964);
   Pz : array (1 .. 5) of F := (0.0, -0.10362204447112311, -0.4035234171143214, -0.22330757889265573, 0.17925877295037118);
   Vx : array (1 .. 5) of F := (0.0, 0.606326392995832, -1.0107743461787924, 1.0827910064415354, 0.979090732243898);
   Vy : array (1 .. 5) of F := (0.0, 2.81198684491626, 1.8256623712304119, 0.8687130181696082, 0.5946989986476762);
   Vz : array (1 .. 5) of F := (0.0, -0.02521836165988763, 0.008415761376584154, -0.010832637401363636, -0.034755955504078104);
   M  : constant array (1 .. 5) of F := (39.47841760435743, 0.03769367487038949, 0.011286326131968767, 0.0017237240570597112, 0.0020336868699246304);

   procedure Pair (I, J : Positive) with Inline is
      Dx : constant F := Px (I) - Px (J);
      Dy : constant F := Py (I) - Py (J);
      Dz : constant F := Pz (I) - Pz (J);
      D2 : constant F := Dx * Dx + Dy * Dy + Dz * Dz;
      Mag : constant F := 0.01 / (D2 * Sqrt (D2));
      Mi : constant F := M (I);
      Mj : constant F := M (J);
   begin
      Vx (I) := Vx (I) - (Dx * Mj) * Mag;
      Vy (I) := Vy (I) - (Dy * Mj) * Mag;
      Vz (I) := Vz (I) - (Dz * Mj) * Mag;
      Vx (J) := Vx (J) + (Dx * Mi) * Mag;
      Vy (J) := Vy (J) + (Dy * Mi) * Mag;
      Vz (J) := Vz (J) + (Dz * Mi) * Mag;
   end Pair;

   function Energy return F is
      E : F := 0.0;
      Dx, Dy, Dz : F;
   begin
      for I in 1 .. 5 loop
         E := E + 0.5 * M (I) * (Vx (I) * Vx (I) + Vy (I) * Vy (I) + Vz (I) * Vz (I));
         for J in I + 1 .. 5 loop
            Dx := Px (I) - Px (J); Dy := Py (I) - Py (J); Dz := Pz (I) - Pz (J);
            E := E - (M (I) * M (J)) / Sqrt (Dx * Dx + Dy * Dy + Dz * Dz);
         end loop;
      end loop;
      return E;
   end Energy;

   Mx, My, Mz : F := 0.0;
begin
   for I in 2 .. 5 loop
      Mx := Mx + Vx (I) * M (I);
      My := My + Vy (I) * M (I);
      Mz := Mz + Vz (I) * M (I);
   end loop;
   Vx (1) := -Mx / M (1); Vy (1) := -My / M (1); Vz (1) := -Mz / M (1);

   Put (Energy, 1, 9, 0); New_Line;
   for Step in 1 .. N loop
      Pair (1, 2); Pair (1, 3); Pair (1, 4); Pair (1, 5);
      Pair (2, 3); Pair (2, 4); Pair (2, 5);
      Pair (3, 4); Pair (3, 5);
      Pair (4, 5);
      for I in 1 .. 5 loop
         Px (I) := Px (I) + 0.01 * Vx (I);
         Py (I) := Py (I) + 0.01 * Vy (I);
         Pz (I) := Pz (I) + 0.01 * Vz (I);
      end loop;
   end loop;
   Put (Energy, 1, 9, 0); New_Line;
end Main;
