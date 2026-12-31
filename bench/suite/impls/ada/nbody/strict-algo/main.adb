with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Numerics.Long_Elementary_Functions; use Ada.Numerics.Long_Elementary_Functions;
with Ada.Long_Float_Text_IO; use Ada.Long_Float_Text_IO;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 1000);
   type Vector is array (1 .. 3) of Long_Float;
   type Planet is record
      P, V : Vector;
      Mass : Long_Float;
   end record;
   -- Velocities per year and masses scaled by the solar mass.
   B : array (1 .. 5) of Planet := (
      ((0.0, 0.0, 0.0),
       (0.0, 0.0, 0.0), 39.47841760435743),
      ((4.841431442464721, -1.1603200440274284, -0.10362204447112311),
       (0.606326392995832, 2.81198684491626, -0.02521836165988763), 0.03769367487038949),
      ((8.34336671824458, 4.124798564124305, -0.4035234171143214),
       (-1.0107743461787924, 1.8256623712304119, 0.008415761376584154), 0.011286326131968767),
      ((12.894369562139131, -15.111151401698631, -0.22330757889265573),
       (1.0827910064415354, 0.8687130181696082, -0.010832637401363636), 0.0017237240570597112),
      ((15.379697114850917, -25.919314609987964, 0.17925877295037118),
       (0.979090732243898, 0.5946989986476762, -0.034755955504078104), 0.0020336868699246304));
   Momentum : Vector := (others => 0.0);
   D : Vector;
   D2, Mag : Long_Float;

   function Squared (X : Vector) return Long_Float is
     (X (1) * X (1) + X (2) * X (2) + X (3) * X (3));

   function Distance (I, J : Positive) return Vector is
     (for K in Vector'Range => B (I).P (K) - B (J).P (K));

   procedure Print_Energy is
      E : Long_Float := 0.0;
   begin
      for I in B'Range loop
         E := E + 0.5 * B (I).Mass * Squared (B (I).V);
         for J in I + 1 .. B'Last loop
            E := E - (B (I).Mass * B (J).Mass) / Sqrt (Squared (Distance (I, J)));
         end loop;
      end loop;
      Put (E, Fore => 1, Aft => 9, Exp => 0);
      New_Line;
   end Print_Energy;
begin
   for A of B loop
      for K in Vector'Range loop
         Momentum (K) := Momentum (K) + A.V (K) * A.Mass;
      end loop;
   end loop;
   for K in Vector'Range loop
      B (1).V (K) := -Momentum (K) / B (1).Mass;
   end loop;
   Print_Energy;
   for Step in 1 .. N loop
      for I in B'Range loop
         for J in I + 1 .. B'Last loop
            D := Distance (I, J);
            D2 := Squared (D);
            Mag := 0.01 / (D2 * Sqrt (D2));
            for K in Vector'Range loop
               B (I).V (K) := B (I).V (K) - (D (K) * B (J).Mass) * Mag;
               B (J).V (K) := B (J).V (K) + (D (K) * B (I).Mass) * Mag;
            end loop;
         end loop;
      end loop;
      for A of B loop
         for K in Vector'Range loop
            A.P (K) := A.P (K) + 0.01 * A.V (K);
         end loop;
      end loop;
   end loop;
   Print_Energy;
end Main;
