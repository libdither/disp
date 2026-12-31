with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;
with Interfaces; use Interfaces;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 30);
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;
   package Limbs is new Ada.Containers.Vectors (Positive, Unsigned_32);
   subtype Big is Limbs.Vector;
   subtype Wide is Unsigned_64;
   Mask : constant Wide := 16#FFFFFFFF#;

   procedure Scale (A : in out Big; Factor : Wide) is
      Carry, V : Wide := 0;
   begin
      for I in 1 .. A.Last_Index loop
         V := Wide (A.Element (I)) * Factor + Carry;
         A.Replace_Element (I, Unsigned_32 (V and Mask));
         Carry := Shift_Right (V, 32);
      end loop;
      if Carry /= 0 then A.Append (Unsigned_32 (Carry)); end if;
   end Scale;

   procedure Add (A : in out Big; B : Big) is
      Carry, V : Wide := 0;
   begin
      while A.Last_Index < B.Last_Index loop A.Append (0); end loop;
      for I in 1 .. A.Last_Index loop
         V := Wide (A.Element (I)) + Carry;
         if I <= B.Last_Index then V := V + Wide (B.Element (I)); end if;
         A.Replace_Element (I, Unsigned_32 (V and Mask));
         Carry := Shift_Right (V, 32);
      end loop;
      if Carry /= 0 then A.Append (Unsigned_32 (Carry)); end if;
   end Add;

   function Less (A, B : Big) return Boolean is
   begin
      if A.Last_Index /= B.Last_Index then return A.Last_Index < B.Last_Index; end if;
      for I in reverse 1 .. A.Last_Index loop
         if A.Element (I) /= B.Element (I) then
            return A.Element (I) < B.Element (I);
         end if;
      end loop;
      return False;
   end Less;

   procedure Subtract (A : in out Big; B : Big) is
      Borrow, V : Wide := 0;
   begin
      for I in 1 .. A.Last_Index loop
         V := Wide (A.Element (I)) - Borrow;
         if I <= B.Last_Index then V := V - Wide (B.Element (I)); end if;
         A.Replace_Element (I, Unsigned_32 (V and Mask));
         Borrow := Shift_Right (V, 63);
      end loop;
      while A.Last_Index > 1 and then A.Last_Element = 0 loop A.Delete_Last; end loop;
   end Subtract;

   -- X = Acc + 3 * Num stays nonnegative after digit elimination.
   X, Num, Den, Temp, Remainder : Big;
   K : Wide := 0;
   Line : String (1 .. 10) := (others => ' ');
   I, Digit : Natural := 0;
begin
   X.Append (3);
   Num.Append (1);
   Den.Append (1);
   while I < N loop
      K := K + 1;
      Scale (X, 2 * K + 1);
      Temp := Num;
      Scale (Temp, K - 1);
      Add (X, Temp);
      Scale (Num, K);
      Scale (Den, 2 * K + 1);
      Temp := Num;
      Scale (Temp, 4);
      if not Less (X, Temp) then
         Remainder := X;
         Digit := 0;
         while not Less (Remainder, Den) loop
            Subtract (Remainder, Den);
            Digit := Digit + 1;
         end loop;
         Temp := Remainder;
         Add (Temp, Num);
         -- The second quotient agrees iff Remainder + Num < Den.
         if Less (Temp, Den) then
            Line (I mod 10 + 1) := Character'Val (48 + Digit);
            I := I + 1;
            if I mod 10 = 0 or I = N then
               Put_Line (Line & ASCII.HT & ":" & Image (I));
               Line := (others => ' ');
            end if;
            X := Remainder;
            Scale (X, 10);
            Scale (Num, 10);
         end if;
      end if;
   end loop;
end Main;
