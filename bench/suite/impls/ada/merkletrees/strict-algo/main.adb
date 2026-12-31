with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;
with Interfaces; use Interfaces;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 10);
   function Hex (X : Unsigned_64) return String is
      Symbols : constant String := "0123456789abcdef";
      Result : String (1 .. 16);
      V : Unsigned_64 := X;
   begin
      for I in reverse Result'Range loop
         Result (I) := Symbols (1 + Integer (V and 15));
         V := Shift_Right (V, 4);
      end loop;
      return Result;
   end Hex;
   subtype Word is Unsigned_64;
   type Node is record
      Hash : Word;
      Left, Right : Natural;
   end record;
   package Pools is new Ada.Containers.Vectors (Positive, Node);
   Tree : Pools.Vector;

   function Mix (X : Word) return Word is
      A : constant Word := (X xor Shift_Right (X, 30)) * 16#BF58476D1CE4E5B9#;
      B : constant Word := (A xor Shift_Right (A, 27)) * 16#94D049BB133111EB#;
   begin
      return B xor Shift_Right (B, 31);
   end Mix;

   function Combine (L, R : Natural) return Word is
     (Mix (Tree.Element (L).Hash xor Rotate_Left (Tree.Element (R).Hash, 17) xor 16#D1B54A32D192ED03#));

   function Build (D : Natural; Index : Word) return Positive is
      P : Node;
   begin
      if D = 0 then
         P := (Mix (Index xor 16#9E3779B97F4A7C15#), 0, 0);
      else
         P.Left := Build (D - 1, Index * 2);
         P.Right := Build (D - 1, Index * 2 + 1);
         P.Hash := Combine (P.Left, P.Right);
      end if;
      Tree.Append (P);
      return Tree.Last_Index;
   end Build;

   function Verify (Index : Positive) return Word is
      P : constant Node := Tree.Element (Index);
      L, R : Word;
   begin
      if P.Left = 0 then
         return 1;
      end if;
      L := Verify (P.Left);
      R := Verify (P.Right);
      if L = 0 or R = 0 or P.Hash /= Combine (P.Left, P.Right) then
         return 0;
      end if;
      return 1 + L + R;
   end Verify;

   Root : constant Positive := Build (N, 0);
begin
   Put_Line (Hex (Tree.Element (Root).Hash) & Verify (Root)'Image);
end Main;
