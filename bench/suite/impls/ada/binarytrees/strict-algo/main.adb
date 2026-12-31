with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 10);
   Depth : constant Natural := Integer'Max (N, 6);
   type Node is record
      Left, Right : Natural;
   end record;
   package Pools is new Ada.Containers.Vectors (Positive, Node);
   subtype Count is Long_Long_Integer;
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;

   function Build (Pool : in out Pools.Vector; D : Natural) return Positive is
      P : Node := (0, 0);
   begin
      if D > 0 then
         P.Left := Build (Pool, D - 1);
         P.Right := Build (Pool, D - 1);
      end if;
      Pool.Append (P);
      return Pool.Last_Index;
   end Build;

   function Check (Pool : Pools.Vector; Root : Positive) return Count is
      P : constant Node := Pool.Element (Root);
   begin
      if P.Left = 0 then
         return 1;
      end if;
      return 1 + Check (Pool, P.Left) + Check (Pool, P.Right);
   end Check;

   function Temporary (D : Natural) return Count is
      Pool : Pools.Vector;
      Root : constant Positive := Build (Pool, D);
   begin
      return Check (Pool, Root);
   end Temporary;

   Long_Lived : Pools.Vector;
   Root : Positive;
   D : Natural := 4;
   Total, Iterations : Count;
begin
   Put_Line ("stretch tree of depth " & Image (Depth + 1) & ASCII.HT &
             " check:" & Temporary (Depth + 1)'Image);
   Root := Build (Long_Lived, Depth);
   while D <= Depth loop
      Iterations := 2 ** (Depth - D + 4);
      Total := 0;
      for I in 1 .. Iterations loop
         Total := Total + Temporary (D);
      end loop;
      declare
         S : constant String := Iterations'Image;
      begin
         Put_Line (S (2 .. S'Last) & ASCII.HT & " trees of depth " & Image (D) &
                   ASCII.HT & " check:" & Total'Image);
      end;
      D := D + 2;
   end loop;
   Put_Line ("long lived tree of depth " & Image (Depth) & ASCII.HT &
             " check:" & Check (Long_Lived, Root)'Image);
end Main;
