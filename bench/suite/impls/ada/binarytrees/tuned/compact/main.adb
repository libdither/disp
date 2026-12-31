with Ada.Text_IO, Ada.Command_Line, Ada.Unchecked_Deallocation;
use Ada.Text_IO, Ada.Command_Line;

procedure Main is
   subtype I64 is Long_Long_Integer;
   type Node;
   type Ptr is access Node;
   type Node is record L, R : Ptr; end record;
   procedure Free is new Ada.Unchecked_Deallocation (Node, Ptr);

   function S (X : I64) return String is
     (declare T : constant String := X'Image; begin T (2 .. T'Last));

   function Make (D : Natural) return Ptr is
     (if D = 0 then new Node'(null, null) else new Node'(Make (D - 1), Make (D - 1)));

   function Check (P : in out Ptr; Drop : Boolean := True) return I64 is
      Res : constant I64 := (if P.L = null then 1 else 1 + Check (P.L, Drop) + Check (P.R, Drop));
   begin
      if Drop then Free (P); end if;
      return Res;
   end Check;

   N : constant Natural := Natural'Max (6, (if Argument_Count > 0 then Natural'Value (Argument (1)) else 10));
   P, Long : Ptr;
   D : Natural := 4;
   It, Sum : I64;
begin
   P := Make (N + 1);
   Put_Line ("stretch tree of depth " & S (I64 (N + 1)) & ASCII.HT & " check:" & Check (P)'Image);
   Long := Make (N);
   while D <= N loop
      It := 2 ** (N - D + 4);
      Sum := 0;
      for I in 1 .. It loop
         P := Make (D);
         Sum := Sum + Check (P);
      end loop;
      Put_Line (S (It) & ASCII.HT & " trees of depth " & S (I64 (D)) & ASCII.HT & " check:" & Sum'Image);
      D := D + 2;
   end loop;
   Put_Line ("long lived tree of depth " & S (I64 (N)) & ASCII.HT & " check:" & Check (Long)'Image);
end Main;
