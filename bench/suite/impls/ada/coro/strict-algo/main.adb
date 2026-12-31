with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 100);
   type Filter is record
      Prime, Next : Natural := 0;
   end record;
   Stages : array (1 .. N) of Filter;
   Head, Tail, Stage : Natural := 0;
   X : Positive := 2;
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;
begin
   while Tail < N loop
      Stage := Head;
      while Stage /= 0 and then X mod Stages (Stage).Prime /= 0 loop
         Stage := Stages (Stage).Next;
      end loop;
      if Stage = 0 then
         Put_Line (Image (X));
         if Tail /= 0 then
            Stages (Tail).Next := Tail + 1;
         end if;
         Tail := Tail + 1;
         Stages (Tail).Prime := X;
         Head := 1;
      end if;
      X := X + 1;
   end loop;
end Main;
