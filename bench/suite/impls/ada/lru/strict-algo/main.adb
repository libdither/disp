with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;
with Interfaces; use Interfaces;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 2000);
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
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;
   subtype Word is Unsigned_64;
   type Item is record
      Prev, Next : Integer := -1;
      Present : Boolean := False;
      Value : Word := 0;
   end record;
   Cache : array (0 .. 511) of Item;
   Head, Tail : Integer := -1;
   State : Word := 16#123456789ABCDEF0#;
   Hash : Word := 16#CBF29CE484222325#;
   Prime : constant Word := 1099511628211;
   Hits, Misses, Evictions, Size, K : Natural := 0;

   procedure Unlink (Key : Natural) is
      P : constant Integer := Cache (Key).Prev;
      Q : constant Integer := Cache (Key).Next;
   begin
      if P < 0 then Head := Q; else Cache (P).Next := Q; end if;
      if Q < 0 then Tail := P; else Cache (Q).Prev := P; end if;
      Cache (Key).Present := False;
   end Unlink;

   procedure Promote (Key : Natural) is
   begin
      if Cache (Key).Present then
         Unlink (Key);
      elsif Size = 256 then
         Unlink (Tail);
         Evictions := Evictions + 1;
      else
         Size := Size + 1;
      end if;
      Cache (Key).Prev := -1;
      Cache (Key).Next := Head;
      Cache (Key).Present := True;
      if Head < 0 then Tail := Key; else Cache (Head).Prev := Key; end if;
      Head := Key;
   end Promote;
begin
   for Step in 0 .. N - 1 loop
      State := State * 6364136223846793005 + 1442695040888963407;
      K := Natural (Shift_Right (State, 16) and 511);
      if Shift_Right (State, 32) mod 10 < 6 then
         if Cache (K).Present then
            Hits := Hits + 1;
            Hash := (Hash xor Cache (K).Value) * Prime;
            Promote (K);
         else
            Misses := Misses + 1;
            Hash := (Hash xor Word (K + 1)) * Prime;
         end if;
      else
         Cache (K).Value := (Shift_Right (State, 8) xor Word (Step)) and 16#FFFFFFFF#;
         Promote (K);
      end if;
   end loop;
   while Head >= 0 loop
      Hash := (Hash xor (Shift_Left (Word (Head), 32) or Cache (Head).Value)) * Prime;
      Head := Cache (Head).Next;
   end loop;
   Put_Line (Image (Hits) & Misses'Image & Evictions'Image & Size'Image & " " & Hex (Hash));
end Main;
