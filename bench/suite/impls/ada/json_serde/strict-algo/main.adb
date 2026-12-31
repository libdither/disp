with Ada.Containers.Vectors;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line; use Ada.Command_Line;
with Interfaces; use Interfaces;

procedure Main is
   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 50);
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;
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
   type Kind is (Obj, Arr, Str, Num, Bool, Nil);
   type Node is record
      Tag : Kind;
      Key, Text : Unbounded_String;
      Value : Word := 0;
      After : Positive := 1;
   end record;
   -- Nodes are in preorder. After points just beyond the subtree.
   package Nodes is new Ada.Containers.Vectors (Positive, Node);
   Tree : Nodes.Vector;
   Raw, Output : Unbounded_String;
   Pos : Positive := 1;
   Count, Total : Word := 0;
   Hash : Word := 16#CBF29CE484222325#;

   function Current return Character is (Element (Raw, Pos));

   procedure Expect (C : Character) is
   begin
      if Current /= C then raise Program_Error; end if;
      Pos := Pos + 1;
   end Expect;

   function Quoted return Unbounded_String is
      Start : constant Positive := Pos + 1;
   begin
      Expect ('"');
      while Current /= '"' loop Pos := Pos + 1; end loop;
      Pos := Pos + 1;
      return Unbounded_Slice (Raw, Start, Pos - 2);
   end Quoted;

   procedure Parse (Key : Unbounded_String := Null_Unbounded_String) is
      Id : constant Positive := Tree.Last_Index + 1;
      Item : Node;
      Name : Unbounded_String;
      Closing : Character;
   begin
      Item.Key := Key;
      Tree.Append (Item);
      case Current is
         when '{' | '[' =>
            Item.Tag := (if Current = '{' then Obj else Arr);
            Closing := (if Item.Tag = Obj then '}' else ']');
            Pos := Pos + 1;
            while Current /= Closing loop
               if Tree.Last_Index > Id then Expect (','); end if;
               if Item.Tag = Obj then
                  Name := Quoted;
                  Expect (':');
               end if;
               Parse (Name);
            end loop;
            Pos := Pos + 1;
         when '"' =>
            Item.Tag := Str;
            Item.Text := Quoted;
         when 't' | 'f' =>
            Item.Tag := Bool;
            Item.Value := Boolean'Pos (Current = 't');
            Pos := Pos + (if Current = 't' then 4 else 5);
         when 'n' =>
            Item.Tag := Nil;
            Pos := Pos + 4;
         when '0' .. '9' =>
            Item.Tag := Num;
            while Current in '0' .. '9' loop
               Item.Value := Item.Value * 10 + Word (Character'Pos (Current) - 48);
               Pos := Pos + 1;
            end loop;
         when others => raise Program_Error;
      end case;
      Item.After := Tree.Last_Index + 1;
      Tree.Replace_Element (Id, Item);
   end Parse;

   procedure Walk (Id : Positive) is
      Item : constant Node := Tree.Element (Id);
      Child : Positive := Id + 1;
   begin
      Count := Count + 1;
      if Item.Tag = Num then Total := Total + Item.Value; end if;
      while Child < Item.After loop
         Walk (Child);
         Child := Tree.Element (Child).After;
      end loop;
   end Walk;

   procedure Serialize (Id : Positive) is
      Item : constant Node := Tree.Element (Id);
      Child : Positive := Id + 1;
   begin
      case Item.Tag is
         when Obj | Arr =>
            Append (Output, Character'(if Item.Tag = Obj then '{' else '['));
            while Child < Item.After loop
               if Child > Id + 1 then Append (Output, ','); end if;
               if Item.Tag = Obj then
                  Append (Output, '"' & Tree.Element (Child).Key & """:");
               end if;
               Serialize (Child);
               Child := Tree.Element (Child).After;
            end loop;
            Append (Output, Character'(if Item.Tag = Obj then '}' else ']'));
         when Str => Append (Output, '"' & Item.Text & '"');
         when Num =>
            declare
               S : constant String := Item.Value'Image;
            begin
               Append (Output, S (2 .. S'Last));
            end;
         when Bool => Append (Output, String'(if Item.Value = 1 then "true" else "false"));
         when Nil => Append (Output, "null");
      end case;
   end Serialize;
begin
   Append (Raw, "{""items"":[");
   for I in 0 .. N - 1 loop
      if I > 0 then Append (Raw, ','); end if;
      Append (Raw, "{""id"":" & Image (I) & ",""active"":" & (if I mod 2 = 0 then "true" else "false") &
              ",""name"":""item_" & Image (I) & """,""tags"":[" & Image (I mod 7) & "," &
              Image ((I + 1) mod 7) & "," & Image ((I + 2) mod 7) &
              "],""meta"":{""score"":" & Image ((I * 37 + 11) mod 10000) &
              ",""opt"":" & (if I mod 5 = 0 then "null" else Image ((I * 17 + 3) mod 1000)) & "}}");
   end loop;
   Append (Raw, "],""count"":" & Image (N) & "}");
   Parse;
   Walk (1);
   Serialize (1);
   if Pos /= Length (Raw) + 1 or Output /= Raw then raise Program_Error; end if;
   for I in 1 .. Length (Output) loop
      Hash := (Hash xor Word (Character'Pos (Element (Output, I)))) * 1099511628211;
   end loop;
   Put_Line (Image (Length (Output)) & Count'Image & Total'Image & " " & Hex (Hash));
end Main;
