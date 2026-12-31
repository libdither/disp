with Ada.Containers.Hashed_Maps;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams; use Ada.Streams;
with Ada.Text_IO.Text_Streams; use Ada.Text_IO.Text_Streams;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Interfaces; use Interfaces;

procedure Main is
   function Read_All return Unbounded_String is
      Input : constant Stream_Access := Stream (Standard_Input);
      Chunk : Stream_Element_Array (1 .. 65_536);
      Last : Stream_Element_Offset;
      Text : String (1 .. Chunk'Length);
      Result : Unbounded_String;
   begin
      loop
         Input.Read (Chunk, Last);
         exit when Last = 0;
         for I in 1 .. Last loop
            Text (Integer (I)) := Character'Val (Chunk (I));
         end loop;
         Append (Result, Text (1 .. Integer (Last)));
      end loop;
      return Result;
   end Read_All;

   Data : constant Unbounded_String := Read_All;
   function Image (X : Integer) return String is
      S : constant String := X'Image;
   begin
      return (if X < 0 then S else S (2 .. S'Last));
   end Image;
   subtype Count is Long_Long_Integer;
   subtype Word is Unsigned_64;
   type Counts is array (Natural range <>) of Count;
   Alphabet : constant String := "ACGT";
   One : Counts (0 .. 3) := (others => 0);
   Two : Counts (0 .. 15) := (others => 0);
   Seq : Unbounded_String;
   N : Natural := 0;
   Active : Boolean := False;
   I, Start : Positive := 1;
   B, Prev : Natural := 0;

   function Base (C : Character) return Natural is
     (case C is
         when 'a' | 'A' => 0, when 'c' | 'C' => 1,
         when 'g' | 'G' => 2, when 't' | 'T' => 3,
         when others => 4);

   procedure Frequencies (Table : in out Counts; Total : Count) is
      K, Pct : Natural;
   begin
      for J in Table'Range loop
         K := 0;
         for L in Table'Range loop
            if Table (L) > Table (K) then K := L; end if;
         end loop;
         Pct := Natural ((200000 * Table (K) + Total) / (2 * Total));
         if Table'Length = 16 then Put (Alphabet (K / 4 + 1)); end if;
         Put (Alphabet (K mod 4 + 1));
         declare
            Fraction : constant String := Image (1000 + Pct mod 1000);
         begin
            Put_Line (" " & Image (Pct / 1000) & "." & Fraction (Fraction'First + 1 .. Fraction'Last));
         end;
         Table (K) := -1;
      end loop;
      New_Line;
   end Frequencies;

   function Hash (Key : Word) return Ada.Containers.Hash_Type is
     (Ada.Containers.Hash_Type'Mod (Key xor Shift_Right (Key, 32)));
   package Maps is new Ada.Containers.Hashed_Maps (Word, Count, Hash, "=");

   procedure Query (Pattern : String) is
      K : constant Positive := Pattern'Length;
      Mask : constant Word := Shift_Left (1, 2 * K) - 1;
      Code, Key : Word := 0;
      Table : Maps.Map;
      Pos : Maps.Cursor;
      Inserted : Boolean;
      Hits : Count := 0;
   begin
      for J in 1 .. N loop
         Code := (Shift_Left (Code, 2) or Word (Character'Pos (Element (Seq, J)))) and Mask;
         if J >= K then
            Table.Insert (Code, 1, Pos, Inserted);
            if not Inserted then Table.Replace_Element (Pos, Maps.Element (Pos) + 1); end if;
         end if;
      end loop;
      for C of Pattern loop Key := Shift_Left (Key, 2) or Word (Base (C)); end loop;
      if Table.Contains (Key) then Hits := Table.Element (Key); end if;
      declare
         S : constant String := Hits'Image;
      begin
         Put_Line (S (2 .. S'Last) & ASCII.HT & Pattern);
      end;
   end Query;
begin
   while I <= Length (Data) loop
      Start := I;
      while I <= Length (Data) and then Element (Data, I) not in ASCII.CR | ASCII.LF loop
         I := I + 1;
      end loop;
      if Element (Data, Start) = '>' then
         exit when Active;
         Active := I - Start >= 6 and then Slice (Data, Start, Start + 5) = ">THREE";
      elsif Active then
         for J in Start .. I - 1 loop
            B := Base (Element (Data, J));
            if B < 4 then Append (Seq, Character'Val (B)); end if;
         end loop;
      end if;
      I := I + 1;
   end loop;
   N := Length (Seq);
   for J in 1 .. N loop
      B := Character'Pos (Element (Seq, J));
      One (B) := One (B) + 1;
      if J > 1 then Two (4 * Prev + B) := Two (4 * Prev + B) + 1; end if;
      Prev := B;
   end loop;
   Frequencies (One, Count'Max (1, Count (N)));
   Frequencies (Two, Count'Max (1, Count (N) - 1));
   Query ("GGT");
   Query ("GGTA");
   Query ("GGTATT");
   Query ("GGTATTTTAATT");
   Query ("GGTATTTTAATTTATAGT");
end Main;
