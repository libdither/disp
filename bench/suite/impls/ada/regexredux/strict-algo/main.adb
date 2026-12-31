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
   A, B : Unbounded_String;
   Start : Positive := 1;
   Clean : Natural;

   procedure Count_Variants (Seq : Unbounded_String) is
      type Pattern_List is array (1 .. 9) of access constant String;
      Patterns : constant Pattern_List := (
         new String'("agggtaaa|tttaccct"),
         new String'("[cgt]gggtaaa|tttaccc[acg]"),
         new String'("a[act]ggtaaa|tttacc[agt]t"),
         new String'("ag[act]gtaaa|tttac[agt]ct"),
         new String'("agg[act]taaa|ttta[agt]cct"),
         new String'("aggg[acg]aaa|ttt[cgt]ccct"),
         new String'("agggt[cgt]aa|tt[acg]accct"),
         new String'("agggta[cgt]a|t[acg]taccct"),
         new String'("agggtaa[cgt]|[acg]ttaccct"));
      Seeds : constant array (1 .. 2) of Unsigned_16 :=
        (2#00_10_10_10_11_00_00_00#, 2#11_11_11_00_01_01_01_11#);
      Lookup : array (Unsigned_16) of Unsigned_8 := (others => 0);
      Counts, Next : array (1 .. 9) of Natural := (others => 0);
      Key, Base : Unsigned_16 := 0;
      Shift, Run, P : Natural := 0;
   begin
      -- Each pattern is an exact 8-mer or a single change on either strand.
      for Strand in Seeds'Range loop
         Lookup (Seeds (Strand)) := 1;
         for J in 0 .. 7 loop
            Shift := 2 * (if Strand = 1 then 7 - J else J);
            for Change in Unsigned_16 range 1 .. 3 loop
               Lookup (Seeds (Strand) xor Shift_Left (Change, Shift)) := Unsigned_8 (J + 2);
            end loop;
         end loop;
      end loop;
      for I in 1 .. Length (Seq) loop
         Base := (case Element (Seq, I) is
                     when 'a' | 'A' => 0, when 'c' | 'C' => 1,
                     when 'g' | 'G' => 2, when 't' | 'T' => 3,
                     when others => 4);
         if Base = 4 then
            Run := 0;
         else
            Run := Run + 1;
            Key := Shift_Left (Key, 2) or Base;
            P := Natural (Lookup (Key));
            if Run >= 8 and then P /= 0 and then I >= Next (P) then
               Counts (P) := Counts (P) + 1;
               Next (P) := I + 8;
            end if;
         end if;
      end loop;
      for J in Patterns'Range loop Put_Line (Patterns (J).all & Counts (J)'Image); end loop;
   end Count_Variants;

   procedure Substitute (Src : Unbounded_String; Dst : in out Unbounded_String; Pass : Positive) is
      N : constant Natural := Length (Src);
      I, J : Positive := 1;
      Width : Natural;
      Opening : constant Character := (if Pass = 4 then '<' else '|');
      Closing : constant Character := (if Pass = 4 then '>' else '|');
   begin
      Delete (Dst, 1, Length (Dst));
      while I <= N loop
         Width := 0;
         case Pass is
            when 1 =>
               if I + 3 <= N and then Slice (Src, I, I + 3) in "tHaN" | "tHat" then
                  Append (Dst, "<4>");
                  Width := 4;
               end if;
            when 2 =>
               if I + 2 <= N and then Slice (Src, I, I + 2) in "aND" | "caN" | "HaD" | "HaS" | "WaS" then
                  Append (Dst, "<3>");
                  Width := 3;
               end if;
            when 3 =>
               if I + 1 <= N and then Slice (Src, I, I + 1) in "aN" | "aS" | "at" | "BY" then
                  Append (Dst, "<2>");
                  Width := 2;
               end if;
            when others =>
               if Element (Src, I) = Opening then
                  J := I + 1;
                  while J <= N and then Element (Src, J) /= Closing loop J := J + 1; end loop;
                  if J > N then
                     Append (Dst, Slice (Src, I, N));
                     return;
                  elsif Pass = 4 or J > I + 1 then
                     Append (Dst, Character'(if Pass = 4 then '|' else '-'));
                     Width := J - I + 1;
                  end if;
               end if;
         end case;
         if Width = 0 then
            Append (Dst, Element (Src, I));
            Width := 1;
         end if;
         I := I + Width;
      end loop;
   end Substitute;
begin
   for I in 1 .. Length (Data) loop
      if Element (Data, I) = ASCII.LF then
         for J in Start .. I - 1 loop
            exit when Element (Data, J) = '>';
            Append (A, Element (Data, J));
         end loop;
         Start := I + 1;
      end if;
   end loop;
   Append (A, Slice (Data, Start, Length (Data)));
   Clean := Length (A);
   Count_Variants (A);
   for Pass in 1 .. 5 loop
      if Pass mod 2 = 1 then Substitute (A, B, Pass); else Substitute (B, A, Pass); end if;
   end loop;
   New_Line;
   Put_Line (Image (Length (Data)));
   Put_Line (Image (Clean));
   Put_Line (Image (Length (B)));
end Main;
