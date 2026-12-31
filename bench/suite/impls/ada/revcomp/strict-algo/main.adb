with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams; use Ada.Streams;
with Ada.Text_IO.Text_Streams; use Ada.Text_IO.Text_Streams;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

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
   Output : constant Stream_Access := Stream (Standard_Output);
   Source : constant String := "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
   Target : constant String := "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
   Table : array (Character) of Character;
   Seq : Unbounded_String;
   N : constant Natural := Length (Data);
   I, Start, Last : Positive := 1;

   procedure Flush_Sequence is
      Row : String (1 .. 60);
      Used : Natural := 0;
   begin
      for J in reverse 1 .. Length (Seq) loop
         Used := Used + 1;
         Row (Used) := Table (Element (Seq, J));
         if Used = 60 or J = 1 then
            String'Write (Output, Row (1 .. Used) & ASCII.LF);
            Used := 0;
         end if;
      end loop;
      Seq := Null_Unbounded_String;
   end Flush_Sequence;
begin
   for C in Character loop Table (C) := C; end loop;
   for J in Source'Range loop Table (Source (J)) := Target (J); end loop;
   while I <= N loop
      Start := I;
      while I <= N and then Element (Data, I) not in ASCII.CR | ASCII.LF loop
         I := I + 1;
      end loop;
      Last := I;
      if I <= N and then Element (Data, I) = ASCII.CR then I := I + 1; end if;
      if I <= N and then Element (Data, I) = ASCII.LF then I := I + 1; end if;
      if Element (Data, Start) = '>' then
         Flush_Sequence;
         String'Write (Output, Slice (Data, Start, I - 1));
      else
         Append (Seq, Slice (Data, Start, Last - 1));
      end if;
   end loop;
   Flush_Sequence;
end Main;
