with Ada.Text_IO, Ada.Streams, Ada.Text_IO.Text_Streams, Ada.Strings.Unbounded;
use Ada.Text_IO, Ada.Streams, Ada.Text_IO.Text_Streams, Ada.Strings.Unbounded;

procedure Main is
   Inp : constant Stream_Access := Stream (Standard_Input);
   Outp : constant Stream_Access := Stream (Standard_Output);
   Src : constant String := "ABCDGHKMNRSTUVWY";
   Dst : constant String := "TVGHCDMKNYSAABWR";
   Lut : array (Character) of Character;
   Data, Seq : Unbounded_String;
   Buf : Stream_Element_Array (1 .. 65536);
   Txt : String (1 .. 65536);
   Got : Stream_Element_Offset;
   I, S, N : Natural := 1;

   procedure Flush is
      Row : String (1 .. 61);
      U : Natural := 0;
   begin
      for J in reverse 1 .. Length (Seq) loop
         U := U + 1;
         Row (U) := Lut (Element (Seq, J));
         if U = 60 or J = 1 then
            Row (U + 1) := ASCII.LF;
            String'Write (Outp, Row (1 .. U + 1));
            U := 0;
         end if;
      end loop;
      Seq := Null_Unbounded_String;
   end Flush;
begin
   for C in Character loop Lut (C) := C; end loop;
   for J in Src'Range loop
      Lut (Src (J)) := Dst (J);
      Lut (Character'Val (Character'Pos (Src (J)) + 32)) := Dst (J);
   end loop;
   loop
      Inp.Read (Buf, Got);
      exit when Got = 0;
      for J in 1 .. Got loop Txt (Natural (J)) := Character'Val (Buf (J)); end loop;
      Append (Data, Txt (1 .. Natural (Got)));
   end loop;
   N := Length (Data);
   while I <= N loop
      S := I;
      while I <= N and then Element (Data, I) /= ASCII.LF loop I := I + 1; end loop;
      if I <= N then I := I + 1; end if;
      if Element (Data, S) = '>' then
         Flush;
         String'Write (Outp, Slice (Data, S, I - 1));
      else
         for J in S .. I - 1 loop
            if Element (Data, J) not in ASCII.CR | ASCII.LF then Append (Seq, Element (Data, J)); end if;
         end loop;
      end if;
   end loop;
   Flush;
end Main;
