with Ada.Text_IO, Ada.Streams, Ada.Text_IO.Text_Streams, Ada.Unchecked_Deallocation, Interfaces.C, System;
use Ada.Text_IO, Ada.Streams, Ada.Text_IO.Text_Streams, Interfaces.C;

procedure Main is
   pragma Suppress (All_Checks);
   type Str_Ptr is access String;
   procedure Free_Str is new Ada.Unchecked_Deallocation (String, Str_Ptr);
   type Lut_Arr is array (Character) of Character;
   type Lut_Ptr is access Lut_Arr;
   procedure Free_Lut is new Ada.Unchecked_Deallocation (Lut_Arr, Lut_Ptr);

   type Pthread_T is mod 2 ** 64;
   type Start_Fn is access function (Arg : System.Address) return System.Address;
   pragma Convention (C, Start_Fn);
   function Pthread_Create (T : out Pthread_T; A : System.Address; F : Start_Fn; Arg : System.Address) return int;
   pragma Import (C, Pthread_Create, "pthread_create");
   function Pthread_Join (T : Pthread_T; R : System.Address) return int;
   pragma Import (C, Pthread_Join, "pthread_join");

   type Section is record
      Data    : Str_Ptr;
      Hdr_Lo  : Natural;
      Hdr_Hi  : Natural;
      Body_Lo : Natural;
      Body_Hi : Natural;
      Out_Buf : Str_Ptr;
      Out_Len : Natural;
      Lut     : Lut_Ptr;
   end record;
   type Sec_Arr is array (Positive range <>) of aliased Section;
   type Sec_Ptr is access Sec_Arr;
   procedure Free_Sec is new Ada.Unchecked_Deallocation (Sec_Arr, Sec_Ptr);

   function Process_Section (Arg : System.Address) return System.Address;
   pragma Convention (C, Process_Section);

   function Process_Section (Arg : System.Address) return System.Address is
      S : Section with Import, Address => Arg;
      B_Len : constant Natural := (if S.Body_Hi >= S.Body_Lo then S.Body_Hi - S.Body_Lo + 1 else 0);
      Dst : Str_Ptr;
      Op, Col, Need, I : Natural := 0;
      Ch : Character;
   begin
      if B_Len = 0 then
         S.Out_Buf := null; S.Out_Len := 0;
         return System.Null_Address;
      end if;
      Dst := new String (1 .. B_Len + B_Len / 60 + 4);
      I := S.Body_Hi;
      while I >= S.Body_Lo loop
         Need := 60 - Col;
         if I - S.Body_Lo + 1 >= Need then
            for K in 1 .. Need loop
               Ch := S.Data (I);
               I := I - 1;
               exit when Ch = ASCII.LF or else Ch = ASCII.CR;
               Op := Op + 1;
               Dst (Op) := S.Lut (Ch);
               Col := Col + 1;
            end loop;
            if Col = 60 then
               Op := Op + 1;
               Dst (Op) := ASCII.LF;
               Col := 0;
            end if;
         else
            Ch := S.Data (I);
            I := I - 1;
            if Ch /= ASCII.LF and then Ch /= ASCII.CR then
               Op := Op + 1;
               Dst (Op) := S.Lut (Ch);
               Col := Col + 1;
               if Col = 60 then
                  Op := Op + 1;
                  Dst (Op) := ASCII.LF;
                  Col := 0;
               end if;
            end if;
         end if;
      end loop;
      if Col > 0 then
         Op := Op + 1;
         Dst (Op) := ASCII.LF;
      end if;
      S.Out_Buf := Dst;
      S.Out_Len := Op;
      return System.Null_Address;
   end Process_Section;

   Inp : constant Stream_Access := Stream (Standard_Input);
   Outp : constant Stream_Access := Stream (Standard_Output);
   Chunk : Stream_Element_Array (1 .. 65536);
   Got : Stream_Element_Offset;
   Cap : Natural := 65536;
   Len : Natural := 0;
   Data : Str_Ptr := new String (1 .. Cap);
   Next_Data : Str_Ptr;
   Lut : Lut_Ptr := new Lut_Arr;
   Src : constant String := "ABCDGHKMNRSTUVWY";
   Dst : constant String := "TVGHCDMKNYSAABWR";
   Sec_Cap : Natural := 16;
   Num_Secs : Natural := 0;
   Secs : Sec_Ptr := new Sec_Arr (1 .. Sec_Cap);
   Next_Secs : Sec_Ptr;
   Pos, H_Lo, H_Hi, B_Lo, B_Hi : Natural;
   Threads : array (1 .. 16) of Pthread_T;
   Spawned : Natural := 0;
   Rc : int;
   Dummy : System.Address;
begin
   for C in Character loop Lut (C) := C; end loop;
   for J in Src'Range loop
      Lut (Src (J)) := Dst (J);
      Lut (Character'Val (Character'Pos (Src (J)) + 32)) := Dst (J);
   end loop;

   loop
      Inp.Read (Chunk, Got);
      exit when Got = 0;
      if Len + Natural (Got) > Cap then
         while Len + Natural (Got) > Cap loop Cap := Cap * 2; end loop;
         Next_Data := new String (1 .. Cap);
         if Len > 0 then Next_Data (1 .. Len) := Data (1 .. Len); end if;
         Free_Str (Data);
         Data := Next_Data;
      end if;
      for J in 1 .. Got loop
         Len := Len + 1;
         Data (Len) := Character'Val (Chunk (J));
      end loop;
   end loop;

   Pos := 1;
   while Pos <= Len loop
      H_Lo := 1; H_Hi := 0;
      if Data (Pos) = '>' then
         H_Lo := Pos;
         while Pos <= Len and then Data (Pos) /= ASCII.LF loop Pos := Pos + 1; end loop;
         if Pos <= Len then Pos := Pos + 1; end if;
         H_Hi := Pos - 1;
      end if;
      B_Lo := Pos;
      while Pos <= Len and then Data (Pos) /= '>' loop Pos := Pos + 1; end loop;
      B_Hi := Pos - 1;
      if Num_Secs = Sec_Cap then
         Sec_Cap := Sec_Cap * 2;
         Next_Secs := new Sec_Arr (1 .. Sec_Cap);
         Next_Secs (1 .. Num_Secs) := Secs (1 .. Num_Secs);
         Free_Sec (Secs);
         Secs := Next_Secs;
      end if;
      Num_Secs := Num_Secs + 1;
      Secs (Num_Secs) := (Data, H_Lo, H_Hi, B_Lo, B_Hi, null, 0, Lut);
   end loop;

   if Num_Secs > 1 and then Len >= 256 * 1024 then
      for Idx in 1 .. Num_Secs - 1 loop
         if Spawned < Threads'Length then
            Spawned := Spawned + 1;
            Rc := Pthread_Create (Threads (Spawned), System.Null_Address, Process_Section'Access, Secs (Idx)'Address);
         else
            Dummy := Process_Section (Secs (Idx)'Address);
         end if;
      end loop;
      Dummy := Process_Section (Secs (Num_Secs)'Address);
      for Idx in 1 .. Spawned loop
         Rc := Pthread_Join (Threads (Idx), System.Null_Address);
      end loop;
   else
      for Idx in 1 .. Num_Secs loop
         Dummy := Process_Section (Secs (Idx)'Address);
      end loop;
   end if;

   for Idx in 1 .. Num_Secs loop
      if Secs (Idx).Hdr_Hi >= Secs (Idx).Hdr_Lo then
         String'Write (Outp, Data (Secs (Idx).Hdr_Lo .. Secs (Idx).Hdr_Hi));
      end if;
      if Secs (Idx).Out_Len > 0 then
         String'Write (Outp, Secs (Idx).Out_Buf (1 .. Secs (Idx).Out_Len));
         Free_Str (Secs (Idx).Out_Buf);
      end if;
   end loop;

   Free_Sec (Secs);
   Free_Lut (Lut);
   Free_Str (Data);
end Main;
