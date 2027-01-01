with Ada.Text_IO, Ada.Text_IO.Text_Streams, Ada.Command_Line, Ada.Unchecked_Deallocation, Interfaces, Interfaces.C, System;
use Ada.Text_IO, Ada.Text_IO.Text_Streams, Ada.Command_Line, Interfaces, Interfaces.C;

procedure Main is
   pragma Suppress (All_Checks);
   type Cr_Arr is array (Natural range <>) of Long_Float;
   type Cr_Ptr is access Cr_Arr;
   type Str_Ptr is access String;
   procedure Free_Cr is new Ada.Unchecked_Deallocation (Cr_Arr, Cr_Ptr);
   procedure Free_Str is new Ada.Unchecked_Deallocation (String, Str_Ptr);

   type Pthread_T is mod 2 ** 64;
   type Start_Fn is access function (Arg : System.Address) return System.Address;
   pragma Convention (C, Start_Fn);
   function Pthread_Create (T : out Pthread_T; A : System.Address; F : Start_Fn; Arg : System.Address) return int;
   pragma Import (C, Pthread_Create, "pthread_create");
   function Pthread_Join (T : Pthread_T; R : System.Address) return int;
   pragma Import (C, Pthread_Join, "pthread_join");
   function Sysconf (Name : int) return long;
   pragma Import (C, Sysconf, "sysconf");

   function Mandel8 (Cr : Cr_Ptr; Off : Natural; Ci : Long_Float) return Unsigned_8 is
      C0 : constant Long_Float := Cr (Off);     C1 : constant Long_Float := Cr (Off + 1);
      C2 : constant Long_Float := Cr (Off + 2); C3 : constant Long_Float := Cr (Off + 3);
      C4 : constant Long_Float := Cr (Off + 4); C5 : constant Long_Float := Cr (Off + 5);
      C6 : constant Long_Float := Cr (Off + 6); C7 : constant Long_Float := Cr (Off + 7);
      Zr0 : Long_Float := C0; Zi0 : Long_Float := Ci; Tr0 : Long_Float := Zr0 * Zr0; Ti0 : Long_Float := Zi0 * Zi0;
      Zr1 : Long_Float := C1; Zi1 : Long_Float := Ci; Tr1 : Long_Float := Zr1 * Zr1; Ti1 : Long_Float := Zi1 * Zi1;
      Zr2 : Long_Float := C2; Zi2 : Long_Float := Ci; Tr2 : Long_Float := Zr2 * Zr2; Ti2 : Long_Float := Zi2 * Zi2;
      Zr3 : Long_Float := C3; Zi3 : Long_Float := Ci; Tr3 : Long_Float := Zr3 * Zr3; Ti3 : Long_Float := Zi3 * Zi3;
      Zr4 : Long_Float := C4; Zi4 : Long_Float := Ci; Tr4 : Long_Float := Zr4 * Zr4; Ti4 : Long_Float := Zi4 * Zi4;
      Zr5 : Long_Float := C5; Zi5 : Long_Float := Ci; Tr5 : Long_Float := Zr5 * Zr5; Ti5 : Long_Float := Zi5 * Zi5;
      Zr6 : Long_Float := C6; Zi6 : Long_Float := Ci; Tr6 : Long_Float := Zr6 * Zr6; Ti6 : Long_Float := Zi6 * Zi6;
      Zr7 : Long_Float := C7; Zi7 : Long_Float := Ci; Tr7 : Long_Float := Zr7 * Zr7; Ti7 : Long_Float := Zi7 * Zi7;
      B : Unsigned_8 := 0;
   begin
      for Outer in 1 .. 7 loop
         if not (Tr0 + Ti0 <= 4.0 or else Tr1 + Ti1 <= 4.0 or else Tr2 + Ti2 <= 4.0 or else Tr3 + Ti3 <= 4.0
                 or else Tr4 + Ti4 <= 4.0 or else Tr5 + Ti5 <= 4.0 or else Tr6 + Ti6 <= 4.0 or else Tr7 + Ti7 <= 4.0)
         then
            return 0;
         end if;
         for Inner in 1 .. 7 loop
            Zi0 := (Zr0 + Zr0) * Zi0 + Ci; Zr0 := Tr0 - Ti0 + C0; Tr0 := Zr0 * Zr0; Ti0 := Zi0 * Zi0;
            Zi1 := (Zr1 + Zr1) * Zi1 + Ci; Zr1 := Tr1 - Ti1 + C1; Tr1 := Zr1 * Zr1; Ti1 := Zi1 * Zi1;
            Zi2 := (Zr2 + Zr2) * Zi2 + Ci; Zr2 := Tr2 - Ti2 + C2; Tr2 := Zr2 * Zr2; Ti2 := Zi2 * Zi2;
            Zi3 := (Zr3 + Zr3) * Zi3 + Ci; Zr3 := Tr3 - Ti3 + C3; Tr3 := Zr3 * Zr3; Ti3 := Zi3 * Zi3;
            Zi4 := (Zr4 + Zr4) * Zi4 + Ci; Zr4 := Tr4 - Ti4 + C4; Tr4 := Zr4 * Zr4; Ti4 := Zi4 * Zi4;
            Zi5 := (Zr5 + Zr5) * Zi5 + Ci; Zr5 := Tr5 - Ti5 + C5; Tr5 := Zr5 * Zr5; Ti5 := Zi5 * Zi5;
            Zi6 := (Zr6 + Zr6) * Zi6 + Ci; Zr6 := Tr6 - Ti6 + C6; Tr6 := Zr6 * Zr6; Ti6 := Zi6 * Zi6;
            Zi7 := (Zr7 + Zr7) * Zi7 + Ci; Zr7 := Tr7 - Ti7 + C7; Tr7 := Zr7 * Zr7; Ti7 := Zi7 * Zi7;
         end loop;
      end loop;
      if Tr0 + Ti0 <= 4.0 then B := B or 16#80#; end if;
      if Tr1 + Ti1 <= 4.0 then B := B or 16#40#; end if;
      if Tr2 + Ti2 <= 4.0 then B := B or 16#20#; end if;
      if Tr3 + Ti3 <= 4.0 then B := B or 16#10#; end if;
      if Tr4 + Ti4 <= 4.0 then B := B or 16#08#; end if;
      if Tr5 + Ti5 <= 4.0 then B := B or 16#04#; end if;
      if Tr6 + Ti6 <= 4.0 then B := B or 16#02#; end if;
      if Tr7 + Ti7 <= 4.0 then B := B or 16#01#; end if;
      return B;
   end Mandel8;

   type Job is record
      Buf       : Str_Ptr;
      Hdr_Len   : Natural;
      Cr        : Cr_Ptr;
      N         : Natural;
      Row_Bytes : Natural;
      Inv_N     : Long_Float;
      Y0, Y1    : Natural;
   end record;

   function Render (Arg : System.Address) return System.Address;
   pragma Convention (C, Render);

   function Render (Arg : System.Address) return System.Address is
      J : Job with Import, Address => Arg;
      Full_Bytes : constant Natural := J.N / 8;
      Rem_Bits : constant Natural := J.N mod 8;
      Mask : constant Unsigned_8 := (if Rem_Bits = 0 then 16#FF# else Shift_Left (Unsigned_8'(16#FF#), 8 - Rem_Bits));
      Ci : Long_Float;
      Base : Natural;
   begin
      for Y in J.Y0 .. J.Y1 - 1 loop
         Ci := Long_Float (Y) * J.Inv_N - 1.0;
         Base := J.Hdr_Len + Y * J.Row_Bytes;
         for Bx in 0 .. Full_Bytes - 1 loop
            J.Buf (Base + Bx + 1) := Character'Val (Mandel8 (J.Cr, Bx * 8, Ci));
         end loop;
         if Rem_Bits > 0 then
            J.Buf (Base + Full_Bytes + 1) := Character'Val (Mandel8 (J.Cr, Full_Bytes * 8, Ci) and Mask);
         end if;
      end loop;
      return System.Null_Address;
   end Render;

   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 200);
   S : constant String := N'Image;
   Hdr : constant String := "P4" & ASCII.LF & S (2 .. S'Last) & S & ASCII.LF;
   Inv_N : constant Long_Float := 2.0 / Long_Float (N);
   Row_Bytes : constant Natural := (N + 7) / 8;
   Padded_N : constant Natural := Row_Bytes * 8;
   Cr : Cr_Ptr := new Cr_Arr (0 .. Padded_N - 1);
   Total : Str_Ptr := new String (1 .. Hdr'Length + N * Row_Bytes);
   Cpus : constant Natural := Natural (long'Max (1, long'Min (16, Sysconf (84))));
   Nt, Y0, Y1 : Natural;
   Jobs : array (1 .. 16) of aliased Job;
   Threads : array (1 .. 16) of Pthread_T;
   Rc : int;
   Dummy : System.Address;
begin
   for X in 0 .. N - 1 loop Cr (X) := Long_Float (X) * Inv_N - 1.5; end loop;
   for X in N .. Padded_N - 1 loop Cr (X) := 4.0; end loop;
   Total (1 .. Hdr'Length) := Hdr;

   if N >= 64 and then Cpus > 1 then
      Nt := Natural'Min (Cpus, N / 16);
      for T in 1 .. Nt loop
         Y0 := (N * (T - 1)) / Nt;
         Y1 := (N * T) / Nt;
         Jobs (T) := (Total, Hdr'Length, Cr, N, Row_Bytes, Inv_N, Y0, Y1);
         if T < Nt then
            Rc := Pthread_Create (Threads (T), System.Null_Address, Render'Access, Jobs (T)'Address);
         end if;
      end loop;
      Dummy := Render (Jobs (Nt)'Address);
      for T in 1 .. Nt - 1 loop
         Rc := Pthread_Join (Threads (T), System.Null_Address);
      end loop;
   else
      Jobs (1) := (Total, Hdr'Length, Cr, N, Row_Bytes, Inv_N, 0, N);
      Dummy := Render (Jobs (1)'Address);
   end if;

   String'Write (Stream (Standard_Output), Total.all);
   Free_Str (Total);
   Free_Cr (Cr);
end Main;
