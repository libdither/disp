with Ada.Text_IO, Ada.Command_Line, Ada.Numerics.Long_Elementary_Functions, Ada.Long_Float_Text_IO,
     Ada.Unchecked_Deallocation, Interfaces.C, System;
use Ada.Text_IO, Ada.Command_Line, Ada.Numerics.Long_Elementary_Functions, Ada.Long_Float_Text_IO, Interfaces.C;

procedure Main is
   pragma Suppress (All_Checks);
   subtype I64 is Long_Long_Integer;
   type Vec is array (Natural range <>) of Long_Float;
   type Vec_Ptr is access Vec;
   procedure Free_Vec is new Ada.Unchecked_Deallocation (Vec, Vec_Ptr);

   type Pthread_T is mod 2 ** 64;
   type Start_Fn is access function (Arg : System.Address) return System.Address;
   pragma Convention (C, Start_Fn);
   function Pthread_Create (T : out Pthread_T; A : System.Address; F : Start_Fn; Arg : System.Address) return int;
   pragma Import (C, Pthread_Create, "pthread_create");
   function Pthread_Join (T : Pthread_T; R : System.Address) return int;
   pragma Import (C, Pthread_Join, "pthread_join");
   function Sysconf (Name : int) return long;
   pragma Import (C, Sysconf, "sysconf");

   type Job is record
      Src    : Vec_Ptr;
      Dst    : Vec_Ptr;
      N      : Natural;
      Lo, Hi : Natural;
      Trans  : Boolean;
   end record;

   function Mul_Range (Arg : System.Address) return System.Address;
   pragma Convention (C, Mul_Range);

   function Mul_Range (Arg : System.Address) return System.Address is
      J : Job with Import, Address => Arg;
      N : constant Natural := J.N;
      N4 : constant Natural := (N / 4) * 4;
      D, Step, D0, D1, D2, D3, I6 : I64;
      S0, S1, S2, S3 : Long_Float;
      Col : Natural;
   begin
      if J.Trans then
         for I in J.Lo .. J.Hi - 1 loop
            I6 := I64 (I);
            D := I6 * (I6 + 1) / 2 + 1;
            Step := I6 + 2;
            S0 := 0.0; S1 := 0.0; S2 := 0.0; S3 := 0.0;
            Col := 0;
            while Col < N4 loop
               D0 := D; D := D + Step; Step := Step + 1;
               D1 := D; D := D + Step; Step := Step + 1;
               D2 := D; D := D + Step; Step := Step + 1;
               D3 := D; D := D + Step; Step := Step + 1;
               S0 := S0 + J.Src (Col) / Long_Float (D0);
               S1 := S1 + J.Src (Col + 1) / Long_Float (D1);
               S2 := S2 + J.Src (Col + 2) / Long_Float (D2);
               S3 := S3 + J.Src (Col + 3) / Long_Float (D3);
               Col := Col + 4;
            end loop;
            S0 := (S0 + S1) + (S2 + S3);
            while Col < N loop
               S0 := S0 + J.Src (Col) / Long_Float (D);
               D := D + Step; Step := Step + 1;
               Col := Col + 1;
            end loop;
            J.Dst (I) := S0;
         end loop;
      else
         for I in J.Lo .. J.Hi - 1 loop
            I6 := I64 (I);
            D := I6 * (I6 + 1) / 2 + I6 + 1;
            Step := I6 + 1;
            S0 := 0.0; S1 := 0.0; S2 := 0.0; S3 := 0.0;
            Col := 0;
            while Col < N4 loop
               D0 := D; D := D + Step; Step := Step + 1;
               D1 := D; D := D + Step; Step := Step + 1;
               D2 := D; D := D + Step; Step := Step + 1;
               D3 := D; D := D + Step; Step := Step + 1;
               S0 := S0 + J.Src (Col) / Long_Float (D0);
               S1 := S1 + J.Src (Col + 1) / Long_Float (D1);
               S2 := S2 + J.Src (Col + 2) / Long_Float (D2);
               S3 := S3 + J.Src (Col + 3) / Long_Float (D3);
               Col := Col + 4;
            end loop;
            S0 := (S0 + S1) + (S2 + S3);
            while Col < N loop
               S0 := S0 + J.Src (Col) / Long_Float (D);
               D := D + Step; Step := Step + 1;
               Col := Col + 1;
            end loop;
            J.Dst (I) := S0;
         end loop;
      end if;
      return System.Null_Address;
   end Mul_Range;

   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 100);
   Cpus : constant Natural := Natural (long'Max (1, long'Min (16, Sysconf (84))));
   Nt : constant Natural := (if N >= 128 then Natural'Min (Cpus, N / 32) else 1);
   U : Vec_Ptr := new Vec'(0 .. N - 1 => 1.0);
   V : Vec_Ptr := new Vec'(0 .. N - 1 => 0.0);
   Tmp : Vec_Ptr := new Vec'(0 .. N - 1 => 0.0);
   UV, VV : Long_Float := 0.0;

   procedure Mul_Par (Src, Dst : Vec_Ptr; Trans : Boolean) is
      Jobs : array (1 .. 16) of aliased Job;
      Threads : array (1 .. 16) of Pthread_T;
      Rc : int;
      Dummy : System.Address;
   begin
      if Nt <= 1 then
         Jobs (1) := (Src, Dst, N, 0, N, Trans);
         Dummy := Mul_Range (Jobs (1)'Address);
         return;
      end if;
      for T in 1 .. Nt loop
         Jobs (T) := (Src, Dst, N, (N * (T - 1)) / Nt, (N * T) / Nt, Trans);
         if T < Nt then
            Rc := Pthread_Create (Threads (T), System.Null_Address, Mul_Range'Access, Jobs (T)'Address);
         end if;
      end loop;
      Dummy := Mul_Range (Jobs (Nt)'Address);
      for T in 1 .. Nt - 1 loop
         Rc := Pthread_Join (Threads (T), System.Null_Address);
      end loop;
   end Mul_Par;
begin
   for K in 1 .. 10 loop
      Mul_Par (U, Tmp, False); Mul_Par (Tmp, V, True);
      Mul_Par (V, Tmp, False); Mul_Par (Tmp, U, True);
   end loop;
   for I in 0 .. N - 1 loop
      UV := UV + U (I) * V (I);
      VV := VV + V (I) * V (I);
   end loop;
   Put (Sqrt (UV / VV), 1, 9, 0); New_Line;
   Free_Vec (U); Free_Vec (V); Free_Vec (Tmp);
end Main;
