with Ada.Text_IO, Ada.Command_Line, Interfaces, Interfaces.C, System;
use Ada.Text_IO, Ada.Command_Line, Interfaces, Interfaces.C;

procedure Main is
   pragma Suppress (All_Checks);
   subtype I64 is Long_Long_Integer;
   type U8_Arr is array (0 .. 31) of Unsigned_8;
   type Fact_Arr is array (0 .. 20) of Unsigned_64;

   type Pthread_T is mod 2 ** 64;
   type Start_Fn is access function (Arg : System.Address) return System.Address;
   pragma Convention (C, Start_Fn);
   function Pthread_Create (T : out Pthread_T; A : System.Address; F : Start_Fn; Arg : System.Address) return int;
   pragma Import (C, Pthread_Create, "pthread_create");
   function Pthread_Join (T : Pthread_T; R : System.Address) return int;
   pragma Import (C, Pthread_Join, "pthread_join");
   function Sysconf (Name : int) return long;
   pragma Import (C, Sysconf, "sysconf");

   type Chunk is record
      N         : Natural;
      Start_Idx : Unsigned_64;
      End_Idx   : Unsigned_64;
      Fact      : Fact_Arr;
      Checksum  : I64;
      Max_Flips : I64;
   end record;

   function Run_Chunk (Arg : System.Address) return System.Address;
   pragma Convention (C, Run_Chunk);

   function Run_Chunk (Arg : System.Address) return System.Address is
      Ch : Chunk with Import, Address => Arg;
      N : constant Natural := Ch.N;
      P, PP, Cnt, Tmp : U8_Arr := (others => 0);
      Rem_Idx, Idx : Unsigned_64;
      D, M, Q, QQ, Lo, Hi : Natural;
      Q0, T, P0 : Unsigned_8;
      Flips, Checksum, Max_Flips : I64 := 0;
   begin
      for I in 0 .. N - 1 loop P (I) := Unsigned_8 (I); end loop;
      Rem_Idx := Ch.Start_Idx;
      for K in reverse 1 .. N - 1 loop
         D := Natural (Rem_Idx / Ch.Fact (K));
         Rem_Idx := Rem_Idx mod Ch.Fact (K);
         Cnt (K) := Unsigned_8 (D);
         if D > 0 then
            M := K + 1;
            for I in 0 .. M - 1 loop Tmp (I) := P ((I + D) mod M); end loop;
            for I in 0 .. M - 1 loop P (I) := Tmp (I); end loop;
         end if;
      end loop;

      Idx := Ch.Start_Idx;
      loop
         Q0 := P (0);
         if Q0 /= 0 then
            Flips := 1;
            if P (Natural (Q0)) /= 0 then
               for I in 0 .. N - 1 loop PP (I) := P (I); end loop;
               Q := Natural (Q0);
               loop
                  QQ := Natural (PP (Q));
                  exit when QQ = 0;
                  PP (Q) := Unsigned_8 (Q);
                  if Q >= 3 then
                     Lo := 1; Hi := Q - 1;
                     while Lo < Hi loop
                        T := PP (Lo); PP (Lo) := PP (Hi); PP (Hi) := T;
                        Lo := Lo + 1; Hi := Hi - 1;
                     end loop;
                  end if;
                  Q := QQ;
                  Flips := Flips + 1;
               end loop;
            end if;
            if Flips > Max_Flips then Max_Flips := Flips; end if;
            if (Idx and 1) = 0 then Checksum := Checksum + Flips; else Checksum := Checksum - Flips; end if;
         end if;

         Idx := Idx + 1;
         exit when Idx = Ch.End_Idx;

         if Cnt (1) = 0 then
            T := P (0); P (0) := P (1); P (1) := T;
            Cnt (1) := 1;
         else
            T := P (0); P (0) := P (1); P (1) := T;
            Cnt (1) := 0;
            for I in 2 .. N - 1 loop
               P0 := P (0);
               for J in 0 .. I - 1 loop P (J) := P (J + 1); end loop;
               P (I) := P0;
               Cnt (I) := Cnt (I) + 1;
               exit when Natural (Cnt (I)) <= I;
               Cnt (I) := 0;
            end loop;
         end if;
      end loop;

      Ch.Checksum := Checksum;
      Ch.Max_Flips := Max_Flips;
      return System.Null_Address;
   end Run_Chunk;

   function Img (X : I64) return String is
     (declare T : constant String := X'Image; begin (if X < 0 then T else T (2 .. T'Last)));

   N : constant Natural := (if Argument_Count > 0 then Natural'Value (Argument (1)) else 7);
   Fact : Fact_Arr := (others => 1);
   Total, Lo, Hi : Unsigned_64;
   Cpus : constant Natural := Natural (long'Max (1, long'Min (16, Sysconf (84))));
   Nt : Natural;
   Chunks : array (1 .. 16) of aliased Chunk;
   Threads : array (1 .. 16) of Pthread_T;
   Checksum, Max_Flips : I64 := 0;
   Rc : int;
   Dummy : System.Address;
begin
   if N >= 2 then
      for I in 1 .. Natural'Min (N, 20) loop
         Fact (I) := Fact (I - 1) * Unsigned_64 (I);
      end loop;
      Total := Fact (N);
      if N >= 8 and then Cpus > 1 then
         Nt := Natural'Min (Cpus, N);
         for T in 1 .. Nt loop
            Lo := (Total * Unsigned_64 (T - 1)) / Unsigned_64 (Nt);
            Hi := (Total * Unsigned_64 (T)) / Unsigned_64 (Nt);
            Chunks (T) := (N, Lo, Hi, Fact, 0, 0);
            if T < Nt then
               Rc := Pthread_Create (Threads (T), System.Null_Address, Run_Chunk'Access, Chunks (T)'Address);
            end if;
         end loop;
         Dummy := Run_Chunk (Chunks (Nt)'Address);
         for T in 1 .. Nt - 1 loop
            Rc := Pthread_Join (Threads (T), System.Null_Address);
         end loop;
         for T in 1 .. Nt loop
            Checksum := Checksum + Chunks (T).Checksum;
            if Chunks (T).Max_Flips > Max_Flips then Max_Flips := Chunks (T).Max_Flips; end if;
         end loop;
      else
         Chunks (1) := (N, 0, Total, Fact, 0, 0);
         Dummy := Run_Chunk (Chunks (1)'Address);
         Checksum := Chunks (1).Checksum;
         Max_Flips := Chunks (1).Max_Flips;
      end if;
   end if;
   Put_Line (Img (Checksum) & ASCII.LF & "Pfannkuchen(" & Img (I64 (N)) & ") = " & Img (Max_Flips));
end Main;
