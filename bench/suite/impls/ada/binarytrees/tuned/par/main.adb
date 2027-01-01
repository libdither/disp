with Ada.Text_IO, Ada.Command_Line, Ada.Unchecked_Deallocation, Interfaces.C, System;
use Ada.Text_IO, Ada.Command_Line, Interfaces.C;

procedure Main is
   pragma Suppress (All_Checks);
   subtype I64 is Long_Long_Integer;
   type Node is record L, R : Integer; end record;
   type Node_Arr is array (Positive range <>) of Node;
   type Node_Arr_Ptr is access Node_Arr;
   procedure Free_Arr is new Ada.Unchecked_Deallocation (Node_Arr, Node_Arr_Ptr);

   type Pthread_T is mod 2 ** 64;
   type Start_Fn is access function (Arg : System.Address) return System.Address;
   pragma Convention (C, Start_Fn);
   function Pthread_Create (T : out Pthread_T; A : System.Address; F : Start_Fn; Arg : System.Address) return int;
   pragma Import (C, Pthread_Create, "pthread_create");
   function Pthread_Join (T : Pthread_T; R : System.Address) return int;
   pragma Import (C, Pthread_Join, "pthread_join");
   function Sysconf (Name : int) return long;
   pragma Import (C, Sysconf, "sysconf");

   function Build (Nodes : Node_Arr_Ptr; Top : in out Integer; D : Natural) return Integer is
      Idx, L, R : Integer;
   begin
      Top := Top + 1;
      Idx := Top;
      if D > 0 then
         L := Build (Nodes, Top, D - 1);
         R := Build (Nodes, Top, D - 1);
         Nodes (Idx) := (L, R);
      else
         Nodes (Idx) := (0, 0);
      end if;
      return Idx;
   end Build;

   function Check (Nodes : Node_Arr_Ptr; Idx : Integer) return I64 is
      N : constant Node := Nodes (Idx);
   begin
      if N.L = 0 then return 1; end if;
      return 1 + Check (Nodes, N.L) + Check (Nodes, N.R);
   end Check;

   type Job is record
      Depth : Natural;
      Iters : I64;
      Sum   : I64;
   end record;

   function Run_Job (Arg : System.Address) return System.Address;
   pragma Convention (C, Run_Job);

   function Run_Job (Arg : System.Address) return System.Address is
      J : Job with Import, Address => Arg;
      Nodes : Node_Arr_Ptr := new Node_Arr (1 .. 2 ** (J.Depth + 1));
      Top, Root : Integer;
      S : I64 := 0;
   begin
      for I in 1 .. J.Iters loop
         Top := 0;
         Root := Build (Nodes, Top, J.Depth);
         S := S + Check (Nodes, Root);
      end loop;
      Free_Arr (Nodes);
      J.Sum := S;
      return System.Null_Address;
   end Run_Job;

   function Img (X : I64) return String is
     (declare T : constant String := X'Image; begin T (2 .. T'Last));

   N : constant Natural := Natural'Max (6, (if Argument_Count > 0 then Natural'Value (Argument (1)) else 10));
   Cpus : constant Natural := Natural (long'Max (1, long'Min (16, Sysconf (84))));
   Stretch, Long_Nodes : Node_Arr_Ptr;
   Top, Sroot, Lroot : Integer;
   D : Natural := 4;
   Iters, Total, Lo, Hi : I64;
   Nt : Natural;
   Jobs : array (1 .. 16) of aliased Job;
   Threads : array (1 .. 16) of Pthread_T;
   Rc : int;
   Dummy : System.Address;
begin
   Stretch := new Node_Arr (1 .. 2 ** (N + 2));
   Top := 0; Sroot := Build (Stretch, Top, N + 1);
   Put_Line ("stretch tree of depth " & Img (I64 (N + 1)) & ASCII.HT & " check:" & Check (Stretch, Sroot)'Image);
   Free_Arr (Stretch);

   Long_Nodes := new Node_Arr (1 .. 2 ** (N + 1));
   Top := 0; Lroot := Build (Long_Nodes, Top, N);

   while D <= N loop
      Iters := 2 ** (N - D + 4);
      Nt := Natural (I64'Min (I64 (Cpus), Iters));
      if Nt > 1 and then Iters >= 8 then
         for T in 1 .. Nt loop
            Lo := (Iters * I64 (T - 1)) / I64 (Nt);
            Hi := (Iters * I64 (T)) / I64 (Nt);
            Jobs (T) := (Depth => D, Iters => Hi - Lo, Sum => 0);
            if T < Nt then
               Rc := Pthread_Create (Threads (T), System.Null_Address, Run_Job'Access, Jobs (T)'Address);
            end if;
         end loop;
         Dummy := Run_Job (Jobs (Nt)'Address);
         Total := Jobs (Nt).Sum;
         for T in 1 .. Nt - 1 loop
            Rc := Pthread_Join (Threads (T), System.Null_Address);
            Total := Total + Jobs (T).Sum;
         end loop;
      else
         Jobs (1) := (Depth => D, Iters => Iters, Sum => 0);
         Dummy := Run_Job (Jobs (1)'Address);
         Total := Jobs (1).Sum;
      end if;
      Put_Line (Img (Iters) & ASCII.HT & " trees of depth " & Img (I64 (D)) & ASCII.HT & " check:" & Total'Image);
      D := D + 2;
   end loop;

   Put_Line ("long lived tree of depth " & Img (I64 (N)) & ASCII.HT & " check:" & Check (Long_Nodes, Lroot)'Image);
   Free_Arr (Long_Nodes);
end Main;
