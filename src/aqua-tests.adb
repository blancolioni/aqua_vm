with Ada.Sequential_IO;
with Ada.Text_IO;
with Ada.Unchecked_Conversion;

with Interfaces;

with Aqua.CPU.Test;
with Aqua.Images;
with Aqua.Logging;
with Aqua.Options;

with Aqua.Instruction;

package body Aqua.Tests is

   Log_Enabled  : constant Boolean := False;

   Loader_Value : constant Word_8 := 16#98#;
   L_Header     : constant := 1;
   L_Footer     : constant := 2;
   L_Quote      : constant := 3;
   L_Location   : constant := 4;

   type Word_8_Array is array (Address_Type range <>) of Word_8;
   type Word_8_Array_Access is access Word_8_Array;

   Char_IO_Address : constant Address_Type := 16#FFD2#;

   type Test_Memory is new Aqua.Addressable.Instance with
      record
         M : Word_8_Array_Access;
      end record;

   overriding procedure Get_Word_8
     (This    : in out Test_Memory;
      Address : Address_Type;
      Value   : out Word_8);

   overriding procedure Set_Word_8
     (This    : in out Test_Memory;
      Address : Address_Type;
      Value   : Word_8);

   ------------------------
   -- Create_Test_Memory --
   ------------------------

   function Create_Test_Memory (Size : Word) return Aqua.Addressable.Reference
   is
   begin
      return new Test_Memory'
        (Aqua.Addressable.Instance with M => new Word_8_Array (0 .. Size - 1));
   end Create_Test_Memory;

   ----------------
   -- Get_Word_8 --
   ----------------

   overriding procedure Get_Word_8
     (This    : in out Test_Memory;
      Address : Address_Type;
      Value   : out Word_8)
   is
   begin
      Value := This.M (Address);
   exception
      when Constraint_Error =>
         raise Constraint_Error with
           "bad address: " & Aqua.Images.Hex_Image (Address);
   end Get_Word_8;

   ---------
   -- Run --
   ---------

   procedure Run
     (CPU  : in out Aqua.CPU.Instance'Class;
      Argc : Word_32;
      Argv : Word_32;
      Path : String)
   is
      package Word_8_IO is new Ada.Sequential_IO (Word_8);
      use Word_8_IO;
      File : File_Type;
      Address : Address_Type := 0;
      Start   : Address_Type := 0;

      procedure Put (W : Word_8);

      ---------
      -- Put --
      ---------

      procedure Put (W : Word_8) is
      begin
         CPU.Set_Word_8 (Address, W);
         Address := Address + 1;
      end Put;

   begin
      if Aqua.Options.Trace then
         Aqua.Logging.Start;
      end if;
      Open (File, In_File, Path);
      while not End_Of_File (File) loop
         declare
            W : Word_8;
         begin
            Read (File, W);
            if W = Loader_Value then
               Read (File, W);
               case W is
                  when L_Header =>
                     Read (File, W);
                     if W > 1 then
                        raise Constraint_Error with
                          "cannot read version" & W'Image & " object files";
                     end if;
                     Read (File, W);
                     for I in 1 .. W * 4 loop
                        Read (File, W);
                     end loop;
                  when L_Quote =>
                     Read (File, W);
                     Read (File, W);
                     for I in 1 .. W * 4 loop
                        Read (File, W);
                        Put (W);
                     end loop;
                  when L_Location =>
                     Read (File, W);
                     Read (File, W);
                     Address := 0;
                     for I in 1 .. 4 loop
                        Read (File, W);
                        Address := Address * 256 + Address_Type (W);
                     end loop;
                     if Start = 0 then
                        Start := Address;
                     end if;
                  when L_Footer =>
                     Read (File, W);
                     Read (File, W);
                     Aqua.CPU.Test.Put_R (CPU, 19, Word_32 (W));
                     for I in W .. 255 loop
                        declare
                           G : Word_32 := 0;
                        begin
                           for I in 1 .. 4 loop
                              Read (File, W);
                              G := G * 256 + Word_32 (W);
                           end loop;
                           Aqua.CPU.Test.Set_Register (CPU, I, G);
                        end;
                     end loop;
                  when others =>
                     raise Constraint_Error with
                       "invalid loader command:" & W'Image;
               end case;
            else
               Put (W);
               for I in 1 .. 3 loop
                  Read (File, W);
                  Put (W);
               end loop;
            end if;
         end;
      end loop;
      Close (File);
      Aqua.CPU.Test.Set_Register (CPU, 0, Argc);
      Aqua.CPU.Test.Set_Register (CPU, 1, Argv);
      CPU.Start (Word_32 (Start));
      if Aqua.Options.Trace then
         Aqua.Logging.Stop;
      end if;
   end Run;

   ----------------
   -- Set_Word_8 --
   ----------------

   overriding procedure Set_Word_8
     (This    : in out Test_Memory;
      Address : Address_Type;
      Value   : Word_8)
   is
   begin
      if Address = Char_IO_Address then
         Ada.Text_IO.Put (Character'Val (Value));
      else
         This.M (Address) := Value;
      end if;
   exception
      when Constraint_Error =>
         raise Constraint_Error with
           "Bad address: " & Aqua.Images.Hex_Image (Address);
   end Set_Word_8;

   ----------
   -- Test --
   ----------

   procedure Test (CPU : in out Aqua.CPU.Instance'Class) is
   begin

      --  The self-test pokes memory directly (addresses up to 0xEFFF, the
      --  program at 0xC000 and char IO at 0xFFD2), so back the CPU with a
      --  Test_Memory bus before anything touches Set_Word_8.
      CPU.Attach_Bus (Create_Test_Memory (16#1_0000#));

      for Op in Word_8 loop
         declare
            Control : constant Aqua.Instruction.Control_Record :=
                        Aqua.Instruction.Get_Control (Op);
         begin
            if not Control.Bad_Instruction then
               Ada.Text_IO.Put_Line
                 (Aqua.Images.Hex_Image (Op)
                  & " "
                  & Aqua.Instruction.Show (Control));
            end if;
         end;
      end loop;

      for I in Word range 0 .. 16#EFFF# loop
         CPU.Set_Word_8 (I, Word_8 (I mod 256));
      end loop;

      for I in Word range 0 .. 16#EFFF# loop
         declare
            B : Word_8;
         begin
            CPU.Get_Word_8 (I, B);
            pragma Assert (B = Word_8 (I mod 256));
         end;
      end loop;

      for I in Word range 0 .. 16#2FFF# loop
         declare
            W : Word_32;
            A : constant Word := I * 4;
            V : constant Word := A mod 256;
            X : constant Word_32 :=
                  V + 3 + 256 * (V + 2 + 256 * (V + 1 + 256 * (V + 0)));
         begin
            for J in Word range 0 .. 3 loop
               CPU.Get_Word_32 (A + J, W);
               pragma Assert (W = X);
            end loop;
         end;
      end loop;

      declare
         Last_Local       : constant := 126;
         Subroutine_Depth : constant := 30;
      begin

         for I in Word_8 range 0 .. Last_Local loop
            Aqua.CPU.Test.Set_Register
              (CPU, I, Word (I));
         end loop;

         Aqua.CPU.Test.Log_State (CPU);

         for Push_Index in 1 .. Subroutine_Depth loop

            Aqua.CPU.Test.Push_Registers (CPU, Last_Local + 1);
            Aqua.CPU.Test.Log_State (CPU);

            for I in Word_8 range 0 .. Last_Local loop
               declare
                  R : constant Word := Aqua.CPU.Test.Get_Register (CPU, I);
               begin
                  pragma Assert
                    (R = 0,
                     "expected 0 but found" & R'Image & " at" & I'Image);
               end;
            end loop;

            for I in Word_8 range 0 .. Last_Local loop
               Aqua.CPU.Test.Set_Register
                 (CPU, I, Word (Push_Index) * 1000 + Word (I));
            end loop;

            for I in Word_8 range 0 .. Last_Local loop
               declare
                  Expect : constant Word :=
                             Word (Push_Index) * 1000 + Word (I);
                  Found  : constant Word :=
                             Aqua.CPU.Test.Get_Register (CPU, I);
               begin
                  pragma Assert (Expect = Found,
                                 "expected" & Expect'Image
                                 & " but found" & Found'Image
                                 & " at push" & Push_Index'Image
                                 & " and register" & I'Image);
               end;

            end loop;

         end loop;

         for Pop_Index in reverse 1 .. Subroutine_Depth loop

            Aqua.CPU.Test.Pop_Registers (CPU, 0);
            Aqua.CPU.Test.Log_State (CPU);

            for I in Word_8 range 0 .. Last_Local loop
               declare
                  Value : constant Word :=
                            Aqua.CPU.Test.Get_Register (CPU, I);
                  Expect : constant Word :=
                             Word (Pop_Index - 1) * 1000 + Word (I);
               begin
                  pragma Assert
                    (Value = Expect,
                     "expected" & Expect'Image
                     & " but found" & Value'Image
                     & " at pop" & Pop_Index'Image
                     & " and register" & I'Image);
               end;
            end loop;

         end loop;
      end;

      for Y in Word_32 range 0 .. 20 loop
         for Z in Word_32 range 0 .. 20 loop

            declare
               procedure Check (Expected : Word_32);

               -----------
               -- Check --
               -----------

               procedure Check (Expected : Word_32) is
                  Found : constant Word_32 :=
                            Aqua.CPU.Test.Get_Register (CPU, 0);
               begin
                  pragma Assert (Expected = Found,
                                 "expected" & Expected'Image
                                 & " but found" & Found'Image);
               end Check;

            begin
               Aqua.CPU.Test.Set_Register (CPU, 0, 0);
               Aqua.CPU.Test.Set_Register (CPU, 1, Y);
               Aqua.CPU.Test.Set_Register (CPU, 2, Z);
               Aqua.CPU.Test.Execute (CPU, 16#20_00_01_02#);
               Check (Y + Z);
               Aqua.CPU.Test.Execute (CPU, 16#21_00_01_02#);
               Check (Y + 2);
               Aqua.CPU.Test.Execute (CPU, 16#22_00_01_02#);
               Check (Y + Z);
               Aqua.CPU.Test.Execute (CPU, 16#23_00_01_02#);
               Check (Y + 2);
               Aqua.CPU.Test.Execute (CPU, 16#24_00_01_02#);
               Check (Y - Z);
               Aqua.CPU.Test.Execute (CPU, 16#25_00_01_02#);
               Check (Y - 2);
               Aqua.CPU.Test.Execute (CPU, 16#26_00_01_02#);
               Check (Y - Z);
               Aqua.CPU.Test.Execute (CPU, 16#27_00_01_02#);
               Check (Y - 2);

               Aqua.CPU.Test.Set_Register (CPU, 3, Y + Z);
               Aqua.CPU.Test.Execute (CPU, 16#A8_03_01_02#);
               Aqua.CPU.Test.Execute (CPU, 16#88_00_01_02#);
               declare
                  W : Word;
               begin
                  CPU.Get_Word_32 (Y + Z, W);
                  Check (W);
               end;

               Aqua.CPU.Test.Execute (CPU, 16#88_00_01_02#);
               declare
                  W : Word;
               begin
                  CPU.Get_Word_32 ((Y + Z) and 16#FFFF_FFFC#, W);
                  Check (W);
               end;

            end;
         end loop;
      end loop;

      --  Floating point register pairs.  A pair is (R, R + 1) for any R;
      --  there is no even-alignment rule, so an odd base must round-trip
      --  intact and %255 -- which has no successor -- must be rejected.
      declare
         use type Interfaces.IEEE_Float_64;

         subtype Real is Interfaces.IEEE_Float_64;

         function To_Bits is
           new Ada.Unchecked_Conversion (Real, Word_64);
         function To_Real is
           new Ada.Unchecked_Conversion (Word_64, Real);

         Op_FAdd : constant Word_8 := 16#04#;
         Op_FCmp : constant Word_8 := 16#01#;

         A : constant Real := 1.1;
         B : constant Real := 2.2;

         procedure Set_Pair (R : Word_8; Value : Real);
         function Get_Pair (R : Word_8) return Real;
         function Encode (Op, X, Y, Z : Word_8) return Word_32;

         function Encode (Op, X, Y, Z : Word_8) return Word_32
         is (Word_32 (Op) * 2 ** 24 + Word_32 (X) * 2 ** 16
             + Word_32 (Y) * 2 ** 8 + Word_32 (Z));

         function Get_Pair (R : Word_8) return Real is
            Hi : constant Word_64 :=
                   Word_64 (Aqua.CPU.Test.Get_Register (CPU, R));
            Lo : constant Word_64 :=
                   Word_64 (Aqua.CPU.Test.Get_Register (CPU, R + 1));
         begin
            return To_Real (Hi * 2 ** 32 + Lo);
         end Get_Pair;

         procedure Set_Pair (R : Word_8; Value : Real) is
            Bits : constant Word_64 := To_Bits (Value);
         begin
            Aqua.CPU.Test.Set_Register
              (CPU, R, Word_32 (Bits / 2 ** 32));
            Aqua.CPU.Test.Set_Register
              (CPU, R + 1, Word_32 (Bits mod 2 ** 32));
         end Set_Pair;

      begin
         --  Odd bases, zero low words.
         Set_Pair (1, 1.5);
         Set_Pair (3, 2.25);
         Aqua.CPU.Test.Execute (CPU, Encode (Op_FAdd, 5, 1, 3));
         pragma Assert (To_Bits (Get_Pair (5)) = To_Bits (Real'(3.75)));

         --  Odd bases with non-zero low words: both halves must move.
         Set_Pair (7, A);
         Set_Pair (9, B);
         Aqua.CPU.Test.Execute (CPU, Encode (Op_FAdd, 11, 7, 9));
         pragma Assert (To_Bits (Get_Pair (11)) = To_Bits (A + B));

         --  Mixed parity: even source, odd source, even destination.
         Set_Pair (20, A);
         Set_Pair (23, B);
         Aqua.CPU.Test.Execute (CPU, Encode (Op_FAdd, 26, 20, 23));
         pragma Assert (To_Bits (Get_Pair (26)) = To_Bits (A + B));

         --  %255 as a pair operand is rejected, not wrapped round to %0.
         declare
            Rejected : Boolean := False;
         begin
            begin
               Aqua.CPU.Test.Execute (CPU, Encode (Op_FAdd, 255, 1, 3));
            exception
               when Aqua.CPU.Bad_Instruction =>
                  Rejected := True;
            end;
            pragma Assert (Rejected);
         end;

         --  %255 is still a legal integer destination for a compare.
         Set_Pair (1, 1.5);
         Set_Pair (3, 2.25);
         Aqua.CPU.Test.Execute (CPU, Encode (Op_FCmp, 255, 1, 3));
         pragma Assert
           (Aqua.CPU.Test.Get_Register (CPU, 255) = 16#FFFF_FFFF#);

         --  %255 holds the halt message address for trap 0, 0, 0, so clear
         --  it again before the self-test program below runs.
         Aqua.CPU.Test.Set_Register (CPU, 255, 0);
      end;

      declare
         subtype Hex_Code is String (1 .. 8);
         Program : constant array (Positive range <>) of Hex_Code :=
                     ["E1000020",
                      "E101007F",
                      "E102FFD2",
                      "A1000200",
                      "21000001",
                      "30030100",
                      "4B03FFFC",
                      "E100000A",
                      "A1000200",
                      "00000000"];
         Address : Address_Type := 16#C000#;

         function To_Word_8 (Ch : Character) return Word_8 is
           (if Ch in '0' .. '9'
            then Character'Pos (Ch) - 48
            else Character'Pos (Ch) - 55);

      begin
         for Code of Program loop
            for Byte in 1 .. 4 loop
               declare
                  X : constant Word_8 :=
                        16 * To_Word_8 (Code (Byte * 2 - 1))
                        + To_Word_8 (Code (Byte * 2));
               begin
                  CPU.Set_Word_8 (Address, X);
                  Address := Address + 1;
               end;
            end loop;
         end loop;

         Address := 16#C000#;
         for I in 1 .. 10 loop
            declare
               X : Word_32;
            begin
               CPU.Get_Word_32 (Address, X);
               Ada.Text_IO.Put_Line
                 (Aqua.Images.Hex_Image (Word (Address))
                  & ": "
                  & Aqua.Images.Hex_Image (X)
                  & "   "
                  & Aqua.Instruction.Show
                    (Aqua.Instruction.Get_Control (Word_8 (X / 2 ** 24))));
            end;
            Address := Address + 4;
         end loop;

         if Log_Enabled then
            Aqua.Logging.Start;
         end if;

         CPU.Start (16#C000#);

         if Log_Enabled then
            Aqua.Logging.Stop;
         end if;

      end;

   end Test;

end Aqua.Tests;
