package body Aqua.Devices.RAM is

   type Word_8_Array is array (Address_Type range <>) of Word_8;
   type Word_8_Array_Access is access Word_8_Array;

   subtype Parent is Aqua.Devices.Instance;

   type RAM_Instance is new Parent with
      record
         M : Word_8_Array_Access;
      end record;

   type RAM_Reference is access all RAM_Instance'Class;

   overriding function Name (This : RAM_Instance) return String is ("RAM");

   overriding procedure Get_Word_8
     (This : in out RAM_Instance; Address : Address_Type; Value : out Word_8);

   overriding procedure Set_Word_8
     (This : in out RAM_Instance; Address : Address_Type; Value : Word_8);

   overriding procedure Get_Word_32
     (This : in out RAM_Instance; Address : Address_Type; Value : out Word_32);

   overriding procedure Set_Word_32
     (This : in out RAM_Instance; Address : Address_Type; Value : Word_32);

   ----------------
   -- Get_Word_8 --
   ----------------

   overriding procedure Get_Word_8
     (This : in out RAM_Instance; Address : Address_Type; Value : out Word_8)
   is
   begin
      Value := This.M (Address);
   end Get_Word_8;

   -----------------
   -- Get_Word_32 --
   -----------------

   --  Read the four bytes directly from backing store, big-endian, matching
   --  the inherited Aqua.Addressable implementation but without the four
   --  dispatching Get_Word_8 calls.

   overriding procedure Get_Word_32
     (This : in out RAM_Instance; Address : Address_Type; Value : out Word_32)
   is
      A : constant Address_Type := Address and Word_32_Address_Mask;
   begin
      Value := Word_32 (This.M (A))     * 2 ** 24
             + Word_32 (This.M (A + 1)) * 2 ** 16
             + Word_32 (This.M (A + 2)) * 2 ** 8
             + Word_32 (This.M (A + 3));
   end Get_Word_32;

   ----------
   -- Load --
   ----------

   function Load
     (Command : Aqua.Commands.Command_Line;
      Bus     : not null access Aqua.Addressable.Instance'Class)
      return Reference
   is
      This : constant RAM_Reference := new RAM_Instance;
   begin
      This.Initialize (Command, Bus);
      This.M := new Word_8_Array (0 .. This.Bound - This.Base - 1);
      return Reference (This);
   end Load;

   ----------------
   -- Set_Word_8 --
   ----------------

   overriding procedure Set_Word_8
     (This : in out RAM_Instance; Address : Address_Type; Value : Word_8)
   is
   begin
      This.M (Address) := Value;
   end Set_Word_8;

   -----------------
   -- Set_Word_32 --
   -----------------

   --  Write the four bytes directly to backing store, big-endian, matching
   --  the inherited Aqua.Addressable implementation but without the four
   --  dispatching Set_Word_8 calls.

   overriding procedure Set_Word_32
     (This : in out RAM_Instance; Address : Address_Type; Value : Word_32)
   is
      A : constant Address_Type := Address and Word_32_Address_Mask;
   begin
      This.M (A)     := Word_8 (Value / 2 ** 24 mod 256);
      This.M (A + 1) := Word_8 (Value / 2 ** 16 mod 256);
      This.M (A + 2) := Word_8 (Value / 2 ** 8  mod 256);
      This.M (A + 3) := Word_8 (Value mod 256);
   end Set_Word_32;

end Aqua.Devices.RAM;
