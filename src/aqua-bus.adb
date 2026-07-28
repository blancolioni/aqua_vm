with Aqua.Images;
with Aqua.Logging;

package body Aqua.Bus is

   function Find_Device
     (This    : in out Instance;
      Address : Address_Type)
      return Aqua.Devices.Reference;
   --  Return the device containing Address, using the one-entry cache and
   --  falling back to an ordered-map Floor search. Raises Bus_Error if no
   --  device covers Address.

   -----------------
   -- Find_Device --
   -----------------

   function Find_Device
     (This    : in out Instance;
      Address : Address_Type)
      return Aqua.Devices.Reference
   is
   begin
      if This.Cache_Valid
        and then Address in This.Cache_Base .. This.Cache_Bound - 1
      then
         return This.Cache_Dev;
      end if;

      declare
         Position : constant Device_Maps.Cursor :=
                      This.Device_Map.Floor (Address);
      begin
         if not Device_Maps.Has_Element (Position) then
            raise Bus_Error with Aqua.Images.Hex_Image (Address);
         end if;

         declare
            Device : constant Aqua.Devices.Reference :=
                       Device_Maps.Element (Position);
         begin
            if Address not in Device.Base .. Device.Bound - 1 then
               raise Bus_Error with Aqua.Images.Hex_Image (Address);
            end if;
            This.Cache_Valid := True;
            This.Cache_Base  := Device.Base;
            This.Cache_Bound := Device.Bound;
            This.Cache_Dev   := Device;
            return Device;
         end;
      end;
   end Find_Device;

   ----------------
   -- Create_Bus --
   ----------------

   function Create_Bus return Reference is
   begin
      return This : constant Reference := new Instance do
         This.Initialize (16#0000_0000#, 16#FFFF_FFFC#);
      end return;
   end Create_Bus;

   ----------------
   -- Get_Word_8 --
   ----------------

   overriding procedure Get_Word_8
     (This    : in out Instance;
      Address : Address_Type;
      Value   : out Word_8)
   is
      Device : constant Aqua.Devices.Reference :=
                 Find_Device (This, Address);
   begin
      Device.Get_Word_8 (Address - Device.Base, Value);
   end Get_Word_8;

   -----------------
   -- Get_Word_32 --
   -----------------

   overriding procedure Get_Word_32
     (This    : in out Instance;
      Address : Address_Type;
      Value   : out Word_32)
   is
      Real_Address : constant Address_Type := Address - Address mod 4;
      Device       : constant Aqua.Devices.Reference :=
                       Find_Device (This, Real_Address);
   begin
      Device.Get_Word_32 (Real_Address - Device.Base, Value);
   end Get_Word_32;

   -------------
   -- Install --
   -------------

   procedure Install
     (This   : in out Instance'Class;
      Device : not null access Aqua.Devices.Instance'Class)
   is
   begin
      This.Device_Map.Insert (Device.Base, Aqua.Devices.Reference (Device));
      This.Cache_Valid := False;
   end Install;

   ------------------
   -- Scan_Devices --
   ------------------

   procedure Scan_Devices
     (This    : Instance'Class;
      Process : not null access
        procedure (Base, Bound : Address_Type;
                   Device : Aqua.Devices.Reference))
   is
   begin
      for Position in This.Device_Map.Iterate loop
         declare
            Device : constant Aqua.Devices.Reference :=
                       Device_Maps.Element (Position);
         begin
            Process (Device.Base, Device.Bound, Device);
         end;
      end loop;
   end Scan_Devices;

   ----------------
   -- Set_Word_8 --
   ----------------

   overriding procedure Set_Word_8
     (This : in out Instance; Address : Address_Type; Value : Word_8)
   is
      Device : constant Aqua.Devices.Reference :=
                 Find_Device (This, Address);
   begin
      if Address = 16#0184# then
         Aqua.Logging.Log
           (Aqua.Images.Hex_Image (Address)
            & " := "
            & Aqua.Images.Hex_Image (Value));
      end if;
      Device.Set_Word_8 (Address - Device.Base, Value);
   end Set_Word_8;

   -----------------
   -- Set_Word_16 --
   -----------------

   overriding procedure Set_Word_16
     (This    : in out Instance;
      Address : Address_Type;
      Value   : Word_16)
   is
      Real_Address : constant Address_Type := Address - Address mod 2;
      Device       : constant Aqua.Devices.Reference :=
                       Find_Device (This, Real_Address);
   begin
      Device.Set_Word_16 (Real_Address - Device.Base, Value);
   end Set_Word_16;

   -----------------
   -- Set_Word_32 --
   -----------------

   overriding procedure Set_Word_32
     (This    : in out Instance;
      Address : Address_Type;
      Value   : Word_32)
   is
      Real_Address : constant Address_Type := Address - Address mod 4;
      Device       : constant Aqua.Devices.Reference :=
                       Find_Device (This, Real_Address);
   begin
      if Real_Address = 16#0184# then
         Aqua.Logging.Log
           (Aqua.Images.Hex_Image (Real_Address)
            & " := "
            & Aqua.Images.Hex_Image (Value));
      end if;

      Device.Set_Word_32 (Real_Address - Device.Base, Value);
   end Set_Word_32;

   ----------
   -- Tick --
   ----------

   procedure Tick (This : in out Instance'Class) is
   begin
      for Device of This.Device_Map loop
         Device.Tick;
      end loop;
   end Tick;

end Aqua.Bus;
