with Aqua.Files;
with Aqua.Images;
with Aqua.Linker;
with Aqua.Logging;
with Aqua.Names;

with Aqua.Devices.Linker;
with Aqua.Devices.MM;

package body Aqua.OS is

   Trace_Relocation : constant Boolean := False;
   Trace_Loads      : Boolean := False;

   type OS_Device_Instance is new Aqua.Devices.Instance with
      record
         OS : Reference;
      end record;

   overriding function Name (This : OS_Device_Instance) return String
   is ("os");

   overriding procedure Get_Word_32
     (This    : in out OS_Device_Instance;
      Address : Address_Type;
      Value   : out Word_32);

   overriding procedure Set_Word_32
     (This    : in out OS_Device_Instance;
      Address : Address_Type;
      Value   : Word_32)
   is null;

   procedure Resolve_Reference
     (This      : not null access Instance'Class;
      Reference : Undefined_Reference;
      Op        : Word_8;
      R         : Word_8);

   ------------
   -- Create --
   ------------

   function Create
     (Bus : not null access Aqua.Bus.Instance'Class;
      Quiet : Boolean := False)
      return Reference
   is
      This : constant Reference := new Instance;

      procedure Process
        (Base, Bound : Address_Type;
         Device      : Aqua.Devices.Reference);

      -------------
      -- Process --
      -------------

      procedure Process
        (Base, Bound : Address_Type;
         Device      : Aqua.Devices.Reference)
      is
         Name : constant String := Device.Name;
      begin
         if Name = "RAM" then
            declare
               Page_Base  : constant Physical_Page_Address :=
                              To_Physical_Page (Base)
                              + (if Base mod Page_Size = 0
                                 then 0 else 1);
               Page_Bound : constant Physical_Page_Address :=
                              To_Physical_Page (Bound);
            begin
               if Page_Base < Page_Bound then
                  declare
                     Rec : constant Page_Range_Record :=
                             Page_Range_Record'
                               (Available, Page_Base, Page_Bound);
                  begin
                     This.Pages.Append (Rec);
                     This.Free_Pages.Append (Rec);
                  end;
               end if;
            end;
         elsif Name = "ld" then
            Aqua.Devices.Linker.Set_Manager (Device, This);
         elsif Name = "mm" then
            Aqua.Devices.MM.Set_Manager (Device, This);
         end if;
      end Process;

   begin
      This.Quiet := Quiet;
      This.Bus := Aqua.Bus.Reference (Bus);
      Bus.Scan_Devices (Process'Access);

      declare
         D : constant Aqua.Devices.Reference :=
               new OS_Device_Instance'
                 (Aqua.Devices.Instance with OS => This);
      begin
         D.Initialize (16#FFFF_E000#, 16#FFFF_E100#);
         Bus.Install (D);
      end;

      --  Fill the flat protection table. Ranges are half-open
      --  (Base .. Bound - 1), matching the old list-scan semantics.
      --  Table defaults to all-False, so only protected ranges are set.
      declare
         procedure Protect
           (Base, Bound : Virtual_Page_Address;
            Bits        : Protection_Bits);

         procedure Protect
           (Base, Bound : Virtual_Page_Address;
            Bits        : Protection_Bits)
         is
         begin
            for Page in Base .. Bound - 1 loop
               This.Protection (Page) := Bits;
            end loop;
         end Protect;
      begin
         Protect (16#100#, 16#1FF#, (True, False, True));
         Protect (16#200#, 16#2FF#, (True, False, False));
         Protect (16#300#, 16#3FF#, (True, True, False));
         Protect (Virtual_Page_Address (Base_Address (Heap) / Page_Size),
                  Virtual_Page_Address (Heap_Bound / Page_Size),
                  (True, True, False));
         Protect (16#400#, 16#7FF#, (True, True, False));
      end;
      return This;
   end Create;

   -------------------
   -- Define_Symbol --
   -------------------

   procedure Define_Symbol
     (Loader : Loader_Type;
      Module : String;
      Name   : String;
      Offset : Word_32)
   is
      Full_Name : constant String :=
                    Module & "." & Name;
   begin
      if Trace_Relocation then
         Aqua.Logging.Log
           (Full_Name & " = "
            & Aqua.Images.Hex_Image (Address_Type (Offset) + Loader.Base));
      end if;

      if Loader.OS.Symbols.Contains (Full_Name) then
         if Loader.OS.Symbols (Full_Name).Defined then
            raise Constraint_Error with
              "redefinition of symbol " & Full_Name;
         end if;
         Loader.OS.Symbols.Delete (Full_Name);
      end if;

      Loader.OS.Symbols.Insert
        (Full_Name,
         Symbol_Reference'
           (Name'Length, Name, True, Address_Type (Offset) + Loader.Base));
   end Define_Symbol;

   ------------------------
   -- External_Reference --
   ------------------------

   procedure External_Reference
     (This   : in out Instance'Class;
      Module : String;
      Name   : String)
   is
   begin
      if Trace_Relocation then
         Aqua.Logging.Log
           ("EXT: " & Module & "." & Name);
      end if;

      declare
         Full_Name : constant String :=
                       Module & "." & Name;
      begin
         if not This.Symbols.Contains (Full_Name) then
            This.Symbols.Insert
              (Full_Name,
               Symbol_Reference'
                 (Name'Length, Name, False, 0));
         end if;
      end;

   end External_Reference;

   ----------
   -- Find --
   ----------

   function Find
     (Map  : Module_Maps.Map;
      Addr : Address_Type)
      return Module_Maps.Cursor
   is
      Best_Base : Address_Type := 0;
      Best_Pos  : Module_Maps.Cursor := Module_Maps.No_Element;
   begin
      for Position in Map.Iterate loop
         declare
            Element : constant Module_Reference := Map (Position);
            Base    : constant Address_Type :=
                        Element.Virt_Base (Code);
         begin
            if Addr >= Base
              and then Base > Best_Base
            then
               Best_Base := Base;
               Best_Pos  := Position;
            end if;
         end;
      end loop;
      return Best_Pos;
   end Find;

   ---------------------
   -- Get_Module_Name --
   ---------------------

   overriding function Get_Module_Name
     (This    : Instance;
      Address : Address_Type)
      return String
   is
      Position : constant Module_Maps.Cursor := Find (This.Modules, Address);
   begin
      if Module_Maps.Has_Element (Position) then
         return Module_Maps.Element (Position).Name;
      else
         return "";
      end if;
   end Get_Module_Name;

   -------------------------
   -- Get_Protection_Bits --
   -------------------------

   function Get_Protection_Bits
     (This    : Instance;
      Page    : Virtual_Page_Address)
      return Protection_Bits
   is (This.Protection (Page));

   ------------------------
   -- Get_Symbol_Address --
   ------------------------

   function Get_Symbol_Address
     (This : Instance;
      Name : String)
      return Address_Type
   is
      Position : constant Symbol_Reference_Maps.Cursor :=
                   This.Symbols.Find (Name);
   begin
      if Symbol_Reference_Maps.Has_Element (Position) then
         declare
            Rec : Symbol_Reference renames This.Symbols (Position);
         begin
            if Rec.Defined then
               return Rec.Virtual_Addr;
            else
               return 0;
            end if;
         end;
      else
         return 0;
      end if;
   end Get_Symbol_Address;

   -----------------
   -- Get_Word_32 --
   -----------------

   overriding procedure Get_Word_32
     (This    : in out OS_Device_Instance;
      Address : Address_Type;
      Value   : out Word_32)
   is
      Register : constant Word_32 := Address / 4;
   begin
      if Register = 0 then
         Value := This.OS.Handlers;
      else
         Value := 0;
      end if;
   end Get_Word_32;

   -------------------------------
   -- Install_Exception_Handler --
   -------------------------------

   procedure Install_Exception_Handler
     (This        : in out Instance;
      Base, Bound : Address_Type;
      Handler     : Address_Type)
   is
      Start : constant Address_Type :=
                This.Bounds (Text);
      Dest  : Address_Type := Start;
   begin

      This.Bus.Set_Word_32
        (Address => This.Map (Dest),
         Value   => Base);
      Dest := Dest + 4;
      This.Bus.Set_Word_32
        (Address => This.Map (Dest),
         Value   => Bound);
      Dest := Dest + 4;
      This.Bus.Set_Word_32
        (Address => This.Map (Dest),
         Value   => Handler);
      Dest := Dest + 4;
      This.Bus.Set_Word_32
        (Address => This.Map (Dest),
         Value   => This.Handlers);
      Dest := Dest + 4;
      This.Bounds (Text) := Dest;
      This.Handlers := Start;
   end Install_Exception_Handler;

   ----------
   -- Load --
   ----------

   function Load
     (This     : not null access Instance'Class;
      Data     : System.Storage_Elements.Storage_Array;
      Segment  : Memory_Segment)
      return Loader_Type
   is

      Loader : constant Loader_Type := Loader_Type'
        (Base => This.Bounds (Segment),
         Bound => This.Bounds (Segment) + Address_Type (Data'Length),
         OS    => Reference (This),
         Segment => Segment);

      Dest : Address_Type := This.Bounds (Segment);

   begin

      if Trace_Loads then
         Aqua.Logging.Log
           ("load: segment " & Segment'Image
            & " start " & Aqua.Images.Hex_Image (Dest)
            & " phys " & Aqua.Images.Hex_Image (This.Map (Dest))
            & " size "
            & System.Storage_Elements.Storage_Count'Image
              (Data'Length));
      end if;

      for Item of Data loop
         This.Bus.Set_Word_8
           (Address => This.Map (Dest),
            Value   => Word_8 (Item));
         Dest := Dest + 1;
      end loop;
      This.Bounds (Segment) := Dest;

      --  A code section gets a veneer pool at its tail (issue #131): far
      --  pushj fixups are pointed at 'jmp' veneers written here, and the
      --  pool trails the section so it is always within the sixteen-bit
      --  reach of any call site inside it. Reserved by bumping the bound,
      --  so the overflow check below covers it too.

      if Segment = Code then
         declare
            Pool : Veneer_Pool;
         begin
            while Dest mod 4 /= 0 loop
               Dest := Dest + 1;
            end loop;
            Pool.First := Dest;
            Pool.Next := Dest;
            Dest := Dest + 4 * Veneer_Pool_Words;
            Pool.Limit := Dest;
            This.Bounds (Segment) := Dest;
            This.Veneer_Pools.Insert (Loader.Base, Pool);
         end;
      end if;

      --  A segment that outgrows the gap to its neighbour would carry on
      --  loading into the neighbour's addresses without any fault -- the
      --  pages there are mapped -- so refuse loudly instead. Found while
      --  hunting #131; not the cause of it, but the same silent-corruption
      --  shape one size up.
      declare
         Limit : constant Address_Type :=
                   (case Segment is
                       when Code         => Base_Address (Text),
                       when Text         => Base_Address (Aqua.OS.Data),
                       when Aqua.OS.Data => Base_Address (Stack),
                       when Stack        => Base_Address (Heap),
                       when Heap         => Heap_Bound);
      begin
         if Dest > Limit then
            raise Constraint_Error with
              "segment overflow: " & Segment'Image
              & " has grown to " & Aqua.Images.Hex_Image (Dest)
              & ", past the start of the next segment at "
              & Aqua.Images.Hex_Image (Word_32 (Limit));
         end if;
      end;

      return Loader;

   end Load;

   ---------
   -- Map --
   ---------

   overriding function Map
     (This    : in out Instance;
      Address : Address_Type;
      Read    : Boolean := False;
      Write   : Boolean := False;
      Execute : Boolean := False)
      return Address_Type
   is
      Virtual_Page : constant Virtual_Page_Address :=
                       To_Virtual_Page (Address);
   begin
      if Address >= 16#F000_0000# then
         return Address;
      end if;

      --  Only touch the protection table when a check is actually
      --  requested; plain Map calls (e.g. loading) skip it entirely.
      if Read or else Write or else Execute then
         declare
            Bits : constant Protection_Bits :=
                     This.Get_Protection_Bits (Virtual_Page);
         begin
            if Read and then not Bits.R then
               raise Aqua.MM.Protection_Fault with
                 "read attempt: " & Aqua.Images.Hex_Image (Address);
            end if;
            if Write and then not Bits.W then
               raise Aqua.MM.Protection_Fault with
                 "write attempt: " & Aqua.Images.Hex_Image (Address);
            end if;
            if Execute and then not Bits.X then
               raise Aqua.MM.Protection_Fault with
                 "execution attempt: " & Aqua.Images.Hex_Image (Address);
            end if;
         end;
      end if;

      return Address_Type (This.Ensure_Mapped (Virtual_Page)) * Page_Size
        + Address mod Page_Size;

   end Map;

   -------------------
   -- Ensure_Mapped --
   -------------------

   function Ensure_Mapped
     (This : in out Instance;
      Page : Virtual_Page_Address)
      return Physical_Page_Address
   is
      Slot : Physical_Map_Entry renames This.Memory_Map (Page);
   begin
      if not Slot.Mapped then
         if This.Free_Pages.Is_Empty then
            raise Out_Of_Memory;
         end if;

         declare
            First : Page_Range_Record renames
                      This.Free_Pages (This.Free_Pages.First);
         begin
            Slot.Physical_Page := First.Base;
            Slot.Mapped        := True;
            First.Base         := First.Base + 1;
            if First.Base = First.Bound then
               This.Free_Pages.Delete_First;
            end if;
         end;
      end if;

      return Slot.Physical_Page;
   end Ensure_Mapped;

   ---------------
   -- Translate --
   ---------------

   overriding function Translate
     (This         : in out Instance;
      Virtual_Base : Address_Type)
      return Aqua.MM.Page_Mapping
   is
      Page : constant Virtual_Page_Address := To_Virtual_Page (Virtual_Base);
      Phys : constant Physical_Page_Address := This.Ensure_Mapped (Page);
      Bits : constant Protection_Bits := This.Get_Protection_Bits (Page);
   begin
      return (Physical_Base => Address_Type (Phys) * Page_Size,
              Readable      => Bits.R,
              Writable      => Bits.W,
              Executable    => Bits.X);
   end Translate;

   --------------
   -- Relocate --
   --------------

   ------------------
   -- Out_Of_Reach --
   ------------------

   function Out_Of_Reach
     (Site, Target : Address_Type;
      Limit_Words  : Word_32)
      return Boolean
   is
      Distance : constant Address_Type :=
                   (if Target >= Site then Target - Site else Site - Target);
   begin
      return Distance / 4 >= Address_Type (Limit_Words);
   end Out_Of_Reach;

   ----------------
   -- Get_Veneer --
   ----------------

   function Get_Veneer
     (This   : in out Instance'Class;
      Site   : Address_Type;
      Target : Address_Type;
      Name   : String)
      return Address_Type
   --  The address of a 'jmp Target' veneer within reach of Site,
   --  writing one into Site's module's pool if no slot already jumps
   --  there (issue #131). See the note on Veneer_Pools in the spec.
   is
      use Veneer_Pool_Maps;

      function Jump_Word (From : Address_Type) return Word_32
      --  'jmp Target' as encoded at address From: opcode 16#F0#, or
      --  16#F1# with the two's-complement low bits for a backward jump,
      --  matching what Execute_Branch's XYZ convention expects.
      is (if Target >= From
          then 16#F0_00_00_00# + (Target - From) / 4
          else 16#F1_00_00_00#
             + (2 ** 24 - (From - Target) / 4) mod 2 ** 24);

      Position : constant Cursor := This.Veneer_Pools.Floor (Site);
   begin
      if not Has_Element (Position) then
         raise Constraint_Error with
           "no veneer pool covers the reference to " & Name
           & " at " & Aqua.Images.Hex_Image (Word_32 (Site));
      end if;

      declare
         Pool : Veneer_Pool := Element (Position);
         Slot : Address_Type := Pool.First;
      begin
         --  A slot already jumping to Target serves any site in the pool's
         --  module, since the displacement is relative to the SLOT.
         while Slot < Pool.Next loop
            declare
               Existing : Word_32;
            begin
               This.Bus.Get_Word_32 (This.Map (Slot), Existing);
               if Existing = Jump_Word (Slot) then
                  return Slot;
               end if;
            end;
            Slot := Slot + 4;
         end loop;

         if Pool.Next >= Pool.Limit then
            raise Constraint_Error with
              "veneer pool exhausted resolving " & Name
              & " for the reference at "
              & Aqua.Images.Hex_Image (Word_32 (Site))
              & ": more than" & Integer'Image (Veneer_Pool_Words)
              & " distinct far targets in one module (issue #131)";
         end if;

         Slot := Pool.Next;
         This.Bus.Set_Word_32 (This.Map (Slot), Jump_Word (Slot));
         Pool.Next := Slot + 4;
         This.Veneer_Pools.Replace_Element (Position, Pool);
         return Slot;
      end;
   end Get_Veneer;

   -----------------------
   -- Check_Fixup_Reach --
   -----------------------

   procedure Check_Fixup_Reach
     (Name         : String;
      Site, Target : Address_Type;
      Limit_Words  : Word_32)
   --  A Relative_XY fixup has 16 bits of word displacement and a
   --  Relative_XYZ fixup 24, each doubled by the backward opcode variant.
   --  A target further away than that cannot be encoded, and both fixup
   --  paths used to truncate the displacement silently (mod 2**16 or
   --  2**24), sending the branch -- or, far worse, the pushj -- to a
   --  well-defined wrong address. That is issue #131: the plugin's code
   --  segment grew past 16#140000#, exactly 2**16 words from its base,
   --  and the first cross-module call that spanned the full distance
   --  landed 256Kb short of its routine. Refuse loudly instead: the
   --  message names the symbol, which the truncated call never could.
   is
      Distance : constant Address_Type :=
                   (if Target >= Site then Target - Site else Site - Target);
   begin
      if Out_Of_Reach (Site, Target, Limit_Words) then
         raise Constraint_Error with
           "relocation out of range: " & Name
           & " is" & Address_Type'Image (Distance / 4)
           & " words from the referencing instruction at "
           & Aqua.Images.Hex_Image (Word_32 (Site))
           & ", but the instruction can only encode "
           & "a displacement below" & Limit_Words'Image
           & " (issue #131)";
      end if;
   end Check_Fixup_Reach;

   procedure Relocate
     (Loader     : Loader_Type;
      Sym_Loader : Loader_Type;
      Name       : String;
      Offset     : Word_32;
      Value      : Word_32;
      Context    : Relocation_Context;
      Defined    : Boolean)
   is
      Address : constant Address_Type :=
                  Loader.OS.Map (Offset + Loader.Base);
      Loader_Addr : constant Address_Type :=
                      Offset + Loader.Base;
      Loader_Value : constant Word_32 := Value + Sym_Loader.Base;
   begin

      if Trace_Relocation then
         Aqua.Logging.Log
           ("Relocate: " & Name
            & ": loader base=" & Aqua.Images.Hex_Image (Loader.Base)
            & "; sym base=" & Aqua.Images.Hex_Image (Sym_Loader.Base)
            & "; offset=" & Aqua.Images.Hex_Image (Offset)
            & "; value=" & Aqua.Images.Hex_Image (Value)
            & "; context=" & Context'Image
            & "; defined=" & Defined'Image);
      end if;

      if not Defined then

         if Context = No_Context then

            declare
               Position : constant Undefined_Reference_Maps.Cursor :=
                            Loader.OS.Pending_Refs.Find (Loader_Addr);
            begin
               if not Undefined_Reference_Maps.Has_Element (Position) then
                  Loader.OS.Pending_Refs.Insert
                    (Loader_Addr,
                     Undefined_Reference'
                       (Name'Length, Name, Loader_Addr, Context));
               end if;
            end;

         else
            declare
               Op, R : Word_8;
               Trap  : Word_32;
            begin
               Loader.OS.Bus.Get_Word_8 (Address, Op);
               Loader.OS.Bus.Get_Word_8 (Address + 1, R);

               Trap :=
                 16#0002_0000#
               + Word_32 (Op) * 256
                 + Word_32 (R);

               Loader.OS.Bus.Set_Word_32
                 (Address, Trap);

               Loader.OS.Refs.Insert
                 (Offset + Loader.Base,
                  (Name'Length, Name, Offset + Loader.Base, Context));
            end;
         end if;
      else
         case Context is
            when No_Context =>
               Loader.OS.Bus.Set_Word_32 (Address, Loader_Value);
            when Relative_XY =>
               declare
                  Op     : Word_8;
                  Target : Address_Type := Loader_Value;
               begin
                  Loader.OS.Bus.Get_Word_8 (Address, Op);
                  Op := Op - Op mod 2;

                  --  Sixteen bits of word displacement. A pushj whose
                  --  routine is further away than that goes through a
                  --  'jmp' veneer instead (issue #131); anything else out
                  --  of reach is refused, since only a call can be
                  --  redirected without changing its meaning.

                  if Out_Of_Reach (Loader_Addr, Target, 2 ** 16) then
                     if Op = 16#F2# then
                        Target :=
                          Get_Veneer
                            (Loader.OS.all, Loader_Addr, Target, Name);
                     end if;
                     Check_Fixup_Reach (Name, Loader_Addr, Target, 2 ** 16);
                  end if;

                  if Target < Loader_Addr then
                     Op := Op + 1;
                  end if;

                  declare
                     Offset : constant Word_32 :=
                                (if Target >= Loader_Addr
                                 then Target - Loader_Addr
                                 else (not (Loader_Addr - Target)) + 1)
                                / 4;
                     W      : Word_32;
                  begin
                     Loader.OS.Bus.Get_Word_32 (Address, W);
                     W :=
                       Word_32 (Op) * 2 ** 24
                       + (W and (255 * 2 ** 16))
                       + Offset mod 65536;
                     Loader.OS.Bus.Set_Word_32 (Address, W);
                  end;
               end;
            when Relative_XYZ =>
               declare
                  Op      : Word_8;
                  Offset  : constant Word_32 :=
                              (if Loader_Value >= Loader_Addr
                               then Loader_Value - Loader_Addr
                               else (not (Loader_Addr - Loader_Value)) + 1)
                              / 4;
                  Code    : Word_32;
               begin

                  Loader.OS.Bus.Get_Word_8 (Address, Op);
                  Op := Op - Op mod 2;

                  if Loader_Value < Loader_Addr then
                     Op := Op + 1;
                     Loader.OS.Bus.Set_Word_8 (Address, Op);
                  end if;

                  Check_Fixup_Reach
                    (Name, Loader_Addr, Address_Type (Loader_Value), 2 ** 24);

                  Code := Word_32 (Op) * 2 ** 24
                    + Offset mod 2 ** 24;
                  Loader.OS.Bus.Set_Word_32 (Address, Code);
               end;
         end case;

      end if;
   end Relocate;

   ------------------
   -- Request_Heap --
   ------------------

   overriding function Request_Heap
     (This : in out Instance;
      Size : Word_32)
      return Address_Type
   is
      Actual_Size : constant Word_32 := Size * 1024;
      Result      : constant Address_Type := This.Bounds (Heap);
   begin
      if Actual_Size > 65536 then
         Aqua.Logging.Log
           ("size too big: " & Aqua.Images.Hex_Image (Actual_Size));
         return 0;
      end if;

      --  Refuse rather than hand out an address the protection table does not
      --  cover. Returning zero is what mm.allocate tests for, so the program
      --  halts here instead of building objects in unmapped pages and reading
      --  them back as Void a long way away (#119).

      if Address_Type (Actual_Size) > Heap_Bound - Result then
         Aqua.Logging.Log
           ("heap exhausted: " & Aqua.Images.Hex_Image (Result)
            & " + " & Aqua.Images.Hex_Image (Actual_Size)
            & " would pass the heap bound "
            & Aqua.Images.Hex_Image (Word_32 (Heap_Bound)));
         return 0;
      end if;

      This.Bounds (Heap) := @ + Actual_Size;
      if False then
         Aqua.Logging.Log
           ("request size "
            & Aqua.Images.Hex_Image (Actual_Size)
            & "; returning "
            & Aqua.Images.Hex_Image (Result));
      end if;
      return Result;
   end Request_Heap;

   -------------
   -- Resolve --
   -------------

   overriding procedure Resolve
     (This   : not null access Instance;
      Address : Address_Type;
      Op      : Word_8;
      R       : Word_8)
   is
      Ref : constant Undefined_Reference_Maps.Cursor :=
              This.Refs.Floor (Address);

   begin
      if not Undefined_Reference_Maps.Has_Element (Ref) then
         raise Constraint_Error with
           "no relocation found at "
           & Aqua.Images.Hex_Image (Word_32 (Address));
      else
         This.Resolve_Reference
           (Undefined_Reference_Maps.Element (Ref), Op, R);
      end if;
   end Resolve;

   -----------------------
   -- Resolve_Reference --
   -----------------------

   procedure Resolve_Reference
     (This      : not null access Instance'Class;
      Reference : Undefined_Reference;
      Op        : Word_8;
      R         : Word_8)
   is

      Address : constant Address_Type := Reference.Offset;

      procedure Update
        (Value : Word_32);

      ------------
      -- Update --
      ------------

      procedure Update
        (Value : Word_32)
      is
      begin
         case Reference.Context is
            when No_Context =>
               This.Bus.Set_Word_32
                 (This.Map (Address), Value);

            when Relative_XY =>
               declare
                  Op_Code : constant Word_8 := Op - Op mod 2;
                  Target  : Address_Type := Value;
               begin
                  --  As at load time: a far pushj goes through a veneer,
                  --  anything else far is refused (issue #131).

                  if Out_Of_Reach (Address, Target, 2 ** 16) then
                     if Op_Code = 16#F2# then
                        Target :=
                          Get_Veneer
                            (This.all, Address, Target, Reference.Name);
                     end if;
                     Check_Fixup_Reach
                       (Reference.Name, Address, Target, 2 ** 16);
                  end if;

                  declare
                     Offset   : constant Word_32 :=
                                  (if Target >= Address
                                   then Target - Address
                                   else (not (Address - Target)) + 1)
                                  / 4;
                     Op_Value : constant Word_32 :=
                                  (Word_32 (Op_Code)
                                   + (if Target < Address then 1 else 0))
                                  * 2 ** 24;
                     W        : Word_32;
                  begin
                     W := Op_Value
                       + (Word_32 (R) * 2 ** 16)
                       + Offset mod 65536;
                     This.Bus.Set_Word_32 (This.Map (Address), W);
                  end;
               end;
            when Relative_XYZ =>
               declare
                  Offset  : constant Word_32 :=
                              (if Value >= Address
                               then Value - Address
                               else (not (Address - Value)) + 1)
                              / 4;
               begin

                  declare
                     W        : Word_32;
                     Op_Code  : constant Word_8 := Op - Op mod 2;
                     Op_Value : constant Word_32 :=
                                  (Word_32 (Op_Code)
                                   + (if Value < Address then 1 else 0))
                                  * 2 ** 24;
                  begin
                     Check_Fixup_Reach
                       (Reference.Name, Address,
                        Address_Type (Value), 2 ** 24);
                     W := Op_Value
                       + Offset mod 2 ** 24;
                     This.Bus.Set_Word_32 (This.Map (Address), W);
                  end;
               end;
         end case;
      end Update;

      Full_Name   : constant String := Reference.Name;
      Module_Name : constant String :=
                      Aqua.Names.Get_Module_Name (Full_Name);
   begin
      if This.Symbols.Contains (Full_Name)
        and then This.Symbols (Full_Name).Defined
      then
         if Trace_Relocation then
            Aqua.Logging.Log
              ("Found " & Full_Name & " at "
               & Aqua.Images.Hex_Image
                 (This.Symbols (Full_Name).Virtual_Addr));
         end if;
         Update (This.Symbols (Full_Name).Virtual_Addr);
      elsif Module_Name = "" then
         raise Aqua.Ld.Undefined_Reference with
           "undefined: " & Full_Name;
      else
         if not This.Modules.Contains (Module_Name) then
            declare
               File_Name : constant String :=
                             Aqua.Names.To_File_Name (Module_Name);
               Path      : constant String :=
                             Aqua.Files.Find_File (File_Name);
            begin
               if Path = "" then
                  raise Constraint_Error with
                    "cannot find module: " & Module_Name;
               end if;

               Aqua.Linker.Load (This, Path);
            end;
         end if;

         if This.Symbols.Contains (Full_Name) then
            if Trace_Relocation then
               Aqua.Logging.Log
                 ("Found " & Full_Name & " at "
                  & Aqua.Images.Hex_Image
                    (This.Symbols (Full_Name).Virtual_Addr));
            end if;
            Update (This.Symbols (Full_Name).Virtual_Addr);
         else
            raise Constraint_Error with
              "label " & Aqua.Names.Get_Local_Name (Full_Name)
              & " not defined in module " & Module_Name;
         end if;
      end if;
   end Resolve_Reference;

   --------------------------------
   -- Resolve_Pending_References --
   --------------------------------

   procedure Resolve_Pending_References
     (This : not null access Instance'Class)
   is
   begin
      while not This.Pending_Refs.Is_Empty loop
         declare
            Ref : constant Undefined_Reference :=
                    This.Pending_Refs.First_Element;
         begin
            This.Pending_Refs.Delete_First;
            pragma Assert (Ref.Context = No_Context,
                           "expected a no context reference for "
                           & Ref.Name
                           & " in pending reference list");
            This.Resolve_Reference (Ref, 0, 0);
         end;
      end loop;
   end Resolve_Pending_References;

   ----------------
   -- Start_Load --
   ----------------

   procedure Start_Load
     (This : in out Instance;
      Name : String)
   is
      Bases : constant Segment_Address_Array := This.Bounds;
   begin
      This.Modules.Insert
        (Name,
         Module_Reference'
           (Name'Length, Name,
            Virt_Base => Bases,
            Phys_Base => [others => 0]));
   end Start_Load;

   -----------------------------
   -- To_Module_Local_Address --
   -----------------------------

   overriding function To_Module_Local_Address
     (This    : Instance;
      Address : Address_Type)
      return Address_Type
   is
      Position : constant Module_Maps.Cursor := Find (This.Modules, Address);
   begin
      if Module_Maps.Has_Element (Position) then
         return Address - Module_Maps.Element (Position).Virt_Base (Code);
      else
         return Address;
      end if;
   end To_Module_Local_Address;

   -------------------
   -- Trace_Loading --
   -------------------

   procedure Trace_Loading (Enabled : Boolean) is
   begin
      Trace_Loads := Enabled;
   end Trace_Loading;

end Aqua.OS;
