private with Ada.Containers.Indefinite_Hashed_Maps;
private with Ada.Containers.Indefinite_Ordered_Maps;
private with Ada.Containers.Ordered_Maps;
private with Ada.Containers.Doubly_Linked_Lists;
private with Ada.Strings.Hash_Case_Insensitive;
private with Ada.Strings.Equal_Case_Insensitive;

with System.Storage_Elements;

with Aqua.Bus;
with Aqua.Ld;
with Aqua.MM;

package Aqua.OS is

   Out_Of_Memory : exception;

   type Instance is
     new Aqua.MM.Memory_Manager
     and Aqua.Ld.Link_Manager
     and Debugger_Interface
   with private;

   type Reference is access all Instance'Class;

   function Create
     (Bus   : not null access Aqua.Bus.Instance'Class;
      Quiet : Boolean := False)
      return Reference;

   type Memory_Segment is (Code, Text, Data, Heap, Stack);

   type Loader_Type is private;

   function Load
     (This     : not null access Instance'Class;
      Data     : System.Storage_Elements.Storage_Array;
      Segment  : Memory_Segment)
     return Loader_Type;

   function Base
     (This : Loader_Type)
      return Address_Type;

   procedure Define_Symbol
     (Loader : Loader_Type;
      Module : String;
      Name   : String;
      Offset : Word_32);

   procedure External_Reference
     (This   : in out Instance'Class;
      Module : String;
      Name   : String);

   procedure Relocate
     (Loader     : Loader_Type;
      Sym_Loader : Loader_Type;
      Name       : String;
      Offset     : Word_32;
      Value      : Word_32;
      Context    : Relocation_Context;
      Defined    : Boolean);

   procedure Resolve_Pending_References
     (This : not null access Instance'Class);

   function Get_Symbol_Address
     (This : Instance;
      Name : String)
      return Address_Type;

   procedure Start_Load
     (This : in out Instance;
      Name : String);

   procedure Install_Exception_Handler
     (This        : in out Instance;
      Base, Bound : Address_Type;
      Handler     : Address_Type);

   procedure Trace_Loading (Enabled : Boolean);

private

   Page_Size : constant := 16#1000#;

   type Virtual_Page_Address is new Address_Type range 0 .. 2 ** 20 - 1;
   type Physical_Page_Address is new Address_Type range 0 .. 2 ** 20 - 1;

   function To_Physical_Page
     (Address : Address_Type)
      return Physical_Page_Address
   is (Physical_Page_Address (Address / Page_Size));

   function To_Virtual_Page
     (Address : Address_Type)
      return Virtual_Page_Address
   is (Virtual_Page_Address (Address / Page_Size));

   type Physical_Map_Entry is
      record
         Mapped        : Boolean := False;
         Physical_Page : Physical_Page_Address := 0;
      end record;

   --  Direct-mapped virtual -> physical translation table, one entry per
   --  virtual page. O(1) lookup; replaces the old linked-list scan.
   type Virtual_Map_Array is
     array (Virtual_Page_Address) of Physical_Map_Entry;

   type Memory_Page_Type is (Available, Device);

   type Page_Range_Record is
      record
         Page_Type   : Memory_Page_Type;
         Base, Bound : Physical_Page_Address;
      end record;

   package Page_Range_Lists is
     new Ada.Containers.Doubly_Linked_Lists (Page_Range_Record);

   type Symbol_Reference (Length : Natural) is
      record
         Name         : String (1 .. Length);
         Defined      : Boolean;
         Virtual_Addr : Address_Type;
      end record;

   package Symbol_Reference_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Symbol_Reference,
        Hash            => Ada.Strings.Hash_Case_Insensitive,
        Equivalent_Keys => Ada.Strings.Equal_Case_Insensitive);

   type Undefined_Reference (Length : Natural) is
      record
         Name    : String (1 .. Length);
         Offset  : Address_Type;
         Context : Relocation_Context;
      end record;

   package Undefined_Reference_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps
       (Address_Type, Undefined_Reference, "<");

   type Segment_Address_Array is array (Memory_Segment) of Address_Type;

   type Module_Reference (Length : Natural) is
      record
         Name      : String (1 .. Length);
         Phys_Base : Segment_Address_Array := [others => 0];
         Virt_Base : Segment_Address_Array := [others => 0];
      end record;

   package Module_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Module_Reference,
        Hash            => Ada.Strings.Hash_Case_Insensitive,
        Equivalent_Keys => Ada.Strings.Equal_Case_Insensitive);

   function Find
     (Map : Module_Maps.Map;
      Addr : Address_Type)
      return Module_Maps.Cursor;

   Base_Address : constant Segment_Address_Array :=
                    [Code  => 16#10_0000#,
                     Text  => 16#20_0000#,
                     Data  => 16#30_0000#,
                     Heap  => 16#80_0000#,
                     Stack => 16#40_0000#];

   Heap_Bound : constant Address_Type := 16#0400_0000#;
   --  One past the last heap address. The heap grows upward from
   --  Base_Address (Heap) and this is where it stops.
   --
   --  It is the single place the size is written down: Create marks the pages
   --  below it readable and writable, and Request_Heap refuses to hand out
   --  anything at or above it. Those two used to disagree -- the protection
   --  table stopped at 16#EF_FFFF# while Request_Heap had no ceiling at all,
   --  so once a program had allocated about 7Mb the allocator carried on
   --  returning addresses into pages that were mapped for nothing, and the
   --  objects built there read back as zero. That is what made a large enough
   --  source file corrupt the semantic pass instead of failing it (#119).
   --
   --  It must not exceed the bound of the RAM device in aqua.config, which is
   --  what actually backs these addresses.

   type Protection_Bits is
      record
         R, W, X : Boolean := False;
      end record;

   --  Direct-mapped protection table, one entry per virtual page.
   --  O(1) lookup; replaces the old linked-list range scan.
   type Page_Protection_Array is
     array (Virtual_Page_Address) of Protection_Bits;

   --  Veneers (issue #131). pushj has sixteen bits of word displacement --
   --  256Kb of reach either way -- and the code segment is bigger than
   --  that, so a cross-module call can name a routine its instruction
   --  cannot express. The loader used to truncate the displacement
   --  silently; now, an out-of-reach pushj is pointed at a VENEER: a
   --  single 'jmp target' (24 bits of displacement, reach 64Mb) written
   --  into a small pool that trails the calling module's own code, and so
   --  is always in reach of the call site. pushj has already pushed the
   --  frame and set rJ before the veneer's jmp runs, and jmp disturbs
   --  neither, so the callee and its eventual pop are none the wiser.
   --
   --  One pool per loaded code section, keyed by the section's base
   --  address: the pool serving a site is Veneer_Pools.Floor (site).
   --  Veneers are shared -- a second call from the same module to the
   --  same target reuses the slot -- which bounds each pool by the number
   --  of distinct far targets, not the number of call sites.

   Veneer_Pool_Words : constant := 128;

   type Veneer_Pool is
      record
         First : Address_Type := 0;
         Next  : Address_Type := 0;
         Limit : Address_Type := 0;
      end record;

   package Veneer_Pool_Maps is
     new Ada.Containers.Ordered_Maps (Address_Type, Veneer_Pool);

   type Instance is
     new Aqua.MM.Memory_Manager
     and Aqua.Ld.Link_Manager
     and Debugger_Interface with
      record
         Bounds        : Segment_Address_Array := Base_Address;
         Bus           : Aqua.Bus.Reference;
         Pages         : Page_Range_Lists.List;
         Free_Pages    : Page_Range_Lists.List;
         Memory_Map    : Virtual_Map_Array;
         Protection    : Page_Protection_Array;
         Symbols       : Symbol_Reference_Maps.Map;
         Modules       : Module_Maps.Map;
         Refs          : Undefined_Reference_Maps.Map;
         Pending_Refs  : Undefined_Reference_Maps.Map;
         Veneer_Pools  : Veneer_Pool_Maps.Map;
         Handlers      : Address_Type := 0;
         Quiet         : Boolean;
      end record;

   overriding function Map
     (This    : in out Instance;
      Address : Address_Type;
      Read    : Boolean := False;
      Write   : Boolean := False;
      Execute : Boolean := False)
      return Address_Type;

   overriding function Translate
     (This         : in out Instance;
      Virtual_Base : Address_Type)
      return Aqua.MM.Page_Mapping;

   function Ensure_Mapped
     (This : in out Instance;
      Page : Virtual_Page_Address)
      return Physical_Page_Address;
   --  Return the physical page backing Page, allocating one on first touch.

   overriding function Request_Heap
     (This : in out Instance;
      Size : Word_32)
      return Address_Type;

   overriding procedure Resolve
     (This   : not null access Instance;
      Address : Address_Type;
      Op      : Word_8;
      R       : Word_8);

   overriding function Get_Module_Name
     (This    : Instance;
      Address : Address_Type)
      return String;

   overriding function To_Module_Local_Address
     (This    : Instance;
      Address : Address_Type)
      return Address_Type;

   function Get_Protection_Bits
     (This    : Instance;
      Page    : Virtual_Page_Address)
      return Protection_Bits;

   type Loader_Type is
      record
         OS      : Reference;
         Base    : Address_Type;
         Bound   : Address_Type;
         Segment : Memory_Segment;
      end record;

   function Base
     (This : Loader_Type)
      return Address_Type
   is (This.Base);

end Aqua.OS;
