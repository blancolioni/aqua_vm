package Aqua.MM is

   Protection_Fault : exception;

   type Memory_Manager is interface;

   function Map (This    : in out Memory_Manager;
                 Address : Address_Type;
                 Read    : Boolean := False;
                 Write   : Boolean := False;
                 Execute : Boolean := False)
                 return Address_Type
                 is abstract;

   --  Result of translating a whole page: the physical base address the page
   --  maps to, plus its (static) protection bits. Lets a caller cache the
   --  mapping and service many same-page accesses without re-dispatching.
   type Page_Mapping is
      record
         Physical_Base : Address_Type := 0;
         Readable      : Boolean := False;
         Writable      : Boolean := False;
         Executable    : Boolean := False;
      end record;

   function Translate
     (This         : in out Memory_Manager;
      Virtual_Base : Address_Type)
      return Page_Mapping
      is abstract;
   --  Translate a page-aligned virtual address, allocating a physical page on
   --  first touch (as Map does). Performs no protection check itself.

   function Request_Heap
     (This : in out Memory_Manager;
      Size : Word_32)
      return Address_Type
      is abstract;

end Aqua.MM;
