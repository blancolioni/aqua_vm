# Dynamic linking in the Aqua VM

## Summary

The Aqua VM resolves external references **lazily**, at run time, and the
unit of linking is a single **object file (module)** — never a library
archive. The first time control reaches an unresolved reference to a
symbol in module `M`, the VM loads `M`'s object file, resolves the
symbol, patches the referring instruction in place, and resumes.

Because the atom of linking is one compilation module, the model maps
directly onto **Ada packages**: one package → one module → one object
file → one demand-load unit. The symbol-naming and file-naming
conventions already in the code are the GNAT conventions, so the fit is
not a coincidence to be engineered — it is close to free.

## The linking atom is an object file

There is no archive/`.a` concept anywhere in the VM. A "library" is just
the set of loose module object files reachable on the object search path
(`Aqua.Files.Find_File`). Symbols are named `module.local`, and the
module component is exactly a file:

- `Aqua.Names.Get_Module_Name` — everything before the last `.` in a
  symbol (`src/aqua-names.adb:30`).
- `Aqua.Names.Get_Local_Name` — everything after (`src/aqua-names.adb:10`).
- `Aqua.Names.To_File_Name` — lowercases the module, maps `.` → `-`, and
  appends `.o` (`src/aqua-names.adb:50`).

So the symbol `Parent.Child.Feature` has module `Parent.Child`, local name
`Feature`, and lives in the object file `parent-child.o`. **That is the
GNAT Ada-unit object-file naming scheme verbatim.**

## How lazy resolution works

### 1. Load time — plant a trap

When a module is loaded (`Aqua.Linker.Load`, `src/aqua-linker.adb:43`),
its relocations are applied by `Aqua.OS.Relocate` (`src/aqua-os.adb:463`).
For an **undefined** reference that carries a relocation context (a
relative branch/call, `Relative_XY` or `Relative_XYZ`):

1. Read the opcode byte `Op` and register byte `R` out of the referring
   instruction.
2. Overwrite the instruction with a trap word
   `16#0002_0000# + Op*256 + R` (`src/aqua-os.adb:514`). The original
   `Op`/`R` are preserved inside the trap's immediate field so the
   instruction can be reconstructed later.
3. Record the pending reference (name + address + context) in `Refs`
   (`src/aqua-os.adb:522`).

Undefined references with **no** context (`No_Context`, an absolute data
word) cannot be re-encoded as a trap, so they are queued in
`Pending_Refs` and resolved at the end of the current load by
`Resolve_Pending_References` (`src/aqua-os.adb:766`) — these must be
satisfiable within the load, not deferred to first use.

### 2. Run time — the trap fires

When the CPU executes the planted trap (`Execute_Trap`,
`src/aqua-cpu.adb:607`, non-zero X/Y/Z case), it saves state to the trap
globals and vectors the PC to the guest trap handler at `rT`. The
handler writes the reference's address and the `Op`/`R` bytes to the
**`ld` MMIO device** and then issues `RESUME`.

### 3. The `ld` device drives resolution

`Aqua.Devices.Linker` (`src/aqua-devices-linker.adb`) is a two-register
MMIO device (`ld`):

- register 1 (`Offset`) — the address of the reference being resolved.
- register 0 (`Command`) — writing it with the top bit set
  (`src/aqua-devices-linker.adb:87`) triggers resolution. `Op` and `R`
  are unpacked from the low bytes and passed on:
  `Manager.Resolve (Offset, Op, R)` (`src/aqua-devices-linker.adb:96`).

### 4. The OS resolves and back-patches

`Aqua.OS.Resolve` (`src/aqua-os.adb:619`) finds the recorded reference at
that address and calls `Resolve_Reference` (`src/aqua-os.adb:643`):

- If the symbol is already defined, patch the instruction with the real
  relative offset (re-encoding `Op`/`R`) and return.
- Otherwise, take the module component of the name; if that module is not
  loaded yet, resolve it to a file with `To_File_Name` + `Find_File` and
  **load that one object file** (`src/aqua-os.adb:730`). Then look the
  symbol up again and patch.
- If the module loads but still does not define the symbol, or the name
  has no module component, raise `Undefined_Reference`.

After `Resolve_Reference` rewrites the trap word back into a real
instruction, `RESUME` re-executes it — now resolved. Subsequent hits on
the same reference cost nothing because the trap is gone.

### Flow

```
load module M
  └─ Relocate: undefined ref to N.f, relative context
       └─ plant TRAP 0x00020000|Op|R  at the call site
          record Refs[addr] = {name="N.f", context}

... execution reaches the call site ...

TRAP  ──▶ guest handler (rT) ──▶ write ld device: Offset=addr, Command=hi|Op|R
                                     └─ OS.Resolve(addr, Op, R)
                                          └─ Resolve_Reference:
                                               module "N" not loaded?
                                                 └─ Find_File("n.o"); Linker.Load
                                               patch call site with real offset
RESUME ──▶ re-execute the now-resolved instruction
```

## Why this maps naturally onto Ada packages

The granularity of the linker is one compilation module, which is the
same granularity as an Ada package:

- **1:1:1:1.** One package (spec + body) compiles to one module, emitted
  as one object file, loaded as one dynamic-link unit. No sub-package or
  super-library granularity to reconcile.
- **Names line up with no mangling.** The dotted `module.local` symbol
  *is* `Package.Entity`; `Get_Module_Name`/`Get_Local_Name` split on
  exactly the boundary Ada already draws, and `To_File_Name` produces the
  GNAT object-file name.
- **"Linking a library" disappears.** There is no archive step. Making a
  package available means putting its object file where `Find_File`
  looks. Only the packages that execution actually reaches are loaded,
  and only at first reference.
- **First-use order is an elaboration hook.** The trap that pulls in
  `P`'s object file on first reference is the natural place to run `P`'s
  elaboration before returning to the caller.

## Open design questions

These are the places where "load an object file on first reference" does
not, by itself, satisfy Ada semantics, and where a decision is needed:

- **Elaboration order and circular `with`s.** Demand-loading gives
  first-*reference* order, but Ada elaboration is stricter
  (`pragma Elaborate_All`, access-before-elaboration). First reference is
  not necessarily a legal elaboration order for mutually dependent
  packages. The resolve path needs an explicit per-module elaboration
  pass with cycle detection, not just "load then jump."
- **Generics are not one object file.** A generic package is not a single
  emitted module; each instantiation is distinct code. Either each
  instantiation becomes its own synthesized module (with a generated
  name such as `Parent.Inst`) or it is inlined into the instantiating
  module. This breaks the clean 1:1 unless names are generated.
- **Child packages and private views.** `Parent.Child` is a separate
  module but shares `Parent`'s private part. The dotted naming already
  nests, but the current symbol table is flat and resolves any symbol by
  name — it does not enforce the visibility rules that would stop
  `Parent.Child.private_thing` being referenced from outside.
- **Data segments and initialization.** Package-level state lands in the
  Data/Heap segments. Demand-loading a module must map its data segment
  and run its initialization, not only its code. The segment split by ELF
  flags already exists in `Load_Program_Bits` (`src/aqua-linker.adb:228`);
  it just has to fire on the trap-driven load path as well.

## Key source map

| Concern | Location |
| --- | --- |
| Symbol ↔ module ↔ file naming | `src/aqua-names.adb` |
| ELF load, segment split | `src/aqua-linker.adb:43`, `:228` |
| Relocation, trap planting | `src/aqua-os.adb:463` |
| No-context pending refs | `src/aqua-os.adb:766` |
| Trap execution / vector to `rT` | `src/aqua-cpu.adb:607` |
| `ld` MMIO device | `src/aqua-devices-linker.adb` |
| OS resolve + demand load + patch | `src/aqua-os.adb:619`, `:643` |
| Object search path | `src/aqua-files.adb` |
