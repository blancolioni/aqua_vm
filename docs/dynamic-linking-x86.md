# Object-file dynamic linking on x86-64 (OS context)

Companion to [dynamic-linking.md](dynamic-linking.md). That document
describes the Aqua VM's lazy, object-file-granularity dynamic linker.
This one asks: how would the same scheme — demand-load a single ELF
object the first time a symbol in it is referenced, and back-patch the
reference — be built on real x86-64 hardware, for an operating system
that owns the page tables and may patch code pages?

The valuable, Ada-package-aligned part of the Aqua design carries over
unchanged: a `symbol → object-file` map, load-on-first-reference, and
running the object's initialization as an elaboration hook. What changes
is the mechanism for redirecting the reference, and the concurrency and
protection rules that x86-64 imposes.

## Two mechanisms for the redirect

Aqua overwrites the call site with a `TRAP` and later rewrites it to a
real instruction. On x86-64 there are two idioms, and the choice is not
about whether you *can* patch code (in an OS you can) but about **page
sharing** and **SMP safety**.

### GOT indirection (never touch `.text`)

The standard ELF idiom. Calls go `call foo@PLT`; the PLT stub does
`jmp *foo@GOT(%rip)`. The GOT slot points at a resolver first and at the
real function after resolution. You patch a **writable data pointer**,
never code.

- Keeps `.text` read-only and **shareable** across address spaces.
- No cross-modifying-code problem.
- Costs one indirect jump on **every** call, forever.

### Call-site patching (rewrite the `call`)

Rewrite the `call rel32` displacement to point straight at the resolved
function. This is what the Linux module loader, `alternatives`,
`jump_label`, and `ftrace` do.

- Zero indirection after the one-time patch.
- **De-shares** any code page shared read-only across address spaces
  (the write forces a private copy).
- Requires the SMP-safe cross-modification protocol below.

### The decision

- **Code is private to one address space (or a single system image):**
  patch the call site. The whole reason to pay the patch cost is to get
  full-speed direct calls afterward.
- **Code is shared read-only across address spaces:** keep those edges
  GOT-indirected even though you *could* patch — patching silently COWs
  and de-shares the page.

For an OS where a loaded object corresponds to an Ada package and code is
not shared across processes, call-site patching is the better fit.

## SMP-safe cross-modification: the int3 / text_poke protocol

The one hazard that "ring 0 can write code pages" does **not** remove:
another core may be fetching the very instruction being rewritten. A
plain store into live `.text` can be observed as a torn instruction.
x86-64 permits cross-modifying code only under a defined protocol
(Intel SDM, "Handling Self- and Cross-Modifying Code"). The mature
implementation is Linux `text_poke_bp()`:

```
1. Store 0xCC (int3) over the FIRST byte of the target instruction.
     - a single-byte store is atomic with respect to instruction fetch.
2. IPI + serialize every other core.
     - any core that reaches the int3 in the window takes #BP;
       its handler waits for / emulates the pending patch.
3. Write the REMAINING bytes of the new instruction (the tail),
   while the first byte is still int3.
4. Overwrite the first byte last, with a serializing store.
     - all cores now observe the complete new instruction.
```

Never make the live mapping writable to do this. Patch through a
**separate RW alias** of the same physical page (Linux uses a temporary
per-CPU mm). The live PTE stays RX, which avoids toggling `CR0.WP` — a
trick that is unsafe under SMP and incompatible with CET.

## Lazy binding with call-site patching

The full design: Aqua's "trap on first use, resolve, patch" with a
resolver stub in place of the trap and `text_poke_bp` in place of the
instruction rewrite.

At load, an unresolved `call foo` is emitted as a normal `call` into a
per-symbol **resolver stub**. The stub is the trap — no `int3` needed at
rest.

```
loaded object A, unresolved ref to N.f:
    call  resolver_stub_Nf      ; ordinary rel32 into a thunk

first execution reaches the stub:
    resolver_stub_Nf:
        push  <ref site + symbol id>
        jmp   resolve            ; common resolver trampoline

resolve:
    1. identify symbol N.f from the pushed id
    2. module N not loaded?
         Find_File("n.o")  ->  mmap/allocate sections
         apply R_X86_64_* relocations
         run N's .init_array          ; <-- elaboration hook
    3. addr = address of N.f
    4. text_poke_bp: rewrite the ORIGINAL `call rel32`
       so its displacement targets addr directly
    5. return to re-execute the (now direct) call

every later call to N.f:
    call  N.f                   ; full speed, no stub, no indirection
```

Data references (Aqua's `No_Context` case — an absolute pointer in `.data`
rather than a relative `call`) cannot be trapped by a stub. Resolve those
**eagerly** when the object is loaded, via `R_X86_64_64` / `R_X86_64_GLOB_DAT`
relocations — the direct analog of Aqua's `Pending_Refs` list.

## Loading an ET_REL object

Per section, because a relocatable object has no ready-made segments:

- Allocate `.text` (RX), `.rodata` (R), `.data` (RW), `.bss` (zero-fill).
- Map RW, apply relocations, then `mprotect` `.text`/`.rodata` down to
  their final protections (W^X): no page is ever writable and executable
  at the same time.
- Only after protections are final and caches serialized may another core
  reach the new code.

Relocation types to handle (x86-64):

| Reloc | Use |
| --- | --- |
| `R_X86_64_PLT32`, `R_X86_64_PC32` | relative calls / jumps |
| `R_X86_64_64`, `R_X86_64_32(S)` | absolute data references |
| `R_X86_64_GOTPCREL`, `R_X86_64_REX_GOTPCRELX` | GOT-relative loads (relaxable form can be rewritten `mov`→`lea` when the target turns out local) |
| `R_X86_64_TPOFF32`, `R_X86_64_DTPMOD64`, `R_X86_64_DTPOFF64` | TLS / per-task state, if supported |

## x86-64 gotchas beyond the race

- **`rel32` reach is ±2 GiB.** A direct `call rel32` can only be patched
  to a target within 2 GiB. Place all module regions within a 2 GiB
  window of their callers (as the kernel does with `MODULES_VADDR` near
  kernel text) so direct calls stay patchable. For a far edge, fall back
  to a trampoline (`movabs $addr,%rXX; jmp *%rXX`) or keep that edge
  GOT-indirected.
- **CET / IBT.** With indirect-branch tracking on, any patched call whose
  target is reached indirectly needs an `endbr64` landing pad at the
  entry (the compiler emits one for address-taken functions). Do not
  strip `endbr64` during relocation. Shadow stack is unaffected —
  call-site patching does not touch returns.
- **Cache / fetch serialization.** x86 instruction cache is coherent with
  the poking store, but the cross-core *fetch* serialization (int3 dance
  + IPI) is mandatory. Keep it behind an arch hook: on ARM64 the same
  patch also needs `IC IVAU; DSB ISH; ISB` broadcast.
- **NX during construction.** Allocate module memory non-executable,
  write and relocate, flip to RX last.

## Eager vs lazy

Laziness pays only when load cost is high and many objects go
unreferenced on a given run. The Linux module loader is deliberately
**eager**: at `insmod` it resolves every undefined symbol against
`kallsyms` and relocates the whole object, no per-call stubs. If an OS
loads a known, bounded set of packages at boot, eager whole-object
resolution is simpler and removes the resolver stub, the int3 protocol on
the hot path, and the first-call latency spike. Reserve lazy binding for
the case where the reachable set is genuinely unpredictable.

## Precedents to crib from

- **Linux module loader** (`arch/x86/kernel/module.c`,
  `apply_relocate_add`): `ET_REL` `.ko`, direct relocation into code,
  symbol resolution against `kallsyms`. Eager. The closest structural
  match to object-file-granularity loading.
- **alternatives / jump_label (static keys) / ftrace**: the live
  code-patching machinery; `text_poke` / `text_poke_bp` is the SMP-safe
  primitive.
- **LLVM JITLink / RuntimeDyld**: userspace, but load-relocate-resolve of
  relocatable objects with GOT/PLT stubs — a good reference for resolver
  and trampoline bookkeeping.

## Mapping: Aqua VM to x86-64 OS

| Aqua VM | x86-64 OS (call-site patching) |
| --- | --- |
| Plant `TRAP` at the call site | `call` into a per-symbol resolver stub |
| Trap → `rT` → `ld` device → `Resolve` | resolver stub → resolver trampoline |
| Rewrite instruction with real offset | `text_poke_bp` the `call rel32` to the target |
| `Find_File(module).o` on first ref | `symbol → .o` map + `mmap` + relocate `ET_REL` |
| `No_Context` pending data refs | `R_X86_64_64` / `GLOB_DAT`, resolved eagerly at load |
| Elaboration hook on first use | run the object's `.init_array` in the resolver |
| Unified memory, no cache concern | int3/text_poke protocol + arch cache serialization |
| (n/a — single execution context) | page-sharing decision: patch vs GOT per edge |

## Recommendation

Keep the object-file demand-load and the `symbol → object` map — that is
the part that aligns with the Ada package model and is worth preserving.
For redirection, prefer **call-site patching over a GOT** wherever code is
private to one address space, implementing the trap as a resolver stub
reached by an ordinary `call` and the rewrite with the **int3 /
text_poke_bp** protocol for SMP safety. Reserve module memory within a
±2 GiB window so `rel32` stays patchable; use a trampoline for far edges.
Run each object's `.init_array` in the resolver as the elaboration hook.
Where a code region genuinely must be shared read-only across address
spaces, leave those edges GOT-indirected even though ring 0 could patch
them, because patching would COW and de-share the page. If the reachable
set of packages is known and bounded at boot, consider eager
whole-object resolution (the module-loader model) and drop lazy binding
altogether.
