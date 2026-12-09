# Design

## Context

The workspace contains the PDF and an empty OpenSpec baseline. The old project's Menhir grammar already demonstrates expression precedence, delimited lists and function calls. Its statement grammar lacks the conditional and loop forms the PDF uses. The restart can reuse those grammar ideas while defining its own source contract.

## Goals / Non-Goals

Compile complete OwO programs ahead of time while retaining dynamic values and OwO source locations. Python supplies defaults for values, name binding and mutation. Full Python compatibility, imports, classes, closures and a Python runtime dependency fall outside this change.

## Decisions

1. **Native backend.** Lex with ocamllex, parse with Menhir into a source-located AST, resolve names, then emit OCaml and link the OwO runtime through `ocamlopt`. This reuses the native toolchain and tracing garbage collector. A direct machine-code backend would also need a calling convention, allocator and GC integration. Use a private temporary build directory per invocation and publish the binary only after a successful link.
2. **Phrase syntax.** Recognize reserved phrases at word boundaries outside strings and comments. Allow horizontal spacing between words. Emit ordinary tokens for punctuation and names, using longer phrases such as `OMG NO WAY` before shorter prefixes. Grammar productions determine nesting and precedence without symbol-table lookups. Validate Menhir conflicts during development. Spelling follows the PDF examples (`itz`); use a single identifier such as `array_of_numbas` in declarations and uses.
3. **Values and evaluation.** Use tagged runtime values, mutable array storage and string-keyed object tables. Integer arithmetic uses arbitrary-precision integers (Zarith); mixed numeric operations promote to float and division produces a float. Dispatch text concatenation and repetition by operand tags. Sequence operand and argument evaluation explicitly before calling runtime helpers so generated OCaml preserves OwO evaluation order. Implement equality structurally for collections with a visited-pair guard for cycles.
4. **Frames.** Collect local targets over an entire function body before emission. Initialize their slots to an internal unbound marker and check it on reads. A bare declaration introduces a name without assigning a value. Diagnose duplicate explicit declarations in one scope at build time. For loops bind each element value to an ordinary slot. Emit function calls with fresh frames, arity checks and an immediate return path. A function reaching its end yields an internal none value, false in conditions and printable as `None`.
5. **PDF reconciliation.** Close functions, branches, switches and loops with `plz`. Supply a switch subject explicitly; the PDF leaves it implicit and closes with `GOT IT! owo`. Menhir can distinguish the subject from the first case by the case keyword. Keep input textual so leading zeros survive a round trip. An explicit `int` conversion preserves the factorial use case. Use bracket notation for array elements and object fields so aliases have observable reads and writes.

## Executable reference example

```text
CALL ME factorial (numba)
    Iz numba less than 2?
        HERE'S UR 1! owo
    plz
    HERE'S UR numba muwipwy factorial(numba minuz 1)! owo
plz

I haz a numba! owo
GIMME numba! owo
scream out loud factorial(int(numba))! owo
```

## Risks / Trade-offs

- Generated OCaml names and locations can obscure user errors. Give generated bindings fresh names and pass OwO spans into failing runtime operations.
- Mutable collections can form cycles. Delegate lifetime to OCaml's GC and bound recursive formatting by tracking active containers.
- Build machines need compatible runtime objects and a native linker. Test the installed compiler outside the source checkout and run its output separately.

## Migration Plan

Port the PDF examples into runnable fixtures, preserving their intent and documenting spelling and delimiter changes beside the examples. Treat the previous repository as a syntax reference. There is no installed compiler in this workspace to migrate.
