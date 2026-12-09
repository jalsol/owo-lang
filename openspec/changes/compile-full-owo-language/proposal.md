# Proposal

## Why

The original PDF illustrates an entire language, while the old Menhir parser covers only part of it. The restart gives those examples a consistent syntax and a native execution model with dynamic values.

## What Changes

- Compile OwO files to native executables with a managed runtime.
- Support every PDF feature family, including objects, arrays, arithmetic, comparisons, both loops, branching, switch, recursive functions, comments and console I/O.
- Use Python-like assignment, shared mutable objects and function scope. Preserve bare declarations for delayed initialization.
- **BREAKING** relative to the sketches: use explicit block endings, consistent identifiers and an explicit switch subject. Publish runnable adaptations of the PDF examples.

## Capabilities

### New Capabilities

- `native-compilation` covers the build command, executable and diagnostics.
- `values-and-bindings` covers dynamic values, expressions, names and mutation.
- `statements-and-control` covers source syntax, control flow, functions and I/O.

### Modified Capabilities

## Impact

New OCaml/Dune compiler, Menhir grammar, runtime library and executable-level fixtures in this project. The old GitHub repository serves as a reference. Users will need a native OCaml toolchain to build programs.
