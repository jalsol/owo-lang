# native-compilation Specification

## Purpose

Lets authors build OwO source into native programs and trace failures to their source.

## Requirements

### Requirement: Native build

`owo build PATH.owo` SHALL produce a native executable alongside the source, with the `.owo` suffix removed. The executable SHALL manage allocation automatically and run on a compatible host without the OwO compiler or source file.

#### Scenario: Run a compiled program

- **WHEN** a user builds `hello.owo` containing `scream out loud "hai"! owo` and runs the binary alone
- **THEN** stdout contains `hai` followed by a newline and the process exits successfully

### Requirement: Build and runtime diagnostics

The compiler SHALL reject malformed source with a nonzero exit and source location. An executed invalid operation SHALL terminate the executable with a nonzero exit and an OwO source location on stderr.

#### Scenario: Missing block end

- **WHEN** an `Iz` block reaches end of file without `plz`
- **THEN** the build fails and identifies the input file and line

#### Scenario: Executed invalid operation

- **WHEN** a successfully compiled program evaluates `1 minuz "a"`
- **THEN** execution fails and the diagnostic identifies the subtraction in the OwO file
