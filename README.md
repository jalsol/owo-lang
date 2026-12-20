# OwO

OwO compiles `.owo` programs to native executables. Install with
`opam install .` from the checkout using OCaml 5.1 or newer. Building an
OwO program uses the same native OCaml toolchain, ocamlfind, Jane Street
Core and Zarith. The compiler uses Core_unix for linker processes and
temporary build directories, Command_unix for argument parsing and help,
and Stdio for file I/O.
PPX Jane derives typed comparison, hashing and S-expression support for the
runtime’s collection identity keys. Core and Zarith are linked into each
compiled program.

Put this in `hello.owo`:

```text
scream out loud "hai"! owo
```

```sh
owo build hello.owo
./hello
```

Use `owo build -help` for command usage. The build writes an executable
alongside the source. It can run on a compatible
host without the source or the OwO compiler.

See the [language and compiler design](DESIGN.md) for the full syntax,
runtime behavior, and native build pipeline.

## Source syntax

Identifiers use ASCII letters, digits and underscores and start with a letter
or underscore. Use `I haz a name! owo` for a bare declaration and
`name itz value! owo` to assign it. `NVM BUT` starts a line comment outside
strings. Spaces and tabs can separate the words in a keyword phrase.

Simple statements end with `! owo`. Close functions, loops, if statements and
switches with `plz`. The `Iz condition?` header ends with a question mark
and the optional else arm starts with `aww nooo, then`. Supply a subject
after `WUT?????`, then use `OMG itz value` for each case and `OMG NO WAY`
for the optional final default. Indentation is for readability.

The examples use `itz` consistently and give each name one identifier, such as
`array_of_numbas`. Arrays use zero-based indices with negative indices counting
from the end. Objects use text keys. Index an array with `items[0]` or read an
object field with `person["name"]`. Assignments to an index mutate the shared
collection. Indexed assignment evaluates the value first, then the container
and index. Operator operands and function arguments are evaluated left to right.

`GIMME name! owo` reads a line as text, preserving leading zeros.
Use `int(name)` for arithmetic on signed decimal input.

## Examples and tests

- [Data and comments](examples/data.owo) and [arithmetic](examples/arithmetic.owo)
- [Loops, if/else and switch](examples/control.owo)
- [Functions](examples/functions.owo) and [recursive factorial](examples/factorial.owo)
- [Console input and conversion](examples/input.owo)
- [Concurrency with goroutines and channels](examples/concurrency.owo)

Run `dune runtest` with Bash and the native OCaml toolchain available. It
runs PPX Expect snapshots for diagnostics, parsed syntax and runtime output, plus
Base_quickcheck properties for strings, array indexing and object equality.
Native integration tests build binaries and compare stdout, stderr and exit
status.
