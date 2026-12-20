# OwO language and compiler design

## Source and syntax

OwO is a dynamically typed language that compiles to a native executable. Use `owo build hello.owo` to compile the program below, then run `./hello`.

```owo
NVM BUT: Comments run to the end of the line.
I haz a name! owo
name itz "world"! owo
scream out loud "Hello, " pluz name! owo
```

### Statement boundaries

Simple statements end with `! owo`. Functions, conditionals, loops, and switches end with `plz`. Indentation has no effect. A newline can separate tokens, but a keyword phrase stays on one line. Spaces and tabs may separate its words.

Keywords are case-sensitive. Identifiers start with an ASCII letter or underscore and continue with ASCII letters, digits, or underscores. Keyword phrases match complete words, so `scream` can be a name and `scream out loud` introduces output. `NVM BUT` starts a comment outside a string, including after a complete statement.

### Bindings and scope

`I haz a name! owo` reserves a binding without initializing it. `name itz expr! owo` creates or updates the binding and can change its type. Assignment may be used without a declaration. A second explicit declaration in the same scope is a build error. Reading an uninitialized or unknown name fails when the read executes.

Top-level statements share a global scope. Each function invocation has its own frame. Parameters, declarations, plain assignment targets, input targets, and loop variables designate locals throughout a function, including before their first assignment. Use `MR WORLDWIDE name! owo` inside a function to route assignments, reads, input targets, and loop variables for `name` to the global scope instead. Other name reads use the global scope. Branches and loops use the enclosing scope, so a binding assigned in a branch is visible after that branch runs.

## Values and expressions

### Literals and operators

Integer literals are arbitrary precision. Decimal literals are floating-point numbers and accept forms such as `3.14`, `1.`, and `-.5`. Numeric literals may carry a leading `+` or `-`. Double-quoted strings support `\"`, `\\`, `\n`, `\r`, and `\t`. Boolean literals are `riu` and `phake`.

Subscripts bind most tightly. Infix precedence from highest to lowest is:

- `muwipwy` and `dividid`
- `pluz` and `minuz`
- `less than` and `literally same fr fr`

Infix operators at the same level associate left to right. Use parentheses to group an expression. Operands and call arguments evaluate left to right.

Arithmetic treats Booleans as integers, with `riu` equal to 1 and `phake` equal to 0. Integer addition, subtraction, and multiplication stay exact. Mixed arithmetic promotes to floating point, and division always returns a decimal. Dividing by zero or using incompatible operands is a runtime error. `pluz` also concatenates two strings, and `muwipwy` repeats text with an integer or Boolean count. A nonpositive count gives empty text.

`less than` orders numbers and compares two strings lexicographically. Equality compares numbers across numeric types and compares arrays and objects by their contents. Conditions treat `phake`, numeric zero, empty strings and collections, and the implicit function result `None` as false.

### Collections and mutation

Arrays use comma-separated expressions in brackets. Objects use comma-separated fields in braces, with identifier or quoted keys. Array indices are zero-based integers. Negative indices count from the end. Object keys are strings. Missing keys and invalid indices fail at runtime. Writing a new object key adds it.

```owo
people itz [{name: "Alice", age: 30}]! owo
alias itz people! owo
alias[-1]["name"] itz "Bo"! owo
scream out loud people[0]["name"]! owo
```

Assignment and argument passing share collections. Rebinding a name changes only that binding, while an indexed write changes the shared collection. An indexed write evaluates its right-hand side first, then the container and index.

## Control flow

### Conditions and loops

`Iz expr?` runs the first arm when the expression is truthy. Use `aww nooo, then` for an optional false arm. The while header `im in a loop omg while expr` rechecks the condition before each pass.

```owo
counter itz 0! owo
im in a loop omg while counter less than 3
    counter itz counter pluz 1! owo
plz

Iz counter literally same fr fr 3?
    scream out loud "Reached three"! owo
aww nooo, then
    scream out loud "Unexpected counter"! owo
plz
```

A for loop evaluates its array expression once and assigns each element in order to the loop variable. Rebinding the loop variable updates only its slot. A loop over an empty array leaves the binding as it was.

```owo
aaa im looping for numba in [1, 2, 3]
    scream out loud numba muwipwy 2! owo
plz
```

### Switch

`WUT????? expr` evaluates its subject once. `OMG itz expr` arms are compared in source order using equality. The first matching body runs and control continues after `plz`. A final `OMG NO WAY` arm handles the no-match case when supplied.

```owo
WUT????? counter
    OMG itz 3
        scream out loud "Three"! owo
    OMG NO WAY
        scream out loud "Another number"! owo
plz
```

## Functions and console I/O

### Functions

Define top-level functions with `CALL ME name (params)` and close them with `plz`. Calls use `name(args)` with comma-separated positional arguments. Functions can call later definitions and recurse. A function call can also stand alone as a statement, with its result discarded.

`HERE'S UR expr! owo` returns immediately from the current function, including from a nested block. A function that reaches its end returns `None`. Duplicate function names and parameters are build errors. Unknown functions and incorrect argument counts fail when called.

### Input and output

`GIMME name! owo` binds a line of input as text, preserving whitespace and leading zeros while removing the line ending. The final line may end at EOF without a line terminator. A read with no remaining input raises an error. The built-in `int(text)` accepts decimal digits with an optional leading sign. Convert input explicitly before using it in arithmetic.

`scream out loud expr! owo` writes the value to stdout followed by a newline. Plain text is printed directly. Text nested in a collection is quoted, object fields are displayed in key order, and a recursive collection reference is abbreviated with an ellipsis.

### Concurrency

`YEET name(args)! owo` spawns a lightweight concurrent task (similar to a goroutine). Arguments are evaluated left to right on the spawning task before the task starts, and the program waits for all spawned tasks to finish before exiting. Uncaught runtime errors in any task terminate the program with that task's source location on stderr.

Built-in channel operations coordinate tasks:

- `chan()` creates an unbuffered channel; `chan(capacity)` creates a buffered channel with a non-negative integer capacity.
- `send(ch, value)` sends a value, blocking when unbuffered with no receiver or when the buffer is full. Sending on a closed channel raises a runtime error.
- `recv(ch)` receives a value, blocking until a value is available or the channel is closed. Receiving from a closed, drained channel returns `None`.
- `close(ch)` closes the channel, waking blocked receivers with `None` and blocked senders with a runtime error. Closing an already-closed channel raises a runtime error.

Channels are truthy, use identity equality, and format as `<channel>`. Built-in mutexes provide mutual exclusion for shared state:

- `mutex()` creates an unlocked mutex.
- `lock(m)` acquires the mutex, suspending the calling task (without blocking its OS domain) when contended.
- `unlock(m)` releases the mutex and wakes the next FIFO waiter; unlocking an unlocked mutex raises a runtime error.

Mutexes are truthy, use identity equality, and format as `<mutex>`. The runtime scheduler distributes tasks across multiple OCaml 5 `Domain`s (configurable via `OWO_PROCS`, defaulting to `Domain.recommended_domain_count ()`) using a shared FIFO run queue, OCaml 5 effects, domain-local safepoint budgets on loop iterations and function calls, and global deadlock detection when all live tasks are blocked on channels or mutexes with no pending stdin read. Shared globals use atomics, objects use per-object mutexes, channels and mutexes use internal mutexes, and console I/O is serialized so parallel tasks remain race-safe.

### Example from stdin

```owo
CALL ME factorial (numba)
    Iz numba less than 2?
        HERE'S UR 1! owo
    plz
    HERE'S UR numba muwipwy factorial(numba minuz 1)! owo
plz

GIMME numba! owo
scream out loud factorial(int(numba))! owo
```

Build with `owo build factorial.owo`. Input `5` produces `120`.

## Native compiler architecture

### Front end and name resolution

The ocamllex scanner recognizes raw lexemes, and a phrase layer combines keywords while retaining source spans. Menhir parses statements and expressions into a located AST and enforces precedence and delimiters. The resolver collects global and function-local slots before emission. It detects duplicate declarations and functions, including attempts to define the built-in `int`, and rejects top-level returns.

### Generated code and runtime

The emitter translates the AST to OCaml. It uses explicit `let` bindings to sequence side effects before invoking runtime operations. Globals and locals are arrays of slots initialized to an unbound marker. Each call gets a fresh local frame, and an internal exception carries early returns to the caller.

The runtime represents values with tagged OCaml variants. It uses Zarith for integers, OCaml arrays for indexed storage, and string-keyed hash tables for objects. OCaml manages allocation and collection lifetime. Equality tracks pairs of visited containers, and output tracks containers on the current path, so both operations terminate on cycles.

### Linking and diagnostics

The CLI writes generated OCaml to a private temporary directory beside the source. It invokes `ocamlfind ocamlopt` and links the native OwO runtime, Core, and Zarith. It renames the binary into place after a successful link, then removes the temporary files. The resulting executable can run on a compatible host without the OwO source or compiler.

Syntax, binding, and runtime failures report OwO source locations as `file:line:column` where available. The CLI and compiled program write diagnostics to stderr and exit nonzero on failure.

The build requires OCaml 5.1 or newer and the native toolchain. Install the compiler with `opam install .`. Run `dune runtest` for parser and runtime tests and native integration tests. The `examples/` directory contains runnable programs for data, arithmetic, control flow, functions, recursion, and input.
