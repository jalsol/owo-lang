# Tasks

## 1. Native build and source locations

- [x] 1.1 Set up Dune, Menhir, ocamllex, Zarith, a runtime library and an installed `owo` command. Verify a clean package build.
- [x] 1.2 Compile and link a literal output statement through the native backend. Test the documented `owo build hello.owo` command and execute the binary outside the build directory.
- [x] 1.3 Carry source spans from tokens through emission. Verify malformed input and failed linking return nonzero and leave a previous successful executable intact.

## 2. Source grammar

- [x] 2.1 Tokenize literals, identifiers, reserved phrases, punctuation and comments. Test phrase boundaries, horizontal spacing and comment markers inside strings.
- [x] 2.2 Parse expressions, calls, arrays, objects, subscripts, declarations and assignments. Check AST shapes for mixed precedence, reject initialized declarations and publish normalized PDF data and arithmetic examples.
- [x] 2.3 Parse both loops, if/else, switch, functions, return and console statements. Exercise nested forms at different indentations, missing terminators and standalone function calls. Run Menhir conflict checks and document the revised delimiters.

## 3. Values, storage and expressions

- [x] 3.1 Implement dynamic numeric, string and Boolean operations, comparisons and truth tests. Verify arithmetic precedence end to end, large integers, string repetition, incompatible operands and division by zero.
- [x] 3.2 Implement mutable arrays and string-keyed objects with indexed reads and writes. Test shared nested objects, negative indices, invalid accesses and cycle-safe formatting and equality.
- [x] 3.3 Resolve globals and function-local slots, including bare declarations, branch assignments and runtime read checks. Test rebinding across types, local shadowing, duplicate declarations and an unexecuted invalid read.
- [x] 3.4 Emit expressions and calls with explicit left-to-right evaluation. Test operand order with functions that print distinguishable values.

## 4. Control flow and console

- [x] 4.1 Implement functions, parameter binding, arity errors, recursion and early return. Test mutation through a parameter, parameter rebinding and implicit return.
- [x] 4.2 Implement branches, both loops and switch. Publish working examples and test empty loops, loop-name rebinding, one-time switch subject evaluation, duplicate matches and the default arm.
- [x] 4.3 Implement line input, integer conversion and value output. Verify leading zeros, invalid decimal text, EOF, line endings and source-located conversion errors. Document conversion in the input example.

## 5. Full-language acceptance

- [x] 5.1 Build and run the design's factorial program from the installed CLI. Verify inputs 0, 1 and 5 print 1, 1 and 120 respectively, with no compiler or source required at execution time.
- [x] 5.2 Run fixtures covering every PDF section through the native CLI. Compare stdout, stderr and exit status with expectations and run the complete Dune test suite.
