# statements-and-control Specification

## Purpose

Defines the source forms that control execution, call functions and interact with the console.

## Requirements

### Requirement: Source boundaries

Simple statements SHALL end in `! owo`. Each compound statement SHALL end in `plz`. Indentation SHALL have no semantic effect. `NVM BUT` outside a string SHALL start a line comment, including immediately after a statement. Identifiers SHALL use ASCII letters or underscore followed by letters, digits or underscores.

#### Scenario: Comments inside and outside strings

- **WHEN** the source contains `scream out loud "NVM BUT"! owo NVM BUT: example`
- **THEN** the program prints `NVM BUT` once

#### Scenario: Bare declarations only

- **WHEN** the source contains `I haz a x itz 2! owo`
- **THEN** the parser rejects the combined declaration and assignment

### Requirement: Conditional and iteration

`Iz expr?` with optional `aww nooo, then` SHALL execute the selected branch. `im in a loop omg while expr` SHALL recheck its condition before each iteration. False, numeric zero, empty strings and empty collections SHALL be false in conditions. `aaa im looping for name in expr` SHALL bind successive array elements to the loop name in order.

#### Scenario: While and conditional

- **WHEN** a counter starts at zero, a while loop increments it until three and an `Iz` compares it with three
- **THEN** the true branch executes once after the loop

#### Scenario: Rebinding an element name

- **WHEN** a for loop over `[1, 2]` doubles its loop name by assignment
- **THEN** the array still holds `[1, 2]` and the loop name holds `4` after the loop

### Requirement: Switch selection

`WUT????? expr` SHALL evaluate its subject once, compare `OMG itz expr` arms in order using equality and execute only the first match. A final optional `OMG NO WAY` arm SHALL run when no case matches. The entire switch SHALL end in `plz`.

#### Scenario: First match

- **WHEN** a subject equals the first two case values
- **THEN** only the first case body executes

#### Scenario: No match

- **WHEN** no arm matches
- **THEN** the default executes if present, otherwise execution resumes after `plz`

### Requirement: Functions and return

`CALL ME name (params)` SHALL introduce a callable top-level function supporting positional arguments, recursion and `HERE'S UR expr! owo` for immediate return. Calls SHALL evaluate arguments left to right. Rebinding a parameter SHALL affect only the callee's binding.

#### Scenario: Caller observes element writes

- **WHEN** a function writes `items[0] itz 7! owo` and then `items itz [0]! owo`
- **THEN** the caller's original array retains the element `7`

#### Scenario: Recursive factorial

- **WHEN** factorial returns 1 for inputs below 2 and otherwise returns its argument times factorial of its predecessor
- **THEN** calling factorial with 5 yields 120

### Requirement: Console input and output

`GIMME name! owo` SHALL bind one line of input as text with its line ending removed. End of input SHALL raise a runtime error. `int(expr)` SHALL convert a signed decimal integer string to an integer or report a conversion error. `scream out loud expr! owo` SHALL print the value followed by a newline.

#### Scenario: Preserve input text

- **WHEN** input `005` is read and printed directly
- **THEN** stdout contains `005` followed by a newline

#### Scenario: Factorial from standard input

- **WHEN** input `5` is read, converted with `int`, passed to factorial and printed
- **THEN** stdout contains `120` followed by a newline
