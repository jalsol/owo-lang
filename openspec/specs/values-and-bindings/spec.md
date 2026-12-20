# values-and-bindings Specification

## Purpose

Defines the values an OwO program can manipulate and how names refer to those values.

## Requirements

### Requirement: Dynamic bindings

`name itz expr! owo` SHALL evaluate the expression and bind its value, including when the name is new or changes type. `I haz a name! owo` SHALL reserve an uninitialized name. An executed read of an unbound or uninitialized name SHALL raise a runtime error.

#### Scenario: Change type

- **WHEN** `score` is assigned `0` and then `"high"`
- **THEN** reading `score` yields the string `high`

#### Scenario: Delayed initialization

- **WHEN** execution reads a bare declaration before assignment or input
- **THEN** execution fails at the read

### Requirement: Name resolution

Top-level code and each function invocation SHALL have distinct scopes. Assignments, parameters, loop targets and declarations within a function SHALL designate function-local names throughout its body unless opted into the top-level scope with `MR WORLDWIDE name! owo`. Other names SHALL resolve in the top-level scope. Branches and loops SHALL use their enclosing scope.

#### Scenario: Branch assignment escapes

- **WHEN** an executed branch assigns `answer` and the next statement reads it
- **THEN** the assigned value is visible

#### Scenario: Uninitialized local shadows outer name

- **WHEN** a function reads `x` before its own later assignment and a global `x` exists
- **THEN** the read raises an uninitialized-local error

#### Scenario: Global opt-in mutates top-level binding

- **WHEN** a function executes `MR WORLDWIDE counter! owo` and assigns `counter itz counter pluz 1! owo`
- **THEN** the top-level `counter` reflects the updated value

#### Scenario: Global opt-in rejects local declaration conflict

- **WHEN** a function contains both `MR WORLDWIDE x! owo` and a parameter or `I haz a x! owo`
- **THEN** the build fails with a conflict error

### Requirement: Collections and aliasing

Arrays and objects SHALL be mutable. Assignment and argument passing SHALL share a collection. Array subscripts and object string keys SHALL support reading and writing. Array indices SHALL be zero-based with negative indices counting from the end.

#### Scenario: Nested aliases

- **WHEN** `a` contains `[{name: "Alice"}]`, `b itz a! owo` executes and `b[0]["name"]` is assigned `"Bo"`
- **THEN** `a[0]["name"]` yields `Bo`

#### Scenario: Invalid lookup

- **WHEN** a program reads a missing key or an out-of-range array index
- **THEN** execution fails at the lookup

### Requirement: Literals and operators

Expressions SHALL support integers, decimals, double-quoted strings, `riu`, `phake`, arrays, objects, parentheses, `pluz`, `minuz`, `muwipwy`, `dividid`, `less than` and `literally same fr fr`. Multiplication and division SHALL bind above addition and subtraction, arithmetic above comparisons. Arithmetic operators of equal precedence SHALL associate leftward.

#### Scenario: Numeric operations

- **WHEN** a program evaluates `(8 minuz 2 pluz 3 muwipwy 2) dividid 4`
- **THEN** the result is the floating-point value 3.0

#### Scenario: Text operations

- **WHEN** `"ha" muwipwy 2 pluz "!"` is evaluated
- **THEN** the result is `haha!`

#### Scenario: Boolean comparison

- **WHEN** a program evaluates `2 less than 3` and `2 literally same fr fr 3`
- **THEN** the results are `riu` and `phake` respectively

#### Scenario: Invalid arithmetic

- **WHEN** a divisor is zero or the operands do not support the operator
- **THEN** execution reports an OwO runtime error
