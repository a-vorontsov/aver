# The Aver language

Aver is a small, statically typed, imperative language with structs and
single-parameter generics. Programs are compiled by `averc` to a text
bytecode that runs on the `aver` virtual machine (built with RPython, with a
tracing JIT).

This document describes the language as implemented. Limitations that are
likely to surprise you are called out in **Note** paragraphs, and collected
in [Not supported](#not-supported) at the end.

```
struct Point { x : int; y : int; }

func manhattan(p Point) int {
    return abs(p.x) + abs(p.y);
}

func abs(n int) int {
    if (n < 0) { return -n; }
    return n;
}

func main() void {
    let p = Point{ x = 3; y = -4; };
    println manhattan(p);   // 7
}
```

Contents:
[Program structure](#program-structure) ·
[Lexical rules](#lexical-rules) ·
[Types](#types) ·
[Variables](#variables) ·
[Expressions and operators](#expressions-and-operators) ·
[Statements](#statements) ·
[Functions](#functions) ·
[Structs](#structs) ·
[Arrays](#arrays) ·
[Null](#null) ·
[Generics](#generics) ·
[Input and output](#input-and-output) ·
[Runtime errors](#runtime-errors) ·
[Tools](#tools) ·
[Not supported](#not-supported)

## Program structure

A program is one `.av` file containing, in this order:

1. any number of struct definitions, then
2. any number of function definitions, one of which must be
   `func main() void` (no parameters, no type parameter, returns `void`).

Execution starts at `main`. Functions may call functions defined later in the
file, and may be recursive. Function and struct names must be unique.

**Note:** all structs must come before all functions; a struct after a
function is a syntax error.

## Lexical rules

- **Comments** run from `//` to the end of the line. There are no block
  comments.
- **Identifiers** for variables, functions, parameters and fields start with
  a lower-case letter or `_`, followed by letters, digits and `_`.
- **Struct names** start with an upper-case letter followed by at least one
  more letter or `_` (no digits): `Point`, `Tree_node`.
- **A single upper-case letter** (`T`, `K`, ...) is always the generic type
  parameter, never a name. See [Generics](#generics).
- **Statements** end with `;`. Blocks are `{ ... }` and are required around
  the bodies of `if`, `else`, `while`, `for` and functions.
- **Whitespace** (spaces, tabs, newlines) separates tokens and is otherwise
  ignored.

Keywords: `bool`, `break`, `char`, `continue`, `else`, `false`, `float`,
`for`, `func`, `if`, `input`, `int`, `let`, `null`, `pass`, `print`,
`println`, `return`, `string`, `struct`, `true`, `void`, `while`.

## Types

| Type | Values | Default value |
|---|---|---|
| `int` | 64-bit signed integers; overflow wraps around | `0` |
| `float` | 64-bit IEEE 754 floating point | `0.0` |
| `bool` | `true`, `false` | `false` |
| `char` | a single byte | `'\0'` (NUL) |
| `string` | immutable byte strings | `""` |
| `T[]` | fixed-size arrays of `T`, e.g. `int[]`, `float[][]` | an empty array |
| `Name`, `Name~T~` | references to struct values | `null` |
| `void` | only as a function's return type | — |

The default value is what a variable declared without an initial value
holds (`let x int;`).

**Note:** there is no way to write a `char` value yet (no character
literals), and no conversions between types (for example, no int-to-float
or int-to-string).

## Variables

```
let count = 0;            // type inferred from the value: int
let ratio float = 0.5;    // type written explicitly
let name string;          // default value: ""
count = count + 1;        // assignment
```

- A declaration needs a type, an initial value, or both. When both are
  given they must agree.
- Variables are scoped to the block they are declared in. A variable can be
  used from its declaration to the end of its block, including in nested
  blocks.
- Sibling blocks may reuse a name, but a block may not redeclare a variable
  from an enclosing block (no shadowing).
- `let x = null;` is an error: the type of `null` cannot be inferred. Write
  the type: `let x Point = null;`.

## Expressions and operators

### Literals

| Kind | Examples | Notes |
|---|---|---|
| int | `0`, `42`, `-7` | must fit in OCaml's 63-bit integers (see note) |
| float | `0.5`, `3.0`, `-1.25` | digits on both sides of the `.`; no exponent form |
| bool | `true`, `false` | |
| string | `"hello"` | may span lines; no escape sequences |
| null | `null` | see [Null](#null) |
| array | `[1, 2, 3]`, `[]`, `int[10]`, `float[3][4]` | see [Arrays](#arrays) |
| struct | `Point{ x = 1; y = 2; }` | see [Structs](#structs) |
| input | `input` | reads an `int`; see [Input and output](#input-and-output) |

**Note:** integer literals larger than 4,611,686,018,427,387,903 (2^62 − 1)
fail to compile ("internal compiler error: int_of_string"), even though
`int` values themselves are 64-bit. Since there are no escape sequences, a
string can contain a tab or newline only by including the character itself.

### Operators

From lowest to highest precedence:

| Operators | Operand types | Result |
|---|---|---|
| `\|\|` | `bool` | `bool`, short-circuit |
| `&&` | `bool` | `bool`, short-circuit |
| `==` `!=` `<` `<=` `>` `>=` | see below | `bool` |
| `+` `-` | `int`, `float`; `+` also joins two `string`s | same as operands |
| `*` `/` `%` | `int`, `float` (`%` is `int` only) | same as operands |
| `-x` `!x` (prefix) | `-`: `int`, `float`; `!`: `bool` | same as operand |

- Binary operators are left-associative, and **comparison operators share
  one precedence level**, so `a == b < c` means `(a == b) < c`, which is a
  type error. Use parentheses.
- Both operands of a binary operator must have the same type; there are no
  implicit conversions (`1 + 2.0` is an error).
- `<`, `<=`, `>`, `>=` work on `int` and `float` only (not strings).
- `==` and `!=` work on two values of the same type, or a struct or array
  compared with `null`. Strings, numbers, bools and chars compare by value;
  **structs and arrays compare by identity** (whether they are the same
  object), not by contents.
- `int` division rounds towards negative infinity, and `%` takes the sign of
  the divisor: `-7 / 2` is `-4`, `-7 % 2` is `1`, `7 % -2` is `-1`.
  Dividing by zero is a runtime error.
- `&&` and `||` evaluate their right operand only when needed, so
  `p != null && p.x > 0` is safe.

### Function calls

`name(arg, ...)` calls a function; a generic function needs its type argument:
`name~int~(arg)`. A call to a `void` function cannot be used as a value.

**Note:** arguments are currently evaluated right to left.

## Statements

```
let x = 1;                 // declaration
x = x + 1;                 // assignment to a variable
p.x = 5;                   // ... to a struct field (chains allowed: a.b.c = 1)
grid[1][2] = 7;            // ... to an array element
print "no newline";        // output without a newline
println x;                 // output followed by a newline
f(x);                      // function call; any result is discarded
pass;                      // does nothing

if (x > 0) { ... }
if (x > 0) { ... } else { ... }
if (x > 0) { ... } else if (x < 0) { ... } else { ... }

while (x > 0) { ... }

for (let i = 0; i < 10; i = i + 1) { ... }

break;                     // leave the innermost loop
continue;                  // next iteration of the innermost loop
return x;                  // return a value from a non-void function
```

- Conditions of `if`, `while` and `for` must be `bool`.
- **`else if`** chains any number of conditions; the first one that holds
  runs its block, and the final `else` is optional. It means exactly the
  same as nesting `else { if ... }`.
- **`for (init; condition; update)`**: each part may be left out
  (`for (;;)` loops until a `break` or `return`). `init` may be a `let`, an
  assignment or a call; `update` may be an assignment or a call. A variable
  declared in `init` is scoped to the loop.
- **`continue`** in a `for` loop runs the update before the next test; in a
  `while` loop it goes straight to the condition.
- `break` and `continue` are only allowed inside loops.

**Note:** there is no bare `return;`: a `void` function ends by reaching the
end of its body, so wrap the rest of the body in an `if` to return early.

## Functions

```
func gcd(a int, b int) int {
    while (b != 0) {
        let t = b;
        b = a % b;
        a = t;
    }
    return a;
}
```

- Parameters are written `name type`, separated by commas. Parameters are
  local variables and may be reassigned.
- A `void` function cannot `return` a value.
- A non-void function must return a value on every path. The compiler
  checks this: a `return` at the end, or in every branch of an
  `if`/`else` (or `else if` chain ending in `else`), counts; a loop counts
  only if it has no condition
  (`for (;;)` or `while (true)`) and contains no `break` of its own.
- Every `return` value must match the declared return type (`null` is
  allowed for struct and array return types).
- Functions may be recursive; very deep recursion is a runtime error
  (stack overflow) rather than a crash.
- Each name defines one function: there is no overloading.

## Structs

```
struct Node { value : int; next : Node; }

func main() void {
    let a = Node{ value = 1; };          // next is null
    let b = Node{ value = 2; next = a; };
    b.next.value = 10;                   // changes a too
    println a.value;                     // 10
    println b;                           // {2,{10,null}}
}
```

- A struct has named, typed fields written `name : type;`. Fields can be of
  any type, including the struct itself.
- `Name{ field = value; ... }` creates a struct. Fields can be given in any
  order; **every field left out is `null`, whatever its type**, so an
  omitted `int` field is `null`, and using it in arithmetic is a runtime
  error.
- Structs are references: assigning a struct or passing it to a function
  shares the same object (no copy). Changes through one reference are
  visible through all of them.
- `==` compares identity.
- Field access is `variable.field`, and may be chained: `a.b.c`.

**Note:** a field chain must start at a variable. `f().x`, `a[0].x` and
`(expr).x` are syntax errors; assign to a variable first.

## Arrays

```
let primes = [2, 3, 5, 7];       // array literal
let flags = bool[100];           // 100 elements, all false
let grid = float[3][4];          // 3 rows of 4 floats, all 0.0
grid[1][2] = 2.5;
println primes[3];               // 7
```

- Arrays have a fixed size set when they are created. Indexing outside the
  array is a runtime error.
- `T[n]`, `T[m][n]`, ... create arrays filled with `T`'s default value. The
  sizes must be integer literals, and `T` must be a primitive type or the
  generic type `T`. In `T[m][n]` the outer array has `m` rows of `n`
  elements, and every row is a separate array.
- Array literals `[a, b, ...]` need elements of one type; `null` may be
  mixed with struct or array elements. `[]` is an empty array of any array
  type.
- Arrays are references, like structs: assignment and passing share the
  array, and `==` compares identity.
- Array types are written with the element type first: `int[]`,
  `string[][]`. Array parameters and struct fields work the same way:
  `func sum(values int[]) int`, `struct Board { cells : bool[]; }`.

**Note:** there is no way to get an array's length, and array types can only
be written for primitive element types: `Point[]` is not a valid type, so an
array of structs can only be created with a literal (`[p, q]`) and its type
inferred. Sizes in `T[n]` cannot be variables.

## Null

`null` is the absence of a struct or array.

- `null` can be stored, passed, returned and compared wherever a struct or
  array type is expected.
- It cannot be used where `int`, `float`, `bool`, `char` or `string` is
  expected: `let n int = null;` is a compile error.
- Reading a field of `null` or indexing a `null` array is a runtime error.
- Struct fields that were not initialised hold `null` (see
  [Structs](#structs)).

## Generics

A struct or function can take **one** type parameter, written `~T~` after
its name. Inside the definition, any single upper-case letter stands for
that parameter.

```
struct Box~T~ { value : T; }

func unbox~T~(b Box~T~) T {
    return b.value;
}

func main() void {
    let b = Box~int~{ value = 3; };
    let n int = unbox~int~(b);
    println n + 1;                       // 4
    let s = Box~string~{ value = "hi"; };
    println unbox~string~(s);            // hi
}
```

- Every use of a generic struct or function gives the type argument
  explicitly: `Box~int~{...}`, `unbox~int~(b)`, `Box~T~` (inside another
  generic definition). There is no type inference.
- Inside a generic body the type parameter is opaque: values of type `T`
  can be stored, passed, returned and compared with `==` and `!=`, but not
  used in arithmetic.
- A type parameter can only be used inside a generic struct or function.

**Note:** there is exactly one type parameter (no `Map~K,V~`), and because
every single capital letter means "the type parameter", `struct P { ... }`
or a variable named `X` are not possible.

## Input and output

- `print expr;` writes a value; `println expr;` writes it followed by a
  newline. Any non-void value can be printed:

  | Value | Printed as |
  |---|---|
  | `int` | `42`, `-7` |
  | `float` | the shortest form that reads back exactly: `0.5`, `2.0`, `1e-07`, `0.3333333333333333` |
  | `bool` | `true`, `false` |
  | `string`, `char` | the characters themselves |
  | `null` | `null` |
  | array | `[1,2,3]` (elements printed recursively) |
  | struct | `{1,hello,null}` (fields in declaration order) |

- `input` is an `int` expression that reads one line from standard input.
  Surrounding spaces are ignored; anything else that is not an integer, or
  reaching the end of input, is a runtime error. There is no way to read
  other types.

## Runtime errors

These stop the program with a message on standard error,
`Runtime error: <description>`, and exit status 3. Output printed before
the error is kept.

- division or modulo by zero
- array index out of bounds
- reading a field of `null`, or indexing a `null` array
- using `null` (for example an uninitialised struct field) in arithmetic or
  as a condition
- `input` that is not an integer, or no more input
- stack overflow from too-deep recursion

## Tools

```sh
averc program.av                    # writes program.avb
averc --output out.avb program.av   # chooses the output file
aver program.avb                    # runs it (JIT build)
aver-nojit program.avb              # runs it without the JIT
aver --jit off program.avb          # JIT build with the JIT disabled
```

`averc` prints compile errors as `file:line:column: message` and exits with
status 1. See the [README](../README.md) for building, tests, benchmarks and
JIT tuning (`--jit`).

## Not supported

Things you might expect that Aver does not have (yet):

- character literals, escape sequences in strings, and floats in exponent
  form
- conversions between types (int/float/string/char)
- string operations other than `+` and `==`/`!=` (no length, indexing,
  substrings or comparison)
- array length, arrays sized at run time, and array types for structs
  (`Point[]`)
- a bare `return;`, compound assignment (`+=`) and `++`/`--`
- field access on anything but a variable (`f().x`, `a[0].x`)
- bitwise operators
- more than one type parameter, and type inference for generics
- enums or unions, function values, closures, methods, and exceptions
- global variables and constants
- modules or imports (a program is a single file)
- input other than integers; no file I/O or command-line arguments
- maths functions such as `sqrt`
