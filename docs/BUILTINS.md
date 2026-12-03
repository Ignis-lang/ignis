# Builtins and Compiler Directives

This document describes the builtin functions and compiler directives available in Ignis.

## Builtin Syntax

There are two categories of builtins:

**Directive builtins** use the `@` prefix:

```
@name(arg1, arg2, ...)
@name<Type>()
```

**Function builtins** are called like regular functions but are resolved by the compiler:

```
name(arg)
name<Type>()
```

Both categories are expressions -- they have a type and return a value (or diverge with `Never`).

By contrast, user-defined compile-time directives are declaration attributes,
not builtin expressions. They are declared with `@directive(...)`, use
`std::compile`, and execute under a default-deny sandbox.

Use the documented directive forms (`@read`, `@write`, `@dropInPlace`, `@dropGlue`, etc.); names emitted by the C backend are not Ignis source-level APIs.

### Argument Types

Builtin arguments come in two forms:

- **Expression arguments**: any valid Ignis expression, passed inside `(...)`
- **Type arguments**: types passed via generic syntax `<T>`

```ignis
@sizeOf<i32>()                 // type argument
@panic("something went wrong") // expression argument
maxOf<i32>()                   // function builtin with type argument
```

---

## Directive Builtins (`@` prefix)

### `@compileError(message)`

Emits a compile-time error with the given message. The program will not compile if the compiler reaches this expression.

| | |
|---|---|
| **Arguments** | 1 string literal |
| **Returns** | `Never` |

```ignis
function main(): void {
    @compileError("this should not compile");
}
```

Use inside a `@configFlag` or `@if` false branch to reject unsupported configurations:

```ignis
@configFlag(!@platform("linux"))
function linuxOnly(): void {
    @compileError("This module only supports Linux");
}
```

> **Note**: `@compileError` emits its diagnostic during type checking, which runs on all reachable AST nodes. Items excluded by `@configFlag` or `@if` are stripped at parse time and never reach the analyzer, so the error only fires when the item is actually included.

---

### `@sizeOf<T>()`

Returns the size in bytes of a type as laid out by the code generation backend.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | none |
| **Returns** | `u64` |

```ignis
function main(): i32 {
    let s: u64 = @sizeOf<i32>();
    return s as i32; // 4
}
```

Emits C `sizeof(T)`.

---

### `@alignOf<T>()`

Returns the alignment in bytes required by a type.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | none |
| **Returns** | `u64` |

```ignis
function main(): i32 {
    let a: u64 = @alignOf<i32>();
    return a as i32; // 4
}
```

Emits C `_Alignof(T)`.

---

### `@typeName<T>()`

Returns a human-readable string representation of a type name. Resolved at compile time -- the result is a string literal in the generated code.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | none |
| **Returns** | `str`, or `static str` where that type is expected |

```ignis
function main(): void {
    let name: str = @typeName<i32>(); // "i32"
    return;
}
```

Inside a method, `@typeName<Self>()` (like `@sizeOf<Self>()` and `@alignOf<Self>()`) names the
type the method belongs to: the record or enum, the extended type in an `extension` block, and, in
a trait default, each implementer the default is copied onto (`"Point"`, `"Color"`, `"i64"`). A
type parameter names the concrete type of each instantiation: `@typeName<T>()` inside
`function nameOf<T>()` is `"i32"` for `nameOf<i32>()` and `"str"` for `nameOf<str>()`, and `Self`
in a generic record instantiated as `Box<i32>` prints the same text as `@typeName<Box<i32>>()`.

---

### `@bitCast<T>(value)`

Reinterprets the bit pattern of a value as another type. Source and target types must have the same byte size.

| | |
|---|---|
| **Type arguments** | 1 type (target) |
| **Arguments** | 1 expression (value to reinterpret) |
| **Returns** | `T` |

```ignis
function floatBits(f: f32): u32 {
    return @bitCast<u32>(f);
}
```

The compiler validates at compile time that `@sizeOf<Source>() == @sizeOf<Target>()`. At runtime, this emits a `memcpy` with a `_Static_assert` for size equality.

---

### `@pointerCast<T>(ptr)`

Converts between pointer types. Both the argument and the type argument must be pointer types.

| | |
|---|---|
| **Type arguments** | 1 pointer type (target) |
| **Arguments** | 1 expression (pointer to cast) |
| **Returns** | `T` |

```ignis
function toBytePtr(ptr: *i32): *u8 {
    return @pointerCast<*u8>(ptr);
}
```

---

### `@integerFromPointer(ptr)`

Converts a pointer to its integer address representation.

| | |
|---|---|
| **Arguments** | 1 expression (pointer) |
| **Returns** | `u64` |

```ignis
function getAddress(ptr: *i32): u64 {
    return @integerFromPointer(ptr);
}
```

---

### `@pointerFromInteger<T>(value)`

Converts an integer address to a pointer. The type argument must be a pointer type.

| | |
|---|---|
| **Type arguments** | 1 pointer type |
| **Arguments** | 1 expression (integer) |
| **Returns** | `T` |

```ignis
function fromAddress(addr: u64): *i32 {
    return @pointerFromInteger<*i32>(addr);
}
```

---

### `@read<T>(ptr)`

Reads a value of type `T` through a pointer.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 1 expression (`*mut T` or `*T`) |
| **Returns** | `T` |

```ignis
function load(ptr: *mut i32): i32 {
    return @read<i32>(ptr);
}
```

The pointer argument must be a `*mut T` or a `*T`; any other argument type is an error (A0018). Passing `null` is a compile-time error when statically known.

---

### `@write<T>(ptr, value)`

Writes a value of type `T` to a mutable pointer.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 2 expressions (`*mut T`, `T`) |
| **Returns** | `void` |

```ignis
function store(ptr: *mut i32, value: i32): void {
    @write<i32>(ptr, value);
}
```

The first argument must be exactly `*mut T` and the second a `T`; any other argument type is an error (A0018). Passing `null` is a compile-time error when statically known.

---

### `@readVolatile<T>(ptr)`

Reads a value of type `T` through a pointer with a volatile access.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 1 expression (`*mut T` or `*T`) |
| **Returns** | `T` |

```ignis
function readStatus(address: *mut u32): u32 {
    return @readVolatile<u32>(address);
}
```

Same rules as `@read`. The load is emitted as C `*(T volatile*)(ptr)`, with the qualifier after the element type so it applies to the accessed object for every `T`: for a pointer element it is `*(struct S* volatile*)(ptr)`, a volatile load of the pointer itself. The C compiler never elides it, merges it with another access, or reorders it across other volatile accesses. Use it for memory-mapped device registers and memory shared with code the compiler cannot see.

---

### `@writeVolatile<T>(ptr, value)`

Writes a value of type `T` to a mutable pointer with a volatile access.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 2 expressions (`*mut T`, `T`) |
| **Returns** | `void` |

```ignis
function writeControl(address: *mut u32, value: u32): void {
    @writeVolatile<u32>(address, value);
}
```

Same rules as `@write`. The store is emitted as C `*(T volatile*)(ptr) = value`, with the same guarantees as `@readVolatile`.

---

### Atomic primitives

`@atomicLoad`, `@atomicStore`, `@atomicRmw`, `@atomicCompareExchange` and `@fence` are the compiler's atomic operations. They are low-level primitives meant for the standard library, which builds its public atomic types on them; ordinary code should use those types.

| Builtin | Arguments | Returns |
|---|---|---|
| `@atomicLoad<T>(ptr, ordering)` | `*T`, ordering | `T` |
| `@atomicStore<T>(ptr, value, ordering)` | `*mut T`, `T`, ordering | `void` |
| `@atomicRmw<T>(ptr, operation, value, ordering)` | `*mut T`, operation, `T`, ordering | `T`, the previous value |
| `@atomicCompareExchange<T>(ptr, expected, desired, success, failure)` | `*mut T`, `T`, `T`, ordering, ordering | `T`, the value observed |
| `@fence(ordering)` | ordering | `void` |

```ignis
function increment(counter: *mut u64): u64 {
    return @atomicRmw<u64>(counter, :add, 1, :relaxed);
}

function tryLock(flag: *mut boolean): boolean {
    return !@atomicCompareExchange<boolean>(flag, false, true, :acquire, :relaxed);
}
```

**Types.** `T` is an integer primitive (`i8` to `i64`, `u8` to `u64`), `boolean`, or a raw pointer type. Any other `T` is an error (A0251). Inside a generic function, a `T` that is a type parameter is checked again for each type it is instantiated with.

**Orderings.** An ordering is one of the atom literals `:relaxed`, `:acquire`, `:release`, `:acqRel` and `:seqCst`, written at the call. A variable or any other expression is an error (A0248), and so is an atom that names no ordering (A0249). Each operation accepts:

| Operation | Allowed orderings |
|---|---|
| `@atomicLoad` | `:relaxed`, `:acquire`, `:seqCst` |
| `@atomicStore` | `:relaxed`, `:release`, `:seqCst` |
| `@atomicRmw` | any |
| `@atomicCompareExchange` success | any |
| `@atomicCompareExchange` failure | `:relaxed`, `:acquire`, `:seqCst` |
| `@fence` | any |

Any other ordering is an error (A0250).

**Read-modify-write.** The `@atomicRmw` operation is an atom literal: `:swap`, `:add`, `:sub`, `:and`, `:or` or `:xor`. Every one returns the value the memory held before the operation. `:swap` works on every supported `T`; the others need an integer `T` (A0251). An atom that names no operation is A0249, and a non-literal operation is A0248. Integer arithmetic wraps.

**Compare-exchange.** `@atomicCompareExchange` is strong: it does not fail spuriously. It writes `desired` when the memory holds `expected` and returns the value it observed, so the exchange happened exactly when the result equals `expected`.

**Code generation.** The C backend emits GCC builtins with `__ATOMIC_*` ordering constants: `__atomic_load_n`, `__atomic_store_n`, `__atomic_exchange_n` for `:swap`, `__atomic_fetch_add`/`sub`/`and`/`or`/`xor`, `__atomic_compare_exchange_n` with `weak` set to 0 and the observed value read back through a temporary, and `__atomic_thread_fence`. QBE IL has no atomic instructions, so the QBE backend calls GCC's libatomic instead: the sized entry points `__atomic_load_N`, `__atomic_store_N`, `__atomic_exchange_N`, `__atomic_fetch_add_N`/`sub`/`and`/`or`/`xor`, `__atomic_compare_exchange_N` (strong, with `expected` passed through a stack slot and read back as the observed value) and `atomic_thread_fence`, where `N` is the byte size of `T`. A QBE link adds `-latomic` after `-Wl,--as-needed`, so only a program that uses an atomic depends on the library.

---

### `@zeroed<T>()`

A value of type `T` whose every byte is zero.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | none |
| **Returns** | `T` |

```ignis
record Point {
    public x: i32;
    public y: i32;
}

function origin(): Point {
    return @zeroed<Point>();
}

record Tables {
    static mut STACK: u8[16384] = @zeroed<u8[16384]>();
}
```

`T` must have a zero value, otherwise the call is `A0239`. Integers, floats, `boolean`, `char` and raw pointers do (zero, `0.0`, `false`, the null character and `null`), and so do fixed arrays, records and payload-free enums built from them: the first variant of an enum is tag 0. A string, a reference, a function value, a slice, a range, a tuple, a type parameter, a value that implements `Drop` and an enum with a payload do not. The message names the field or element that has no zero.

Anywhere an expression is allowed it is built where it is written: a scalar is its zero constant, and an array or record is a fresh local whose bytes are set to zero with `__builtin_memset`, so a freestanding unit needs no libc call to declare. In the initializer of a `const` or a `static` it is part of the constant that seeds the global: a global that is all zero is declared without an initializer and lands in `.bss`, and a zero nested in a larger initializer is written `{0}`.

---

### `@splat<T[N]>(value)`

An array of `N` elements that all equal `value`.

| | |
|---|---|
| **Type arguments** | 1 fixed array type, `T[N]` |
| **Arguments** | 1 expression (`T`) |
| **Returns** | `T[N]` |

```ignis
record Tables {
    static mut MARKS: u8[8] = @splat<u8[8]>(0xAA);
}

function filled(value: u32): u32[16] {
    return @splat<u32[16]>(value);
}
```

The type argument has to be a fixed array type (`A0241`). `value` is checked against the element type, so a literal adapts to it, and the element type has to be Copy because the value is copied into every element (`A0242`). `value` is evaluated once.

In a function body the array is a fresh local that is filled with `__builtin_memset` when the element is one byte (`u8`, `i8`, `boolean`) or `value` is a constant zero, and with a counted loop otherwise.

In the initializer of a `const` or a `static` the value has to be a constant. A zero value is the same constant as `@zeroed<T[N]>()`, however large `N` is. Any other value is written out once per element, so the array holds at most 65536 elements, the limit of array ranges, and a larger one is `A0240`.

---

### `@sliceFromParts<T>(data, len)`

Builds a non-owning `T[]` slice from a data pointer and an element count.

| | |
|---|---|
| **Type arguments** | 1 element type |
| **Arguments** | 2 expressions (data pointer, length) |
| **Returns** | `T[]` |

This low-level operation does not allocate or copy elements. The caller must ensure the
pointer covers the stated number of elements and that the backing storage remains valid
for every use of the slice; construction alone does not prove either condition.

`data` is a raw pointer or a reference. Its pointee need not be `T`: the storage it points
to is read as `T` elements (`@sliceFromParts<u64>(&pair, 2)` reads a two-field record of
`u64` as two words), so the caller also answers for that layout.

---

### `@dropInPlace<T>(ptr)`

Runs drop glue for `T` at the given address.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 1 expression (`*mut T` or `&mut T`) |
| **Returns** | `void` |

```ignis
function dropValue(ptr: *mut i32): void {
    @dropInPlace<i32>(ptr);
}
```

Any other argument type is an error (A0018).

If `T` does not need drop, this is a no-op.

---

### `@dropGlue<T>()`

Returns a monomorphized drop callback for `T`.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | none |
| **Returns** | `(*mut u8) -> void` |

```ignis
extern Runtime {
    function alloc(size: u64, align: u64, dropFn: (*mut u8) -> void): *mut void;
}

function allocBoxed<T>(size: u64, align: u64): *mut void {
    return Runtime::alloc(size, align, @dropGlue<T>());
}
```

This is used by containers and runtimes that need to drop unknown generic payloads through a uniform callback ABI.

---

### `@eq<T>(left, right)`

Compares two references to values of type `T` using the canonical equality path.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 2 expressions (`&T`, `&T`) |
| **Returns** | `boolean` |

```ignis
import Eq from "std::hash";

@implements(Eq)
record UserId {
    public value: i32;

    equals(&self, other: &UserId): boolean {
        return self.value == other.value;
    }
}

function same(left: &UserId, right: &UserId): boolean {
    return @eq<UserId>(left, right);
}
```

Supported categories today:

- integer primitives
- `boolean`
- `char`
- `str`
- records and enums implementing canonical `std::hash::Eq`

Unsupported equality must be rejected during analysis before code generation.

Each argument must be a `&T` or a `&mut T`; any other argument type is an error (A0018).

---

### `@hash<T>(value, hasher)`

Feeds `value` into a hasher using the concrete hash path for `T`.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 2 expressions (`&T`, a hasher value) |
| **Returns** | `void` |

```ignis
import Hasher from "std::hash";

let mut hasher: Hasher = Hasher::new();

@hash<Key>(&key, (&mut hasher) as &mut Hasher);
```

The first argument is checked expecting `&T`; the hasher argument is checked on its own.
For primitive `T` the call emits the matching `std::hash::Hasher` write method
(`writeStr`, `writeU64`, `writeByte`, and so on); for a record or enum it emits a call to
that type's `hash` method — the `std::hash::Hash` trait implementation
(`ignis/codegen/mod.ign`, `Lir::Instr::BuiltinHash`). `std::collections` uses it to force
concrete hash dispatch after monomorphization.

---

### `@debugString<T>(value)`

Formats the value a reference points at as a `String`, with compiler-generated text and no trait bound on `T`.

| | |
|---|---|
| **Type arguments** | 1 type |
| **Arguments** | 1 expression (`&T`) |
| **Returns** | `String` (the one declared by `std::string`) |

```ignis
let point: Point = Point { x: 1, y: 2 };
let text: String = @debugString<Point>(&point);   // Point { x: 1, y: 2 }
```

| `T` | Text |
|---|---|
| integers | as written, `-42` |
| floats | the shortest digits that read back the same value, with `.0` when it is whole: `2.5`, `3.0` |
| `boolean` | `true`, `false` |
| `char` | `'c'`, with `\'`, `\\`, `\n`, `\r`, `\t` escaped |
| `str`, `String` | quoted, with `\"`, `\\`, `\n`, `\r`, `\t` escaped |
| enum | `VARIANT`, or `VARIANT(payload, ...)` with each payload formatted the same way: `ERROR(INVALID_CHARACTER(0))`, `NONE` |
| record | `Name { field: value, ... }`, `Name {}` without fields; an instance of a generic record is named as written (`Pair`) |
| `&T`, `&mut T` | formatted through, as the value it points at |
| raw pointer | hexadecimal, `0x0` for null |
| anything else (functions, closures, arrays, slices, tuples, ranges) | its type name between angle brackets |

The argument must be a reference to exactly `T` (`A0045` otherwise), and the build must include
`std::string` (`A0116` otherwise). Hosted builds only: a freestanding build reports the
instruction as unsupported. The call lowers to `String::create` over the text, which the C
backend writes into a per-thread buffer through one helper per type
(`ignis/codegen/mod.ign`, `Lir::Instr::DebugText`). The QBE backend writes the same text through the
same per-type helpers, emitted as IL with a per-thread buffer (`ignis/codegen/qbe/mod.ign`).
Each thread's buffer is freed when that thread ends (the main thread's at process exit), on both
backends, and a failed allocation for it panics as `panic at <file>:<line>:<column>: out of memory`,
naming the function that asked for the text.

---

### `@panic(message)`

Prints a message and its location to stderr and terminates the program with exit code 101.

| | |
|---|---|
| **Arguments** | 1 expression of type `str` or `String` |
| **Returns** | `Never` |

```ignis
function divide(a: i32, b: i32): i32 {
    if (b == 0) {
        @panic("division by zero");
    }
    return a / b;
}
```

The return type is `Never`, so the compiler knows execution does not continue past a `@panic` call.

The message is any expression of type `str` or `String` (`A0116` for another type), not only a
literal. Every panic prints one line:

```
panic at <file>:<line>:<column>: <message>
```

The file is named relative to the project root, `std/...` relative to the std root, or by its bare
file name when it is outside both; the line and the column (in characters) count from 1. A panic
takes the location of its own `@panic`, the match that does not cover its value, or the use of a
dropped value, unless it sits in a `@trackCaller` function (see `docs/web/language/attributes.md`),
where a `@panic` reports the location of the call to that function.

Emits `fprintf(stderr, "panic at %s: %s\n", location, message); exit(101);` in the C backend.
A freestanding build (`std = false`) calls the program's `@panicHandler`
function with the message, file and line instead (see `docs/PROJECT.md`), and ignores
`@trackCaller`. The QBE backend prints the same line over `dprintf(2, ...)`, takes the same hidden
caller parameter and accepts a computed `str` or `String` message.

Known limits of the debug text and the location:

- `@debugString` prints floats with `%g` digits that read back the same value, so `NaN` and infinities
  appear as `nan`, `inf` and `-inf`, and large or tiny values in exponent form (`1e+20`), with no
  `.0` added.
- `@trackCaller` is refused on `@test`, `@externName` and runtime-handler functions, which are
  reached by their declared signature.

---

### `@trap()`

Emits a hardware trap instruction directly. This is the low-level version of `@panic` with no message.

| | |
|---|---|
| **Arguments** | none |
| **Returns** | `Never` |

```ignis
function mustNotReach(): void {
    @trap();
}
```

Generates `__builtin_trap()` in the C backend, which produces an illegal instruction on most architectures (e.g., `ud2` on x86). The operating system terminates the process with a signal (typically SIGILL or SIGTRAP).

---

### `@unreachable()`

Asserts to the compiler that a point in the program is unreachable. If execution reaches this point, behavior is **undefined**.

| | |
|---|---|
| **Arguments** | none |
| **Returns** | `Never` |

```ignis
function getSign(x: i32): i32 {
    if (x > 0) { return 1; }
    if (x < 0) { return -1; }
    if (x == 0) { return 0; }
    @unreachable();
}
```

Unlike `@trap()`, which forces a predictable crash, `@unreachable()` generates no safety instruction. The optimizer may assume this point is never reached and eliminate code paths accordingly.

Use `@trap()` when you want a safe, debuggable crash. Use `@unreachable()` only when you can prove the point is unreachable.

---

### Reflection: `@fields`, `@field`, `@fieldType`, `@attribute`

Valid only inside `comptime for (field of @fields<Self>()) { ... }` in a method whose `Self` is a
record; the loop is unrolled before name resolution, one copy per field (see `docs/TRAITS.md`,
"Field Reflection").

- `@fields<Self>()`: the loop's iterable. Over a type parameter, an enum or another type it is
  `A0293`; anywhere else `A0295`.
- `@field(value, field)`: becomes `value.<name>`, a place usable like the field. In a record
  initializer, `@field(field)` names the field of a `comptime for` entry:
  `Self { comptime for (field of @fields<Self>()) @field(field): value }`.
- `@fieldType(field)`: the field's written type, in any type position.
- `@attribute<A>(field)` / `@attribute<A>(Self)`: `Option<A>` holding the constant values of the
  declarable attribute `A` written on the field or the record, `NONE` when absent. `A` must be a
  record marked `@attribute(...)` (`A0282`). `@attribute<A>(Self)` reads the attribute on the
  record or enum `Self` is, and `A` must be declared for that kind (`@attribute(record)` or
  `@attribute(enum)`); any other attribute is reported (`A0297`) instead of always yielding `NONE`.

```ignis
comptime for (field of @fields<Self>()) {
  let value: @fieldType(field) = @field(self, field);

  if (let Option::SOME(column) = @attribute<Column>(field)) {
    text.pushStr(column.name);
  }
}
```

## Comparison: `@panic` vs `@trap` vs `@unreachable`

| Builtin | Emits code | Predictable crash | UB if reached | Use case |
|---------|:---:|:---:|:---:|---------|
| `@panic(message)` | Yes (fprintf+exit) | Yes | No | Logic errors, failed assertions |
| `@trap()` | Yes (trap) | Yes | No | Low-level assertions, impossible states |
| `@unreachable()` | No | No | **Yes** | Optimization hints with formal proof |

---

## Function Builtins (no `@` prefix)

These are called like regular functions but resolved by the compiler.

### `maxOf<T>()`

Returns the maximum representable value for a numeric type.

| | |
|---|---|
| **Type arguments** | 1 numeric type |
| **Arguments** | none |
| **Returns** | `T` |

```ignis
function main(): i32 {
    let max: i32 = maxOf<i32>(); // 2147483647
    return max;
}
```

Supported types: all integer types (`i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64`) and floating-point types (`f32`, `f64`).

---

### `minOf<T>()`

Returns the minimum representable value for a numeric type.

| | |
|---|---|
| **Type arguments** | 1 numeric type |
| **Arguments** | none |
| **Returns** | `T` |

```ignis
function main(): i32 {
    let min: i32 = minOf<i32>(); // -2147483648
    return min;
}
```

For unsigned types, `minOf` returns `0`.

### `typeOf` — reserved but unsupported

`typeOf` is a builtin name the language reserves, but the current self-hosted analyzer
does not type it: a use of `@typeOf` is rejected as an unsupported construct, and the bare
`typeOf(...)` form is not accepted either (`ignis/analyzer/typecheck_tests.ign`,
`typecheckKnownButUntypedBuiltinNamesItself`). There is no way today to obtain a type
identifier as a value, and no form that puts a type where a type is expected.

---

## Summary

### Directive Builtins

| Builtin | Arguments | Return type | Emits runtime code |
|---------|-----------|:---:|:---:|
| `@compileError("msg")` | 1 string literal | `Never` | No (compile error) |
| `@sizeOf<T>()` | 1 type arg | `u64` | Yes (`sizeof`) |
| `@alignOf<T>()` | 1 type arg | `u64` | Yes (`_Alignof`) |
| `@typeName<T>()` | 1 type arg | `str` / `static str` | No (resolved to literal) |
| `@bitCast<T>(expr)` | 1 type arg + 1 expr | `T` | Yes (`memcpy`) |
| `@pointerCast<T>(ptr)` | 1 type arg + 1 expr | `T` | Yes (C cast) |
| `@integerFromPointer(ptr)` | 1 pointer expr | `u64` | Yes (C cast) |
| `@pointerFromInteger<T>(int)` | 1 type arg + 1 expr | `T` | Yes (C cast) |
| `@read<T>(ptr)` | 1 type arg + 1 expr | `T` | Yes (load through pointer) |
| `@write<T>(ptr, value)` | 1 type arg + 2 exprs | `void` | Yes (store through pointer) |
| `@readVolatile<T>(ptr)` | 1 type arg + 1 expr | `T` | Yes (volatile load through pointer) |
| `@writeVolatile<T>(ptr, value)` | 1 type arg + 2 exprs | `void` | Yes (volatile store through pointer) |
| `@atomicLoad<T>(ptr, ordering)` | 1 type arg + 2 exprs | `T` | Yes (`__atomic_load_n`) |
| `@atomicStore<T>(ptr, value, ordering)` | 1 type arg + 3 exprs | `void` | Yes (`__atomic_store_n`) |
| `@atomicRmw<T>(ptr, operation, value, ordering)` | 1 type arg + 4 exprs | `T` | Yes (`__atomic_exchange_n`, `__atomic_fetch_*`) |
| `@atomicCompareExchange<T>(ptr, expected, desired, success, failure)` | 1 type arg + 5 exprs | `T` | Yes (`__atomic_compare_exchange_n`) |
| `@fence(ordering)` | 1 expr | `void` | Yes (`__atomic_thread_fence`) |
| `@zeroed<T>()` | 1 type arg | `T` | Yes (`__builtin_memset`, or `{0}` in a static) |
| `@splat<T[N]>(value)` | 1 array type arg + 1 expr | `T[N]` | Yes (`__builtin_memset` or a fill loop, or a constant in a static) |
| `@sliceFromParts<T>(data, len)` | 1 type arg + 2 exprs | `T[]` | Yes (slice construction) |
| `@dropInPlace<T>(ptr)` | 1 type arg + 1 expr | `void` | Yes (drop glue call) |
| `@dropGlue<T>()` | 1 type arg | `(*mut u8) -> void` | Yes (function pointer constant) |
| `@eq<T>(left, right)` | 1 type arg + 2 refs | `boolean` | Yes |
| `@hash<T>(value, hasher)` | 1 type arg + 2 exprs | `void` | Yes (hasher write method or `hash` call) |
| `@debugString<T>(value)` | 1 type arg + 1 ref | `String` | Yes (per-type text helper + `String::create`) |
| `@panic(message)` | 1 `str` or `String` | `Never` | Yes (fprintf + exit) |
| `@trap()` | none | `Never` | Yes (`__builtin_trap`) |
| `@unreachable()` | none | `Never` | No (`__builtin_unreachable`) |
| `@fields<Self>()` | 1 type arg, `comptime for` iterable only | — | No (unrolled) |
| `@field(value, field)` | 1 expr + descriptor | field type | No (field access) |
| `@fieldType(field)` | descriptor, type position | — | No (written type) |
| `@attribute<A>(field)` / `@attribute<A>(Self)` | 1 type arg + descriptor or `Self` | `Option<A>` | Yes (constant value) |

### Function Builtins

| Builtin | Arguments | Return type | Emits runtime code |
|---------|-----------|:---:|:---:|
| `maxOf<T>()` | 1 type arg | `T` | Yes (C constant) |
| `minOf<T>()` | 1 type arg | `T` | Yes (C constant) |

`typeOf` is reserved but unsupported; see its section above. `sizeOf`, `alignOf`,
`maxOf` and `minOf` are also accepted written without the `@` prefix in callee position.

## Compile-Time Directives

These are parser-level constructs that conditionally include or exclude declarations and statements. They are resolved at parse time based on the compilation context (target triple, features, build mode).

### `@configFlag(condition)`

Works in two contexts:

**Item attribute** — conditionally includes the next declaration. If the condition is false, the item is entirely skipped at parse time.

```ignis
@configFlag(@platform("linux"))
extern __errno {
  @externName("__errno_location")
  function errno_location(): *mut i32;
}

@configFlag(@platform("macos"))
extern __errno {
  @externName("__error")
  function errno_location(): *mut i32;
}
```

Valid on: any top-level declaration, namespace item, or block statement.

**Expression** — evaluates to a `boolean` literal (`true` or `false`) at parse time. Useful for conditional logic inside function bodies.

```ignis
function getPlatformName(): str {
    if (@configFlag(@platform("linux"))) {
        return "Linux";
    }
    if (@configFlag(@platform("macos"))) {
        return "macOS";
    }
    return "unknown";
}
```

Since the result is a literal boolean, untaken branches become `if (false) { ... }` in the generated code.

### `@if(condition) { ... } @else { ... }`

Conditionally includes one of two blocks of declarations/statements.

```ignis
@if(@platform("linux") && @arch("x86_64")) {
  function getPageSize(): u64 { return 4096; }
} @else {
  function getPageSize(): u64 { return 16384; }
}
```

The `@else` branch is optional. Without it, the block is simply omitted when the condition is false.

### `@ifelse(condition) { ... } @else { ... }`

Same as `@if`, but the `@else` branch is **mandatory**. Compile error if omitted.

### Condition Predicates

| Predicate | Example | Matches |
|-----------|---------|----------|
| `@platform("name")` | `@platform("linux")` | Target OS |
| `@arch("name")` | `@arch("x86_64")` | Target architecture |
| `@abi("name")` | `@abi("gnu")` | Target ABI/environment |
| `@target("triple")` | `@target("x86_64-unknown-linux-gnu")` | Exact target triple match |
| `@feature("name")` | `@feature("simd")` | Enabled feature flag |
| `@debug()` | `@debug()` | True in debug builds |
| `@release()` | `@release()` | True in release builds |

### Boolean Combinators

Conditions support `&&`, `||`, `!`, and parentheses:

```ignis
@configFlag(@platform("linux") && @arch("x86_64"))
function optimized(): void { }

@if(!@platform("windows") || @feature("force_posix")) {
  function usePosixApi(): void { }
}
```

### Feature Validation

If `known_features` is declared in `ignis.toml`, using an undeclared feature name in `@feature("...")` is a compile error. Without `known_features`, any name is accepted.

```toml
[build]
known_features = ["simd", "logging"]
default_features = ["logging"]
```

Features are enabled via CLI: `ignis build --feature simd` or `--features simd,logging`.

### Target Triple Priority

The target triple used by predicates follows: **CLI** (`--target-triple`) > **ignis.toml** (`target_triple`) > **host** (auto-detected).

---

## Diagnostics

| Code | Message | Severity |
|------|---------|----------|
| A0110 | Unknown builtin '@name' | Error |
| A0111 | *(user-provided message from @compileError)* | Error |
| A0112 | @name expects N argument(s), got M | Error |
| A0113 | @name expects a string literal argument | Error |
| A0070 | Wrong number of type arguments for '@name': expected N, got M | Error |
| A0248 | The ordering (or operation) of an atomic builtin must be an atom literal | Error |
| A0249 | Unknown memory ordering, or unknown `@atomicRmw` operation | Error |
| A0250 | The ordering is not allowed for this atomic operation | Error |
| A0251 | The atomic builtin does not support this type | Error |
