# Ignis Language Reference (Current)

This document describes the syntax currently implemented by the compiler on `main`.
It focuses on language-level features with short, practical examples.

## 1. Program Structure

An Ignis file is a sequence of declarations.

```ignis
import Io from "std::io";

const VERSION: i32 = 1;

function main(): i32 {
    Io::println("Hello");
    return VERSION;
}
```

Top-level declarations include:

- `function`
- `const`
- `import`
- `export`
- `extern`
- `namespace`
- `type` aliases
- `record`
- `enum`
- `trait`

### 1.1 Reserved words

These words are keywords everywhere, so none of them can name a variable, a parameter, a field, a function or a type:

`as` `asm` `atom` `binary` `boolean` `break` `char` `comptime` `const` `continue` `declare` `decorator` `defer` `else` `enum` `export` `extern` `f32` `f64` `false` `for` `from` `function` `hex` `i8` `i16` `i32` `i64` `if` `import` `in` `inline` `is` `let` `match` `meta` `mut` `namespace` `null` `of` `private` `public` `record` `return` `self` `static` `str` `this` `trait` `true` `type` `u8` `u16` `u32` `u64` `void` `when` `while`

Some of them read like ordinary names and catch people out: `from` (it introduces an import's source), `record`, `type`, `hex`, `in`, `is`, `of`, `meta`, `atom` and `binary`. A field that would be called `type` is usually written `kind` or `mainType`, and a variable called `from` is usually written `source` or `start`. A few more words are reserved only in one place: `pure`, `inout` and `clobber` inside an `asm` header (Section 8). `fn` is not reserved; it means a function pointer only in type position, right before `(`.

## 2. Comments and Documentation Comments

`///` documents the next item. `//!` documents the enclosing module or namespace.

```ignis
//! Math utilities module docs
//! this block documents the enclosing file/module

// line comment

/* block comment */

/// doc comment for the next declaration
function add(a: i32, b: i32): i32 {
    return a + b;
}

//! inner doc comment for the enclosing module/namespace
namespace Math {
    //! docs for namespace body
    function id(x: i32): i32 {
        return x;
    }
}
```

## 3. Types

### 3.1 Primitive Types

- Signed integers: `i8`, `i16`, `i32`, `i64`
- Unsigned integers: `u8`, `u16`, `u32`, `u64`
- Floating point: `f32`, `f64`
- `boolean`
- `char` (one Unicode scalar value)
- `atom`
- `str`
- `static str`
- `void`
- `never`

### 3.2 `str` and `static str`

- `str` is a primitive UTF-8 byte string slice type.
- A string literal `"..."` cannot span lines: a newline before the closing quote is an error (I0025). Write `\n` in it, or use a template literal, which may span lines and keeps the newlines as written (see [Section 9.13](#913-template-literals)).
- `static str` is the type of string literals and compile-time strings such as `@typeName<T>()`. It has the same representation as `str` and is written with both keywords in any type position: annotations, parameters, return types, fields, statics, generic arguments and aliases.
- A `static str` converts implicitly to `str` wherever a `str` is expected: assignment, argument, return, field initializer, and overload resolution (`Io::println(text)` picks the `str` overload). The conversion is not applied inside other types: `Vector<static str>` is not a `Vector<str>`.
- A `str` never converts to `static str` (A0267). Use a literal, or an owned `String` when the text is not a literal.
- A string literal or `@typeName` has type `static str` where `static str` is the expected type, also as a generic argument (`Vector<static str>`, `Option<static str>`). Anywhere else it has type `str`, so `let text = "a";` declares a `str`.
- `==`, `!=`, `@eq`, `Hash`, literal `match` patterns and `@extension(str)` methods accept `static str`, including comparisons between a `static str` and a `str`.

```ignis
record Entry {
  name: static str;
}

let entry: Entry = Entry { name: "first" };
let view: str = entry.name;          // OK: static str converts to str
// let stored: static str = view;    // ERROR A0267
```

`str` is second-class: a value of view type (`str`, `&T`, `&mut T`, a slice, a record or container holding one) may only live where its owner is visible. It cannot sit in a `static` or `static mut` field (A0268), and it is neither `Send` nor `Sync`, so `Channel<T: Send>`, `Thread::spawn`, `Arc<T>` and every other API bounded by them reject it. See Views below for the full rules.

### 3.3 `char`

- `char` is one Unicode scalar value.
- Character literals must resolve to exactly one Unicode scalar.
- Empty literals, multi-scalar literals, and surrogate escapes are rejected.

### 3.4 `atom`

`atom` is a primitive type for interned labels. Atom literals use the `:` prefix.

```ignis
function status(ok: boolean): atom {
    if (ok) {
        return :ok;
    }
    return :error;
}
```

### 3.5 `null`

`null` is a literal of type `NullPtr`. It coerces to any pointer type when the context provides one.

```ignis
let p: *i32 = null;          // coerces to *i32
let q: *mut u8 = null;       // coerces to *mut u8

if (p == null) {              // pointer comparison
    return -1;
}
```

Using `null` where a non-pointer type is expected is a compile-time error. Dereferencing `null` and arithmetic on `null` are also rejected at compile time. `null` can appear as a match pattern on pointer-typed scrutinees.

### 3.6 `never`

`never` is the bottom type. It is the type of expressions that never produce a value: `@panic(...)`, `@trap()`, `@unreachable()`. It is compatible with any other type, so a function that always panics satisfies any return type.

```ignis
function fail(): i32 {
    @panic("fatal");
    // no return needed: @panic has type never
}
```

### 3.7 References and Pointers

```ignis
function main(): i32 {
    let mut x: i32 = 41;

    let rx: &i32 = &x;
    let mx: &mut i32 = &mut x;

    let p: *i32 = &x as *i32;
    let mp: *mut i32 = &mut x as *mut i32;

    *mp = *mp + 1;
    return *rx;
}
```

### 3.8 Arrays, Slices and Function Types

```ignis
type Mapper = (i32) -> i32;

function main(): i32 {
    let arr: i32[3] = [1, 2, 3];
    return arr[0];
}
```

`(A, B) -> R` is a closure type: a function value that may carry an environment. `fn(A, B) -> R` is a function pointer type: a function value with no environment, which is Copy, `Send` and `Sync` (see [Section 5.5](#55-function-pointers)). `fn` is not a keyword; it means a function pointer only in type position, right before `(`.

An array can also be built from a range of integer literals: `[0..4]` is `[0, 1, 2, 3]` (see [Section 9.14](#914-ranges)).

A fixed array also coerces to a slice of the same element type: `T[]` is the slice type, a
pointer-and-length view, and `let view: i32[] = [1, 2, 3];` binds the array as a slice.
Slices are non-owning views; callers must keep their backing storage valid. The current
selfhost borrow checker does not track slice-view lifetimes.

Every slice, and every reference to one, has two methods:

```ignis
function sum(bytes: u8[]): u64 {
    let n: u64 = bytes.length();
    let p: *u8 = bytes.asPtr();
    let mut total: u64 = 0;
    let mut index: u64 = 0;

    while (index < n) {
        total = total + (@read<u8>(p + index) as u64);
        index = index + 1;
    }

    return total;
}
```

`length()` is the number of elements, as `u64`; a fixed array `T[N]` answers it too, as `N`.
`asPtr()` is a read-only pointer `*T` to the first element of a slice; a slice is a read-only
view, so there is no mutable form, and a fixed array has no `asPtr()`. Neither takes arguments,
and they win over any extension method of the same name. Other methods come from extension
blocks over slices (`extension<T: Eq> T[] { ... }`, see 4.8); a call on a fixed array `T[N]`
reaches them through the array's slice, except that a method returning a reference into its receiver (`&T`, `Option<&T>`) is rejected on a temporary array such as a call result (A0139). The receiver is evaluated once.

For practical guidance on when to use fixed-size arrays versus `std::vector::Vector<T>`, and how they relate to `String`, `HashMap`, and `HashSet`, see `docs/STDLIB_DATA_STRUCTURES.md`.

### 3.9 Range Types

`Range<T>` and `RangeInclusive<T>` are builtin types, the types of `a..b` and `a..=b`. `T` is an integer type. A range is a pair of bounds of that type and nothing else: it is Copy, it is never dropped, and its C representation is a struct of two `T` values, one struct per element type, so it needs no standard library. See [Section 9.14](#914-ranges).

```ignis
function width(span: Range<i32>): i32 {
    return span.end - span.start;
}

record Window {
    public columns: RangeInclusive<u8>;
}
```

A record, enum or alias named `Range` or `RangeInclusive` takes precedence over the builtin type of that name.

### 3.10 Generic Type Use

```ignis
record Box<T> {
    public value: T;
}

function main(): i32 {
    let b: Box<i32> = Box { value: 42 };
    return b.value;
}
```

A type parameter may be bounded by traits, as in `K: Hash & Eq`. Every type argument has to satisfy every bound of the parameter it binds (A0247): a record or enum by declaring `@implements` for the trait, a type parameter by declaring the same bound, and the integer primitives, `boolean`, `char` and `str` satisfy `Eq` and `Hash` without a declaration, as every Copy type satisfies `Copy`. `Send` and `Sync` are lang traits judged from a type's structure: raw pointers and closure values are neither, function pointers (`fn(A) -> R`) are both, `&T` follows whether `T` is `Sync`, and records, enums, arrays and tuples follow their members unless a record or enum declares the trait in `@implements` (for a generic one, every type argument must also have the trait), which the `thread_safety` lint warns about when its structure disagrees (A0254). View types — a `str`, a reference, a slice, or a record or container holding one — are neither, so `share<T: Sync>(&text)` rejects a `str` just as `Channel<T: Send>` does: sharing a view by reference across threads outlives the owner it borrows, exactly as sending it would. A closure bound to a `Send` or `Sync` type parameter, or passed to a parameter marked `@sendable`, is judged by its captures at the call (A0252), and a closure bound to `Sync` may not capture by mutable reference; a named function or a forwarded `@sendable` parameter is accepted, and any other function value is rejected there (A0253). `@sendable` is valid only on a parameter of function type (A0255), which stays callable inside the function.

A generic record or enum may refer to itself through indirection with its own type parameters (`record List<T> { public next: Vector<List<T>>; }`), a permutation of them, or arguments that hold no parameter (`Vector<List<i32>>`). Reaching itself, directly or through other types, with an argument that nests one of its parameters (`record Nest<T> { public inner: Vector<Nest<Vector<T>>>; }`) is rejected at that field or variant (A0275): every instance would need a larger one, so monomorphization could never finish.

## 4. Declarations

### 4.1 Functions

```ignis
function add(a: i32, b: i32): i32 {
    return a + b;
}

inline(always) function hotPath(x: i32): i32 {
    return x + 1;
}
```

The `inline` modifier comes before `function`. Three variants exist:

- `inline function f() { ... }` -- hint to inline
- `inline(always) function f() { ... }` -- force inline
- `inline(never) function f() { ... }` -- prevent inline

Generic functions:

```ignis
function identity<T>(value: T): T {
    return value;
}
```

Generic type arguments can be inferred from call arguments:

```ignis
let x = identity(42);       // T inferred as i32
let y = identity<i64>(42);  // T explicitly i64
```

A static method infers the same way, both its own type parameters and those of a generic owner:
`Binder::bind(&point)` infers `T` of `static bind<T: Describe>(value: &T)`, and
`Box::make(9, true)` on `record Box<U> { static make<T>(item: U, tag: T): Box<U> }` infers `U` as
`i32` and `T` as `boolean`. When no single argument binds every parameter, each parameter is taken
from the first argument whose type mentions it alone.

Function overloading is supported by signature differences. Functions with the same name in the
same scope, a type's static methods with the same name, and a type's instance methods with the same
name each form an overload set, and a call picks one from its argument types:

- An overload is ranked by its parameters: an argument of exactly the parameter's type costs
  nothing, an argument that only converts to it (integer widening, `static str` to `str`, a fixed
  array to a slice, a function pointer to a closure) costs more, and any other argument rules the
  overload out.
- A generic overload, one that infers a type parameter from an argument, ranks below every
  non-generic overload that accepts the call, even one that needs conversions. An `i32` argument
  picks `f(value: i64)` over `f<T>(value: T)`.
- A generic overload whose inferred type arguments miss a bound of its type parameters is set aside
  first. Only when no other overload matches is it selected, and the call reports the bound (A0247).
- The lowest-ranked overload wins. A tie is ambiguous (A0101), and no matching overload is an error
  (A0100).

```ignis
function bind(value: i64): String { ... }
function bind<T: Describe>(value: T): String { ... }

bind(3 as i32);              // the i64 overload: i32 does not satisfy Describe
bind(Point { x: 1 });        // the generic overload, when Point implements Describe
```

### 4.2 Variables and Constants

Variable declarations support optional type annotations. When the type is omitted, it is inferred from the initializer or from later usage.

```ignis
let x: i32 = 10;       // explicit type
let y = 20;             // inferred as i32 from literal
let mut z = x + y;      // inferred as i32 from expression
const LIMIT: i32 = 100; // constants require a type annotation
```

Deferred inference is also supported. A variable can be declared without type or initializer and resolved when first assigned:

```ignis
let mut value;           // type unknown here
value = computeResult(); // type inferred from assignment
```

If an inference variable is never constrained, the compiler reports an error.

### 4.3 Literal Coercion

Numeric literals adapt to the expected type from context. A plain integer literal like `42` defaults to `i32`, but coerces to `i8`, `u16`, `i64`, etc. if the target type requires it and the value fits within the target range. Float literals coerce similarly between `f32` and `f64`.

```ignis
let a: u8 = 255;        // 255 fits in u8, coerced
let b: i64 = 1000000;   // coerced to i64
let c: f32 = 3.14;      // coerced to f32
```

Overflow is a compile-time error: `let x: u8 = 256;` fails.

### 4.4 Implicit Integer Widening

Same-sign integers implicitly widen to a larger type when assigned or compared. No explicit cast is needed.

```ignis
let a: u8 = 10;
let b: u32 = a;       // u8 -> u32, implicit widening

let x: i8 = -5;
let y: i64 = x;       // i8 -> i64, implicit widening
```

Allowed widening chains:

- **Unsigned**: `u8` → `u16` → `u32` → `u64`
- **Signed**: `i8` → `i16` → `i32` → `i64`

Mixed-sign conversions (`u8` → `i32`, `i8` → `u32`) still require an explicit `as` cast.

### 4.5 Type Aliases

```ignis
type Id = i32;
type IntBox = Box<i32>;
type Identity<T> = T;
type Callback = (i32) -> i32;
```

An alias is transparent: `Shared<Store>` is `Arc<Mutex<Store>>` wherever it is written, in a
signature, a local annotation, a type argument or the receiver of a method call, and the bounds of
`Arc` and `Mutex` apply to `Store`. The alias that shape needs is already in the standard library:
`std::sync` exports `Shared<T>` as `Arc<Mutex<T>>`, so import it instead of declaring your own. An
alias may name another alias, declared before or after it, and may be exported and imported like any
declaration.

Tuple patterns and tuple expressions parse, but a tuple type cannot be spelled: `(...)` in
type position always requires `->`, so an alias like `type Pair<T> = (T, T);` is rejected
by the parser (`ignis/parser/types.ign`, `test_cases/e2e/err/ownership/tuple_pattern_needs_a_tuple_type.ign`).
Use a record for a named pair of values.

### 4.6 Records

Fields and methods are private by default.

```ignis
record Counter {
    public value: i32;

    get(&self): i32 {
        return self.value;
    }

    increment(&mut self): void {
        self.value += 1;
        return;
    }

    public static new(start: i32): Counter {
        return Counter { value: start };
    }
}
```

A field of function type is called like a method: `value.name(args)` calls the field `name` when the record has no instance method of that name. The receiver can be a record value or a reference to one (`&` or `&mut`), the same receivers a method call accepts; through a pointer, dereference first: `(*pointer).name(args)`. The field may be typed by an alias of a function type, and on a generic record the field's type takes the instance's type arguments. A record that declares an instance method and a function-typed field with the same name is an error at the method (A0257).

```ignis
record Handler {
    public onEvent: (i32) -> i32;
}

function dispatch(handler: &Handler, event: i32): i32 {
    return handler.onEvent(event);
}
```

Any expression whose type is a function type can be called directly, so `(handler.onEvent)(1)` and `makeHandler()(1)` work as well.

Records support static fields and static methods:

```ignis
record Config {
    static MAX_SIZE: i32 = 1024;

    public static default(): Config {
        return Config {};
    }
}

let max = Config::MAX_SIZE;
```

Inside the methods of a record or enum, static or instance, `Self::name` means what the owner's own name does: `Self::default()` calls a static method, `Self::MAX_SIZE` reads a static field, and in an enum `Self::HIGH` or `Self::SOME(x)` builds or matches a variant. In a generic owner `Self` is the owner with its own type parameters, so `Self::create(value)` inside `Wrap<U>` calls `Wrap::create<U>(value)`. A bare `Wrap::create(value)` inside `Wrap<U>` infers `U` from its arguments; with nothing to infer from, it means `Self::create(...)`. `Self::name` reaches only the owner's members: a name the owner does not declare is an error even when a top-level declaration has that name. Outside a record, enum or trait, `Self::name` is an error (A0280).

A `static mut` field is one global storage location, so its initializer must be a constant expression: a literal, a constant, an expression of those, or an array or record literal whose elements and fields are constant expressions. Any other initializer is an error (A0230).

```ignis
record Tables {
    static mut IDS: u64[3] = [1, 2, 3];
    static mut ORIGIN: Point = Point { x: 0, y: 0 };
}
```

An immutable static field or a constant with a constant initializer has an address of its own: `&Table::ROWS` and `&DIGITS` point at one read-only global, the same in every function and valid for the whole program, so the pointer can be returned or stored. The global exists only when some function takes the address; reads still use the constant value directly. Writing through such a pointer, for example after a cast to `*mut`, is undefined.

```ignis
record Table {
    static ROWS: u8[4] = [1, 2, 3, 4];
}

function rowAt(index: u64): *u8 {
    return (&Table::ROWS as *u8) + index;
}
```

Taking the address of an immutable static field or constant whose initializer is not a constant expression is an error (A0245). Such a value has no storage of its own: it is rebuilt from its initializer at every use, so its address would point into the current frame and dangle once the function returns. The rule covers subobject addresses too — `&Table::CELL.value` and `&Table::ROWS[1]` are rejected when the initializer of `CELL` or `ROWS` is not constant — and it applies across module boundaries: an imported definition is judged by the initializer in the module that declares it, so an imported constant that folds stays addressable while a dynamic one does not. Indexing or field access through a static whose value is a pointer or a slice addresses the pointee, not the static's storage, and is not affected. A parenthesized target is the place itself: `&(Table::CELL)` is judged like `&Table::CELL`.

A `static mut` field written without an initializer starts with every byte zero. The compiler emits it as a C global with no initializer, so it costs no space in the object file and a large table needs no literal:

```ignis
record Kernel {
    static mut COUNT: u32;
    static mut STACK: u8[16384];
    static mut SLOTS: Slot[256];
}
```

The type must have a zero value (`A0239`): an integer, a float, `boolean`, `char`, a raw pointer, or a fixed array, record or payload-free enum made of those. A string, a reference, a function value, a slice, a range, a tuple, a generic type, a type that implements `Drop` and an enum with a payload have none. An immutable `static` field written without a value is still an instance field. `@zeroed<T>()` and `@splat<T[N]>(value)` build the same zero or repeated values in an expression, in a `static` initializer or in a function body (see `docs/BUILTINS.md`).

A static field can request an alignment with `@aligned(N)`, so a hardware structure such as a page table can live in a global. `N` is an integer literal (decimal, `0x` hex or `0b` binary) that is a power of two, at most 1073741824 (1 GiB). The global is placed at an address that is a multiple of `N`, and a zero-initialized one stays in zero-initialized storage:

```ignis
record Paging {
    @aligned(0x1000) static mut PML4: u64[512];
    @aligned(64) static ROWS: u8[4] = [1, 2, 3, 4];
}
```

An `N` smaller than the type's own alignment has no effect: the global keeps the type's alignment. An immutable static field or constant has storage only when some function takes its address (see above), so the attribute matters only then. `@aligned` is an error (`A0117`) on a module-level or `extern` constant, which a static field is not. An argument that is missing, repeated, not an integer literal, not a power of two or above 1 GiB is an error (`A0118`, `A0244`, `A0121`, `A0243`).

`@threadLocal` on a `static mut` field gives every thread its own copy of it, emitted as a C `_Thread_local` global (QBE `thread` data). Reads, writes and compound assignments look like any other `static mut` access, and each thread starts from the field's initializer:

```ignis
record Scheduler {
    @threadLocal
    static mut CURRENT: *mut Scheduler;
}
```

The attribute is an error on an immutable `static` field or an instance field (`A0259`). The initializer follows the `static mut` rules (`A0230`, `A0239`). The type must not run a drop (`A0260`), because nothing runs when a thread exits. A thread-local cannot be borrowed (`A0261`): neither `&` / `&mut` of it or of one of its fields or elements, nor a `&self` / `&mut self` method call on it, nor a slice of a fixed array stored in it, since the reference would dangle once its thread exits. Access through a pointer stored in a thread-local, such as `(*Scheduler::CURRENT).field` or `(*Scheduler::CURRENT).tick()`, reaches the pointee and is not affected.

For standard-library records, `::new()` is the canonical constructor naming
convention. Some std records retain `::init()` aliases for compatibility only;
new code should use forms such as `Vector::new<T>()`, `HashMap::new<K, V>()`,
`Layout::new<T>()`, and `ArenaAllocator::new(size)`.

### 4.7 Enums

```ignis
enum Option<T> {
    SOME(T),
    NONE,
}
```

Enums can include methods, static methods, and static fields:

```ignis
enum Priority {
    LOW,
    HIGH,

    DEFAULT_LEVEL: i32 = 1;

    static fromInt(n: i32): Priority {
        if (n > 0) {
            return Priority::HIGH;
        }
        return Priority::LOW;
    }
}
```

#### Try-Capable Enums

Enums marked with `@lang(try)` can use the try operator `!` for early return on failure:

```ignis
@lang(try)
enum Result<T, E> {
    OK(T),
    ERROR(E),
}

@lang(try)
enum Option<T> {
    SOME(T),
    NONE,
}
```

The `@lang(try)` attribute requires exactly two variants. The first variant is treated as "success" and the second as "failure".

### 4.8 Traits

```ignis
trait Describable {
    describe(&self): i32;

    code(&self): i32 {
        return 0;
    }
}

@implements(Describable)
record Item {
    public id: i32;

    describe(&self): i32 {
        return self.id;
    }
}
```

A trait may declare `static` methods, required or with a default body; `Self` in their signatures is the implementing type. A record or enum implements them with `static` methods of the same signature (A0276, A0277), and a generic calls them through a bounded type parameter as `T::name(args)` (A0278), which reaches the implementing type's method after monomorphization. A static trait method is not callable through a value or as `Trait::name(args)` (A0279). Inside a trait's default body, static or instance, `Self::name(args)` calls the trait's static method on the implementing type, as `T::name(args)` does. See `docs/TRAITS.md`.

An existing type, a primitive, `str` or a record or enum including the standard library's, implements a trait through an extension block: `@implements(Describe) extension i64 { describe(&self): i64 { ... } }`, generically `@implements(Describe) extension<T: Describe> Option<T> { ... }`, or for one concrete instance `@implements(Describe) extension Vector<u8> { ... }`, which implements the trait for that instance only. Its methods follow record-method rules, are checked against the trait like a record's, inherit the trait's defaults, and are callable on the type itself (`value.describe()`, `i64::read(raw)`) and through bounds (`T::read` with `T = i64`); the type then satisfies `T: Describe`. A block is allowed only in the module that declares the trait or the one that declares the type, only the trait's for a primitive (A0286); a second implementation for the same type, including a generic block and a block over one of its instances for the same trait, is an error naming both (A0287); a block has to name a trait (A0285) unless it extends a slice, cannot implement a language trait or the canonical `Eq` and `Hash` (A0288), and extends only the types listed above or a slice, `extension<T> T[]` or a concrete `extension char[]` (A0289). A slice counts as a primitive for A0286: a block over a slice that implements a trait lives in the trait's module, and a block without a trait may live in any module. See `docs/TRAITS.md`, "Extension Blocks Over Slices".

### 4.9 Namespaces

```ignis
namespace Math {
    function add(a: i32, b: i32): i32 {
        return a + b;
    }
}

function main(): i32 {
    return Math::add(1, 2);
}
```

Inside a namespace, and inside any namespace nested in it, a member is reached by its bare name. Outside, it is reached only by its path: there is no construct that brings a namespace's members into scope by their bare names. The rule covers every kind of member (records, enums, type aliases, traits, constants, functions and nested namespaces) and every position a name is written in: expressions, record literals, patterns, type annotations, casts, type arguments, bounds and `@implements(...)`. A path written outside has to start at a name reachable from where it is written, so `Inner::f` for `namespace Outer { namespace Inner { ... } }` is only valid inside `Outer`; outside it is `Outer::Inner::f`.

Importing a namespace from another module brings its members, still reached by their path (`import Geometry from "./geometry"`, then `Geometry::Point`).

A bare name that only names a member of a namespace it is written outside of is an error (A0263):

```ignis
namespace Geometry {
    record Point {
        public x: i32;
    }
}

function main(): i32 {
    let point: Point = Point { x: 3 };  // A0263: 'Point' is declared in namespace 'Geometry'; write 'Geometry::Point'
    return point.x;
}
```

### 4.10 Imports, Exports, Extern

```ignis
import Io from "std::io";
import println, print from "std::io";

export function run(): void {
    Io::println("run");
    return;
}

extern libc {
    function puts(s: str): i32;
    const BUFSIZ: i32;
}
```

Some standard-library modules are auto-loaded into every program and need no import: `std::string`, `std::number`, `std::vector`, `std::types`, `std::option`, `std::result`, `std::format`, and `std::process_runtime`. The symbols they export (`String`, `Number`, `Float`, `Vector`, `Type`, `Option`, `Result`, `Display`, and the rest) are already in scope, so an import of one of them (`import String from "std::string";`) is redundant; the compiler reports it as a warning. Every other module, such as `std::io`, `std::collections` or `std::sync`, still needs an import.

Extern blocks support qualified paths and can contain both function signatures and constant declarations (without initializers):

```ignis
extern std::io {
    function write(fd: i32, buf: *u8, count: u64): i64;
}

extern __errno {
    const ENOENT: i32;
    const EACCES: i32;
}
```

The members of an extern block follow the namespace rule: outside the block they are reached only by its path (`libc::puts`, `__errno::ENOENT`), and a bare `puts` is an error (A0263).

#### Function Pointers in Extern Functions

A function-typed parameter or result of an extern function is a plain C function pointer. The argument must be capture-free: a function named directly, or a closure literal that captures nothing. A capturing closure (A0264), or a variable holding a closure (A0217), is an error, and so is a function pointer signature that itself takes or returns a closure value (A0217).

```ignis
extern LibC {
    function qsort(base: *mut u8, count: u64, size: u64, compare: (*u8, *u8) -> i32): void;
}

function compareAscending(left: *u8, right: *u8): i32 {
    return *(left as *i32) - *(right as *i32);
}

function sort(values: *mut i32, count: u64): void {
    LibC::qsort(values as *mut u8, count, 4, compareAscending);
    LibC::qsort(values as *mut u8, count, 4, (left: *u8, right: *u8): i32 -> *(right as *i32) - *(left as *i32));
    return;
}
```

A function pointer an extern function returns is an ordinary function value: it can be stored, called, or passed back to an extern function. A value of a function pointer type `fn(A) -> R` (see [Section 5.5](#55-function-pointers)) is already a C function pointer and passes to a function-typed extern parameter as it is.

#### Extern Records

An extern block can also declare records. Ignis defines the C struct for each one: the struct takes the record's written name, unmangled, and each field keeps its written name, in declaration order. `@packed` and `@aligned` apply as on any record. The record is used from Ignis like any other record, through the extern block's path.

```ignis
extern Device {
    @packed
    record Register {
        public control: u8;
        public status: u32;
    }
}

function reset(register: *mut Device::Register): void {
    (*register).status = 0;
    return;
}
```

An extern record cannot be generic and cannot declare methods, static fields or `@implements`. Each field must have a C representation: an integer, a float, a boolean, a pointer, a function type, another C-layout record (an extern record or a `@cLayout` record), or a fixed array of one of those. A field cannot be named by a C keyword such as `int` or `register`, since C could not spell it as a struct member. Because C struct names are global, two extern records with the same name are an error, even in different extern blocks or modules. Enums and type aliases cannot be declared inside an extern block.

A record outside an extern block gets the same field layout with `@cLayout` (see [Attributes](#7-attributes)).

A function-typed field of an extern or `@cLayout` record is a plain C function pointer, as a function-typed extern parameter is. A value stored into it, by initialization or assignment, must be capture-free: a function named directly, or a closure literal that captures nothing. Reading the field yields an ordinary function value. Taking a reference to the field (`&record.field` or `&mut record.field`) is an error, since the reference could only point at a temporary function value and writes through it would never reach the field: read the field into a local, or assign the field directly.

```ignis
extern Device {
    record Handler {
        public apply: (i32) -> i32;
    }
}

function twice(value: i32): i32 {
    return value * 2;
}

function run(): i32 {
    let mut handler: Device::Handler = Device::Handler { apply: twice };
    handler.apply = (value: i32): i32 -> value + 1;

    let apply: (i32) -> i32 = handler.apply;
    return apply(41);
}
```

#### Side-Effect Imports

`import _ from "..."` loads a module purely for its side effects (e.g., namespace contributions) without binding any name into the importing scope.

```ignis
import _ from "std::libc::memory";   // loads module, no binding
import _ from "./sub_module";         // relative path works too
```

`_` must be the sole item in the import statement. Combining it with named items (`import _, X from "..."`) is an error.

#### Re-Export From

`export X from "..."` imports a symbol and immediately re-exports it. Equivalent to `import X from "..."; export X;` but as a single statement.

```ignis
export CType from "./primitives";
export Foo, Bar from "./lib";
```

The re-exported symbols are available both in the current module's scope and to consumers that import from this module. `export _ from "..."` is not allowed -- use `import _ from "..."` instead.

#### Import Path Resolution

The `from` string is resolved in this order:

1. **Alias match** -- The first segment (before `::`) is checked against the project's `[aliases]` table from `ignis.toml`. Exact segment match is tried first, then prefix match for shorter alias keys. The `"std"` alias is always present and maps to the standard library. Other aliases resolve to the target directory, trying `<dir>/mod.ign` first and falling back to `<dir>.ign`.

2. **Relative path** (`./`, `../`) -- Resolved from the importing file's directory.

3. **Bare path** -- Resolved from the project root (source directory).

Common std modules include:

| Module | Import path | Use when |
|---|---|---|
| I/O | `std::io` | Printing and low-level I/O helpers. |
| CLI parsing | `std::cli` | Building a bounded command parser for declared flags, options, positionals, and `--`. |
| Terminal control | `std::terminal` | Styling text, clearing screen/lines, moving cursors, and checking terminal capability semantically. |
| Data structures | `std::collections`, `std::vector` | Using `HashMap`, `HashSet`, `BitSet`, and `Vector`. |
| Synchronization | `std::sync` | Atomics with an explicit `Ordering`, `Mutex` and its guard, `Condvar`, and `Arc` for sharing a value across threads. |
| Threads | `std::thread` | Spawning a `@sendable` task on a POSIX thread, joining its result, detaching on drop. |

```toml
# ignis.toml
[aliases]
mylib = "libs/mylib"
"@" = "./src"
```

```ignis
import Utils from "mylib::utils";     // exact match: libs/mylib/utils.ign
import Sub from "mylib::sub::mod";    // exact match: libs/mylib/sub/mod.ign
import Token from "@token::token";    // prefix match: ./src/token/token.ign
import Lexer from "@lexer";           // prefix match: ./src/lexer.ign
```

The `"std"` alias is reserved and cannot be overridden in `[aliases]`.

### 4.11 Extension Methods

```ignis
@extension(i32)
function doubled(value: i32): i32 {
    return value * 2;
}

@extension(i32, mut)
function bump(value: i32): i32 {
    return value + 1;
}

function main(): i32 {
    let mut x: i32 = 20;
    let y: i32 = x.doubled();
    return y + x.bump();
}
```

A plain extension takes its receiver by value, so the receiver may be a temporary, the result of a call or an expression: `word.length().toString()` and `(x + 1).doubled()` evaluate the receiver once and pass it on, and a temporary with a destructor is dropped once at the end of the full statement. A `mut` extension needs a place it can mutate, so `(x + 1).bump()` is an error (A0139). A literal receiver (`21.doubled()`) is an error for both forms.

## 5. Closures

Closures are anonymous functions that can capture variables from their enclosing scope.

### 5.1 Syntax

```
(params): ReturnType -> expression
(params): ReturnType -> { block }
```

```ignis
let add = (a: i32, b: i32): i32 -> a + b;
let greet = (): void -> { Io::println("hi"); };
let double = (x: i32): i32 -> x * 2;
```

Closures can be passed as arguments, stored in variables, and used as module-level constants:

```ignis
const add: (i32, i32) -> i32 = (a: i32, b: i32): i32 -> a + b;

function apply(@noescape f: (i32) -> i32, x: i32): i32 {
    return f(x);
}

function main(): i32 {
    return apply((n: i32): i32 -> n * 2, 21);  // 42
}
```

### 5.2 Capture Modes

Closures automatically capture referenced variables from the enclosing scope. The capture mode is inferred from usage:

| Usage inside closure | Inferred mode | Effect |
|---|---|---|
| Read-only, Copy type | By value | Copy of the value at creation |
| Read-only, non-Copy type | By shared reference | `*T` pointer into enclosing scope |
| Mutated | By mutable reference | `*mut T` pointer into enclosing scope |
| Moved (non-Copy consumed) | By value | Ownership transferred at creation |

Manual overrides are available inside the closure body:

```ignis
let mut x: i32 = 10;
let get_x = (): i32 -> @move x;     // force by-value (snapshot)
x = 99;
return get_x();                       // 10, not 99

let see_x = (): i32 -> @ref x;      // force shared reference
let inc_x = (): void -> @refMut x;  // force mutable reference
```

### 5.3 Escape Analysis and `@noescape`

When a closure is passed to a function parameter marked `@noescape`, the compiler guarantees the closure does not outlive the call. This allows safe by-reference captures without heap allocation.

If a closure escapes (stored in a field, returned, passed to a non-`@noescape` parameter) while capturing variables by reference, the compiler reports an error to prevent dangling references.

```ignis
function forEach(data: *i32, len: i32, @noescape f: (i32) -> void): void {
    let mut i: i32 = 0;
    while (i < len) {
        f(data[i as u64]);
        i = i + 1;
    }
}

function main(): i32 {
    let arr: i32[3] = [10, 20, 12];
    let mut sum: i32 = 0;
    forEach((&arr[0]) as *i32, 3, (x: i32): void -> { sum = sum + x; });
    return sum;  // 42
}
```

### 5.4 Environment Lifetime

An escaping closure's environment is heap-allocated and freed when the closure value is dropped, even when every capture is `Copy` and needs no drop of its own. This holds whichever modules create and use the closure. In a freestanding build the allocation and the free go through the program's `@allocHandler` and `@freeHandler`. Capture-free closures need no environment; non-escaping captured closures use a stack environment and never heap-allocate.

### 5.5 Function Pointers

`fn(A, B) -> R` is the type of a function value with no environment. It is written wherever a type is: parameters, results, locals, record and enum fields, type arguments (`Vector<fn(i32) -> i32>`) and aliases (`type Handler = fn(&Request) -> void;`). `fn() -> void` takes nothing.

```ignis
record Math {
    static negate(value: i32): i32 {
        return -value;
    }
}

function double(value: i32): i32 {
    return value * 2;
}

function apply(operation: (i32) -> i32, value: i32): i32 {
    return operation(value);
}

function main(): i32 {
    let named: fn(i32) -> i32 = double;
    let method: fn(i32) -> i32 = Math::negate;
    let literal: fn(i32) -> i32 = (value: i32): i32 -> value + 1;

    return named(1) + method(2) + apply(literal, 3);
}
```

A `fn` value is one of:

- a non-generic function named directly,
- a static method of a non-generic record or enum, named by its path (`Math::negate`),
- a closure literal that captures nothing,
- another `fn` value.

A closure literal that captures a variable is an error that names the capture (A0264): a function pointer has no environment to hold it. A closure-typed value, such as a variable or parameter of type `(i32) -> i32`, is an error too (A0265), even when it captured nothing, because its type does not show what it captured. A generic function cannot be named as a value, as for closures.

A `fn` value converts implicitly to the closure type of the same signature, so it can be passed, returned or stored where `(A) -> R` is expected. The closure gets no environment and calls the pointer. The other direction is limited to the forms above.

A `fn` value is called like any function value: `handler(x)`, through a field as `(record.handler)(x)` or `record.handler(x)`, and through a reference as `(*reference)(x)`.

A `fn` value is Copy, `Send` and `Sync`: copying it copies the pointer, and it owns nothing to drop. A record or enum whose fields are function pointers is Send and Sync by its structure. Function pointers cannot be compared with `==` (A0019).

A function pointer signature cannot take or return a closure type (A0217); it can take or return another function pointer type. The language server does not report A0264 and A0217, which come from the capture pass; `ignis check` does.

## 6. Ownership and Borrowing

Ignis tracks ownership of values that need cleanup (types with `@implements(Drop)` or containing such types). Non-Copy types are moved by default; using a value after it has been moved, dropped, or freed is a compile-time error.

### 6.1 Move Semantics

```ignis
@implements(Drop)
record Resource {
    public id: i32;
    drop(&mut self): void { return; }
}

function main(): i32 {
    let r = Resource { id: 1 };
    let r2 = r;          // r is moved to r2
    // return r.id;      // ERROR: use after move
    return r2.id;
}
```

Passing a non-Copy value to a function also moves it:

```ignis
function consume(r: Resource): i32 {
    return r.id;
}

let r = Resource { id: 42 };
let x = consume(r);
// r is no longer valid here
```

Re-assigning to a moved variable makes it valid again:

```ignis
let mut r = Resource { id: 1 };
let r2 = r;              // r moved
r = Resource { id: 2 };  // r valid again
```

### 6.2 Copy and Structural Copy

Primitive types (`i32`, `boolean`, `char`, pointers, references, etc.) and ranges (`Range<T>`, `RangeInclusive<T>`) are Copy -- assignment copies the value, and the original remains valid.

Records and enums are structurally Copy if all their fields (or variant payloads) are recursively Copy. No annotation is needed:

```ignis
record Vec2 {
    public x: f32;
    public y: f32;
}

let a = Vec2 { x: 1.0, y: 2.0 };
let b = a;     // copy, both a and b are valid
```

Explicit `@implements(Copy)` is also supported and validated (all fields must be Copy). A type with `@implements(Drop)` is never Copy, even if all fields are primitive.

### 6.3 Clone

`@implements(Clone)` requires a `clone(&self): Self` method. Calling `.clone()` produces an independent copy without moving the original:

```ignis
@implements(Drop, Clone)
record Buffer {
    public len: i32;
    drop(&mut self): void { return; }
    clone(&self): Buffer { return Buffer { len: self.len }; }
}

let a = Buffer { len: 10 };
let b = a.clone();   // a is NOT moved
// both a and b are valid
```

### 6.4 Drop

Types with `@implements(Drop)` must provide a `drop(&mut self): void` method. The compiler automatically inserts drop calls at scope exits, early returns, `break`/`continue`, and before overwriting a live variable.

Double-drop and use-after-drop are compile-time errors. A runtime drop guard provides defense-in-depth.

A temporary (a value produced by a call or another expression and not bound to a name) is dropped at the end of the full statement that created it: an expression statement, a `let`, an assignment, a `return`. An `if` condition's temporaries live through the branch that runs and a `match` scrutinee's through the arm, and both are dropped when the whole `if` or `match` ends. A `for ... of` iterable's temporaries live through the whole loop and are dropped once when it ends, however it ends. A temporary is never dropped in the middle of a statement, so `consume(make().toStr())`, `length(&make())` and `${make().toStr()}` in a template literal are valid. `&expr` and `&mut expr` take a reference to any value, not only to a place: a value that is not a place (`&String::create("x")`, `&1`, `&make()`) is stored in a temporary of the statement, so the reference may be passed on within the statement but not kept past it (A0202) or returned (A0043). Parentheses do not make a temporary: `&(x)` is `&x`. Temporaries of one statement are dropped newest first. A view that would outlive its temporary is rejected at compile time (A0202, see Views below).

### 6.5 Borrow Checking

References follow exclusivity rules:

- Multiple `&T` (shared references) are allowed simultaneously.
- A single `&mut T` (mutable reference) is exclusive -- no other references may coexist.
- Mutating a variable while any borrow is active is an error.
- Returning a reference to a local variable is an error.
- A `&mut T` is accepted wherever a `&T` is expected (an argument, an annotated `let`, a `return`, a field), with no `&*`: the shared reference only gives up the right to write. Only the outermost reference converts; `Option<&mut T>` is not an `Option<&T>`.
- A reference to a reference collapses: `& &T` and `& &mut T` are `&T`, `&mut &mut T` is `&mut T`, and `&mut &T` is `&T`. Taking `&r` of a reference `r` reborrows it rather than pointing at `r`, and dereferencing such a value once reaches `T`.

```ignis
let mut x: i32 = 10;
let r1 = &x;
let r2 = &x;          // OK: multiple shared refs
// let m = &mut x;     // ERROR: mutable ref while shared refs exist
```

#### Views

A method that takes `&self` or `&mut self` and returns a `str`, a `&T`, a `&mut T` or a slice returns a *view* of its receiver: the result points into the receiver's storage. A `str` result counts as a view only when the receiver's type needs a drop (it owns heap storage, like `String`). The owner of a view is found through method chains (`a.b().c()` views `a`), field access, indexing, references, dereferences, and locals that were themselves initialized from a view. A free function, an extern function or a static method whose result is a `str`, a `&T`, a `&mut T`, a slice or a value holding one (`Option<&T>`, or an enum with a `str` payload such as `Option<str>`) returns a view of every argument whose type is a `&T`, a `&mut T`, a `str` or a slice: the signature does not say which one, so the shortest-lived of their owners counts. Arguments of any other type (integers, owned values, raw pointers) create no dependency. A function that actually returns a literal or a fresh allocation is still read this way; bind the argument to a local first, or pass the bytes as a raw pointer and length.

A view must not outlive its owner:

- A `let` or an assignment that keeps a view of a temporary (a call result, a method result, any expression that is not a place) is an error (A0202). The temporary is dropped when its statement ends.
- An assignment that stores a view of a local into a binding declared in an outer scope is an error (A0202).
- Returning a view of a local of the function, or of a temporary, is an error (A0043).
- The same rules apply to a view kept inside a value: a field, an enum payload or a tuple or vector element built in place, an assignment into a field of a local, an `Option<&T>` a method returned, and the value a `match` arm produces.
- A pattern binding lives in its scrutinee. When the scrutinee is a temporary, it is dropped when the `match`, `if let` or `while let` condition ends: a view of the binding may be used and kept inside the arm, but not stored into a local declared outside it, and a `let ... else` may not bind into a temporary by reference. An owned arm binding is dropped at the end of its arm, so the same holds for a view of it.
- While a view kept by a binding is still in use, its owner is borrowed. Mutating the owner meanwhile is reported by the borrow rules above, and moving it is an error (A0258). A view kept by a binding declared `&mut T` or holding one (`Option<&mut T>` from `getMut`) borrows its owner mutably, so any other use of the owner, a shared one included, is reported. A view taken through a `&mut T` parameter, `self` or local reference borrows that reference, so mutating through it (`owned.pushStr(..)`) while the view is in use is reported too. A view assigned to a local declared outside the current block keeps its owner borrowed after the block, until the local's last use. The borrow ends after the last statement of the binding's block that uses the binding, or anything carrying its view: a copy of it, an aggregate or field initialized from it, a pattern binding destructured from it, a closure capturing it, or any binding declared or place assigned (a local, a field, `*reference`, an element) by a statement that uses it, when that binding's or place's type can hold a view or a closure. A place whose storage does not resolve to a local of the block, such as a static or a place reached through a reference held inside another value (`wrapper.r.p`), keeps the borrow to the end of the block, and so does a carrier whose address the block takes (`&x`, `&mut x`): aliases are not tracked. Granularity is the whole statement, so a use inside a loop body keeps the borrow for every iteration, and a use in the block's tail expression or in a `defer` body keeps it to the end of the block, wherever the `defer` is written, before the view included. The borrow also lasts to the end of the block when the view is handed somewhere it can outlive its statement: assigned into a place whose type can carry a view (a view, or anything holding a closure value, which may capture one), or given to a call (function, method, closure or `extern` call) one of whose operands gives the callee a place the view could be stored in. An operand reaches a mutable place when its type is `&mut T` or a closure type `(A) -> R` (its captures are not part of the type; a capture-free `fn(A) -> R` reaches nothing), or is a record, enum, tuple, fixed array, generic instance, alias or `&T` that contains one. This holds for every operand that does not carry the view, the receiver and a closure callee included. The operand that carries the view counts only through a place that can hold a view: a `&mut T` whose referent can carry a view (`&mut str`) or a function-typed field next to the view, so a `&mut String` view used as a receiver does not keep the borrow, and neither does a by-reference closure being called, unless the view is also one of its arguments.
- A view passed to an `extern` function, directly or through a function value (a `fn(A) -> R` value may point at one), alone or inside anything carrying it, keeps its owner borrowed to the end of the scope; an Ignis function that wraps one, such as `Io::println`, is an ordinary call.
- In a function that uses raw pointers or inline assembly, borrows held by bindings last to the end of their scope. A function uses them when its body, nested blocks and closure bodies included, contains an `asm` statement, a `@bitCast`, `@read`, `@write` (volatile included) or atomic builtin, any expression whose type holds a raw pointer at any depth (`text as *u8`, `@pointerCast`, a record with a `*u8` field), or any cast that reinterprets a reference, a view or an address (including `@pointerFromInteger`, `@integerFromPointer` and `@sliceFromParts`); the buffers `String` and the standard `@owns` types (`Vector`, `HashMap`, `Rc`, ...) keep for themselves do not count, their type arguments do (`Vector<*u8>`). A callee that keeps a view it received, by turning it into a raw pointer or an address and storing or returning it, or by handing it to an `extern` function, is outside this rule: the callee's own function keeps its borrows to scope end, but its caller's does not, so raw pointers are the programmer's responsibility.
- A view cannot be stored where its owner cannot be seen: a `static` or `static mut` field whose type is a view type is an error (A0268). A `static str` field is accepted, because a static string owns its bytes. A generic record or enum whose declared field or payload is a view is a view type whatever its type arguments are: `Tagged<i32>` with a `text: str` field is one, so it fills neither a `static` nor an `@owns` slot.
- A view type is neither `Send` nor `Sync`, so every API bounded by them rejects one: a `Channel<T: Send>`, a `Thread::spawn` task, an `Arc<T>` and their friends cannot carry a `str`, a reference, a slice, or a record or container holding one. Sharing a view by reference across threads (`&T: Sync`) has the same dangling-owner risk as sending it, so `Sync` is refused too. A closure that captures by reference — or by value a view — is itself a view, and is rejected the same way; a closure that owns everything it captures is not.
- A closure whose captures are views obeys the same storage depth rule as a view: storing it in a `let`, an assignment, a field or an aggregate built in place keeps every capture alive that long, so a capture taken from a local whose scope ends before the binding is an error (A0202, A0043 for a return). Calling the closure later would read storage that was already dropped.
- A type parameter written `@owns` (`record Slot<@owns T>`) is an owning storage slot: the declaring type keeps the argument in storage it allocates, where no owner is visible, so instantiating it with a view type is an error (A0269). `Option`, `Result` and `Mutex` hold their payload inline, so their parameters stay unmarked and `Option<&T>` is legal. Any declaration can mark its own parameters, a generic function's included: `function intoVector<@owns T>(value: T): Vector<T>` rejects `intoVector<str>(view)` at the call. The standard library's heap-owning containers are marked: `Vector`, `HashMap` (both parameters), `HashSet`, `Rc`, `Weak`, `Arc`, and the channel's `ChannelQueue` and `ChannelState`; the raw-pointer wrappers (`Pointer`, `AtomicPtr`) stay unmarked as the unchecked boundary.

Using a view of a temporary inside the statement that created it is fine, for example as a call argument or inside a template literal. To keep the view, bind the owner to a local first:

```ignis
// let text: str = String::create("abc").toStr();   // ERROR A0202
let owned: String = String::create("abc");
let text: str = owned.toStr();                       // OK: owned outlives text

consume(String::create("abc").toStr());              // OK: used within the statement
```

The same fix applies to a function result:

```ignis
// let picked: str = pick(String::create("abc").toStr());   // ERROR A0202
let owned: String = String::create("abc");
let picked: str = pick(owned.toStr());                       // OK
```

### 6.6 FFI Ownership

Extern functions do not consume ownership by default. To indicate that an extern function takes ownership of a parameter, use `@takes`:

```ignis
extern rt {
    function release(@takes ptr: *mut void): void;
}
```

Without `@takes`, passing a non-Copy owned value to an extern function produces a warning about potential memory leaks.

## 7. Attributes

Attributes use `@name` or `@name(args)` and are applied to declarations.

### Declaration attributes

- `@directive(...)` -- declare a compile-time-only directive function
- `@implements(...)` -- lang traits (`Drop`, `Clone`, `Copy`) or user-defined traits
- `@packed` -- remove struct padding
- `@aligned(N)` -- set minimum alignment, on a record, a field or a static field. `N` is an integer literal that is a power of two, at most 1 GiB
- `@cLayout` -- give a record a C layout: fields in declaration order, each emitted under its written name. Its C struct name stays mangled and its methods are allowed. The record cannot be generic or implement `Drop`, and every field needs a C representation and a name that is not a C keyword, as in an extern record (see 4.10)
- `@cold` -- mark function as unlikely to execute
- `@externName("...")` -- override the C symbol name for a function
- `@deprecated` / `@deprecated("...")` -- mark as deprecated
- `@allow(...)`, `@warn(...)`, `@deny(...)` -- lint level overrides
- `@extension(Type)` / `@extension(Type, mut)` -- extension methods
- `@lang(try)` -- mark an enum as try-capable for use with the `!` operator
- `@test` -- mark a top-level function as a native test case
- `@panicHandler`, `@allocHandler`, `@freeHandler` -- runtime handlers of a freestanding (`std = false`) build, which replace libc for panics and escaping closure environments (see `docs/PROJECT.md`)
- `@attribute(targets)` -- mark a record as a declarable attribute (see below)

### Declarable attributes

A record marked `@attribute(<targets>)` is an attribute the program declares. `<targets>` lists
where it applies, among `record`, `enum`, `field`, `function` (methods included) and `variant`.
It is written with its capitalized name, resolved as a type name is (namespaces, imports,
qualified paths), and takes one argument per field in declaration order; a record without fields
is written without parentheses.

```ignis
@attribute(field)
record Column {
  public name: str;
  public width: i32;
}

const WIDTH: i32 = 12;

record Task {
  @Column("title", WIDTH)
  public title: str;
}
```

Arguments are expressions that must be compile-time constants (literals, constants, negation,
anything constant evaluation folds) and fit their field. An unknown or out-of-scope attribute is
`A0117`, whose message names the import to add when another module declares it; a wrong argument
count is `A0118`; a disallowed target `A0281`; a capitalized name that is not an attribute record
`A0282`; an argument that does not fit `A0283` or is not constant `A0284`; invalid
`@attribute(...)` targets `A0290`. The record stays an ordinary record usable as a value.

### Field reflection

Inside a method whose `Self` is a record, `comptime for (field of @fields<Self>()) { ... }` is
unrolled before name resolution into one block per field, in declaration order. `field.name` is a
`str`, `field.index` an `i32`, `@field(value, field)` the place `value.<name>`, `@fieldType(field)`
the field's written type, and `@attribute<A>(field)` / `@attribute<A>(Self)` an `Option<A>` with the
attribute's constant values. A record initializer accepts
`comptime for (field of @fields<Self>()) @field(field): <expression>` to set every field. `comptime`
is a keyword. Diagnostics: `A0292` (`break`/`continue` across the loop), `A0293` (`@fields` not over
a record `Self`), `A0294` (outside a method), `A0295` (descriptor builtin outside its loop), `A0296`
(unknown descriptor member). `@attribute<A>(Self)` reads the attribute on the record or enum `Self` is
and requires `A` to be declared for that kind (`A0297`). Every error reported from one unrolled copy,
bound failures on generic calls included, carries a note naming the field of that iteration. A
method call on a type that is not a record or enum, naming a method of a trait the type has no
extension block for, reports the missing implementation (`A0298`). See `docs/TRAITS.md`, "Field
Reflection".

### Parameter attributes

- `@takes` -- marks an extern function parameter as ownership-consuming
- `@noescape` -- marks a closure parameter as non-escaping (enables safe ref captures)

```ignis
extern rt {
    function release(@takes ptr: *mut void): void;
}

function forEach(@noescape f: (i32) -> void, data: *i32, len: i32): void {
    // f is guaranteed not to escape this call
}
```

### `@directive(...)`

`@directive(...)` marks a function as a compile-time directive declaration.
The metadata is declared with named arguments such as `target`, `phase`,
`effect`, optional `group`, and optional `capabilities`.

```ignis
import Compile from "std::compile";

@directive(target: "record", phase: check, effect: diagnose)
function derive(context: Compile::Context, target: Compile::ItemReference): void {
    Compile::error(context, target, "records must satisfy this invariant");
    return;
}
```

The currently recognized directive phases are `check`, `expand`, `collect`, `finalize`, and `transform`.
`std::compile` is compile-time-only and is not linked into runtime binaries.
The VM currently executes diagnostic calls such as `Compile::error`, `Compile::warning`, and `Compile::note` over `Compile::Context` and `Compile::ItemReference`.
The rest of the `std::compile` surface remains available as opaque compile-time handles for signatures, but unsupported generation operations are hard errors until generated insertion is implemented.

Current migration limits:

- directive declarations and uses are validated and scheduled before lowering
- compile-time capability checks use a default-deny sandbox
- directive functions are excluded from runtime codegen and linking
- generated item insertion and semantic reintegration are not yet available
- `@test` remains compiler-known for native test discovery

### `@test`

`@test` marks a top-level function as a native test case executed by
`ignis test`.

```ignis
import Test from "std::test";

@test
function smoke(): void {
    Test::assert(true);
}
```

The current contract is strict:

- the function must be top-level
- it must not be `extern`
- it must not be generic
- it must take zero parameters
- it must return `void`

### `std::test::Test`

The standard testing namespace is `std::test::Test`.

```ignis
import Test from "std::test";

@test
function assertions(): void {
    let left: String = String::create("same");
    let right: String = String::create("same");

    Test::assert(true);
    Test::assertEq<String>(left, right);
    Test::assertNe<i32>(1, 2);
}
```

Snapshot helpers are also part of this namespace:

- `Test::assertSnapshot(name, actual)`
- `Test::assertFileSnapshot(name, filePath)`

## 8. Statements and Control Flow

### 8.1 `if` / `else`

Parentheses are required in conditions.

```ignis
if (x > 0) {
    return 1;
} else {
    return 0;
}
```

### 8.2 `if let`

`let PATTERN = EXPR` can be used as a condition.

```ignis
if (let Option::SOME(v) = maybeValue()) {
    return v;
}
```

With condition chains:

```ignis
if (let Option::SOME(x) = maybeX() && x > 10) {
    return x;
}
```

### 8.3 `while` and `while let`

```ignis
while (i < 10) {
    i += 1;
}

while (let Option::SOME(v) = nextValue()) {
    total += v;
}
```

### 8.4 `let else`

`let else` is a statement:

```ignis
let Option::SOME(v) = maybeValue() else {
    return -1;
};

let value: i32 = parseNumber() else {
    return -1;
};
```

The `else` block must diverge (`return`, `break`, `continue`, `@panic`, etc.).

Shorthand form (`let name = value else`) is try-aware sugar:

- `value` must be a `@lang(try)` enum.
- `name` binds the success payload (`ok` variant payload).
- on failure variant, control jumps to the `else` block.

If shorthand is used with a non-try value, the compiler reports `A0187`.

### 8.5 `for` (C-style)

The type annotation on the loop variable is optional (inferred from the initializer).

```ignis
for (let i = 0; i < 10; i++) {
    sum += i;
}

for (let i: i32 = 0; i < 10; i++) {
    sum += i;
}
```

### 8.6 `for of`

```ignis
let arr: i32[3] = [1, 2, 3];

for (let x of arr) {
    sum += x;
}

for (let x: &i32 of arr) {
    sum += *x;
}
```

A slice iterates the same way, whether it is a local, a parameter or the result of a call such as `for (let x of values.toSlice())`. So does a `Vector<T>`, or any record with a `data: *T` and a `length: u64` field, generic or not, directly or through a reference (`for (let x of numbers)` with `numbers: &Vector<i32>`). An element that is not `Copy` binds as `&T` or `&mut T` (`for (let name: &String of names)`); by value it is an error (A0272). The loop reads the element pointer and the length once, before the first iteration, so the iterable stays borrowed for the whole loop: growing, shrinking or clearing it in the body is rejected (A0037). An iterable that is not a plain name is evaluated once, before the first iteration. The temporaries it creates live until the loop ends, so `for (let x of makeValues().toSlice())` is valid; they are dropped once after the loop, on a `break` or a `return` too. A view into them may be used inside the body but not stored into a local declared outside the loop (A0202).

A range is also an iterable. `for (let i of a..b)` is a counted loop with no allocation: the bounds are evaluated once, `a` first, so changing a variable the bounds read from inside the body does not change the loop, and `i` is a copy of a hidden counter. A range value iterates the same way.

```ignis
for (let i of 0..n) {
    sum += i;
}

for (let i: u8 of 0..=255) {     // runs 256 times
    count += 1;
}

let span = 2..7;
for (let i of span) {
    sum += i;
}
```

An inclusive range ends on its end bound even when that is the largest value of the type. An empty range, such as `5..5` or `5..0`, runs zero times. The loop variable binds by value only: `for (let i: &i32 of 0..3)` is an error (`A0232`).

### 8.7 `defer`

`defer` schedules an expression to run at scope exit. Multiple defers in the same scope execute in LIFO order (last registered, first executed). Deferred expressions run before automatic drops.

```ignis
function readFile(path: str): i32 {
    let fd: i32 = LibC::File::open(path, LibC::File::O_RDONLY);
    if (fd == -1) {
        return -1;
    }
    defer LibC::File::close(fd);

    // ... use fd ...
    return 0;
    // LibC::File::close(fd) runs here, before scope drops
}
```

Defers fire at every exit point: `return`, `break`, `continue`, and the natural end of the block.

```ignis
function example(): void {
    defer Io::println("third");
    defer Io::println("second");
    defer Io::println("first");
    // prints: first, second, third
}
```

**Restrictions:**

- The deferred expression must be `void`-typed.
- The try operator `!` is not allowed inside a deferred expression.

### 8.8 Inline assembly (`asm`)

`asm` embeds x86-64 instructions, written in Intel syntax. Its header lists the inputs, the outputs and what the instructions clobber, and its body is the instruction text with `{name}` holes:

```ignis
function readPort(port: u16): u8 {
    return asm (port in dx) -> (value: u8 in al) { in {value}, {port} };
}

function cycles(): u64 {
    asm () -> (low: u32 in eax, high: u32 in edx) {
        rdtsc
    }

    return ((high as u64) << 32) | (low as u64);
}

function bump(counter: *mut u64): void {
    asm (*counter inout mem) clobber(flags) { add qword ptr {counter}, 1 }
}
```

- An input is `expression in location`, or `expression inout location` when the instructions also write it back. An output is `name: Type in location`. A location is a register or an operand class.
- `clobber(...)` names what the instructions overwrite besides the outputs. An output list or a clobber list, once written, holds at least one entry.
- `asm` is volatile: it runs where it is written, every time. With `pure`, the instructions only compute their outputs from their inputs, so the C compiler may drop an `asm` whose outputs go unused or merge two identical ones. A `pure` asm needs an output (A0226).
- Where an expression is expected, `asm` is an expression whose value is its output, and it has at most one (A0226). At the start of a statement it is a statement that ends with its body's `}`, and each output becomes an immutable local for the rest of the block. Output names are unique (A0226).
- The body is not Ignis. `{name}` is a hole naming an operand, and `{{` and `}}` write literal braces. Because of that, the body's closing `}` cannot be directly followed by another `}`; write a space or a line break between them. `//` and `/* */` comments in the body are Ignis comments: the formatter keeps them, and the compiler drops them before the assembler sees the text.
- `pure`, `inout` and `clobber` are reserved only in their places in the header. `asm` is a keyword everywhere.

**Locations:**

| Location | Meaning |
| --- | --- |
| `rax`, `eax`, `ax`, `al` | The `a` register, at 64, 32, 16 or 8 bits. `rbx`, `rcx`, `rdx` follow the same pattern (`ebx`, `bx`, `bl`, ...). |
| `rsi`, `esi`, `si`, `sil` | The source index register. `rdi`, `edi`, `di`, `dil` name the destination index register. |
| `r8` to `r15` | The 64-bit registers. `r8d`, `r8w`, `r8b` name their 32, 16 and 8 bit parts. |
| `reg` | Any general-purpose register the compiler picks. |
| `mem` | The operand's place in memory, not a copy of it. |
| `imm` | A constant written into the instruction. Inputs only. |

`rsp`, `rbp` and their parts belong to the compiled function and cannot be named, nor can `ah`, `bh`, `ch` and `dh`. An unknown location is A0220.

**Operands:**

- An operand in a register or `imm` is an integer (`i8` to `u64`) or, in a register, a raw pointer (A0221). An output is always an integer or a raw pointer. An operand in a named register is exactly as wide as the name says: a `u64` goes in `rax`, a `u8` in `al` (A0222). An integer literal in a named register takes the unsigned type of that width.
- An `imm` input is an integer literal, possibly negative, or the name of a constant, and cannot be `inout` (A0225).
- A `mem` input is a place: a local, a field, an element, a dereferenced pointer or a `static mut` (A0225).
- An `inout` input is a place the asm may write: a mutable local, a field or element of one, or a dereferenced `*mut` pointer (A0225).
- Two inputs cannot be in the same register, and neither can two outputs (A0224). An input and an output may share one, which is how a register that is read and then overwritten is written.
- A hole names an output by its name, and an input by the variable it reads or the pointer it dereferences: `{counter}` above names `*counter`. Any other input, such as a literal or a call, has no name. A hole names exactly one operand (A0223).
- A clobber is `memory`, `flags` or a register that holds no operand, each named once (A0224). Anything else is A0220.
- The places an `asm` writes, its `inout` and `mem` inputs and the locals of a statement's outputs, cannot be borrowed while it runs.

**Memory operands need a size.** A `mem` hole stands for an address, and an instruction that cannot tell the operand size from a register, such as one with an immediate, needs it written out: `add qword ptr {counter}, 1`, not `add {counter}, 1`. Clang prints a memory operand without a size, so the second form does not assemble; GCC prints its own size and accepts the repeated one.

### 8.9 Other statements

```ignis
return;
return 42;

break;
continue;
```

## 9. Expressions

### 9.1 Literals

```ignis
42
3.14
true
false
'a'
"hello"
0xFF
0b1010
null
:ok
[1, 2, 3]
```

Template literals are covered in [Section 9.13](#913-template-literals).

Character literal notes:

- `'a'` and escapes such as `'\n'` are valid.
- Unicode escapes are valid when they resolve to one Unicode scalar value.
- Multi-byte UTF-8 encoding is allowed when the literal still represents exactly one Unicode scalar.
- Empty literals, multi-scalar literals, and surrogate escapes are rejected.

### 9.2 Atoms

An atom literal is `:` followed by an identifier.

```ignis
let state: atom = :ready;

match (state) {
    :ready -> return 1,
    :error -> return -1,
    _ -> return 0,
}
```

### 9.3 Record initialization

```ignis
let p: Point = Point { x: 1, y: 2 };
let p2 = Point { x: 3, y: 4 };     // type inferred
```

### 9.4 Calls, paths, member access, indexing

```ignis
let n: i32 = Math::add(1, 2);
let x: i32 = counter.get();
let y: i32 = values[0];
let z: i32 = identity<i32>(x);
let w = identity(x);              // type arg inferred
```

### 9.5 Operators

Arithmetic: `+ - * / %`

Comparison: `== != < > <= >=`

Logical: `&& || !`

Bitwise: `& | ^ ~ << >>`

Assignment: `= += -= *= /= %= &= |= ^= <<= >>= ~=`

A compound assignment `a op= b` assigns `a op b`. `a ~= b` assigns `a & ~b`: it clears in `a` the bits set in `b` (`flags ~= MASK`). The bitwise forms (`&= |= ^= <<= >>= ~=`) take integers only, like the binary operators they stand for.

`%` on `f32` and `f64` is the truncated remainder, C's `fmod`: the result has the sign of the left operand (`-7.5 % 2.0` is `-1.5`). A hosted build links `libm` for it; a freestanding build that uses it has to provide `fmod` (and `fmodf` for `f32`).

**Reading through a reference.** An operand of type `&T` or `&mut T` where `T` is a number, `boolean` or `char` reads as the `T` it refers to when the operator needs a value and the other operand is not a reference: the operands of arithmetic, comparison, equality and the logical operators, and the operand of unary `-`, `!` and `~`. `count > 0`, `0 < count`, `count + 1`, `-count` and `!flag` mean `*count > 0`, `0 < *count`, `*count + 1`, `-*count` and `!*flag`. An unsuffixed literal on the other side adopts the referent's type. The read does not apply where the reference itself is wanted (passing `count` to a `&mut i32` parameter keeps passing the reference), between two references (`a == b` over two `&i32` is still A0019), or for a referent that is not a scalar (a `&Record` is not read as the record, since that would copy or move it).

```ignis
function countdown(count: &mut i32): i32 {
  let mut steps: i32 = 0;

  while (count > 0) {
    count -= 1;
    steps += 1;
  }

  return steps;
}
```

**Equality on a bounded type parameter.** `==` and `!=` on two values of a type parameter `T: Eq` mean `@eq<T>(&a, &b)` and its negation: neither operand is moved, and after monomorphization the comparison uses the same strategy `@eq<T>` uses for the concrete type (primitives, `str`, `String`, records and enums that implement `Eq`). `Eq` here is the canonical `std::hash::Eq`, with or without an import; a trait of your own named `Eq` does not give the comparison. Without the bound the comparison is still A0019.

```ignis
function indexOf<T: Eq>(items: T[], value: T): i64 {
  let mut index: u64 = 0;

  while (index < items.length()) {
    if (items[index] == value) {
      return index as i64;
    }

    index += 1;
  }

  return -1;
}
```

Range: `..` `..=` (see [Section 9.14](#914-ranges))

Pipe: `|>` (left-associative, see [Section 9.12](#912-pipe-operator))

Other: cast `expr as Type`, postfix `x++`, `x--`, prefix `++x`, `--x`.

**Integer operation widths.** Arithmetic obeys the declared width of the result type, not the width C would promote to:

- `+`, `-`, `*`, unary `-` on unsigned types, and `<<` wrap modulo 2^width at every width: the result is the low `width` bits of the mathematical value, sign-decoded for signed types. `2147483647 + 1` on an `i32` is `-2147483648`, `65535 * 3` on a `u16` is `65533`, and negating the `i32` minimum wraps to itself.
- `+`, `-`, `*` and unary `-` on signed types wrap the same way at widths up to 32 bits. At 64 bits their overflow remains undefined in the emitted C and is not covered by this guarantee.
- Shift counts are masked to the shifted type's width minus one through the count's own bit pattern, at every width: `x << 32` on an `i32` shifts by 0, a count of `-1` shifts by 31, and a `u8` shift masks its count to 7.
- `>>` is arithmetic (sign fill) on signed types and logical on unsigned ones.
- Division and remainder are outside this contract: division by zero and signed minimum divided by `-1` remain undefined in the emitted C; no runtime guard is added here.
- Constant evaluation folds the same way: every operation normalizes to the declared width before the next one reads it, so `(2147483647 + 1) < 0` folds to `true`.

### 9.6 Try operator `!`

The postfix `!` operator unwraps a try-capable enum or performs an early return with the error variant.

```ignis
@lang(try)
enum Result<T, E> {
    OK(T),
    ERROR(E),
}

function divide(a: i32, b: i32): Result<i32, str> {
    if (b == 0) {
        return Result::ERROR("division by zero");
    }
    return Result::OK(a / b);
}

function compute(): Result<i32, str> {
    let x = divide(10, 2)!;   // unwrap OK value
    let y = divide(20, 4)!;   // if ERROR, early returns Result::ERROR
    return Result::OK(x + y);
}
```

**Semantics:**

`expr!` desugars to:

```ignis
match (expr) {
    SuccessVariant(value) -> value,
    FailureVariant(err) -> return FailureVariant(err),
}
```

**Requirements:**

- The expression type must be an enum marked with `@lang(try)`
- The function return type must be compatible with the expression type
- The error type must match exactly between the expression and the function's return type

**Example with Option:**

```ignis
@lang(try)
enum Option<T> {
    SOME(T),
    NONE,
}

function findUser(id: i32): Option<str> {
    if (id == 1) {
        return Option::SOME("Alice");
    }
    return Option::NONE;
}

function greetUser(id: i32): Option<str> {
    let name = findUser(id)!;  // if NONE, early returns NONE
    return Option::SOME("Hello, " + name);
}
```

### 9.7 Ternary operator

Ignis supports `cond ? thenExpr : elseExpr`.

```ignis
let x: i32 = isReady ? 1 : 0;
let y: i32 = x > 10 ? x : 10;
```

### 9.8 Cast operator

```ignis
let a: i64 = 42 as i64;
let p: *i32 = &value as *i32;
```

### 9.9 Match expressions

```ignis
let result: i32 = match (value) {
    Option::SOME(x) if x > 0 -> x,
    Option::SOME(_) -> 0,
    Option::NONE -> -1,
};
```

Arms accept expression bodies or block bodies.

### 9.10 Closure expressions

See [Section 5. Closures](#5-closures).

### 9.11 Builtin call expressions

Builtins with `@` are regular expressions and accept type args where applicable.

```ignis
let size: u64 = @sizeOf<i32>();
let ptr: *mut u8 = @pointerFromInteger<*mut u8>(addr);
let ok: boolean = @configFlag(@platform("linux"));
```

### 9.12 Pipe Operator

The pipe operator `|>` passes a value as the first argument to a function on the right-hand side. `lhs |> rhs` desugars to a call where `lhs` is prepended to the argument list.

```ignis
function double(x: i32): i32 {
    return x * 2;
}

function add(x: i32, y: i32): i32 {
    return x + y;
}

function main(): i32 {
    return 10 |> double;           // double(10) = 20
}
```

Pipes are left-associative and can be chained:

```ignis
let result = 1 |> add(2) |> add(3);  // add(add(1, 2), 3) = 6
```

#### Supported RHS forms

| RHS form | Desugar | Example |
|---|---|---|
| Bare function | `f(lhs)` | `x \|> double` |
| Namespace/static path | `Ns::f(lhs)` | `x \|> Math::square` |
| Call with extra args | `f(lhs, a, b)` | `x \|> add(10)` |
| Generic path call | `Ns::f<T>(lhs, a)` | `x \|> identity<i32>` |
| Lambda | `((p): R -> body)(lhs)` | `x \|> (n: i32): i32 -> n * 2` |
| Bare method | `obj.m(lhs)` | `x \|> list.push` |
| Method call | `obj.m(lhs, a)` | `x \|> list.insert(0)` |
| Record init (requires `_`) | `MyRec { field: lhs }` | `x \|> MyRec { value: _ }` |
| Vector literal (requires `_`) | `[lhs, a, b]` | `x \|> [_, 20, 30]` |

For method calls, the receiver (`obj`) is bound to `self` as usual, and the piped value is inserted into the explicit argument list (prepended or at the placeholder position). Placeholders work the same as with free function calls.

Record initialization and vector literals are non-callable forms — they always require a `_` placeholder to indicate where the piped value goes (error A0177 if missing).

#### Precedence

`|>` binds between `||` and the ternary `?`:

```ignis
a || b |> f       // a || (b |> f)
a |> f ? x : y    // (a |> f) ? x : y
```

#### Placeholder

`_` marks where the piped value is inserted on the RHS. It can appear at
any nesting depth within a call, record init, or vector literal:

```ignis
x |> f(1, _, 3)           // f(1, x, 3) — top-level placeholder
x |> f(g(_), 1)           // f(g(x), 1) — deep placeholder
x |> MyRec { value: _ }   // MyRec { value: x }
x |> [_, 20, 30]           // [x, 20, 30]
```

Without a placeholder in a call, the piped value is prepended as the first argument.
Only one `_` per pipe step is allowed (error A0174 if multiple). Record init and
vector literal always require `_` (error A0177 if missing).

`_` inside a lambda body or a nested pipe is not captured — it belongs to
the inner scope:

#### Evaluation order

In `lhs |> f(extra1, extra2)`, `lhs` is evaluated first, then `extra1`, then `extra2`, then the call. This follows naturally from left-to-right argument evaluation.

```ignis
trace(0) |> f(trace(1)) |> g(trace(2))
// Desugars to: g(f(trace(0), trace(1)), trace(2))
// Order: trace(0), trace(1), f(...), trace(2), g(...)
```

### 9.13 Template literals

A template literal is delimited by backticks and evaluates to an owned `String`.
`${ }` interpolates an expression into the surrounding text.

```ignis
let name: str = "ignis";
let version: i32 = 4;

let banner: String = `hello ${name} v${version}`;
let plain: String = `no interpolation`;
```

Templates may span several lines, and the newlines are part of the value.

```ignis
let block: String = `first
second ${name}`;
```

An interpolation may hold any expression, including another template.

```ignis
let nested: String = `outer ${`inner ${version}`}`;
let computed: String = `sum=${version + 1}`;
```

Escapes are the same as in a string literal, plus `` \` `` for a literal backtick
and `\${` for text that should not open an interpolation.

```ignis
let raw: String = `a \` b \${notASlot}`;   // a ` b ${notASlot}
```

#### Interpolable types

An interpolation resolves through `String::concat`, so the slot type must have a
`concat` overload: `String`, `str`, `char`, `boolean`, and every integer and
float type.

A record is interpolated through an explicit conversion.

```ignis
record Point {
    x: i32;
    y: i32;

    public toString(&self): String {
        return `(${self.x}, ${self.y})`;
    }
}

let point: Point = Point { x: 1, y: 2 };
let text: String = `point=${point.toString()}`;
```

#### Ownership

An interpolated variable, field, or element is borrowed, not moved, so it stays
usable afterwards. A temporary is passed by value.

```ignis
let owned: String = String::create("kept");

let first: String = `a=${owned}`;
let second: String = `b=${owned}`;   // owned is still live
```

A slot that already holds a reference is not borrowed a second time, so a
`&String` parameter interpolates directly.

```ignis
function render(label: &String): String {
    return `[${label}]`;
}
```


### 9.14 Ranges

`a..b` is the range from `a` up to, and not including, `b`. `a..=b` includes `b`. Both bounds are required and are integers of one type.

```ignis
let exclusive = 0..4;                    // Range<i32>: 0, 1, 2, 3
let inclusive: RangeInclusive<u8> = 0..=255;
```

**Precedence.** A range binds looser than `||` and tighter than `|>`, and is not associative: `a..b..c` is an error. `a + 1..b * 2` is `(a + 1)..(b * 2)`. `a..`, `..b` and `..=b` are rejected, since open-ended ranges are not supported.

**Element type.** The expected type decides first: `for (let i: u8 of 0..=255)` and `let r: Range<u16> = 0..8` type their literals as `u8` and `u16`. Without one, the bounds decide: a literal bound adopts the type of the other bound, and two literals are `i32`. Bounds of two different integer types are an error, and so is a bound that is not an integer (`A0231`). A literal that does not fit the element type is the usual integer overflow error.

**Values.** A range is a value of `Range<T>` or `RangeInclusive<T>` and can be bound, passed, returned and stored in a record field. `a..b` and `a..=b` are different types. `r.start` and `r.end` read its bounds, and no other member exists (`A0238`). A range has no methods. It is Copy and is never dropped.

```ignis
function total(span: Range<i32>): i32 {
    let mut sum: i32 = 0;

    for (let i of span) {
        sum += i;
    }

    return sum;
}

let n: i32 = total(1..4);       // 6
```

**`for` over a range.** See [Section 8.6](#86-for-of). An inclusive range steps with a flag instead of `<=` unless both bounds are literals and the end is below the maximum of the type, so a range ending on the maximum terminates.

**Array ranges.** A vector literal whose only element is a range, `[a..b]` or `[a..=b]`, is the array of its values:

```ignis
let digits: u8[4] = [0..4];             // [0, 1, 2, 3]
let signed: i8[256] = [-128..=127];

record Tables {
    static mut IDS: u64[3] = [1..4];    // a constant initializer, like [1, 2, 3]
}
```

The bounds must be integer literals (`A0233`), so the array has a fixed size and its values are checked at compile time. The range must not be empty (`A0236`), may hold at most 65536 elements (`A0235`), and must not be combined with other elements (`A0234`). Every value must fit the element type, which is the expected one or else the narrowest of `i32`, `i64` and `u64`. A parenthesized range, `[(0..3)]`, is an array holding one `Range`.

## 10. Pattern Syntax

Patterns are used by `match`, `if let`, `while let`, and `let else`.

Supported pattern forms:

- Wildcard: `_`
- Literal: `1`, `true`, `"x"`, `:ok`, `null`
- Binding: `name`
- Constant: `LIMIT` or `Config::LIMIT`, a name that resolves to a `const`
- Variant path: `Option::SOME(x)`
- Tuple pattern: `(x, y)`
- Or pattern: `A | B`
- Guard in match arm: `pattern if condition`

In a `match` arm, an `if let` or a `while let`, a bare name that resolves to a constant is a
constant pattern: it matches when the value equals the constant's, exactly like the qualified
form, and binds nothing. The constant has to be a value of the matched type: the same type, or
one that widens to it implicitly ([Section 4.4](#44-implicit-integer-widening)), so a `u8`
constant matches a `u64` but a negative `i32` or a `str` does not. A local variable of the same name in scope keeps the name a binding.
In `let`, `let else`, `for` and parameters a bare name always binds.

```ignis
const READY: u64 = 1;

match (state) {
    READY -> 10,   // state == READY
    other -> other, // binds `other`
}
```

Tuple patterns and tuple expressions parse, but a tuple type cannot be spelled — see
[Section 4.5](#45-type-aliases). A tuple pattern matches a tuple expression by destructuring
it element by element (`let (a, (b, c)) = (x, (y, z)) else { ... };`); no pattern name can
stand for a whole tuple, because no tuple type exists to hold one.

Example:

```ignis
match (v) {
    Option::SOME(1 | 2) -> 1,
    Option::SOME(x) if x > 2 -> x,
    _ -> 0,
}
```

## 11. Builtins and Compiler Directives

Directive builtins use `@name(...)` syntax:

```ignis
let s: u64 = @sizeOf<i32>();
let a: u64 = @alignOf<i32>();
let t: str = @typeName<i32>();

let p: *mut u8 = @pointerFromInteger<*mut u8>(addr);
let n: u64 = @integerFromPointer(p);

@panic("fatal");
```

Common directive builtins:

- `@configFlag`
- `@compileError`
- `@sizeOf`, `@alignOf`, `@typeName` (with `Self`, inside a method: the type the method belongs to, or each implementer of a trait default; a type parameter prints the concrete type of each instantiation, `@typeName<T>()` in `nameOf<i32>()` is `"i32"`)
- `@bitCast`, `@pointerCast`, `@integerFromPointer`, `@pointerFromInteger`
- `@read`, `@write`, `@readVolatile`, `@writeVolatile`
- `@atomicLoad`, `@atomicStore`, `@atomicRmw`, `@atomicCompareExchange`, `@fence`
- `@zeroed`, `@splat`
- `@sliceFromParts`
- `@dropInPlace`, `@dropGlue`
- `@hash`, `@eq`
- `@panic`, `@trap`, `@unreachable`
- `@maxOf`, `@minOf`

`@eq<T>(a, b)` supports integer primitives, `boolean`, `char`, `str`, and records or enums that declare `@implements(Eq)` with an `equals(&self, other: &T): boolean` method. Any other `T` is an error (A0246). A generic `@eq<T>` is judged for each concrete `T` it is instantiated with.

## 12. Semantics Summary

- `if` and `while` conditions must be parenthesized.
- `let` conditions are valid in conditional contexts and chain naturally with `&&`.
- `let` conditions in `||` expressions are rejected.
- `let else` requires an `else` branch that always diverges.
- `let name = value else` is shorthand for try-capable enums only; non-try values are rejected (`A0187`).
- `let` declarations support type inference: `let x = expr;` infers the type from the initializer. Deferred inference (`let mut x;` resolved on first assignment) is also supported.
- Numeric literals coerce to the expected type if the value fits.
- Same-sign integers widen implicitly (`u8` → `u32`, `i8` → `i64`). Mixed-sign requires an explicit cast.
- `defer expr;` schedules `expr` to run at scope exit in LIFO order, before automatic drops. The expression must be `void`-typed and cannot use the try operator.
- Extension methods can be defined on supported target types with `@extension(...)`.
- Calling mutating methods (or mut extensions) requires a mutable receiver.
- Non-Copy types are moved on assignment and function call; use-after-move is a compile-time error.
- `@implements(Drop)` types are automatically dropped at scope exit; double-drop is a compile-time error.
- The pipe operator `|>` desugars to a function call with the LHS as the first argument. It supports bare functions, namespace paths, calls with extra args, generic calls, lambdas, and instance method calls. The `_` placeholder controls argument insertion position.
- The try operator `expr!` unwraps a try-capable enum (marked with `@lang(try)`) or performs early return with the error variant. The function return type must be compatible.
- User-defined trait checks target records, enums and extension blocks.
- `a..b` and `a..=b` are values of `Range<T>` and `RangeInclusive<T>`; `for (i of a..b)` is a counted loop and `[a..b]` over literal bounds is an array of the values.
- `T[]` is the slice type: a pointer-and-length view over elements of `T`. A fixed array coerces to a slice of the same element type. Callers must keep the backing storage valid; the current selfhost borrow checker does not track slice-view lifetimes. Dynamic vectors come from `std::vector::Vector<T>`, not from type syntax.
- Use `str` for primitive string slices; there is no `string` type keyword in current syntax.

## 13. Minimal Complete Example

```ignis
import Io from "std::io";

@lang(try)
enum Maybe {
    SOME(i32),
    NONE,
}

function maybePositive(value: i32): Maybe {
    if (value > 0) {
        return Maybe::SOME(value);
    }
    return Maybe::NONE;
}

function double(x: i32): i32 {
    return x * 2;
}

function process(value: i32): Maybe {
    let v = maybePositive(value)!;  // unwrap or early return NONE
    return Maybe::SOME(v * 2);
}

function main(): i32 {
    let result = process(42);
    
    match (result) {
        Maybe::SOME(v) -> {
            let final = v |> double |> (n: i32): i32 -> n + 1;
            Io::println("ok");
            return final;
        },
        Maybe::NONE -> {
            Io::println("error");
            return -1;
        },
    }
}
```
