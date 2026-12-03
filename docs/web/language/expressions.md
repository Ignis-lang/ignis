---
title: Expressions and operators
description: Literals, the operator set, casts, the try operator and the pipe.
section: language
order: 10
status: stable
---

## Literals

```ignis
function examples(): i32 {
    let a: i32 = 42;
    let b: f64 = 3.14;
    let c: boolean = true;
    let d: char = 'a';
    let e: str = "hello";
    let f: i32 = 0xFF;
    let g: i32 = 0b1010;
    let h: atom = :ok;
    let i: i32[3] = [1, 2, 3];

    return a;
}
```

A numeric literal adapts to the type the context asks for, as long as the value fits: `let a: u8 =
255;` is fine and `let x: u8 = 256;` is a compile-time error. Float literals move between `f32` and
`f64` the same way.

Same-sign integers widen implicitly — `u8` through `u64`, `i8` through `i64` — so assigning a `u8`
to a `u32` needs no cast. Crossing signs does: `u8` to `i32` requires an explicit `as`.

## Template literals

A backtick literal builds an owned `String`, and `${ }` drops an expression into the surrounding
text.

```ignis
let banner: String = `hello ${name} v${version}`;
```

See [Template literals](/language/template-literals) for slots, escapes, what a slot accepts, and
why interpolating a variable does not move it.

## Operators

| Group | Operators |
| --- | --- |
| Arithmetic | `+` `-` `*` `/` `%` |
| Comparison | `==` `!=` `<` `>` `<=` `>=` |
| Logical | `&&` `\|\|` `!` |
| Bitwise | `&` `\|` `^` `~` `<<` `>>` |
| Assignment | `=` `+=` `-=` `*=` `/=` `%=` `&=` `\|=` `^=` `<<=` `>>=` |
| Increment | `x++` `x--` `++x` `--x` |
| Cast | `expr as Type` |
| Pipe | `\|>` |
| Try | `expr!` |
| Ternary | `cond ? a : b` |

`==` and `!=` apply to numbers, `boolean`, `char`, atoms, pointers, payload-free enums of the same
enum, and `str`. Two `str` values compare by content: the bytes up to the first NUL, not their
addresses. Other types, including `String` and records, have no `==`; compare them with a method
such as `equals`. The exception is a type parameter bounded by `Eq` (`T: Eq`), whose values
compare with `==` and `!=` as `@eq<T>(&a, &b)` does.

### Reading through a reference

A `&T` or `&mut T` over a number, `boolean` or `char` reads as the value it refers to in
arithmetic, comparison, equality and logical operands and under unary `-`, `!` and `~`, as long
as the other operand is not a reference:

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

The reference itself is still what you get where a reference is expected (passing `count` on to
a `&mut i32` parameter), two references are not compared by what they refer to, and a reference
to a record is not read as the record.

## Casts

```ignis
function main(): i32 {
    let value: i32 = 42;
    let a: i64 = 42 as i64;
    let p: *i32 = &value as *i32;

    return a as i32;
}
```

## The try operator

Postfix `!` unwraps the success variant of a `@lang(try)` enum, or returns the failure variant from
the enclosing function.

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
    let x = divide(10, 2)!;
    let y = divide(20, 4)!;

    return Result::OK(x + y);
}
```

`expr!` is shorthand for a match: the success arm yields the payload, the failure arm returns the
failure variant unchanged. Three conditions have to hold — the expression's type is a `@lang(try)`
enum, the function's return type is compatible with it, and the error type matches exactly. That
last one is the usual reason a `!` refuses to compile.

## The pipe operator

`lhs |> rhs` passes the left value as the first argument to the call on the right, and it is
left-associative.

```ignis
import Io from "std::io";

function add(x: i32, y: i32): i32 {
    return x + y;
}

function main(): i32 {
    add(2, 3)
        |> String::create
        |> Io::println;

    return 0;
}
```

An instance method can be named as `Type::method` and called like a function whose first
argument is the receiver, directly or through the pipe. `Type::method(value, args)` and
`value |> Type::method(args)` mean `value.method(args)`, and the receiver adapts to the method:
`self` moves the value, `&self` borrows it, `&mut self` borrows it mutably (so the value has to
be a mutable place). A generic type infers its type arguments from the receiver. A name that is
both a static and an instance method stays the static one, and a method named this way is only
callable: `let f = Vector::take;` is not supported.

```ignis
import Io from "std::io";

function main(): i32 {
    let mut values: Vector<i32> = Vector::new<i32>();
    values |> Vector::push(1);
    Vector::push(values, 2);
    Vector::push(values, 3);

    let count: u64 = values |> Vector::take(2) |> Vector::length;
    Io::println(`${count}`);

    return 0;
}
```

## Ternary

```ignis
function pick(x: i32, isReady: boolean): i32 {
    let a: i32 = isReady ? 1 : 0;
    let b: i32 = x > 10 ? x : 10;

    return a + b;
}
```
