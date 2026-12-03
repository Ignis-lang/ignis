---
title: Generics
description: Type parameters on functions, records, enums and aliases, and how the compiler specializes them.
section: language
order: 4
status: stable
---

Functions, records, enums and type aliases all take type parameters.

```ignis
function identity<T>(value: T): T {
    return value;
}

record Box<T> {
    public value: T;
}

type Handler<T> = (T) -> void;
```

## Inference at the call site

A type argument is inferred from the arguments when it can be, and written explicitly when you want
a different one.

```ignis
function identity<T>(value: T): T {
    return value;
}

function main(): i32 {
    let x = identity(42);
    let y = identity<i64>(42);

    return x;
}
```

## Bounds

```ignis
trait Weigh {
    weigh(&self): i32;
}

function total<T: Weigh>(value: &T): i32 {
    return value.weigh();
}
```

A type parameter can be bounded by one or more traits, joined with `&`. Every instantiation has to
satisfy every bound, whether the type argument is written or inferred, and whether the generic is
a function, a method, a record or an enum:

- A record or enum satisfies a bound by naming the trait in `@implements`. Having methods with the
  right names is not enough.
- A type parameter satisfies a bound only when it declares the same bound itself.
- `Eq` and `Hash` are satisfied by the integer primitives, `boolean`, `char` and `str`, and `Copy`
  by every Copy type, since primitives have no declaration to write `@implements` on.
- A value of a type parameter bounded by `Eq` supports `==` and `!=`, which mean `@eq<T>(&a, &b)`
  and its negation. `Eq` is the standard `std::hash::Eq` whether or not you import it; a trait of
  your own named `Eq` does not give the comparison. Without the bound they are an error (A0019).
- `Send` and `Sync` are judged from the type's structure, or taken from an `@implements(Send)` /
  `@implements(Sync)` declaration. A closure bound to a `Send` or `Sync` parameter is judged by
  what it captures (A0252); any other function value is rejected (A0253).

A type argument that misses a bound is an error (A0247).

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

## Instantiating a generic type

```ignis
record Box<T> {
    public value: T;
}

function main(): i32 {
    let b: Box<i32> = Box { value: 42 };

    return b.value;
}
```

## Monomorphization

Generics are not erased and they are not boxed. Before any C is emitted, the compiler specializes
every instantiation into a concrete copy: `Box<i32>` and `Box<f64>` become two distinct C structs,
and `identity<i32>` and `identity<i64>` become two functions.

Two consequences worth knowing:

- There is no runtime cost to a type parameter, and no dynamic dispatch hiding behind one.
- A generic that is never instantiated emits no code at all, so a type error inside it still has to
  be caught by the checker rather than by codegen.

After that pass no type parameter survives anywhere in the program. If you are reading compiler
output and find one, that is a bug in the compiler, not a feature of the language.

## Type aliases

An alias can be generic too, and it is transparent: it names an existing type rather than creating
a new one.

```ignis
type Id = i32;
type Handler<T> = (T) -> void;
```

`Shared<Store>` is `Arc<Mutex<Store>>` everywhere you write it, method calls included, and the
bounds of `Arc` and `Mutex` still apply to `Store`. That alias is already in the standard library:
`std::sync` exports `Shared<T>` as `Arc<Mutex<T>>`, so import it instead of declaring your own.
