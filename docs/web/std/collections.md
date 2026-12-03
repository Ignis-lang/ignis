---
title: Vector and HashMap
description: Everyday operations on Vector and HashMap, numeric aggregates, counting, sorting and method chains.
section: std
order: 7
status: stable
---

`Vector<T>` and `HashMap<K, V>` cover most day-to-day collection work. This page shows the common
operations side by side and ends with one worked example. For choosing between arrays, `Vector`,
`HashMap`, `HashSet` and `BitSet`, see [data structures](/docs/std/data-structures). For text, see
[strings](/docs/std/strings).

## Vector

Create one with `Vector::new<T>()`, add with `push`, and read with `get`, which returns an
`Option<&T>` so an out-of-range index is a case you handle.

```ignis
import Io from "std::io";

function main(): i32 {
    let mut values: Vector<i32> = Vector::new<i32>();
    values.push(30);
    values.push(10);
    values.push(20);

    Io::println(String::create(values.length())); // 3

    let first: Option<&i32> = values.get(0);
    Io::println(String::create(*first.unwrap())); // 30

    let missing: Option<&i32> = values.get(9);
    Io::println(missing.isNone() ? "no element" : "element"); // no element

    return 0;
}
```

### Which methods consume the vector

Most methods borrow the vector. A few take it by value, so the variable cannot be used afterwards.
That is what lets them return a vector without copying, which matters for element types such as
`String`.

| Method | Receiver | Result |
| --- | --- | --- |
| `length()`, `isEmpty()`, `get(index)` | `&self` | Reads |
| `push`, `pop`, `set`, `clear`, `sort` | `&mut self` | Changes the vector in place |
| `map`, `fold`, `any`, `all`, `count`, `findIndex`, `forEach` | `&self` | Leaves the vector usable |
| `filter`, `reduce`, `take`, `sorted` | `self` | **Consumes** the vector |

`sort` sorts in place and returns nothing. `sorted` consumes the vector, sorts it and returns it,
so it fits in a chain. Both take a comparison that returns a negative number, zero or a positive
number.

```ignis
import Io from "std::io";

function main(): i32 {
    let mut values: Vector<i32> = Vector::new<i32>();
    values.push(30);
    values.push(10);
    values.push(20);

    values.sort((a: &i32, b: &i32): i32 -> { return *a - *b; });
    Io::println(String::create(*values.get(0).unwrap())); // 10

    let descending: Vector<i32> = values.sorted((a: &i32, b: &i32): i32 -> { return *b - *a; });
    // `values` was moved into `sorted`; use `descending` from here on.
    let top: Vector<i32> = descending.take(2);
    Io::println(String::create(top.length())); // 2
    Io::println(String::create(*top.get(0).unwrap())); // 30

    return 0;
}
```

`take(n)` keeps the first `n` elements and drops the rest. When `n` is at least the length, it
keeps everything.

### Transforming and querying

```ignis
import Io from "std::io";

function main(): i32 {
    let mut values: Vector<i32> = Vector::new<i32>();
    values.push(1);
    values.push(2);
    values.push(3);
    values.push(4);

    let doubled: Vector<i32> = values.map((x: &i32): i32 -> { return *x * 2; });
    let total: i32 = values.fold<i32>(0, (acc: i32, x: &i32): i32 -> { return acc + *x; });
    let hasLarge: boolean = values.any((x: &i32): boolean -> { return *x > 3; });
    let allPositive: boolean = values.all((x: &i32): boolean -> { return *x > 0; });
    let evens: u64 = values.count((x: &i32): boolean -> { return *x % 2 == 0; });
    let firstEven: Option<u64> = values.findIndex((x: &i32): boolean -> { return *x % 2 == 0; });

    Io::println(String::create(doubled.length())); // 4
    Io::println(String::create(total)); // 10
    Io::println(hasLarge ? "yes" : "no"); // yes
    Io::println(allPositive ? "yes" : "no"); // yes
    Io::println(String::create(evens)); // 2
    Io::println(String::create(firstEven.unwrap())); // 1

    return 0;
}
```

`map` and `fold` borrow the elements and leave `values` usable. `fold<U>` takes the starting value
and the step; its result type `U` can differ from the element type.

`filter` and `reduce` consume the vector, because they move elements out instead of copying them:

```ignis
import Io from "std::io";

function main(): i32 {
    let mut words: Vector<String> = Vector::new<String>();
    words.push(String::create("alpha"));
    words.push(String::create(""));
    words.push(String::create("beta"));

    let nonEmpty: Vector<String> = words.filter((word: &String): boolean -> {
        return word.length() > 0;
    });
    // `words` was moved into `filter`.
    Io::println(String::create(nonEmpty.length())); // 2

    let longest: Option<String> = nonEmpty.reduce((best: String, word: &String): String -> {
        return word.length() > best.length() ? word.clone() : best;
    });
    Io::println(longest.unwrap()); // alpha

    return 0;
}
```

`reduce` starts from the first element and returns `NONE` for an empty vector. Use
`fold` when you want an explicit starting value.

### Sum, product, min, max and average

These are free functions rather than methods, one overload per numeric type (`i8` to `i64`, `u8`
to `u64`, `f32`, `f64`). They borrow the vector.

| Function | Result | Empty vector |
| --- | --- | --- |
| `sum(&values)` | The element type | `0` |
| `product(&values)` | The element type | `1` |
| `min(&values)` | `Option<T>` | `NONE` |
| `max(&values)` | `Option<T>` | `NONE` |
| `average(&values)` | `Option<f64>` | `NONE` |

`sum` and `product` use ordinary arithmetic, so they can overflow like `+` and `*` do.

```ignis
import Io from "std::io";

function main(): i32 {
    let mut values: Vector<i32> = Vector::new<i32>();
    values.push(4);
    values.push(8);
    values.push(6);

    Io::println(String::create(sum(&values))); // 18
    Io::println(String::create(product(&values))); // 192
    Io::println(String::create(min(&values).unwrap())); // 4
    Io::println(String::create(max(&values).unwrap())); // 8
    Io::println(String::create(average(&values).unwrap())); // 6

    let none: Vector<i32> = Vector::new<i32>();
    Io::println(average(&none).isNone() ? "no average" : "average"); // no average

    return 0;
}
```

### Searching by value, and arrays and slices

`indexOf`, `lastIndexOf` and `contains` compare elements with `Eq`, and a `Vector<T>` method cannot
add that bound to `T`. They are free functions on a vector (`indexOf(&values, 5)`, which needs the
type argument written, `indexOf<i32>(&values, 5)`), and methods on fixed arrays (`T[N]`) and
slices (`T[]`). `values.toSlice().indexOf(5)` is the same search through the slice.

Fixed arrays and slices also have the read-only methods `findIndex`, `any`, `all`, `count` and
`get(index)`, named and behaving like the `Vector` ones. They need no bound on the element type.
Searches return `Option<u64>`.

```ignis
import Io from "std::io";

const COLORS: char[6] = ['r', 'o', 'y', 'g', 'b', 'v'];

function main(): i32 {
    let target: u64 = COLORS.indexOf('g').unwrap();
    Io::println(String::create(target)); // 3
    Io::println(COLORS.indexOf('x').isNone() ? "not a color" : "color"); // not a color
    Io::println(COLORS.contains('v') ? "has v" : "no v"); // has v

    let numbers: i32[5] = [4, 7, 4, 9, 4];
    Io::println(String::create(numbers.lastIndexOf(4).unwrap())); // 4
    Io::println(String::create(numbers.count((x: &i32): boolean -> { return *x == 4; }))); // 3

    let mut values: Vector<i32> = Vector::new<i32>();
    values.push(5);
    values.push(6);
    Io::println(String::create(indexOf<i32>(&values, 6).unwrap())); // 1
    Io::println(String::create(*values.toSlice().get(0).unwrap())); // 5

    return 0;
}
```

## HashMap

`HashMap<K, V>` needs keys that implement `Hash` and `Eq`. The integer types, `boolean`, `char`,
`str` and `String` do, and a `String` key matches by content: two strings built separately with the
same text are the same key. For your own key type, define a record as in
[data structures](/docs/std/data-structures). `insert` returns the previous value as an `Option`, and
`get` and `getMut` return an `Option` of a reference.

```ignis
import Io from "std::io";
import HashMap from "std::collections";

function main(): i32 {
    let mut names: HashMap<i32, String> = HashMap::new<i32, String>();
    names.insert(1, String::create("apples"));
    names.insert(2, String::create("pears"));

    Io::println(names.get(&1).unwrap().toStr()); // apples

    let replaced: Option<String> = names.insert(2, String::create("plums"));
    Io::println(replaced.unwrap()); // pears

    let mut stock: HashMap<i32, i32> = HashMap::new<i32, i32>();
    stock.insert(1, 5);

    if (let Option::SOME(count) = stock.getMut(&1)) {
        count += 10;
    }
    Io::println(String::create(*stock.get(&1).unwrap())); // 15

    Io::println(stock.get(&9).isNone() ? "no item 9" : "item 9"); // no item 9
    Io::println(String::create(names.length())); // 2

    return 0;
}
```

A `String` key works the same way. Lookups take a reference to any string with the same content:

```ignis
import Io from "std::io";
import HashMap from "std::collections";

function main(): i32 {
    let mut stock: HashMap<String, i32> = HashMap::new<String, i32>();
    stock.insert(String::create("apples"), 5);

    let mut name: String = String::create("app");
    name.push(&String::create("les"));
    Io::println(String::create(*stock.get(&name).unwrap())); // 5

    return 0;
}
```

### Counting

`getOrInsert(key, default)` returns a mutable reference to the stored value, inserting `default`
first when the key is absent. That makes counting a single statement:

```ignis
import Io from "std::io";
import HashMap from "std::collections";

function main(): i32 {
    let mut input: Vector<i32> = Vector::new<i32>();
    input.push(4);
    input.push(7);
    input.push(4);
    input.push(9);
    input.push(7);
    input.push(4);
    let mut counts: HashMap<i32, i32> = HashMap::new<i32, i32>();

    for (let number of &input) {
        counts.getOrInsert(number, 0) += 1;
    }

    Io::println(String::create(*counts.get(&4).unwrap())); // 3
    Io::println(String::create(*counts.get(&7).unwrap())); // 2

    return 0;
}
```

The same code written with a `&mut` local, which is useful when you do more than one thing with the
count:

```ignis
import Io from "std::io";
import HashMap from "std::collections";

function main(): i32 {
    let mut input: Vector<i32> = Vector::new<i32>();
    input.push(4);
    input.push(7);
    input.push(4);
    input.push(9);
    input.push(7);
    input.push(4);
    let mut counts: HashMap<i32, i32> = HashMap::new<i32, i32>();

    for (let number of &input) {
        let count: &mut i32 = counts.getOrInsert(number, 0);
        count += 1;
    }

    Io::println(String::create(*counts.get(&4).unwrap())); // 3

    return 0;
}
```

A reference returned by `getOrInsert` is valid until the next change to the map, so use it right
away.

### Getting the pairs out

A map has no order, so to sort, print or take the top entries you first turn it into a
`Vector<Entry<K, V>>`. An `Entry` is a record with a public `key` and `value`. There are three ways
to do it:

| Form | Map afterwards | Works for |
| --- | --- | --- |
| `map.intoEntries()` | **Consumed** | Any `K` and `V`; the keys and values are moved |
| `entries(&map)` | Still usable | Only when `K` and `V` are `Copy`; the pairs are copied |
| `map.forEach((key: &K, value: &V): void -> ...)` | Still usable | Any `K` and `V`; no vector is built |

```ignis
import Io from "std::io";
import Entry, HashMap, entries from "std::collections";

function main(): i32 {
    let mut map: HashMap<i32, i32> = HashMap::new<i32, i32>();
    map.insert(1, 10);
    map.insert(2, 20);

    let mut total: i32 = 0;
    map.forEach((key: &i32, value: &i32): void -> {
        total += *value;
    });
    Io::println(String::create(total)); // 30

    let copied: Vector<Entry<i32, i32>> = entries(&map);
    Io::println(String::create(copied.length())); // 2

    let moved: Vector<Entry<i32, i32>> = map.intoEntries();
    // `map` was consumed by `intoEntries`.
    Io::println(String::create(moved.length())); // 2

    return 0;
}
```

The order of `forEach`, `entries` and `intoEntries` is unspecified and can change as the map grows.
Sort the result when the order matters.

## Chains and the pipe

Methods chain with `.` and the receiver is consumed or borrowed according to the table above.
`sorted` exists so that a sort can sit in the middle of a chain.

```ignis
import Io from "std::io";
import Entry, HashMap from "std::collections";

function main(): i32 {
    let mut map: HashMap<i32, i32> = HashMap::new<i32, i32>();
    map.insert(1, 10);
    map.insert(2, 30);
    map.insert(3, 20);

    let total: i32 = map.intoEntries()
        .sorted((a: &Entry<i32, i32>, b: &Entry<i32, i32>): i32 -> { return b.value - a.value; })
        .take(2)
        .fold<i32>(0, (acc: i32, entry: &Entry<i32, i32>): i32 -> { return acc + entry.value; });

    Io::println(String::create(total)); // 50

    return 0;
}
```

The pipe `|>` passes the left side as the first argument of the function on the right. A method can
be named as `Type::method`, so it works there too. The receiver adapts to the method: a `self` method
moves the value in, a `&self` method borrows it, and a `&mut self` method borrows it mutably, in
which case the value must be a mutable variable.

```ignis
import Io from "std::io";
import Entry, HashMap from "std::collections";

function byValueDescending(a: &Entry<i32, i32>, b: &Entry<i32, i32>): i32 {
    return b.value - a.value;
}

function main(): i32 {
    let mut map: HashMap<i32, i32> = HashMap::new<i32, i32>();
    map.insert(1, 10);
    map.insert(2, 30);
    map.insert(3, 20);

    let top: Vector<Entry<i32, i32>> = map.intoEntries()
        |> Vector::sorted(byValueDescending)
        |> Vector::take(2);

    Io::println(String::create(top.length())); // 2
    Io::println(String::create(top.get(0).unwrap().key)); // 2

    return 0;
}
```

`Vector::take(top, 2)` and `top |> Vector::take(2)` are the same call; the type arguments come from
the receiver. `map |> HashMap::intoEntries` works the same way, with no parentheses when there are no
extra arguments.

## Example: the three most frequent numbers

Count each number, turn the map into entries, sort by count, keep three, and read them back. The
counts here are all different, so the order is fixed; when two counts tie, `sort` does not promise
which entry comes first, so add a second key to the comparison if you need a stable result.

```ignis
import Io from "std::io";
import Entry, HashMap from "std::collections";

function main(): i32 {
    let mut input: Vector<i32> = Vector::new<i32>();
    input.push(4);
    input.push(7);
    input.push(4);
    input.push(9);
    input.push(7);
    input.push(4);
    input.push(1);
    input.push(7);
    input.push(4);
    input.push(9);
    input.push(2);

    let mut counts: HashMap<i32, i32> = HashMap::new<i32, i32>();
    for (let number of &input) {
        counts.getOrInsert(number, 0) += 1;
    }

    let top: Vector<Entry<i32, i32>> = counts.intoEntries()
        |> Vector::sorted((a: &Entry<i32, i32>, b: &Entry<i32, i32>): i32 -> {
            return b.value - a.value;
        })
        |> Vector::take(3);

    for (let entry: &Entry<i32, i32> of &top) {
        Io::println(String::create(entry.key).concat(" appears ").concat(entry.value).concat(" times"));
    }
    // 4 appears 4 times
    // 7 appears 3 times
    // 9 appears 2 times

    return 0;
}
```

## Where to go next

Reading input usually starts with [strings](/docs/std/strings): `lines()`, `split` and `parse` produce
the numbers that feed these collections.
