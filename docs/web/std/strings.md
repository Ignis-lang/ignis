---
title: Strings
description: Building, splitting, searching, trimming and parsing text with String, str and char.
section: std
order: 6
status: stable
---

Most text work is a short chain of `String` methods. This page lists the common ones, grouped by
what you want to do. The API reference has every signature; the
[data structures overview](/docs/std/data-structures) explains when to pick `String` over `str`.

| Type | What it is | Use it for |
| --- | --- | --- |
| `str` | Immutable UTF-8 text, such as a literal | Passing text you do not own or change |
| `String` | Owned, growable UTF-8 buffer | Everything that builds, splits or stores text |
| `char` | One Unicode scalar, written `'a'` | A single character, as in `'a'` or `','` |

`String::create("text")` copies a `str` into a `String`. `text.toStr()` borrows a `String` as a
`str` without copying. Methods that return text always return a new `String`.

## Building text

`pushStr`, `pushChar` and `push` append to a string you own. `concat` leaves the receiver alone and
returns a new string, so calls chain.

```ignis
import Io from "std::io";

function main(): i32 {
    let mut line: String = String::create("total");
    line.pushStr(": ");
    line.pushChar('#');
    line.push(&String::create(42));
    Io::println(line.toStr()); // total: #42

    let message: String = String::create("x = ").concat(7).concat(", ready: ").concat(true);
    Io::println(message.toStr()); // x = 7, ready: true

    let mut rule: String = String::new();
    rule.pushRepeated("=-", 3);
    Io::println(rule.toStr()); // =-=-=-

    return 0;
}
```

| Method | Receiver | Appends or returns |
| --- | --- | --- |
| `pushStr(s: str)` | `&mut self` | Appends a `str` |
| `pushChar(c: char)` | `&mut self` | Appends one character |
| `push(other: &String)` | `&mut self` | Appends another `String` |
| `pushRepeated(text: str, count: u64)` | `&mut self` | Appends `text` `count` times |
| `concat(value)` | `&self` | A new `String`; `value` can be a `str`, `char`, `boolean`, `&String`, or any number |

`String::create(value)` also turns a number into its decimal text.

## Splitting

`split` returns a `Vector<String>` and has three forms. The separator never appears in the pieces.
Adjacent separators produce empty pieces, and a trailing separator produces a trailing empty piece.

| Form | Splits at |
| --- | --- |
| `split(',')` | Every occurrence of a `char` |
| `split((c: char): boolean -> ...)` | Every Unicode scalar for which the predicate is `true` |
| `split((b: u8): boolean -> ...)` | Every byte for which the predicate is `true`, with no UTF-8 decoding |

```ignis
import Io from "std::io";

function main(): i32 {
    let csv: String = String::create("alice,bob,,carol");

    let fields: Vector<String> = csv.split(',');
    Io::println(String::create(fields.length())); // 4

    let words: Vector<String> = String::create("a b\tc").split((c: char): boolean -> {
        return c == ' ' || c == '\t';
    });
    Io::println(String::create(words.length())); // 3

    let bytes: Vector<String> = csv.split((b: u8): boolean -> {
        return b == 44;
    });
    Io::println(String::create(bytes.length())); // 4

    for (let field: &String of &fields) {
        Io::println(field.toStr());
    }
    // alice
    // bob
    //
    // carol

    return 0;
}
```

Two details about the loop: iterating a `Vector<String>` needs the explicit `&String` type, because
`String` is not `Copy`; and `Io::println` takes a `String` by value or a `str`, so a borrowed
string goes through `toStr()`.

## Searching

`find` and `findLast` return `Option<u64>`: the **byte offset** of the first or last match, or
`NONE`. Each takes a `char` or a predicate over `char`. `substringBytes(start, end)` cuts a piece
back out with those offsets.

```ignis
import Io from "std::io";

function main(): i32 {
    let entry: String = String::create("key=value");

    let equals: Option<u64> = entry.find('=');
    Io::println(String::create(equals.unwrap())); // 3

    let key: String = entry.substringBytes(0, equals.unwrap());
    let value: String = entry.substringBytes(equals.unwrap() + 1, entry.length());
    Io::println(key.toStr()); // key
    Io::println(value.toStr()); // value

    let path: String = String::create("/usr/local/bin");
    let lastSlash: Option<u64> = path.findLast('/');
    Io::println(String::create(lastSlash.unwrap())); // 10

    let digit: Option<u64> = path.find((c: char): boolean -> {
        return c >= '0' && c <= '9';
    });
    Io::println(digit.isNone() ? "no digit" : "has digit"); // no digit

    return 0;
}
```

Offsets count bytes, not characters. In `"año nuevo"` the first space is at offset 4 because `ñ`
takes two bytes. `length()` is also a byte count.

`findByte` and `findLastByte` are the byte-predicate versions. `indexOf(&String)` finds a substring and
`contains`, `startsWith` and `endsWith` answer yes or no.

## Trimming

| Method | Removes |
| --- | --- |
| `trimAsciiWhitespace()` | Leading and trailing space, `\n`, `\r` and `\t` |
| `trimWhere((c: char): boolean -> ...)` | Leading and trailing characters the predicate accepts |
| `trimWhere((b: u8): boolean -> ...)` | The same, byte by byte |

Both return a new `String`.

```ignis
import Io from "std::io";

function main(): i32 {
    let padded: String = String::create("  \t hello \r\n");
    Io::println(padded.trimAsciiWhitespace().toStr()); // hello

    let banner: String = String::create("-- hola --");
    let title: String = banner.trimWhere((c: char): boolean -> {
        return c == '-' || c == ' ';
    });
    Io::println(title.toStr()); // hola

    return 0;
}
```

## Lines

`lines()` splits on `\n` and returns a `Vector<String>`. It handles the two things that usually
bite when reading a file:

- A `\r` right before a `\n` is dropped, so Windows files give the same lines.
- The empty line after a final `\n` is not a line. Empty lines elsewhere stay.

| Text | Lines |
| --- | --- |
| `"a\nb\n"` | `a`, `b` |
| `"a\r\nb"` | `a`, `b` |
| `"a\n\nb"` | `a`, an empty line, `b` |
| `""` | none |

```ignis
import Io from "std::io";

function main(): i32 {
    let input: String = String::create("first\r\nsecond\n\nfourth\n");
    let lines: Vector<String> = input.lines();
    Io::println(String::create(lines.length())); // 4

    for (let line: &String of &lines) {
        Io::println(line.toStr());
    }
    // first
    // second
    //
    // fourth

    return 0;
}
```

## Characters

`toScalars()` decodes the text into a `Vector<char>` with one entry per Unicode scalar. Use it when
you need to index or reverse characters.

```ignis
import Io from "std::io";

function main(): i32 {
    let text: String = String::create("añ😀");
    let scalars: Vector<char> = text.toScalars();
    Io::println(String::create(text.length())); // 7
    Io::println(String::create(scalars.length())); // 3

    return 0;
}
```

`toVectorChars()` and `toChars()` are deprecated, and their name is misleading: they give one
`char` per **byte** without decoding UTF-8, so `"é"` becomes two entries. Use `toScalars()` for
characters and `toBytes()` for bytes.

To visit characters without building a vector, `forEach((c: char): void -> ...)` calls the
function once per scalar, and `map((c: char): char -> ...)` returns a transformed copy.

## Parsing numbers

A number read from text is a `Result<T, ParseError>`. There are three equivalent spellings; pick
the one that reads best where you are.

| Spelling | Input |
| --- | --- |
| `line.parse<i32>()` | A `String` |
| `Number::parse<i32>("42")` | A `str` |
| `Number::parse<i32>('7')` | A single `char`: the digit's value, `7`, not its character code |
| `i32::parse("42")` | A `str`, on the numeric type itself |

`T` can be any integer type, `f32` or `f64`. The text must be exactly the number. Surrounding
whitespace is an error, so trim first when the source is not clean. `lines()` already removes the
`\r` of a CRLF file.

```ignis
import Io from "std::io";

function main(): i32 {
    let line: String = String::create("538");

    let a: Result<i32, ParseError> = line.parse<i32>();
    let b: Result<i32, ParseError> = Number::parse<i32>("538");
    let c: Result<i32, ParseError> = i32::parse("538");
    let d: Result<i32, ParseError> = Number::parse<i32>('7');
    let e: Result<f64, ParseError> = String::create("2.5").parse<f64>();

    Io::println(String::create(a.unwrap())); // 538
    Io::println(String::create(b.unwrap())); // 538
    Io::println(String::create(c.unwrap())); // 538
    Io::println(String::create(d.unwrap())); // 7
    Io::println(String::create(e.unwrap())); // 2.5

    return 0;
}
```

### When parsing fails

`ParseError` says why, and there are three cases:

| Case | Meaning | Example |
| --- | --- | --- |
| `EMPTY` | The text is empty | `""` |
| `INVALID_CHARACTER(offset)` | The text stops matching a number at byte `offset`. The offset equals the length when the text ends too early | `"12x"` gives `INVALID_CHARACTER(2)`; `"-"` gives `INVALID_CHARACTER(1)` |
| `OUT_OF_RANGE` | A well-formed number the type cannot hold | `"300"` as a `u8` |

Handle the result with `match` when each case needs its own response:

```ignis
import Io from "std::io";

function describe(text: str): String {
    return match (u8::parse(text)) {
        Result::OK(value) -> String::create("ok ").concat(value),
        Result::ERROR(ParseError::EMPTY) -> String::create("empty"),
        Result::ERROR(ParseError::INVALID_CHARACTER(offset)) ->
            String::create("bad character at ").concat(offset),
        Result::ERROR(ParseError::OUT_OF_RANGE) -> String::create("too big"),
    };
}

function main(): i32 {
    Io::println(describe("200")); // ok 200
    Io::println(describe("")); // empty
    Io::println(describe("12x")); // bad character at 2
    Io::println(describe("300")); // too big

    return 0;
}
```

When any failure means the same thing, `let ... else` keeps the happy path flat:

```ignis
import Io from "std::io";

function sumLine(line: &String): i32 {
    let mut total: i32 = 0;

    for (let field: &String of &line.split(',')) {
        let Result::OK(number) = field.trimAsciiWhitespace().parse<i32>() else {
            return -1;
        };

        total += number;
    }

    return total;
}

function main(): i32 {
    let good: String = String::create("10, 20,30");
    let bad: String = String::create("10,x");
    Io::println(String::create(sumLine(&good))); // 60
    Io::println(String::create(sumLine(&bad))); // -1

    return 0;
}
```

Reach for `unwrap()` only when the input is already known to be valid. It panics on an `ERROR`.

## Where to go next

Splitting and parsing usually end in a `Vector`. The [collections guide](/docs/std/collections) covers
summing, sorting and counting what you parsed.
