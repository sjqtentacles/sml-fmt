# sml-fmt

> A pure Standard ML, deterministic, idempotent source code formatter.

[![CI](https://github.com/sjqtentacles/sml-fmt/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-fmt/actions)

A deterministic **Standard ML source formatter** built on the
[`sml-mlast`](https://github.com/sjqtentacles/sml-mlast) frontend. It parses
source to an AST and re-renders it with fixed layout rules, so formatting is
**idempotent**: `Format.string (Format.string s) = Format.string s`. Pure SML,
no FFI: byte-identical under [MLton](http://mlton.org/) and
[Poly/ML](https://www.polyml.org/).

```sml
Format.string "fun fact 0=1(* base *)|fact n=n*fact(n-1)"
(* => "fun fact 0 = 1 (* base *) | fact n = n * fact (n - 1)\n" *)
```

Comments are kept, each next to the token it was written next to.

## API

```sml
val string : string -> string     (* format a source string *)
val file   : string -> string     (* read a file, return formatted contents *)
```

## Install (smlpkg)

```sh
smlpkg add github.com/sjqtentacles/sml-fmt
```

or add it to your package's `sml.pkg`:

```
require {
  github.com/sjqtentacles/sml-fmt
}
```

## Layout rules

Blocks (`struct`/`sig`/`let`/`local`) use 2-space indentation, there is one
declaration per line, and the result is terminated by a single newline. A
structure's signature ascription is written at the binding:
`structure S : SIG = struct ... end`.

**Parentheses.** The formatter adds them only around an `if`, `case`, `fn`,
`raise`, `while` or `handle` that stands inside another expression without
them. It removes those that group
nothing: around a name or a constant, a whole condition, argument, right-hand
side or list item, and around a call with one argument.

```sml
if (n > 0) then (f (x)) + 1 else (g y)     (* before *)
if n > 0 then f x + 1 else g y             (* after *)
```

Parentheses that the source has stay in these places, needed or not:

- around an operand of an infix operator, `andalso` or `orelse`, if the operand
  is itself such an expression or a call with two or more arguments:
  `(a * b) + c`, `(p andalso q) orelse r`, `(f x y) + 1`;
- around such an expression before `handle` or `: ty`;
- around `e : ty` and `p : ty`;
- around a `case`, `fn` or `handle` that is the last arm of a match or the last
  clause of a `fun`;
- around a pattern after `as`.

A file is formatted on its own. An infix operator that another file declares
looks like an ordinary name, so `(a ++ b) + c` reads as a call of `a`. The
parentheses and the `op`s of the source are what keep such code correct, which
is why those above stay.

**`op`, `!` and `~`.** `op` stays where the source has it and is added before a
name that is infix at that point. `!x` and `~x` are written without a space.

**Record patterns.** `{a, b}` stays short; it is not written as `{a = a, b = b}`.

**Sequences.** The expressions of `let ... in a; b end` go on a line each,
without parentheses.

**Long lines.** Lines are broken to fit 80 columns. A name, string or comment is
never split, so a long one can go past that. In rare cases a line does even
though a break further left would have made it fit. For example:

```sml
val ready =
  isConnected client
  andalso hasCapacity server
  andalso not (isDraining server)
  andalso isAllowed user
```

A chain of `andalso` or of `orelse` is broken before each one or not at all.

Code that fits on a line is put on one line, except that these line breaks of
the source are kept: before `|`, `else`, `handle` and `and`; after the `=` or
`=>` of a binding or an arm; after `;` in a sequence; and those of a list, tuple
or record that has every item on a line of its own (unless it is a tuple ending
in a function, as in `f (x, fn y => ...)`).

**Blank lines.** One blank line is kept where the source has one or more between
declarations, specifications, clauses, arms, constructors, or the items of a
list, tuple, record or sequence. Blank lines elsewhere inside an expression, and
at the start and end of the file, are removed.

**Comments.** A comment that ends a line, or has a line to itself, still does
after formatting; inside an expression this breaks the line there. The second
and later lines of a comment are re-indented along with its first line; nothing
else in it changes. Blank lines between a comment and its neighbours are kept as
one blank line.

**Strings** keep the spelling of the source, including one written over several
lines with `\ ... \`.

`string` raises `Parser.Parse` / `Lexer.Lex` on malformed input. Before it
returns, it parses its result and compares the syntax tree with that of the
input; it raises `Fail` if they differ, so it never returns other code.

## Build & test

```sh
make test        # MLton: build + run the idempotence suite
make test-poly   # Poly/ML: run the same suite
make all-tests   # both compilers
make example     # format a messy sample program
```

Both compilers report `312 passed, 0 failed` with byte-identical output. The
suite is the idempotence property `fmt (fmt x) = fmt x` over a fixture corpus,
the same corpus with a comment before every token and at several widths, and
exact renderings.

## Example

`make example` formats a deliberately messy program:

```
input (messy):
structure Math=struct
fun gcd a b=if b=0 then a else gcd b(a mod b)
val answer=gcd 48 36 end

formatted (Format.string):
structure Math = struct
  fun gcd a b = if b = 0 then a else gcd b (a mod b)
  val answer = gcd 48 36
end
idempotent (fmt (fmt x) = fmt x): yes
```

## Layout

Layout B (vendoring): own sources in `src/`; the
[`sml-mlast`](https://github.com/sjqtentacles/sml-mlast) tree is vendored
byte-for-byte under `lib/github.com/sjqtentacles/sml-mlast/` (verified with
`diff -rq`) and loaded first.

## License

MIT — see [LICENSE](LICENSE).
