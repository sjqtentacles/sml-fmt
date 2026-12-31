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
(* => "fun fact 0 = 1 (* base *) | fact n = (n * fact (n - 1))\n" *)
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

Infix / typed / `andalso` / `orelse` expressions are fully parenthesised (as
`sml-mlast`'s `PpAst` writes them), blocks (`struct`/`sig`/`let`/`local`) use
2-space indentation, there is one declaration per line, and the result is
terminated by a single newline. A structure's signature ascription is written at
the binding: `structure S : SIG = struct ... end`.

**Long lines.** Lines are broken to fit 80 columns. A name, string or comment is
never split, so a long one can go past that. In rare cases a line does even
though a break further left would have made it fit. For example:

```sml
val ready =
  (((isConnected client andalso hasCapacity server)
   andalso not (isDraining server))
   andalso isAllowed user)
```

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

`string` raises `Parser.Parse` / `Lexer.Lex`
on malformed input.

## Build & test

```sh
make test        # MLton: build + run the idempotence suite
make test-poly   # Poly/ML: run the same suite
make all-tests   # both compilers
make example     # format a messy sample program
```

Both compilers report `220 passed, 0 failed` with byte-identical output. The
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
  fun gcd a b = if (b = 0) then a else gcd b (a mod b)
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
