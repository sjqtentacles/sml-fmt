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
Format.string "fun fact 0=1|fact n=n*fact(n-1)"
(* => "fun fact 0 = 1\n  | fact n = (n * fact (n - 1))\n" *)
```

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

Layout rules (inherited from `sml-mlast`'s `PpAst`): infix / typed / `andalso`
/ `orelse` expressions are fully parenthesised, blocks (`struct`/`sig`/`let`/
`local`) use 2-space indentation, one declaration per line, and the result is
terminated by a single newline. `string` raises `Parser.Parse` / `Lexer.Lex`
on malformed input.

## Build & test

```sh
make test        # MLton: build + run the idempotence suite
make test-poly   # Poly/ML: run the same suite
make all-tests   # both compilers
make example     # format a messy sample program
```

Both compilers report `65 passed, 0 failed` with byte-identical output. The
suite is the idempotence property `fmt (fmt x) = fmt x` over a fixture corpus,
plus exact renderings.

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
