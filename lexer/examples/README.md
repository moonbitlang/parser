# `moonbitlang/lexer` Codemod Examples (`.mbtx`)

These standalone single-file `.mbtx` scripts showcase using `moonbitlang/lexer`
together with `moonbitlang/core/async/fs` to write token-accurate MoonBit
codemods that run directly on the **WebAssembly (`wasm`)** or **native**
backend with zero project boilerplate.

These scripts rely on `@lexer.tokens_from_string_with_utf16_location`, which
reports exact UTF-16 `cnum` offsets matching MoonBit's `String` / `StringView`
slicing (`src[start:end]`) and exposes embedded `InterpSource` spans inside
string/multiline/bytes/regex interpolations — avoiding brittle regexes and
handling comments, raw `#|` strings, and UTF-16 surrogate pairs (emoji)
automatically.

## Examples

### 1. `rewrite_code_unit_at.mbtx`

Rewrites `s.code_unit_at(i)` to `s[i]`, handling nested calls, multiline chains
(without swallowing trailing line comments), multiline trailing commas, and
interpolations.

```sh
moon test --target wasm lexer/examples/rewrite_code_unit_at.mbtx
moon run  --target wasm lexer/examples/rewrite_code_unit_at.mbtx -- path/to/file.mbt
```

### 2. `rewrite_ctor.mbtx`

Migrates an allowlist of `T::new(...)` struct constructors to MoonBit 1.0
`T::T(...)` constructor syntax (`fn T::T(...)` / `fn[...] T::T(...)` at
definitions and `T(...)` / `@pkg.T(...)` at call sites), including `///`
doc-tests and `.mbt.md` fenced `mbt` / `moonbit` code blocks.

```sh
moon test --target wasm lexer/examples/rewrite_ctor.mbtx
moon run  --target wasm lexer/examples/rewrite_ctor.mbtx -- Parser,Seq path/to/file.mbt README.mbt.md
```

### 3. `rewrite_clamped_view.mbtx`

Rewrites `s.clamped_view(...)` calls to slice syntax `s[...]` (`s[:]`, `s[a:]`,
`s[:b]`, `s[a:b]`, including punned `start~`/`end~`, nested calls, multiline
chains, and interpolations) while conservatively skipping optional forwarding
(`start?=`, `end?=`, `end?`), reversed argument order, and comments inside
parens.

```sh
moon test --target wasm lexer/examples/rewrite_clamped_view.mbtx
moon run  --target wasm lexer/examples/rewrite_clamped_view.mbtx -- path/to/file.mbt
```
