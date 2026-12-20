# moonbitlang/lexer

`moonbitlang/lexer` turns MoonBit source text into token streams used by
the parsers in this repository.

The main entry points are `tokens_from_string` and
`tokens_from_string_with_utf16_location`. Both return a `LexResult` containing
tokens, lexical errors, and docstring/comment metadata.

`tokens_from_string` uses the lexer default location accounting.
`tokens_from_string_with_utf16_location` tokenizes the same source but reports
locations in UTF-16 code units, which is useful for editor and LSP integrations.

## Examples

```mbt check
///|
test "tokenize source text" {
  let result = @lexer.tokens_from_string("let answer = 42", comment=false)
  assert_eq(result.errors.length(), 0)
  debug_inspect(
    result.tokens.map(triple => triple.0),
    content=(
      #|[LET, LIDENT("answer"), EQUAL, INT("42"), EOF]
    ),
  )
}
```

```mbt check
///|
test "utf16 location mode keeps the same tokens" {
  let source = "let x = \"😀\""
  let normal = @lexer.tokens_from_string(source, comment=false)
  let utf16 = @lexer.tokens_from_string_with_utf16_location(
    source,
    comment=false,
  )
  debug_inspect(
    normal.tokens.map(triple => triple.0),
    content=(
      #|[LET, LIDENT("x"), EQUAL, STRING("😀"), EOF]
    ),
  )
  debug_inspect(
    utf16.tokens.map(triple => triple.0),
    content=(
      #|[LET, LIDENT("x"), EQUAL, STRING("😀"), EOF]
    ),
  )
}
```

## Standalone `.mbtx` Codemod Examples

See [`examples/`](examples/README.md) for runnable single-file `.mbtx` codemods
built on `moonbitlang/lexer` that run directly on the `wasm` (or `native`)
backend:

- [`examples/rewrite_code_unit_at.mbtx`](examples/rewrite_code_unit_at.mbtx) — rewrites `s.code_unit_at(i)` to `s[i]` (including nested calls, multiline chains, and interpolations).
- [`examples/rewrite_ctor.mbtx`](examples/rewrite_ctor.mbtx) — migrates selected `T::new(...)` constructors to `T::T(...)` / `T(...)` across `.mbt` files, `///` doc-tests, and `.mbt.md` blocks.
- [`examples/rewrite_clamped_view.mbtx`](examples/rewrite_clamped_view.mbtx) — rewrites `s.clamped_view(...)` to slice syntax `s[...]` (`s[:]`, `s[a:]`, `s[:b]`, `s[a:b]`).
