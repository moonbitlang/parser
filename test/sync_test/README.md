# Parser sync tests

These tests compare tokens and ASTs against snapshots from the reference
parser. Keep each fixture's original source and extension unless a documented
adaptation is required. Export expected output from the reference parser.
Never edit snapshots to match this parser's output.

## Refreshing fixtures

Use `mooninfo -dump-ast` and `mooninfo -dump-tokens` to refresh only the
snapshots for the fixtures you changed. Check both flags in each new AST
export, even if the fixture has no reported errors.

- `has_parse_error=false`
- `has_deprecated_syntax=false`

These flags do not cover type checking or warnings W40, W85 and W86. Other
syntax lint warnings do not exclude otherwise valid fixtures. Keep the range
pattern and regex interpolation cases with token-only exports in the lexer
suite. Unterminated regexes belong in lexer and recovery tests.

For `.mbtx` files, export the AST from a temporary `.mbt` copy with the
frontmatter replaced by spaces. Preserve line endings and body positions.
Export tokens from the body separately, shift line spans back to the original
file and preserve leading-comment metadata. The test runner parses the header
with `parse_mbtx_string` and compares all three body parsers.

After adding, removing or reclassifying fixtures, regenerate the test runners
and run the suite from the repository root.

```sh
moon run test/sync_test/generator
moon test test/sync_test
```

The generator discovers `.mbt` and `.mbtx` sources without rewriting snapshots.
Commit the updated snapshots and test runners together.

## Snapshot conventions

Token snapshots retain the historical `STAR` → `["INFIX3", "*"]` compatibility
normalization. When refreshing AST snapshots, restore the redundant singleton
`TryOperatorKind::Exclamation` field that upstream removed, preserving this
library's existing public JSON schema and older snapshots. These are explicit
schema adapters; neither changes source syntax or parser diagnostics.

- `parse_test_statement_attributes.mbtx` replaces `var` with `let mut`. Both
  snapshots use the adapted source. It has no frontmatter, so exporting it
  through a temporary `.mbt` file preserves body positions.
