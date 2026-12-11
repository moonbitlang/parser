# Imported tests

Fixtures are copied intact from the upstream OCaml implementation. Expected ASTs
and tokens must be exported from upstream, not edited to match this parser.

Snapshots are checked in. After adding or removing fixtures, regenerate the
MoonBit test runners and run the sync tests:

```sh
moon run test/sync_test/generator
moon test test/sync_test
```

To refresh expected output, use the upstream build's
`_build/default/bin/moon_objinfo.exe` with `-dump-ast` or `-dump-tokens`.
AST fixtures must have both `has_parse_error=false` and
`has_deprecated_syntax=false`. An empty `.exp.error` file is not sufficient.
These flags do not cover complete type checking or W40/W85/W86 (multiline
escapes and unlabelled jumps in labelled loops). The parsers no longer run a
shared contextual validation pass. Other syntax lint warnings do not exclude
otherwise valid fixtures. The parse-test
range patterns and regex interpolation fixture export tokens only; unterminated
regexes belong in lexer/recovery tests.

Both `.mbt` and `.mbtx` sources retain their upstream extension and complete
contents. When exporting `.mbtx` ASTs, mask the header with spaces in a temporary
`.mbt` input, preserving line endings and body positions. Export tokens from the
body separately and shift their line spans to the original file, retaining the
correct leading-comment metadata. The runner uses `parse_mbtx_string`, parses the
header and compares all three body parsers.
Reading raw `.mbtx` with `mooninfo -dump-ast` is not a substitute for this step.

Token snapshots retain the historical `STAR` → `["INFIX3", "*"]` compatibility
normalization. AST references apply only the schema removals documented in
[MIGRATION.md](../../MIGRATION.md): derivation fields, extensible-enum payloads,
conditional template flags, the singleton try-operator kind, and obsolete
`has_error`/`catch_all` placeholders. Sources and token exports remain intact.

`rejected-fixtures.txt` lists historical imports rejected by the grammars.
Their generated parser tests require rejection by all three parsers;
their token tests continue to compare upstream exports. Add modern syntax
success tests separately. Do not hide or discard diagnostics to keep an old
fixture in the successful AST corpus.

`pipeline_test_error_poly_iter` is a token-only fixture with a removed
single-parameter `|> fn (...)` operand. It is also covered by the parser rejection
runner; its source and token reference remain intact.

`parse_test_get_set` is a token-only fixture containing removed operator method
declarations, calls and references. Its parser rejection test preserves the
original source and token export.

`lexer-rejected-fixtures.txt` separately classifies historical imports that now
produce lexical errors. Their generated lexer tests require at least one lexical
error and still compare every token and span with a fresh upstream export.
All other lexer tests continue to require zero lexical errors. The historical
`parse_test_extend_soft_keyword` source and AST reference are retained; its token
reference is re-exported with `moon_objinfo.exe -dump-tokens` from the upstream
build at `35bb4d6c7495d5d009d62c42383172687f0e4d2f` because `extend~` now
lexes as `EXTEND` followed by an illegal `~`. Array `.. as rest` imports are in
the parser rejection list; focused tests cover each removed form independently.

`syntax-only-fixtures.txt` lists historical imports accepted after removing
contextual validation. These tests require successful parsing and equivalent
ASTs, including locations, without treating the sources as compiler-valid or
changing their upstream exports. Token tests continue to use the original
references. This includes `parse_test_struct_constructor`, whose `fn constr`
name is rejected by the upstream declaration checker rather than its grammar.
Both lists can include token-only fixtures without requiring a successful AST
export.

Refresh only the intended fixtures. The runner generator discovers their
`.mbt`/`.mbtx` sources without rewriting unrelated snapshot files.

`parse_test_escape` is classified as both parser-rejected and lexer-rejected
because it contains removed Char/String hex and octal escapes. Its original
source, AST reference and token reference remain unchanged. Modern escapes and
the retained Byte/Bytes/regex spellings have separate focused success tests.

The `format_test_block_line_doc`, `format_test_or_alias_pattern`,
`format_test_enumview`, `format_test_extend`, `format_test_pattern_guard_comment`,
and `format_test_where_clause` fixtures come from the correspondingly named
files in `../ideas/test/format_test/`. Their complete original sources and
fresh `moon_objinfo.exe -dump-ast` / `-dump-tokens` exports cover block-line UUID
documentation, multiline aliases, declaration boundaries, and match/where
comments. All six AST exports have both exclusion flags set to `false`.

`parse_test_statement_attributes.mbtx` is copied from
`../ideas/test/parse_test/statement_attributes.mbtx` at commit
`fc73534c6cffa6e3092fb5c37329477b26b0562f`. Its only source adaptation replaces
`var` with `let mut`; the upstream file is retained. The adapted source has fresh
upstream AST and token exports, with both exclusion flags `false`, using the
schema adapters above. This fixture has no frontmatter, so its body positions
are unchanged when exported through a temporary `.mbt` file.
