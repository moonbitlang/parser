The lexer fixtures in `expected.json` were freshly exported from `../ideas` at
`fc73534c6cffa6e3092fb5c37329477b26b0562f`. They include the upstream line-break
examples, LF/CRLF/lone CR/U+2028/U+2029/CR+CRLF across scanner modes, literal and
interpolation recovery, and all 88 cases from the preceding `reb` differential
review. `previous_cases.json` preserves that review's source corpus.

`previous_valid.json` contains fresh upstream AST and formatter output for the
63 accepted cases in that corpus. Both upstream AST exclusion flags are false,
and the first lexer scan has no errors. All three source parsers and this
formatter are checked against these results. The stored ASTs apply only the
explicit JSON schema removals documented in `../../../MIGRATION.md`.

Run `python3 test/manual_test/line_break_fixtures/export.py` from any directory
to re-export after building the upstream OCaml tools. The script checks that the
upstream lexer and token serializer match the pinned revision. It compiles the
small `export.ml` driver in a temporary directory and leaves `../ideas` alone.
The MoonBit tests read only the checked-in JSON and never invoke upstream tools.

The exported diagnostics retain their upstream text and spans. The exporter
removes only the outer `Lexing error: ` wrapper, since `LexicalError` supplies
the message body here. Tests translate the library's existing apostrophe
`IllegalCharacter` display to upstream's spelling for comparison; they also
merge identical boundary-scan diagnostics as the upstream sink does. Comment
mode false omits COMMENT tokens while retaining this library's NEWLINE API.

The sole existing CST snapshot change expands `regex interp` to
`regex interpolation`, matching the pinned upstream
`lib/xml/lex/lex_menhir_token_util.ml` token description. No other snapshots were
updated to accept local output.

The String and Bytes escape cases retain their pinned source and token exports.
The test adds explicit removed-escape diagnostics for those two spellings,
reflecting this parser's source syntax removals without changing the upstream
diagnostic references.
