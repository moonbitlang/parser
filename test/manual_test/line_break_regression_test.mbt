///|
#derive(FromJson)
struct LineBreakFixture {
  source : String
  tokens : Array[Json]
  errors : Array[Json]
}

///|
fn line_break_range(start : @basic.Position, end : @basic.Position) -> String {
  "\{start.lnum}:\{start.column()}-\{end.lnum}:\{end.column()}"
}

///|
test "line boundaries match fresh pinned upstream tokens and diagnostics" {
  let fixtures : Array[LineBreakFixture] = @json.from_json(
    @json.parse(
      @fs.read_file_to_string(
        "test/manual_test/line_break_fixtures/expected.json",
      ),
    ),
  )
  for i, fixture in fixtures {
    for comment in [true, false] {
      let lex = @lexer.tokens_from_string(
        fixture.source,
        comment~,
        name="case.mbt",
      )
      let tokens : Array[Json] = lex.tokens.map(triple => {
        "token": ToJson::to_json(triple.0),
        "loc": line_break_range(triple.1, triple.2),
      })
      let expected = if comment {
        fixture.tokens
      } else {
        fixture.tokens.filter(token => {
          !(token is { "token": ["COMMENT", ..], .. })
        })
      }
      assert_eq(
        Json(tokens),
        Json(expected),
        msg="tokens for case \{i}, comment=\{comment}: \{fixture.source.escape()}",
      )
      let errors : Array[Json] = lex.errors.map(error => {
        "loc": line_break_range(error.0, error.1),
        "msg": match error.2 {
          // Retain this library's existing IllegalCharacter display API.
          IllegalCharacter('\'') => "unrecognized character \"'\" (U+0027)"
          err => Show::to_string(err)
        },
      })
      // The upstream diagnostics sink merges equal first-pass errors.
      let unique : Array[Json] = []
      for error in errors {
        if !unique.contains(error) {
          unique.push(error)
        }
      }
      unique.sort_by((a, b) => a.stringify().compare(b.stringify()))
      let expected_errors = fixture.errors.copy()
      // Keep upstream exports intact; these two old escape spellings now
      // additionally produce source-lexing errors in this parser.
      let removed_escapes : Array[(String, String, String)] = match
        fixture.source {
        "\"\\n\\r\\u2028\\u{2029}\\x00\\o377\"" =>
          [("1:20-1:24", "String", "\\x00"), ("1:24-1:29", "String", "\\o377")]
        "b\"\\n\\r\\u2028\\u{2029}\\x00\\o377\"" =>
          [
            ("1:7-1:13", "Bytes", "\\u2028"),
            ("1:13-1:21", "Bytes", "\\u{2029}"),
          ]
        _ => []
      }
      for (loc, literal, escape) in removed_escapes {
        let replacement = if literal == "Bytes" { "\\xHH" } else { "\\u{...}" }
        expected_errors.push({
          "loc": loc,
          "msg": "The escape `\{escape}` is no longer supported in \{literal} literals; use `\{replacement}`.",
        })
      }
      expected_errors.sort_by((a, b) => a.stringify().compare(b.stringify()))
      assert_eq(
        Json(unique),
        Json(expected_errors),
        msg="errors for case \{i}, comment=\{comment}: \{fixture.source.escape()}",
      )
    }
  }
}

///|
test "all source parsers propagate illegal separators once and retain declarations" {
  for separator in ["\r", "\u2028", "\u2029"] {
    for
      expr in [
        "\"😀\\{1" + separator + "+2}\"",
        "b\"😀\\{\"x" + separator + "y\"}\"",
        "\"😀\\{\"\\{1" + separator + "+2}\"}\"",
      ] {
      let source = "let first = " + expr + "\nlet after = 1"
      let lex = @lexer.tokens_from_string(
        source,
        name="original.mbt",
        comment=true,
      )
      assert_eq(lex.errors.length(), 1)
      let (start, end, error) = lex.errors[0]
      let expected_msg = Show::to_string(error)
      for parser in [@parser.Parser::Handrolled, MoonYacc] {
        let (impls, reports) = @parser.parse_string(
          source,
          name="original.mbt",
          parser~,
        )
        assert_eq(impls.length(), 2)
        let lexical = reports.filter(r => r.msg == expected_msg)
        assert_true(!lexical.is_empty())
        assert_true(lexical.any(r => r.loc.start == start && r.loc.end == end))
      }
      let cst = @untyped_cst.parse_structure(source, name="original.mbt")
      let (span_start, span_end) = cst.root().source_span
      assert_eq(source[span_start:span_end], source[:])
      let lexical = reports_from_view(cst.diagnostics_view()).filter(r => {
        r.msg == expected_msg
      })
      assert_eq(lexical.length(), 1)
      assert_eq(lexical[0].loc.start, start)
      assert_eq(lexical[0].loc.end, end)
      let items = cst.root().children.filter(entry => {
        entry.0 is Some("item") && entry.1.kind.is_impl()
      })
      assert_eq(items.length(), 2)
      let (after_start, after_end) = items[1].1.source_span
      assert_eq(source[after_start:after_end], "let after = 1"[:])
    }
  }
}

///|
#derive(FromJson)
struct PreviousRebFixture {
  source : String
  impls : Json
  formatted : String
}

///|
test "previous legal reb differential cases keep ASTs and formatting" {
  let fixtures : Array[PreviousRebFixture] = @json.from_json(
    @json.parse(
      @fs.read_file_to_string(
        "test/manual_test/line_break_fixtures/previous_valid.json",
      ),
    ),
  )
  for fixture in fixtures {
    for parser in [@parser.Parser::Handrolled, MoonYacc] {
      let (impls, reports) = @parser.parse_string(fixture.source, parser~)
      assert_true(reports.is_empty(), msg=fixture.source.escape())
      let actual = @basic.show_loc.protect(Hidden, () => {
        Json(impls.map(impl_ => impl_.json_repr()))
      })
      assert_eq(actual, fixture.impls, msg=fixture.source.escape())
    }
    assert_eq(
      cst_impls_json(fixture.source, ""),
      fixture.impls,
      msg=fixture.source.escape(),
    )
    assert_eq(
      @fmt.format(fixture.source),
      fixture.formatted,
      msg=fixture.source.escape(),
    )
  }
}

///|
test "unterminated quoted and byte literals retain the next declaration" {
  for newline in ["\n", "\r\n"] {
    for prefix in ["\"", "b\"", "re\"", "reb\"", "b'"] {
      let source = "let broken = " + prefix + "😀" + newline + "let after = 1"
      let lex = @lexer.tokens_from_string(
        source,
        comment=true,
        name="recovery.mbt",
      )
      assert_eq(lex.errors.length(), 1)
      let (start, end, err) = lex.errors[0]
      assert_eq(start, end)
      for parser in [@parser.Parser::Handrolled, MoonYacc] {
        let (impls, reports) = @parser.parse_string(
          source,
          parser~,
          name="recovery.mbt",
        )
        assert_eq(impls.length(), 2)
        assert_true(
          reports.any(r => {
            r.msg == Show::to_string(err) &&
            r.loc.start == start &&
            r.loc.end == end
          }),
        )
      }
      let cst = @untyped_cst.parse_structure(source, name="recovery.mbt")
      let items = cst.root().children.filter(entry => {
        entry.0 is Some("item") && entry.1.kind.is_impl()
      })
      assert_eq(items.length(), 2)
      let (after_start, after_end) = items[1].1.source_span
      assert_eq(source[after_start:after_end], "let after = 1"[:])
    }
  }
}

///|
test "CST merges identical nested boundary reports while retaining distinct errors" {
  for ending in ["", "\n", "\r\n"] {
    for atom in ["{1", "{\"", "{b'", "\"\\{{"] {
      let source = "\"\\{" + atom + ending
      let lex = @lexer.tokens_from_string(
        source,
        name="nested.mbt",
        comment=true,
      )
      let cst = @untyped_cst.parse_expression(source, name="nested.mbt")
      for (start, end, err) in lex.errors {
        let matches = reports_from_view(cst.diagnostics_view()).filter(r => {
          r.loc.start == start &&
          r.loc.end == end &&
          r.msg == Show::to_string(err)
        })
        assert_eq(matches.length(), 1, msg=source.escape())
      }
      assert_true(lex.errors.any(error => error.2 is InterpUnbalancedBrace))
      assert_true(lex.errors.any(error => error.2 is UnterminatedString))
      if ending == "" {
        assert_true(
          lex.errors.any(error => {
            error.2 is UnterminatedStringInVariableInterploation
          }),
        )
      } else {
        assert_true(lex.errors.any(error => error.2 is InterpInvalidNewline))
      }
    }
  }
}
