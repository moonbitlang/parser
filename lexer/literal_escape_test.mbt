///|
test "legacy escapes preserve literal kinds, spellings and spans" {
  for
    (source, literal, escape) in [
      ("'\\x41'", "Char", "\\x41"),
      ("'\\o101'", "Char", "\\o101"),
      ("\"\\x41\"", "String", "\\x41"),
      ("\"\\o101\"", "String", "\\o101"),
      ("\"\\uD83D\\uDE00\"", "String", "\\uD83D\\uDE00"),
      ("\"\\ud83d\\ude00\"", "String", "\\ud83d\\ude00"),
      ("b\"\\u0041\"", "Bytes", "\\u0041"),
      ("b\"\\u{41}\"", "Bytes", "\\u{41}"),
      ("b\"\\uD83D\\uDE00\"", "Bytes", "\\uD83D\\uDE00"),
    ] {
    let result = @lexer.tokens_from_string(source, comment=false)
    assert_true(result.errors.is_empty(), msg=source)
    let (tok, start, end) = result.tokens[0]
    assert_eq(start.cnum, 0)
    assert_eq(end.cnum, source.length())
    let (kind, payload) = match tok {
      CHAR(s) => ("Char", s)
      STRING(s) => ("String", s)
      BYTES(s) => ("Bytes", s)
      _ => fail("missing literal token for " + source)
    }
    assert_eq(kind, literal)
    assert_eq(payload, escape)
  }
}

///|
test "literal kinds retain modern byte regex and escaped-text spellings" {
  for
    source in [
      "b'\\x41'", "b'\\o101'", "b\"\\x41\\o101\"", "'\\u0041'", "'\\u{1f600}'", "\"\\u0041\\u{1f600}\"",
      "\"\\\\x41\\\\o101\"", "\"\\\\uD83D\\\\uDE00\"", "b\"\\\\u0041\\\\u{41}\"",
      "re\"\\x41\\o101\\u0041\\uD83D\\uDE00\"", "reb\"\\x41\\o101\\u0041\"", "#|\\x41 \\o101 \\uD83D\\uDE00",
      "$|\\\\x41 \\\\o101\n", "\"😀\\{b'\\x41'}\"", "\"\\{b\"\\x41\\o101\"}\"",
      "\"\\{re\"\\x41\\uD83D\\uDE00\"}\"",
    ] {
    let result = @lexer.tokens_from_string(source, comment=false)
    assert_true(result.errors.is_empty(), msg=source)
  }
}

///|
test "interpolation accepts legacy escapes in text and nested literals" {
  for
    literal in [
      "'\\x41'", "'\\o101'", "\"\\x41\"", "\"\\uD83D\\uDE00\"", "b\"\\u{41}\"", "b\"\\uD83D\\uDE00\"",
    ] {
    for prefix in ["\"\\{ ", "$|\\{ "] {
      let suffix = if prefix.has_prefix("$|") { " }\n" } else { " }\"" }
      let source = prefix + literal + suffix
      let result = @lexer.tokens_from_string(source, comment=false)
      assert_true(result.errors.is_empty(), msg=source)
    }
  }
  for
    source in [
      "\"\\x41\\{value}\"", "b\"\\u0041\\{value}\"", "$|\\x41 \\{value}\n",
    ] {
    let result = @lexer.tokens_from_string(source, comment=false)
    assert_true(result.errors.is_empty(), msg=source)
  }
}

///|
test "legacy literal positions retain Unicode and line offsets" {
  for newline in ["\n", "\r\n"] {
    for utf16 in [false, true] {
      let prefix = "// 😀" + newline + "let s = "
      let literal = "\"😀\\x41\""
      let source = prefix + literal + newline + "let after = 1"
      let result = if utf16 {
        @lexer.tokens_from_string_with_utf16_location(
          source,
          name="literal.mbt",
          comment=true,
        )
      } else {
        @lexer.tokens_from_string(source, name="literal.mbt", comment=true)
      }
      assert_true(result.errors.is_empty())
      guard result.tokens.filter(t => t.0 is STRING("😀\\x41")).get(0)
        is Some((_, start, end)) else {
        fail("missing string literal")
      }
      assert_eq(start.fname, "literal.mbt")
      assert_eq(start.lnum, 2)
      assert_eq(
        start.cnum,
        if utf16 {
          prefix.length()
        } else {
          prefix.char_length()
        },
      )
      assert_eq(
        end.cnum - start.cnum,
        if utf16 {
          literal.length()
        } else {
          literal.char_length()
        },
      )
      guard result.tokens.filter(t => t.0 is LIDENT("after")).get(0)
        is Some((_, after, _)) else {
        fail("missing following declaration")
      }
      assert_eq(after.lnum, 3)
      assert_eq(after.column(), 5)
    }
  }
}
