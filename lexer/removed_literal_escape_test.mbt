///|
test "removed literal escapes report their spelling and preserve recovery tokens" {
  for
    (source, literal, escape, offset) in [
      ("'\\x41'", "Char", "\\x41", 1),
      ("'\\o101'", "Char", "\\o101", 1),
      ("\"\\x41\"", "String", "\\x41", 1),
      ("\"\\o101\"", "String", "\\o101", 1),
      ("\"\\uD83D\\uDE00\"", "String", "\\uD83D\\uDE00", 1),
      ("\"\\ud83d\\ude00\"", "String", "\\ud83d\\ude00", 1),
      ("b\"\\u0041\"", "Bytes", "\\u0041", 2),
      ("b\"\\u{41}\"", "Bytes", "\\u{41}", 2),
      ("b\"\\uD83D\\uDE00\"", "Bytes", "\\uD83D\\uDE00", 2),
    ] {
    let result = @lexer.tokens_from_string(source, comment=false)
    assert_eq(result.errors.length(), 1, msg=source)
    let (start, end, error) = result.errors[0]
    guard error
      is RemovedLiteralEscape(literal=actual_kind, escape=actual_escape) else {
      fail("expected a removed literal escape for " + source)
    }
    assert_eq(actual_kind, literal)
    assert_eq(actual_escape, escape)
    assert_eq(start.cnum, offset)
    assert_eq(end.cnum, offset + escape.length())
    guard result.tokens[0].0
      is (CHAR(payload) | STRING(payload) | BYTES(payload)) else {
      fail("literal recovery token was lost")
    }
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
test "existing interpolation scanning rejects removed escapes without reparsing" {
  for
    (literal, escape, offset) in [
      ("'\\x41'", "\\x41", 1),
      ("'\\o101'", "\\o101", 1),
      ("\"\\x41\"", "\\x41", 1),
      ("\"\\uD83D\\uDE00\"", "\\uD83D\\uDE00", 1),
      ("b\"\\u{41}\"", "\\u{41}", 2),
      ("b\"\\uD83D\\uDE00\"", "\\uD83D\\uDE00", 2),
    ] {
    for prefix in ["\"\\{ ", "$|\\{ "] {
      let suffix = if prefix.has_prefix("$|") { " }\n" } else { " }\"" }
      let source = prefix + literal + suffix
      let result = @lexer.tokens_from_string(source, comment=false)
      assert_eq(result.errors.length(), 1, msg=source)
      let (start, end, error) = result.errors[0]
      assert_true(error is RemovedLiteralEscape(..), msg=source)
      assert_eq(start.cnum, prefix.length() + offset)
      assert_eq(end.cnum, start.cnum + escape.length())
    }
  }
  for
    source in [
      "\"\\x41\\{value}\"", "b\"\\u0041\\{value}\"", "$|\\x41 \\{value}\n",
    ] {
    let result = @lexer.tokens_from_string(source, comment=false)
    assert_eq(result.errors.length(), 1, msg=source)
    assert_true(result.errors[0].2 is RemovedLiteralEscape(..), msg=source)
  }
}

///|
test "removed literal escape positions retain Unicode and line offsets" {
  for newline in ["\n", "\r\n"] {
    for utf16 in [false, true] {
      let prefix = "// 😀" + newline + "let bad = \"😀"
      let source = prefix + "\\x41\"" + newline + "let after = 1"
      let result = if utf16 {
        @lexer.tokens_from_string_with_utf16_location(
          source,
          name="literal.mbt",
          comment=true,
        )
      } else {
        @lexer.tokens_from_string(source, name="literal.mbt", comment=true)
      }
      assert_eq(result.errors.length(), 1)
      let (start, end, _) = result.errors[0]
      assert_eq(start.fname, "literal.mbt")
      assert_eq(start.lnum, 2)
      assert_eq(start.cnum, prefix.length() - (if utf16 { 0 } else { 2 }))
      assert_eq(end.cnum, start.cnum + 4)
      guard result.tokens.filter(t => t.0 is LIDENT("after")).get(0)
        is Some((_, after, _)) else {
        fail("missing following declaration")
      }
      assert_eq(after.lnum, 3)
      assert_eq(after.column(), 5)
    }
  }
}
