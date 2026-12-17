///|
test "illegal separators keep Unicode positions in every scanner" {
  for comment in [true, false] {
    for utf16 in [true, false] {
      for separator in ["\r", "\u2028", "\u2029", "\r\r\n"] {
        for
          (prefix, suffix) in [
            ("// ", ""),
            ("/// ", ""),
            ("#attr(", ")"),
            ("#attr.name(", ")"),
            ("#|", ""),
            ("$|", ""),
            ("\"", "\""),
            ("b\"", "\""),
            ("re\"", "\""),
            ("reb\"", "\""),
            ("\"\\{\"", "\"}\""),
            ("\"\\{b\"", "\"}\""),
            ("\"\\{reb\"", "\"}\""),
            ("\"\\{\"\\{\"", "\"}\"}\""),
          ] {
          // CR + CRLF intentionally interrupts the quoted forms. Their
          // boundary errors are covered by the upstream fixtures instead.
          if separator == "\r\r\n" && prefix.contains("\"") {
            continue
          }
          let source = prefix +
            "😀" +
            separator +
            "tail" +
            suffix +
            "\r\nlet after = 1"
          let start_pos = @basic.Position::{
            fname: "offset.mbtx",
            lnum: 7,
            bol: 37,
            cnum: 40,
          }
          let lex = if utf16 {
            @lexer.tokens_from_string_with_utf16_location(
              source,
              name="offset.mbtx",
              start_pos~,
              comment~,
            )
          } else {
            @lexer.tokens_from_string(
              source,
              name="offset.mbtx",
              start_pos~,
              comment~,
            )
          }
          assert_eq(lex.errors.length(), 1, msg=source.escape())
          let (start, end, err) = lex.errors[0]
          guard err is IllegalLineBreak(_) else {
            fail("expected illegal separator")
          }
          let emoji_width = if utf16 { 2 } else { 1 }
          assert_eq(start.fname, "offset.mbtx")
          assert_eq(start.lnum, 7)
          assert_eq(start.bol, 37)
          assert_eq(start.cnum, 40 + prefix.length() + emoji_width)
          assert_eq(end.cnum, start.cnum + 1)
          guard lex.tokens.filter(t => t.0 is LIDENT("after")).get(0)
            is Some((_, after, _)) else {
            fail("missing following declaration")
          }
          assert_eq(after.column(), 5)
          assert_eq(after.lnum, if separator == "\r\r\n" { 9 } else { 8 })
        }
      }
    }
  }
}

///|
test "only LF and CRLF trigger automatic semicolons" {
  for comment in [true, false] {
    for separator in ["\n", "\r\n", "\r", "\u2028", "\u2029", "\r\r\n"] {
      let lex = @lexer.tokens_from_string("x" + separator + "y", comment~)
      let real_newline = separator == "\n" ||
        separator == "\r\n" ||
        separator == "\r\r\n"
      assert_eq(
        lex.tokens.filter(t => t.0 is NEWLINE).length(),
        if real_newline {
          1
        } else {
          0
        },
      )
      assert_eq(
        lex.tokens.filter(t => t.0 is SEMI(false)).length(),
        if real_newline {
          1
        } else {
          0
        },
      )
      assert_eq(
        lex.errors.length(),
        if separator == "\n" || separator == "\r\n" {
          0
        } else {
          1
        },
      )
    }
  }
}

///|
test "unterminated quotes and invalid bytes stop at zero width boundaries" {
  for newline in ["", "\n", "\r\n"] {
    for prefix in ["\"", "b\"", "re\"", "reb\""] {
      let lex = @lexer.tokens_from_string(
        prefix + "😀" + newline + "let after = 1",
        comment=true,
      )
      if newline == "" {
        assert_eq(
          lex.errors[0].0.cnum,
          prefix.length() + 1 + "let after = 1".length(),
        )
      } else {
        assert_eq(lex.errors[0].0.cnum, prefix.length() + 1)
      }
      let (start, end, err) = lex.errors[0]
      guard err is UnterminatedString else {
        fail("expected unterminated quote")
      }
      assert_eq(start, end)
    }
    let lex = @lexer.tokens_from_string("b'😀" + newline, comment=true)
    assert_eq(lex.errors.length(), 1)
    guard lex.tokens[0] is (BYTE("😀"), start, end) else {
      fail("missing recovery byte")
    }
    assert_eq(start.cnum, 3)
    assert_eq(end.cnum, 3)
    guard lex.errors[0].2 is InvalidByteLiteral("😀") else {
      fail("expected invalid byte")
    }
  }
}

///|
test "invalid metavariable payloads still report embedded illegal separators" {
  for separator in ["\u2028", "\u2029"] {
    for prefix in ["$(", "$$$(", ".$(", ".$$("] {
      let lex = @lexer.tokens_from_string(
        prefix + "😀" + separator + ")",
        enable_metavar=true,
        comment=true,
      )
      let illegal = lex.errors.filter(error => error.2 is IllegalLineBreak(_))
      assert_eq(illegal.length(), 1)
      assert_eq(illegal[0].0.cnum, prefix.length() + 1)
      assert_false(lex.tokens.any(triple => triple.0 is NEWLINE))
    }
  }
}
