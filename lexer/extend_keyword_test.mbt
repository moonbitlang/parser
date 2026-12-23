///|
test "hard keywords leave trailing tildes for the scanner" {
  for
    (word, kind) in [
      ("extend", @tokens.TK_EXTEND),
      ("if", @tokens.TK_IF),
      ("let", @tokens.TK_LET),
    ] {
    for suffix in ["~", "~~"] {
      let source = word + suffix + "value~"
      for comment in [true, false] {
        let lex = @lexer.tokens_from_string(source, comment~)
        let (token, start, end) = lex.tokens[0]
        assert_eq(token.kind(), kind)
        assert_eq(start.cnum, 0)
        assert_eq(end.cnum, word.length())
        assert_eq(lex.errors.length(), suffix.length())
        for i, (start, end, error) in lex.errors {
          assert_true(error is IllegalCharacter('~'))
          assert_eq(start.cnum, word.length() + i)
          assert_eq(end.cnum, word.length() + i + 1)
        }
        assert_true(lex.tokens[1].0 is POST_LABEL("value"))
        assert_eq(lex.tokens[1].1.cnum, word.length() + suffix.length())
        assert_eq(lex.tokens[1].2.cnum, source.length())
      }
    }
  }
}

///|
test "ordinary labels and identifiers with keyword prefixes keep their names" {
  for name in ["value", "extendable"] {
    for suffix in ["~", "~~"] {
      let source = name + suffix
      for comment in [true, false] {
        let lex = @lexer.tokens_from_string(source, comment~)
        assert_eq(lex.errors.length(), 0)
        let (token, start, end) = lex.tokens[0]
        match token {
          POST_LABEL(label) => {
            assert_eq(suffix, "~")
            assert_eq(label, name)
          }
          POST_LABEL_TRANSPARENT(label) => {
            assert_eq(suffix, "~~")
            assert_eq(label, name)
          }
          _ => fail("expected a post label")
        }
        assert_eq(start.cnum, 0)
        assert_eq(end.cnum, source.length())
      }
    }
  }
}
