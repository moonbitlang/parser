///|
test "extend labels lex as a keyword followed by illegal tildes" {
  for (source, count) in [("extend~", 1), ("extend~~", 2)] {
    for comment in [true, false] {
      let lex = @lexer.tokens_from_string(source, comment~)
      guard lex.tokens[0] is (EXTEND, start, end) else {
        fail("extend label bypassed keyword classification")
      }
      assert_eq(start.cnum, 0)
      assert_eq(end.cnum, 6)
      assert_eq(lex.errors.length(), count)
      for i, (start, end, error) in lex.errors {
        assert_true(error is IllegalCharacter('~'))
        assert_eq(start.cnum, 6 + i)
        assert_eq(end.cnum, 7 + i)
      }
      assert_false(
        lex.tokens.any(t => t.0 is (POST_LABEL(_) | POST_LABEL_TRANSPARENT(_))),
      )
    }
  }
}

///|
test "ordinary labels and existing keyword labels keep their token kinds" {
  for
    (source, transparent) in [
      ("value~", false),
      ("value~~", true),
      ("if~", false),
      ("if~~", true),
    ] {
    let lex = @lexer.tokens_from_string(source, comment=false)
    assert_eq(lex.errors.length(), 0)
    assert_eq(lex.tokens[0].0 is POST_LABEL_TRANSPARENT(_), transparent)
    assert_eq(lex.tokens[0].0 is POST_LABEL(_), !transparent)
    assert_eq(lex.tokens[0].2.cnum, source.length())
  }
}
