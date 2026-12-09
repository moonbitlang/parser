///|
priv enum LeftValue {
  Var(Var)
  Field(Expr, Accessor)
  Array(Expr, Expr)
}

///|
fn mk_loc(loc : (Position, Position)) -> Location {
  { start: loc.0, end: loc.1, }
}

///|
test "parse errors retain lexer tokens, expected kinds and positions" {
  fn pos(offset : Int32) -> Position {
    { fname: "error.mbt", lnum: 1, bol: 0, cnum: offset, }
  }
  let tokens : @tokens.Triples = [
    (FN, pos(0), pos(2)),
    (RPAREN, pos(3), pos(4)),
    (EOF, pos(4), pos(4)),
  ]
  try {
    ignore(expression(tokens))
    fail("expected UnexpectedToken")
  } catch {
    ParseError::UnexpectedToken(RPAREN, (start, end), expected) => {
      assert_eq(start, pos(3))
      assert_eq(end, pos(4))
      assert_true(expected.contains(@tokens.TK_LPAREN))
    }
    error => raise error
  }
}

///|
test "empty token streams report the supplied initial position" {
  let initial_pos : Position = {
    fname: "empty.mbt",
    lnum: 3,
    bol: 12,
    cnum: 17,
  }
  for file in [true, false] {
    try {
      if file {
        ignore(structure([], initial_pos~))
      } else {
        ignore(expression([], initial_pos~))
      }
      fail("expected UnexpectedEndOfInput")
    } catch {
      ParseError::UnexpectedEndOfInput(pos, expected) => {
        assert_eq(pos, initial_pos)
        assert_eq(pos.lnum, initial_pos.lnum)
        assert_eq(pos.bol, initial_pos.bol)
        assert_false(expected.is_empty())
      }
      error => raise error
    }
  }
}
