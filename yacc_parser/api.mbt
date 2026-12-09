///|
#derive(Debug)
pub suberror ParseError {
  UnexpectedEndOfInput(@basic.Position, Array[@tokens.TokenKind])
  UnexpectedToken(
    @tokens.Token,
    (@basic.Position, @basic.Position),
    Array[@tokens.TokenKind],
  )
}

///|
fn translate(error : @lr_parser.ParseError) -> ParseError {
  match error {
    UnexpectedEndOfInput(pos, expected) => UnexpectedEndOfInput(pos, expected)
    UnexpectedToken(token, loc, expected) =>
      UnexpectedToken(token, loc, expected)
  }
}

///|
pub fn structure(
  tokens : @tokens.Triples,
  initial_pos? : @basic.Position,
) -> @syntax.Impls raise ParseError {
  @lr_parser.structure(tokens, initial_pos?) catch {
    error => raise translate(error)
  }
}

///|
pub fn expression(
  tokens : @tokens.Triples,
  initial_pos? : @basic.Position,
) -> @syntax.Expr raise ParseError {
  @lr_parser.expression(tokens, initial_pos?) catch {
    error => raise translate(error)
  }
}
