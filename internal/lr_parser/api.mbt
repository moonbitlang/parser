///|
#derive(Debug)
pub suberror ParseError {
  UnexpectedToken(
    @tokens.Token,
    (@basic.Position, @basic.Position),
    Array[@tokens.TokenKind],
  )
  UnexpectedEndOfInput(@basic.Position, Array[@tokens.TokenKind])
}

///|
fn translate(error : @engine.ParseError) -> ParseError {
  match error {
    UnexpectedEndOfInput(pos, expected) =>
      UnexpectedEndOfInput(pos, expected.map(public_token_kind))
    UnexpectedToken(token, loc, expected) =>
      UnexpectedToken(public_token(token), loc, expected.map(public_token_kind))
  }
}

///|
fn[T] finish(
  context : @engine.ReductionContext,
  value : T,
) -> T raise ParseError {
  if context.failure() is Some(failure) {
    raise UnexpectedToken(failure.token, failure.loc, failure.expected)
  }
  value
}

///|
fn engine_tokens(
  tokens : @tokens.Triples,
  context : @engine.ReductionContext,
) -> Array[(@engine.Token, @basic.Position, @basic.Position)] {
  tokens.map(fn(triple) {
    let (token, start, end) = triple
    (engine_token(token, context), start, end)
  })
}

///|
pub fn structure(
  tokens : @tokens.Triples,
  initial_pos? : @basic.Position,
) -> @syntax.Impls raise ParseError {
  let context = @engine.ReductionContext::new()
  let value = @engine.raw_structure(
    engine_tokens(tokens, context),
    initial_pos?,
  ) catch {
    error => {
      ignore(finish(context, ()))
      raise translate(error)
    }
  }
  finish(context, value)
}

///|
pub fn expression(
  tokens : @tokens.Triples,
  initial_pos? : @basic.Position,
) -> @syntax.Expr raise ParseError {
  let context = @engine.ReductionContext::new()
  let value = @engine.raw_expression(
    engine_tokens(tokens, context),
    initial_pos?,
  ) catch {
    error => {
      ignore(finish(context, ()))
      raise translate(error)
    }
  }
  finish(context, value)
}
