///|
/// A syntax failure detected by a reduction, using the public token schema.
pub(all) struct ReductionFailure {
  token : @tokens.Token
  loc : (Position, Position)
  expected : Array[@tokens.TokenKind]
}

///|
/// One context is created for each call to the LR parser. Only terminals used
/// by context-sensitive productions carry it; no AST traversal is involved.
pub struct ReductionContext {
  mut failure : ReductionFailure?
}

///|
pub fn ReductionContext::new() -> ReductionContext {
  { failure: None, }
}

///|
pub fn ReductionContext::reject(
  self : ReductionContext,
  token : @tokens.Token,
  loc : (Position, Position),
  expected : Array[@tokens.TokenKind],
) -> Unit {
  if self.failure is None {
    self.failure = Some({ token, loc, expected, })
  }
}

///|
pub fn ReductionContext::failure(self : ReductionContext) -> ReductionFailure? {
  self.failure
}

///|
impl @debug.Debug for ReductionContext with fn to_repr(_self) {
  Debug::to_repr("<parser reduction context>")
}
