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
/// Reject only the name at a method-specific production during reduction.
fn ReductionContext::reject_removed_operator_method(
  self : ReductionContext,
  token : @tokens.Token,
  name : String,
  loc : (Position, Position),
) -> Unit {
  match name {
    "op_get" | "op_set" | "op_as_view" => self.reject(token, loc, [])
    _ => ()
  }
}

///|
/// Inspect only the right operand's grouping shells during pipe reduction.
fn removed_pipe_function(expr : Expr) -> Bool {
  for expr = expr {
    match expr {
      Group(expr~, ..) => continue expr
      Function(
        func={ parameters: More(Positional(ty~, ..), tail=Empty), kind, .. },
        ..
      ) => break !(kind is Arrow) || ty is Some(_)
      _ => break false
    }
  }
}
