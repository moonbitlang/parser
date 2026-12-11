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
