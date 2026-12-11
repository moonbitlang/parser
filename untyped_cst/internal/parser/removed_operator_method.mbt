///|
/// Called only while parsing an actual method declaration, call or reference.
fn reject_removed_operator_method(
  state : ParserState,
  name : String,
  loc : Location,
) -> Unit {
  match name {
    "op_get" | "op_set" | "op_as_view" =>
      state.report(
        loc,
        "The method name `\{name}` is no longer supported; use the operator directly or a normal method name with `#alias`.",
      )
    _ => ()
  }
}
