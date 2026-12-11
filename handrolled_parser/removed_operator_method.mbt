///|
/// These names are removed only in method syntax, not as ordinary identifiers.
fn State::reject_removed_operator_method(
  self : State,
  name : String,
  loc : Location,
) -> Unit {
  match name {
    "op_get" | "op_set" | "op_as_view" =>
      self.report_error({
        loc,
        msg: "The method name `\{name}` is no longer supported; use the operator directly or a normal method name with `#alias`.",
      })
    _ => ()
  }
}
