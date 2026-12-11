///|
test "reasoning is a labelled where field on functions and loops" {
  for
    source in [
      "fn f() where { reasoning: \"ok\" } {}", "fn f() { for ;; {} where { reasoning: \"ok\" } }",
      "fn f() { for x in xs {} where { reasoning: (1 + 2) } }", "fn f() { for i = 0; i < 1; i = i + 1 {} nobreak {} where { proof_invariant: true, reasoning: \"ok\" } }",
    ] {
    @basic.show_loc.protect(Json, () => expect_accepted(source, source))
  }
  let expr = expect_expression("for ;; {} where { reasoning: 1 }")
  guard expr is For(where_clause=Some(clause), ..) else {
    fail("expected a loop with a where clause")
  }
  guard clause.fields.head() is Some(field) else { fail("missing where field") }
  assert_eq(field.label.name, "reasoning")
  assert_true(field.expr is Constant(c=Int("1"), ..))
}

///|
test "reasoning remains an ordinary identifier outside where fields" {
  for
    source in [
      "fn f() where {} {}", "fn f() where { proof_reasoning: \"ok\", unknown: 1 } {}",
      "fn f() { for ;; {} where { proof_reasoning: \"ok\" } }", "let reasoning = 1",
      "fn reasoning() {}", "fn f(reasoning: Int) { reasoning }", "fn f() { let reasoning = 1; { reasoning } }",
      "fn f() { { reasoning: 1 } }", "fn f() { object.reasoning(); @pkg.reasoning(); consume(reasoning=1) }",
      "fn f() where { proof_reasoning: { reasoning: 1 } } {}", "fn f() where { proof_reasoning: reasoning } {}",
    ] {
    expect_accepted(source, source)
    @basic.show_loc.protect(String, () => expect_accepted(source, source))
  }
}

///|
test "malformed where clauses retain their original syntax diagnostics" {
  for
    source in [
      "fn f() where { reasoning } {}", "fn f() where { reasoning \"ok\" } {}", "fn f() where { reasoning: } {}",
      "fn f() where { reasoning: 1", "fn f() where { reasoning: 1, other: } {}",
    ] {
    expect_rejected(source, source)
    let current = source.replace_all(old="reasoning", new="evidence_")
    let (_, hand_reports) = @parser.parse_string(source)
    let (_, current_hand_reports) = @parser.parse_string(current)
    let cst = @untyped_cst.parse_structure(source)
    let current_cst = @untyped_cst.parse_structure(current)
    assert_false(hand_reports.is_empty(), msg=source)
    assert_false(cst.diagnostics_view().is_empty(), msg=source)
    @basic.show_loc.protect(Json, () => {
      assert_eq(Json(hand_reports), Json(current_hand_reports), msg=source)
      assert_eq(
        Json(reports_from_view(cst.diagnostics_view())),
        Json(reports_from_view(current_cst.diagnostics_view())),
        msg=source,
      )
    })
  }
}
