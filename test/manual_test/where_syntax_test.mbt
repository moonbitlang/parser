///|
fn where_has_missing_node(node : @untyped_cst.CstNode) -> Bool {
  if node.kind is Missing || node.kind is Expr_MissingExpr {
    return true
  }
  node.children.any(entry => where_has_missing_node(entry.1))
}

///|
test "where clauses require complete labelled fields before lowering" {
  for newline in ["\n", "\r\n"] {
    for
      clause in [
        "where", "where { proof_reasoning }", "where { proof_reasoning \"ok\" }",
        "where { 1 }", "where { : \"ok\" }", "where { Proof: \"ok\" }", "where { proof_reasoning: }",
        "where { proof_reasoning = \"ok\" }",
      ] {
      let source = "fn f() { for ;; {} " +
        clause +
        " }" +
        newline +
        "fn after() { 42 }"
      expect_rejected(source, clause)
      let parsed = @untyped_cst.parse_structure(source)
      assert_false(parsed.diagnostics_view().is_empty(), msg=source)
      let (impls, reports) = parsed.to_impls()
      assert_true(impls.is_empty(), msg=source)
      assert_false(reports.is_empty(), msg=source)
      assert_eq(parsed.root().source_span, (0, source.length()), msg=source)
      if clause != "where { Proof: \"ok\" }" {
        assert_true(where_has_missing_node(parsed.root()), msg=source)
      }
      assert_true(
        parsed.root().children.any(entry => {
          source[entry.1.source_span.0:entry.1.source_span.1].contains(
            "fn after()",
          )
        }),
        msg=source,
      )
      let (hand, _) = @parser.parse_string(source)
      assert_true(
        hand.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
        msg=source,
      )
    }
  }
}

///|
test "function where clauses reject record field puns" {
  for
    clause in [
      "where { proof_reasoning }", "where { proof_reasoning \"ok\" }", "where { proof_reasoning: }",
      "where { : \"ok\" }",
    ] {
    expect_rejected("fn f() " + clause + " {}", clause)
  }
}

///|
test "complete where fields preserve comments and AST locations" {
  for newline in ["\n", "\r\n"] {
    for
      source in [
        "fn f() where {} {}", "fn f() { for ;; {} where {} }", "fn f() where { proof_reasoning: \"ok\", other: value } {}",
        "fn f() { for x in xs {} where { proof_reasoning: \"ok\" } }", "fn f() { for ;; {} where { // 🐇\n proof_reasoning: // 🦀\n \"ok\", } }",
        "fn f() { let proof_reasoning = 1; let x = {proof_reasoning}; x }",
      ] {
      let source = source.replace_all(old="\n", new=newline)
      expect_accepted(source, source)
      @basic.show_loc.protect(String, () => expect_accepted(source, source))
    }
  }
}

///|
test "where diagnostics match handrolled reports during declaration recovery" {
  for newline in ["\n", "\r\n"] {
    for
      source in [
        "fn f() where { Proof: \"ok\" } {}\nfn after() {}", "fn f() { for ;; {} where { Proof: \"ok\" } }\nfn after() {}",
        "fn f() where\nfn after() {}", "fn f() where // 🐇\nfn after() {}", "fn f() where",
        "fn f() where }\nfn after() {}",
      ] {
      let source = source.replace_all(old="\n", new=newline)
      let (hand, hand_reports) = @parser.parse_string(source, name="where.mbt")
      let parsed = @untyped_cst.parse_structure(source, name="where.mbt")
      let cst_reports = reports_from_view(parsed.diagnostics_view())
      assert_false(hand_reports.is_empty(), msg=source)
      let hand_json = @basic.show_loc.protect(Json, () => Json(hand_reports))
      let cst_json = @basic.show_loc.protect(Json, () => Json(cst_reports))
      assert_eq(hand_json, cst_json, msg=source)
      assert_eq(parsed.root().source_span, (0, source.length()), msg=source)
      if source.contains("fn after()") {
        assert_true(
          hand.last()
          is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
          msg=source,
        )
        assert_true(
          parsed.root().children.any(entry => {
            source[entry.1.source_span.0:entry.1.source_span.1].contains(
              "fn after()",
            )
          }),
          msg=source,
        )
      }
    }
  }
}
