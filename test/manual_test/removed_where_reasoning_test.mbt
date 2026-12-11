///|
test "legacy reasoning where fields reject all file parser entries" {
  for
    source in [
      "fn f() where { reasoning: \"ok\" } {}", "fn f() { for ;; {} where { reasoning: \"ok\" } }",
      "fn f() { for x in xs {} where { reasoning: (1 + 2) } }", "fn f() { for i = 0; i < 1; i = i + 1 {} nobreak {} where { proof_invariant: true, reasoning: \"ok\" } }",
    ] {
    expect_rejected(source, source)
    let (hand, hand_reports) = @parser.parse_string(source)
    let (_, yacc_reports) = @parser.parse_string(source, parser=MoonYacc)
    let cst = @untyped_cst.parse_structure(source)
    assert_eq(hand_reports.length(), 1, msg=source)
    assert_eq(yacc_reports.length(), 1, msg=source)
    assert_eq(cst.diagnostics_view().length(), 1, msg=source)
    assert_eq(hand_reports[0].loc, yacc_reports[0].loc, msg=source)
    assert_eq(hand_reports[0].loc, cst.diagnostics_view()[0].loc, msg=source)
    assert_eq(hand_reports[0].msg, cst.diagnostics_view()[0].msg, msg=source)
    assert_eq(hand_reports[0].loc.end.cnum - hand_reports[0].loc.start.cnum, 9)
    assert_false(hand.is_empty(), msg=source)
    let (lowered, reports) = cst.to_impls()
    assert_true(lowered.is_empty(), msg=source)
    assert_eq(reports.length(), 1, msg=source)
    let tokens = @lexer.tokens_from_string(source, comment=false).tokens.filter(t => {
        !(t.0 is NEWLINE || t.0 is COMMENT(_))
      },
    )
    let rejected = try {
      ignore(@yacc_parser.structure(tokens))
      false
    } catch {
      UnexpectedToken(LIDENT("reasoning"), (start, end), _) => {
        assert_eq(start, hand_reports[0].loc.start, msg=source)
        assert_eq(end, hand_reports[0].loc.end, msg=source)
        true
      }
      _ => fail("unexpected LR failure: " + source)
    }
    assert_true(rejected, msg=source)
  }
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

///|
test "where field removal preserves expression and mbtx recovery positions" {
  let expr = "for ;; {} where { reasoning: 1 }"
  let lex = @lexer.tokens_from_string(expr, comment=false)
  let (_, hand_reports) = @handrolled_parser.parse_expr(lex.tokens)
  let cst = @untyped_cst.parse_expression(expr)
  assert_eq(hand_reports.length(), 1)
  assert_eq(cst.diagnostics_view().length(), 1)
  assert_eq(hand_reports[0].loc, cst.diagnostics_view()[0].loc)
  assert_true(cst.to_expr().0 is None)
  let rejected = try {
    ignore(
      @yacc_parser.expression(
        lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_))),
      ),
    )
    false
  } catch {
    UnexpectedToken(LIDENT("reasoning"), (start, end), _) => {
      assert_eq(start, hand_reports[0].loc.start)
      assert_eq(end, hand_reports[0].loc.end)
      true
    }
    _ => false
  }
  assert_true(rejected)
  for newline in ["\n", "\r\n"] {
    let source = "---" +
      newline +
      "// 😀" +
      newline +
      "experimental = true" +
      newline +
      "---" +
      newline +
      "fn bad() where { // 🐇" +
      newline +
      " reasoning: \"ok\" } {}" +
      newline +
      "fn after() { 42 }"
    let (hand, hand_reports) = @parser.parse_mbtx_string(
      source,
      name="reasoning.mbtx",
    )
    let (_, yacc_reports) = @parser.parse_mbtx_string(
      source,
      name="reasoning.mbtx",
      parser=MoonYacc,
    )
    let parsed = @untyped_cst.parse_mbtx(source, name="reasoning.mbtx")
    assert_eq(hand_reports.length(), 1, msg=source)
    assert_eq(yacc_reports.length(), 1, msg=source)
    assert_eq(parsed.diagnostics.length(), 1, msg=source)
    assert_eq(hand_reports[0].loc, yacc_reports[0].loc, msg=source)
    assert_eq(hand_reports[0].loc, parsed.diagnostics[0].loc, msg=source)
    assert_eq(hand_reports[0].loc.start.fname, "reasoning.mbtx")
    assert_eq(hand_reports[0].loc.start.lnum, 6)
    assert_true(
      hand.body.last()
      is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
    )
    assert_eq(parsed.body.root().source_span, (0, source.length()))
    assert_true(parsed.body.to_impls().0.is_empty())
    assert_eq(@fmt.format_mbtx(source, block_line=false), source)
  }
  expect_accepted(
    "fn f() where { proof_reasoning: \"ok\" } {}", "where_after_failure",
  )
}
