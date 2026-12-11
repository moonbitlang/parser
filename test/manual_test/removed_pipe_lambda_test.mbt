///|
fn removed_pipe_lambda_expressions() -> Array[String] {
  [
    "value |> fn(x) { x }", "value |> async fn(x) { x }", "value |> fn(x: Int) -> Int { x }",
    "value |> (fn(x) { x })", "value |> (((fn(x) { x })))", "value |> ((x: Int) => x)",
    "value |> (((x: Int) => { x }))", "value |> { fn(x) { x } }", "value |> ({ fn(x) { x } })",
    "value |> { (x: Int) => x }",
  ]
}

///|
test "deprecated single named pipe functions reject every syntax entry" {
  for expr in removed_pipe_lambda_expressions() {
    let source = "fn f() { " + expr + " }"
    expect_rejected(source, expr)
    let lex = @lexer.tokens_from_string(expr, comment=false)
    assert_true(lex.errors.is_empty(), msg=expr)
    let (_, hand_reports) = @handrolled_parser.parse_expr(lex.tokens)
    assert_eq(hand_reports.length(), 1, msg=expr)
    let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_)))
    let rejected = try {
      ignore(@yacc_parser.expression(tokens))
      false
    } catch {
      UnexpectedToken(PIPE, (start, end), _) => {
        assert_eq(start, hand_reports[0].loc.start, msg=expr)
        assert_eq(end, hand_reports[0].loc.end, msg=expr)
        true
      }
      _ => fail("unexpected LR failure: " + expr)
    }
    assert_true(rejected, msg=expr)
    let cst = @untyped_cst.parse_expression(expr)
    let cst_reports = reports_from_view(cst.diagnostics_view())
    assert_eq(Json(hand_reports), Json(cst_reports), msg=expr)
    assert_eq(cst.root().source_span, (0, expr.length()))
    let (lowered, reports) = cst.to_expr()
    assert_true(lowered is None, msg=expr)
    assert_eq(reports.length(), 1, msg=expr)
    let file_tokens = @lexer.tokens_from_string(source, comment=false).tokens.filter(t => {
        !(t.0 is NEWLINE || t.0 is COMMENT(_))
      },
    )
    let rejected_file = try {
      ignore(@yacc_parser.structure(file_tokens))
      false
    } catch {
      UnexpectedToken(PIPE, _, _) => true
      _ => fail("unexpected LR file failure: " + expr)
    }
    assert_true(rejected_file, msg=expr)
  }
}

///|
test "pipe checks preserve modern lambdas and other expression contexts" {
  for
    expr in [
      "value |> x => { x }", "value |> (x => x)", "value |> (((x) => x))", "value |> fn() { value }",
      "value |> fn(a, b) { a }", "value |> fn(_) { value }", "value |> ((_ : Int) => value)",
      "value |> fn(x~) { x }", "value |> fn(x? = 1) { x }", "value |> transform",
      "value |> @pkg.transform", "value |> T::transform", "value |> ((fn(x) { x })())",
      "value |> (fn(x) { x }: (Int) -> Int)", "value |> (if flag { fn(x) { x } } else { fn(x) { x } })",
      "value |> { before(); fn(x) { x } }", "value |> fn(x) { x } + 1", "value <| fn(x) { x }",
      "value <| ((x: Int) => x)", "fn(x) { x }", "((x: Int) => x)", "consume(fn(x) { x })",
      "value |> x => { consume(fn(y) { y }) }", "value |> fn(a, b) { a |> x => { x } }",
      "value |> x => { x } |> transform",
    ] {
    let source = "fn f() { " + expr + " }"
    expect_accepted(source, expr)
    @basic.show_loc.protect(String, () => expect_accepted(source, expr))
  }
}

///|
test "pipe removal diagnostics retain recovery and mbtx offsets" {
  for newline in ["\n", "\r\n"] {
    let header = "---" +
      newline +
      "// 😀" +
      newline +
      "experimental = true" +
      newline +
      "---" +
      newline
    let body = "fn bad() { \"😀\" |> (((x: Int) => x)) }" +
      newline +
      "fn after() { 42 }"
    for source in [body, header + body] {
      let name = "pipe.mbtx"
      let (hand, hand_reports) = @parser.parse_mbtx_string(source, name~)
      let (_, yacc_reports) = @parser.parse_mbtx_string(
        source,
        name~,
        parser=MoonYacc,
      )
      let cst = @untyped_cst.parse_mbtx(source, name~)
      assert_eq(hand_reports.length(), 1, msg=source)
      assert_eq(yacc_reports.length(), 1, msg=source)
      assert_eq(cst.diagnostics.length(), 1, msg=source)
      assert_eq(hand_reports[0].loc, yacc_reports[0].loc, msg=source)
      assert_eq(hand_reports[0].loc, cst.diagnostics[0].loc, msg=source)
      assert_eq(hand_reports[0].msg, cst.diagnostics[0].msg, msg=source)
      assert_eq(hand_reports[0].loc.start.fname, name)
      assert_eq(
        hand_reports[0].loc.end.cnum - hand_reports[0].loc.start.cnum,
        2,
      )
      assert_true(
        hand.body.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
      )
      assert_eq(cst.body.root().source_span, (0, source.length()))
      assert_true(cst.body.to_impls().0.is_empty())
      assert_eq(@fmt.format_mbtx(source, block_line=false), source)
    }
  }
}

///|
test "pipe reductions reject each link without leaking between invocations" {
  let source = "value |> fn(x) { x } |> fn(y) { y }"
  let lex = @lexer.tokens_from_string(source, comment=false)
  let (_, reports) = @handrolled_parser.parse_expr(lex.tokens)
  assert_eq(reports.length(), 2)
  assert_eq(
    @untyped_cst.parse_expression(source).diagnostics_view().length(),
    2,
  )
  let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_)))
  let rejected = try {
    ignore(@yacc_parser.expression(tokens))
    false
  } catch {
    UnexpectedToken(PIPE, (start, _), _) => {
      assert_eq(start.cnum, reports[0].loc.start.cnum)
      true
    }
    _ => false
  }
  assert_true(rejected)
  expect_accepted("fn f() { value |> x => { x } }", "pipe_after_failure")
}
