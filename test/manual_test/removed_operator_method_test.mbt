///|
fn removed_operator_method_names() -> Array[String] {
  ["op_get", "op_set", "op_as_view"]
}

///|
fn assert_operator_lr_rejected(
  source : String,
  structure~ : Bool,
  expected_loc : @basic.Location,
) -> Unit raise {
  let lex = @lexer.tokens_from_string(source, comment=false)
  assert_true(lex.errors.is_empty(), msg=source)
  let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_)))
  let rejected = try {
    if structure {
      ignore(@yacc_parser.structure(tokens))
    } else {
      ignore(@yacc_parser.expression(tokens))
    }
    false
  } catch {
    UnexpectedToken(token, (start, end), expected) => {
      assert_true(token is LIDENT(_) || token is DOT_LIDENT(_), msg=source)
      assert_eq(start, expected_loc.start, msg=source)
      assert_eq(end, expected_loc.end, msg=source)
      assert_true(expected.is_empty(), msg=source)
      true
    }
    _ => fail("unexpected LR failure: " + source)
  }
  assert_true(rejected, msg=source)
}

///|
test "removed operator method calls and references reject every parser entry" {
  for name in removed_operator_method_names() {
    for
      expr in [
        "value.\{name}(0)",
        "value..\{name}(0)",
        "T::\{name}",
        "T::\{name}(value, 0)",
        "@pkg.T::\{name}",
        "&T::\{name}",
        "(T::\{name})(value)",
        "(value // 😀\n).\{name}(0)",
        "value.. // 😀\n\{name}(0)",
        "T:: // 😀\n\{name}",
      ] {
      let source = "fn f() { " + expr + " }"
      expect_rejected(source, expr)
      let tokens = @lexer.tokens_from_string(expr, comment=false).tokens
      let (_, reports) = @handrolled_parser.parse_expr(tokens)
      assert_eq(reports.length(), 1, msg=expr)
      assert_operator_lr_rejected(expr, structure=false, reports[0].loc)
      let cst = @untyped_cst.parse_expression(expr)
      assert_eq(
        Json(reports),
        Json(reports_from_view(cst.diagnostics_view())),
        msg=expr,
      )
      assert_eq(cst.root().source_span, (0, expr.length()))
      assert_true(cst.to_expr().0 is None, msg=expr)
    }
  }
}

///|
test "removed operator method declarations reject token and source entries" {
  for name in removed_operator_method_names() {
    for
      source in [
        "fn T::\{name}(self: T) {}",
        "fn[T] @pkg.Box::\{name}(value: T) {}",
        "fn &T::\{name}() {}",
        "pub async fn T::\{name}() {}",
        "declare fn T::\{name}() -> Int",
        "extern \"C\" fn T::\{name}() = \"op\"",
        "#alias(\"_[_]\")\nfn T::\{name}(self: T) {}",
        "fn T:: // 😀\n\{name}() {}",
      ] {
      expect_rejected(source, source)
      let (_, reports) = @parser.parse_string(source)
      assert_eq(reports.length(), 1, msg=source)
      assert_operator_lr_rejected(source, structure=true, reports[0].loc)
      let cst = @untyped_cst.parse_structure(source)
      assert_eq(
        Json(reports),
        Json(reports_from_view(cst.diagnostics_view())),
        msg=source,
      )
      assert_true(cst.to_impls().0.is_empty(), msg=source)
    }
  }
}

///|
test "operator names remain ordinary identifiers outside method syntax" {
  for name in removed_operator_method_names() {
    for
      source in [
        "fn \{name}() {}",
        "declare fn \{name}() -> Int",
        "extern \"C\" fn \{name}() = \"op\"",
        "let \{name} = 0",
        "fn f(\{name}: Int) { \{name} }",
        "fn f() { @pkg.\{name}(0); \{name}(0) }",
        "fn f() { value.\{name}; (value.\{name})(0); ({\{name}: fn(x) { x }}).\{name} }",
        "fn f() { value.\{name} // 😀\n(0) }",
        "trait Trait { fn \{name}(Self) -> Unit }\nimpl Trait for Int with fn \{name}(self: Int) {}",
        "#alias(\"_[_]\")\nfn T::get(self: T, index: Int) -> Int { index }",
        "fn f() { value.get // 😀\n(0); value.. // 😀\nset(0, 1) }",
      ] {
      expect_accepted(source, source)
      @basic.show_loc.protect(String, () => expect_accepted(source, source))
    }
  }
}

///|
test "operator method errors preserve declarations CST source and mbtx positions" {
  for newline in ["\n", "\r\n"] {
    let header = "---" +
      newline +
      "// 😀" +
      newline +
      "experimental = true" +
      newline +
      "---" +
      newline
    for
      bad in [
        "fn T::op_get() {}", "fn bad() { \"😀\"..op_set(0, 1) }", "let x = @pkg.T::op_as_view",
      ] {
      let body = bad + newline + "fn after() { 42 }"
      for source in [body, header + body] {
        let (hand, hand_reports) = @parser.parse_mbtx_string(
          source,
          name="operator.mbtx",
        )
        let (_, lr_reports) = @parser.parse_mbtx_string(
          source,
          name="operator.mbtx",
          parser=MoonYacc,
        )
        let cst = @untyped_cst.parse_mbtx(source, name="operator.mbtx")
        assert_eq(hand_reports.length(), 1, msg=source)
        assert_eq(lr_reports.length(), 1, msg=source)
        assert_eq(cst.diagnostics.length(), 1, msg=source)
        assert_eq(hand_reports[0].loc, lr_reports[0].loc, msg=source)
        assert_eq(hand_reports[0].loc, cst.diagnostics[0].loc, msg=source)
        assert_eq(hand_reports[0].msg, cst.diagnostics[0].msg, msg=source)
        assert_true(
          hand.body.last()
          is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
        )
        assert_eq(cst.body.root().source_span, (0, source.length()))
        assert_true(
          cst.body.root().children.any(pair => {
            pair.1.kind is Impl_Function &&
            source[pair.1.source_span.0:pair.1.source_span.1].contains(
              "fn after()",
            )
          }),
        )
        assert_true(cst.body.to_impls().0.is_empty())
        assert_eq(
          @fmt.format_mbtx(source, block_line=false),
          source,
          msg=source,
        )
      }
    }
  }
}

///|
test "operator method reduction errors do not leak across invocations" {
  let source = "value.op_get(0); value..op_set(0, 1); T::op_as_view"
  let file = "fn f() { " + source + " }"
  let (_, reports) = @parser.parse_string(file)
  assert_eq(reports.length(), 3)
  assert_eq(@untyped_cst.parse_structure(file).diagnostics_view().length(), 3)
  assert_operator_lr_rejected(file, structure=true, reports[0].loc)
  for
    expr in [
      "value.op_get(other.op_set(0, 1))", "value..op_get(other..op_set(0, 1))",
    ] {
    let tokens = @lexer.tokens_from_string(expr, comment=false).tokens
    let (_, nested_reports) = @handrolled_parser.parse_expr(tokens)
    assert_eq(nested_reports.length(), 2)
    assert_eq(
      Json(nested_reports),
      Json(
        reports_from_view(
          @untyped_cst.parse_expression(expr).diagnostics_view(),
        ),
      ),
    )
    assert_operator_lr_rejected(expr, structure=false, nested_reports[0].loc)
  }
  expect_accepted(
    "fn f() { @pkg.op_get(0); value.get(0) }", "after_operator_error",
  )
}
