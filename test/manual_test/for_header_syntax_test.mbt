///|
fn for_header_rejected_expressions() -> Array[String] {
  [
    "if true { 1 } else { 2 }", "match value { _ => value }", "while true {}", "for ;; {}",
    "try value catch { _ => value }", "try! value", "lexmatch value { re\"x\" => value }",
    "lexscan value { re\"x\" => value }", "∀ x: Int, x > 0", "label~: { value }",
    "x => x", "_ => value", "(x) => x", "(x: Int) => x", "(x, y) => x", "() => value",
    "value |> transform", "transform <| value", "value catch { _ => value }", "value + if true { 1 } else { 2 }",
  ]
}

///|
test "for update and foreach target require infix expressions" {
  for expr in for_header_rejected_expressions() {
    for
      source in [
        "fn f() { for i = 0;; i = " + expr + " {} }",
        "fn f() { for x in " + expr + " {} }",
      ] {
      expect_rejected(source, source)
      let lex = @lexer.tokens_from_string(source, comment=true)
      let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_)))
      let accepted = try {
        ignore(@yacc_parser.structure(tokens))
        true
      } catch {
        _ => false
      }
      assert_false(accepted, msg=source)
    }
  }
}

///|
test "grouped for expressions preserve ASTs and source locations" {
  for
    expr in [
      "(if true { 1 } else { 2 })", "(match value { _ => value })", "(x => x)", "((x: Int) => x)",
      "(value |> transform)", "(transform <| value)", "(try! value)", "(label~: { value })",
      "fn(x) { x }", "async fn(x) { x }", "{ value }", "value + 1",
    ] {
    for
      source in [
        "fn f() { for i = 0;; i = " + expr + " {} }",
        "fn f() { for x in " + expr + " {} }",
      ] {
      expect_accepted(source, source)
      @basic.show_loc.protect(String, () => expect_accepted(source, source))
    }
  }
  for
    source in [
      "fn f() { for i = if true { 1 } else { 2 } {} }", "fn f() { for i = value |> transform;; i = (value |> transform) {} }",
      "fn f() { for x in values; i = if true { 1 } else { 2 }; i = x => x {} }",
      "fn f() { for x in values; i = value |> transform; i = if true { 1 } else { 2 } {} }",
    ] {
    expect_accepted(source, source)
    @basic.show_loc.protect(String, () => expect_accepted(source, source))
  }
}

///|
test "invalid for headers recover declarations and mbtx locations" {
  for newline in ["\n", "\r\n"] {
    for
      bad in [
        "fn f() { for i = 0;; i = if true { 1 } else { 2 } {} }", "fn f() { for i = 0;; i = value |> transform {} }",
        "fn f() { for x in if true { xs } else { ys } {} }", "fn f() { for x in value |> transform {} }",
      ] {
      let header = "---" + newline + "// 🐇" + newline + "---" + newline
      let source = header + bad + newline + "fn after() { 42 }"
      let (hand, reports) = @parser.parse_mbtx_string(source, name="for.mbtx")
      assert_false(reports.is_empty(), msg=source)
      assert_true(
        hand.body.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
        msg=source,
      )
      let parsed = @untyped_cst.parse_mbtx(source, name="for.mbtx")
      assert_false(parsed.diagnostics.is_empty(), msg=source)
      let (impls, lowering_reports) = parsed.body.to_impls()
      assert_true(impls.is_empty(), msg=source)
      assert_false(lowering_reports.is_empty(), msg=source)
      assert_eq(
        parsed.body.root().source_span,
        (0, source.length()),
        msg=source,
      )
      assert_true(
        parsed.body.root().children.any(entry => {
          entry.1.kind is Impl_Function &&
          source[entry.1.source_span.0:entry.1.source_span.1].contains(
            "fn after()",
          )
        }),
        msg=source,
      )
      assert_eq(reports[0].loc.start.fname, "for.mbtx")
      assert_eq(reports[0].loc.start.lnum, 4)
      assert_eq(parsed.diagnostics[0].loc.start.fname, "for.mbtx")
      assert_eq(parsed.diagnostics[0].loc.start.lnum, 4)
    }
  }
}

///|
test "restricted for header diagnostics match handrolled reports" {
  for newline in ["\n", "\r\n"] {
    for expr in ["if true { 1 } else { 2 }", "x => x", "value |> transform"] {
      for
        source in [
          "fn f() { for i = 0;; i = " + expr + " {} }",
          "fn f() { for x in " + expr + " {} }",
        ] {
        let source = "// 🐇" + newline + source
        let (_, hand) = @parser.parse_string(source, name="for.mbt")
        let cst = reports_from_view(
          @untyped_cst.parse_structure(source, name="for.mbt").diagnostics_view(),
        )
        let hand_json = @basic.show_loc.protect(Json, () => Json(hand))
        let cst_json = @basic.show_loc.protect(Json, () => Json(cst))
        assert_eq(hand_json, cst_json, msg=source)
      }
    }
  }
}

///|
test "nested invalid foreach targets retain following declarations" {
  for newline in ["\n", "\r\n"] {
    for
      bad in [
        "fn f() { for x in for ;; {} {} }", "fn f() { for x in value catch { _ => value } {} }",
      ] {
      let source = bad + newline + "fn after() {}"
      let (hand, reports) = @parser.parse_string(
        source,
        name="for_recovery.mbt",
      )
      let cst = @untyped_cst.parse_structure(source, name="for_recovery.mbt")
      assert_false(reports.is_empty(), msg=source)
      assert_false(cst.diagnostics_view().is_empty(), msg=source)
      let hand_json = @basic.show_loc.protect(Json, () => Json(reports))
      let cst_json = @basic.show_loc.protect(Json, () => {
        Json(reports_from_view(cst.diagnostics_view()))
      })
      assert_eq(hand_json, cst_json, msg=source)
      assert_true(
        hand.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
        msg=source,
      )
      assert_true(
        cst.root().children.any(entry => {
          entry.1.kind is Impl_Function &&
          source[entry.1.source_span.0:entry.1.source_span.1].contains(
            "fn after()",
          )
        }),
        msg=source,
      )
      assert_eq(cst.root().source_span, (0, source.length()), msg=source)
    }
  }
}
