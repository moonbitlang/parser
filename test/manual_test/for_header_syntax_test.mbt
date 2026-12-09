///|
test "ordinary for updates and foreach targets accept full expressions" {
  for
    expr in [
      "if true { 1 } else { 2 }", "match value { _ => value }", "while true {}",
      "for ;; {}", "try value catch { _ => value }", "try! value", "lexmatch value { re\"x\" => value }",
      "lexscan value { re\"x\" => value }", "∀ x: Int, x > 0", "label~: { value }",
      "x => x", "_ => value", "(x) => x", "(x: Int) => x", "(x, y) => x", "() => value",
      "value |> transform", "transform <| value", "value catch { _ => value }", "writer <+ \"text\"",
      "p → q",
    ] {
    for
      source in [
        "fn f() { for i = 0;; i = " + expr + " {} }",
        "fn f() { for x in " + expr + " {} }",
      ] {
      @basic.show_loc.protect(Json, () => expect_accepted(source, source))
      let formatted = @fmt.format(source, block_line=false)
      assert_eq(@fmt.format(formatted, block_line=false), formatted, msg=source)
      assert_eq(
        cst_impls_json(formatted, ""),
        cst_impls_json(source, ""),
        msg=source,
      )
    }
  }
}

///|
test "infix operands, loop conditions and comprehensions keep their restrictions" {
  for
    source in [
      "fn f() { for i = 0;; i = value + if true { 1 } else { 2 } {} }", "fn f() { for x in value + if true { 1 } else { 2 } {} }",
      "fn f() { [for x in values |> transform => x] }", "fn f() { [for i = 0;; i = value |> transform => i] }",
      "fn f() { for i = 0; if flag { true } else { false }; i = i + 1 {} }",
    ] {
    expect_rejected(source, source)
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
        "fn f() { for i = 0;; i = value |> {} }", "fn f() { for x in values |> {} }",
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
