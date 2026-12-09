///|
test "bare try operators reject suffixes without losing source or declarations" {
  for
    suffix in [
      " catch { _ => () }", " noraise {}", " catch { _ => () } noraise {}", " catch { _ => () } else { _ => () }",
    ] {
    for gap in ["", " // 😀\n", " // 😀\r\n"] {
      let expr = "try! f()" + gap + suffix
      let parsed = @untyped_cst.parse_expression(expr)
      assert_true(!parsed.diagnostics_view().is_empty(), msg=expr)
      boundary_assert_source(parsed.root(), expr)
      let (lowered, reports) = parsed.to_expr()
      assert_true(lowered is None, msg=expr)
      assert_true(!reports.is_empty(), msg=expr)
      let source = "fn bad() { " + expr + " }\r\nfn after() { 42 }"
      let parsed = @untyped_cst.parse_structure(source)
      assert_true(!parsed.diagnostics_view().is_empty(), msg=source)
      boundary_assert_source(parsed.root(), source)
      assert_true(
        parsed.root().children.any(pair => {
          let child = pair.1
          child.kind is Impl_Function &&
          child.text(source).contains("fn after() { 42 }")
        }),
        msg=source,
      )
    }
  }
}

///|
test "grouped try operators and noraise branches preserve their AST" {
  for
    source in [
      "(try! f()) catch { _ => () }", "try! (f() catch { _ => () })", "(try! f()) catch {} noraise {}",
      "try! (f() catch {} noraise {})", "try! f() |> g", "try! x |> y => { y }",
      "try f() catch {}", "try f() catch {} noraise {}", "f() catch {} noraise {}",
      "try f() catch {} noraise { x => x }", "f() catch {} noraise { x => x }",
    ] {
    ignore(boundary_expr(source))
  }
}
