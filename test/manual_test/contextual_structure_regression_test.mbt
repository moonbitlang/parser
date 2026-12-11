///|
test "grammar rejects removed pipeline and try forms" {
  expect_rejected_cases([
    ("fn f() { x |> (a) => { a } }", "direct_paren_arrow.mbt"),
    ("fn f() { x |> (a, b) => { a } }", "direct_multi_arrow.mbt"),
    ("fn f() { x |> _ => { x } }", "direct_discard_arrow.mbt"),
    ("fn f() { try! g() catch { _ => () } }", "try_bang_catch.mbt"),
    ("fn f() { try! g() noraise { _ => () } }", "try_bang_noraise.mbt"),
    ("fn f() { try! g() catch { _ => () } noraise {} }", "try_bang_both.mbt"),
    ("fn f() { try! x => { x } }", "try_bang_direct_arrow.mbt"),
    (
      "fn f() { try g() catch { _ => () } else { _ => () } }", "old_try_else.mbt",
    ),
    (
      "fn f() { g() catch { _ => () } else { _ => () } }", "old_postfix_else.mbt",
    ),
  ])
}

///|
test "grouped expressions and declarations agree across parsers" {
  for
    source in [
      "fn f() { for i = 0;; i = fn(x) { x } {} }", "fn f() { for x in fn(y) { y } {} }",
      "fn f() { for i = if true { 1 } else { 2 } {} }", "fn f() { for x in values; i = 0; i = if true { 1 } else { 2 } {} }",
      "fn f() { [for x in writer <+ \"text\" => x] }", "fn f() { [for i = 0;; i = writer <+ \"text\" => i] }",
      "fn f() { for i = 0;; i = (writer <+ \"text\") {} }", "fn f() { for x in (writer <+ \"text\") {} }",
      "fn f() { for i = 0;; i = (label~: { 1 }) {} }", "fn f() { for x in (label~: { values }) {} }",
      "fn f() { for i = 0;; i = ({ ... }) {} }", "fn f() { for x in ({ ... }) {} }",
      "fn f() { x |> ((a) => a) }", "fn f() { x |> ((a, b) => a) }", "fn f() { x |> (_ => x) }",
      "fn f() { x |> (() => x) }", "fn f() { x |> ((a : Int, b : Int) => a) }", "fn f() { x |> ((_ : Int) => x) }",
      "fn f() { x |> (fn(a, b) { a }) }", "fn f() { x |> (fn(_) { x }) }", "fn f() { x |> (fn() { x }) }",
      "fn f() { g({\n#|text\n}) }", "fn f() { g(({\n$|text \\{value}\n})) }", "fn f() { guard true else { return }; guard! true; () }",
      "declare let x : Int", "declare type T", "declare fn f() -> Unit", "declare impl Trait for Type",
      "declare fn main", "fn main = \"m\" \"f\"", "fn main {}", "fn main() -> Unit {}",
      "async fn main {}", "fn main raise {}", "fn main() -> Unit raise {}", "async fn main raise {}",
      "fn main noraise {}", "fn init {}", "fn T::main() {}", "fn T::init() {}", "fn f() { fn main() {}; fn init() {}; () }",
      "struct S { fn new() -> S }", "fn S::make() -> S { ... }", "fn f() { (try! g()) catch { _ => () } }",
      "fn f() { try! (g() catch { _ => () }) }",
    ] {
    expect_accepted(source, source)
    @basic.show_loc.protect(String, () => expect_accepted(source, source))
  }
}

///|
test "CST distinguishes absent empty and nonempty noraise blocks" {
  for prefix in ["try ", ""] {
    for suffix in ["", " noraise {}", " noraise { value => value }"] {
      let source = "fn f() { \{prefix}g() catch { _ => () }\{suffix} }"
      expect_accepted(source, "noraise.mbt")
      @basic.show_loc.protect(String, () => {
        expect_accepted(source, "noraise.mbt")
      })
      let (impls, reports) = @parser.parse_string(source)
      assert_true(reports.is_empty())
      guard impls.head()
        is Some(TopFuncDef(decl_body=DeclBody(expr=Try(try_else~, ..)), ..)) else {
        fail("expected try expression")
      }
      assert_eq(try_else is None, suffix == "")
      if suffix == " noraise {}" {
        assert_true(try_else is Some(Empty))
      }
    }
  }
}

///|
test "new syntax errors preserve later declarations and complete CST source" {
  for
    invalid in [
      "fn bad() { try! g() catch { _ => () } }", "fn bad() { try! g() noraise {} }",
      "fn bad() { x |> (a) => { a } }",
    ] {
    let source = "// 😀\r\n\{invalid}\r\nfn after() { 42 }\r\n"
    let (impls, reports) = @parser.parse_string(source)
    assert_true(!reports.is_empty(), msg=source)
    assert_true(
      impls.last()
      is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
      msg=source,
    )
    let cst = @untyped_cst.parse_structure(source)
    assert_true(!cst.diagnostics_view().is_empty(), msg=source)
    let (start, end) = cst.root().source_span
    assert_eq(source[start:end], source[:], msg=source)
    assert_true(
      cst.root().children.any(pair => {
        let (start, end) = pair.1.source_span
        source[start:end].contains("fn after() { 42 }")
      }),
      msg=source,
    )
    let (lowered, diagnostics) = cst.to_impls()
    assert_true(lowered.is_empty(), msg=source)
    assert_true(!diagnostics.is_empty(), msg=source)
  }
}
