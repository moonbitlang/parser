///|
test "modern syntax rejection matrix covers every source parser" {
  expect_rejected_cases([
    ("fn f() { value |> (x) => { x } }", "pipe_paren.mbt"),
    ("fn f() { value |> (x, y) => { x } }", "pipe_multi.mbt"),
    ("fn f() { value |> (x : Int) => { x } }", "pipe_typed.mbt"),
    ("fn f() { value |> _ => { value } }", "pipe_discard.mbt"),
    ("type T derive(Eq)", "derive_abstract.mbt"),
    ("struct S { value : Int } derive(Eq)", "derive_struct.mbt"),
    ("enum E { A } derive(Eq)", "derive_enum.mbt"),
    ("suberror E derive(Eq)", "derive_suberror.mbt"),
    ("pub extenum E { A }", "body_extenum.mbt"),
    ("pub extenum E {}", "empty_body_extenum.mbt"),
    ("fn f() { writer <? \"text\" }", "conditional_template.mbt"),
    ("fn f() { writer <+ { \"key\": value } }", "object_template.mbt"),
    ("fn f() { try g() else { _ => () } }", "try_else_still_rejected.mbt"),
  ])
}

///|
test "modern replacements keep ASTs and source locations consistent" {
  for
    source in [
      "fn op_get() { 1 }", "trait ByteSource { fn op_get(Self, index : Int) -> Byte }\nimpl ByteSource for Bytes with fn op_get(self, index) { self[index] }",
      "trait Views { fn op_as_view(Self) -> Unit; fn op_set(Self) -> Unit }\nimpl Views for Int with fn op_as_view(self : Int) {}\nimpl Views for Int with fn op_set(self : Int) {}",
      "#derive(Eq)\nstruct S { value : Int }", "pub extenum E\nextenum E += { A }",
      "fn f() { value |> x => { x } |> g }", "fn f() { value <| (x, y) => { x + y } }",
      "fn f() { let a = (x, y) => x + y; let b = fn(x) { x }; let _ = _ }", "fn f() { let op_get = 1; let op_set = { op_as_view: op_get }; op_set.op_as_view }",
      "let x = b'\\x41'\nlet y = b'\\o101'\nlet z = '\\u{1f600}'", "let x = re\"\\u0041\\x41\\ \\`\"\nlet y = reb\"\\x41\"",
      "let x = \"\\u0041\\u{41}\"\nlet y = b\"\\\\u0041\"", "fn f() { for i = 0; i < 1; i = (if true { 1 } else { 2 }) {} }",
      "fn f() { for x in (if true { [1] } else { [2] }) {} }",
    ] {
    expect_accepted(source, "modern_replacement.mbt")
    @basic.show_loc.protect(String, () => {
      expect_accepted(source, "modern_replacement.mbt")
    })
  }
}

///|
test "deprecated declaration recovery retains following declarations" {
  for
    removed in [
      "struct S {} derive(Eq)", "pub extenum E { A }", "fn bad() { writer <+ { \"key\": value } }",
    ] {
    let source = removed + "\nfn after() { 42 }"
    let (impls, reports) = @parser.parse_string(source)
    assert_true(!reports.is_empty())
    assert_true(
      impls.last()
      is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
    )
    let cst = @untyped_cst.parse_structure(source)
    assert_true(!cst.diagnostics_view().is_empty())
    let (start, end) = cst.root().source_span
    assert_eq(source[start:end], source[:])
    assert_true(
      cst.root().children.any(pair => {
        let (start, end) = pair.1.source_span
        source[start:end].contains("fn after() { 42 }")
      }),
    )
  }
}
