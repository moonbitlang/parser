///|
test "literals patterns and control expressions preserve ASTs" {
  for
    source in [
      "let module = 0", "let x = \"\\\\uD83D\\\\uDE00\"", "let x = \"\\u0041\\u{1f600}\"",
      "let x = b\"\\\\u0041\\x41\\o101\"", "let x = '\\u{1f600}'\nlet y = b'\\x41'",
      "let x = \"\\{ { let module = 1; module } }\"", "let x = (\n#|\\n \\uD83D\\uDE00 \\{f(_)}\n)",
      "let x = (\n$|quotes \" and ' and a slash /\n$|value \\{ \"\\u{1f600}\\n\\\\\" }\n)",
      "fn f(x) { x is [..\"\\\\uD83D\", ..b\"\\\\u0041\"] }", "fn f(x) { x is [u1be(a), i64be(b), u8le(c), i16le(d), bytes(e), v128le(f)] }",
      "fn f(x) { x is [u0x10le(a), i1_6be(b), u0(v), u65(v), unknown(v)] }", "fn f(x) { x is _..<=Upper; x is Lower..<=Upper; x is _..<_ }",
      "fn f(x) { x is 9>=.._; x is _>..0; x is _>.._ }", "fn f(x) { x is ((0 with value = 1) | 1); x is Some((0 with v = 1) | 1) }",
      "fn f(x) { x is ((0 with a = 1) | (1 with b = 2) | 2) }", "fn f() { label~: while true { while true { break; continue } } }",
      "fn f() { while true { transparent~~: { break; continue } } }", "fn f() { outer~: while true { for i = 0;; { break; continue } } }",
      "fn f() { outer~: while true { for x in xs { break; continue } } }", "fn f() { while true { label~: while ({ break }) {}; label~: for i = ({ continue });; {} } }",
      "fn f() { block~: { while true { break; continue } } }", "fn f() { label~: while true { break label~; continue label~ } }",
      "fn f() { block~: { break block~ } }", "fn f() { while true { while ({ break }) {}; for i = 0;; i = ({ continue }) {}; for x in ({ break }) {} } }",
      "fn f() { while true { while true {} nobreak { break } } }", "fn f() { while true { label~: while true {} nobreak { continue } } }",
      "fn f() { while true { defer (while true { break }); continue } }", "fn f() { while true { [for x in xs => (while true { break })]; continue } }",
      "fn f(x) { while true { match x { (0 with v = (while true { break })) | 1 => (); _ => () }; break } }",
      "using @pkg { value as renamed, CONST as RENAMED, type Type as Renamed, trait Trait as Other }",
      "fn f(xs) { match xs { [head, .. as rest, tail] => rest; _ => [] } }", "using @pkg { value, CONST, type Type, trait Trait, other }",
      "extend Type with Trait::{method as renamed}", "fn f() { try g() catch { _ => () } noraise { _ => () } }",
    ] {
    let (_, reports) = @parser.parse_string(source)
    assert_eq(reports.length(), 0, msg=source + " " + Json(reports).stringify())
    expect_accepted(source, source)
    @basic.show_loc.protect(String, () => expect_accepted(source, source))
    let formatted = @fmt.format(source, block_line=false)
    expect_accepted(formatted, source)
    assert_eq(@fmt.format(formatted, block_line=false), formatted)
  }
}

///|
test "invalid using renames recover following declarations" {
  for
    source in [
      "using @pkg { value as Renamed }", "using @pkg { CONST as renamed }", "using @pkg { type Type as renamed }",
      "using @pkg { trait Trait as renamed }", "using @pkg { value as }", "using @pkg { type lower as Upper }",
      "using @pkg { value as extend }", "using @pkg { extend as renamed }",
    ] {
    let file = source + "\nfn after() { 42 }"
    expect_rejected(file, source)
    let (impls, reports) = @parser.parse_string(file)
    assert_true(!reports.is_empty())
    assert_true(
      impls.last()
      is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
    )
    let cst = @untyped_cst.parse_structure(file)
    assert_true(cst.to_impls().0.is_empty())
    assert_eq(cst.root().source_span, (0, file.length()))
    assert_true(
      cst.root().children.any(pair => {
        file[pair.1.source_span.0:pair.1.source_span.1].contains("fn after()")
      }),
    )
    let lex = @lexer.tokens_from_string(file, comment=false)
    let accepted = try {
      ignore(
        @yacc_parser.structure(
          lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_))),
        ),
      )
      true
    } catch {
      _ => false
    }
    assert_false(accepted)
    assert_eq(@fmt.format(file, block_line=false), file)
  }
}

///|
test "reviewed errors retain recovery ASTs and mbtx CRLF frontmatter offsets" {
  for newline in ["\n", "\r\n"] {
    let header = "---" +
      newline +
      "// 中文😀" +
      newline +
      "experimental = true" +
      newline +
      "---" +
      newline
    for
      bad in [
        "using @pkg { value as Renamed }", "fn f() { try g() catch { _ => () } else { _ => () } }",
      ] {
      let source = header + bad + newline + "fn after() { 42 }"
      let (hand, reports) = @parser.parse_mbtx_string(
        source,
        name="reviewed.mbtx",
      )
      assert_true(!reports.is_empty(), msg=bad)
      assert_true(
        hand.body.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
        msg=bad,
      )
      let (_, yacc) = @parser.parse_mbtx_string(
        source,
        parser=MoonYacc,
        name="reviewed.mbtx",
      )
      assert_true(!yacc.is_empty(), msg=bad)
      let cst = @untyped_cst.parse_mbtx(source, name="reviewed.mbtx")
      assert_true(!cst.diagnostics.is_empty(), msg=bad)
      assert_true(cst.body.to_impls().0.is_empty(), msg=bad)
      assert_eq(reports[0].loc.start.fname, "reviewed.mbtx")
      assert_eq(reports[0].loc.start.lnum, 5)
      assert_eq(reports[0].loc, yacc[0].loc, msg=bad)
      assert_eq(reports[0].loc, cst.diagnostics[0].loc, msg=bad)
      assert_true(reports[0].loc.start.cnum >= header.length() - 1)
      assert_eq(@fmt.format_mbtx(source, block_line=false), source, msg=bad)
    }
  }
}
