///|
test "deprecated extenum owner visibilities reject every source entry point" {
  for
    source in [
      "extenum E", "priv extenum E", "pub(all) extenum E", "extenum E[T]", "declare extenum E",
      "declare priv extenum E", "declare pub(all) extenum E", "#deprecated\npriv extenum E",
      "pub( // keep\n all) extenum E",
    ] {
    expect_rejected(source, source)
    let lex = @lexer.tokens_from_string(
      source,
      name="extenum.mbt",
      comment=false,
    )
    assert_true(lex.errors.is_empty(), msg=source)
    let (_, hand_reports) = @handrolled_parser.parse(lex.tokens)
    assert_eq(hand_reports.length(), 1, msg=source)
    let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_)))
    let rejected = try {
      ignore(@yacc_parser.structure(tokens))
      false
    } catch {
      UnexpectedToken(found, (start, end), expected) => {
        assert_true(found is (UIDENT(_) | PRIV | PUB), msg=source)
        assert_eq(
          @basic.Location::{ start, end, },
          hand_reports[0].loc,
          msg=source,
        )
        assert_true(expected.is_empty(), msg=source)
        true
      }
      _ => false
    }
    assert_true(rejected, msg=source)
    // A rejected invocation must not contaminate the next LR reduction context.
    expect_accepted("pub extenum E", source)
  }
}

///|
test "extenum owner diagnostics identify name or complete visibility modifier" {
  for
    (source, start, end) in [
      ("extenum E", 8, 9),
      ("priv extenum E", 0, 4),
      ("pub(all) extenum E", 0, 8),
    ] {
    let (_, hand) = @parser.parse_string(source, name="owner.mbt")
    let (_, yacc) = @parser.parse_string(
      source,
      name="owner.mbt",
      parser=MoonYacc,
    )
    let cst = @untyped_cst.parse_structure(source, name="owner.mbt")
    assert_eq(hand.length(), 1)
    assert_eq(yacc.length(), 1)
    assert_eq(cst.diagnostics_view().length(), 1)
    assert_eq(hand[0].loc.start.cnum, start)
    assert_eq(hand[0].loc.end.cnum, end)
    assert_eq(hand[0].loc, yacc[0].loc)
    assert_eq(hand[0].loc, cst.diagnostics_view()[0].loc)
  }
}

///|
test "already invalid extenum bodies and derive suffixes keep one recovery error" {
  for
    source in [
      "extenum E derive(Eq)", "priv extenum E derive(Eq)", "pub(all) extenum E derive(Eq)",
      "extenum E { A }", "priv extenum E { A }", "pub(all) extenum E { A }",
    ] {
    expect_rejected(source, source)
    let (_, hand_reports) = @parser.parse_string(source)
    let cst = @untyped_cst.parse_structure(source)
    assert_eq(hand_reports.length(), 1, msg=source)
    assert_eq(cst.diagnostics_view().length(), 1, msg=source)
  }
}

///|
test "modern extenum owners and extension visibilities preserve AST locations" {
  for
    source in [
      "pub extenum E", "pub extenum E[T]", "declare pub extenum E", "pub extenum E\nextenum E += { A }",
      "extenum E += { A }", "priv extenum E += { A }", "pub(all) extenum E += { A }",
      "declare priv extenum E += { A }", "pub(readonly) extenum E", "pub(open) extenum E",
      "pub(other) extenum E", "enum E { A }", "priv enum E { A }",
    ] {
    expect_accepted(source, source)
    @basic.show_loc.protect(String, () => expect_accepted(source, source))
  }
}

///|
test "removed extenum owner modifiers recover following declarations" {
  for newline in ["\n", "\r\n"] {
    for owner in ["extenum E", "priv extenum E", "pub(all) extenum E"] {
      let source = "// 😀" + newline + owner + newline + "fn after() { 42 }"
      let (hand, hand_reports) = @parser.parse_string(source, name="owner.mbt")
      let (_, yacc_reports) = @parser.parse_string(
        source,
        name="owner.mbt",
        parser=MoonYacc,
      )
      let cst = @untyped_cst.parse_structure(source, name="owner.mbt")
      assert_eq(hand_reports.length(), 1, msg=source)
      assert_eq(yacc_reports.length(), 1, msg=source)
      assert_eq(cst.diagnostics_view().length(), 1, msg=source)
      assert_eq(hand_reports[0].loc, yacc_reports[0].loc, msg=source)
      let hand_json = @basic.show_loc.protect(Json, () => Json(hand_reports))
      let cst_json = @basic.show_loc.protect(Json, () => {
        Json(reports_from_view(cst.diagnostics_view()))
      })
      assert_eq(hand_json, cst_json, msg=source)
      assert_true(
        hand.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
      )
      assert_eq(cst.root().source_span, (0, source.length()))
      assert_true(
        cst.root().children.any(entry => {
          source[entry.1.source_span.0:entry.1.source_span.1].contains(
            "fn after()",
          )
        }),
      )
      let (impls, reports) = cst.to_impls()
      assert_true(impls.is_empty())
      assert_eq(reports.length(), 1)
      assert_eq(@fmt.format(source, block_line=false), source)
    }
  }
}

///|
test "mbtx extenum owner diagnostics retain frontmatter positions" {
  for newline in ["\n", "\r\n"] {
    let header = "---" +
      newline +
      "// 😀" +
      newline +
      "experimental = true" +
      newline +
      "---" +
      newline
    for owner in ["extenum E", "priv extenum E", "pub(all) extenum E"] {
      let source = header + owner + newline + "fn after() { 42 }"
      let (hand, hand_reports) = @parser.parse_mbtx_string(
        source,
        name="owner.mbtx",
      )
      let (_, yacc_reports) = @parser.parse_mbtx_string(
        source,
        name="owner.mbtx",
        parser=MoonYacc,
      )
      let cst = @untyped_cst.parse_mbtx(source, name="owner.mbtx")
      assert_eq(hand_reports.length(), 1, msg=source)
      assert_eq(yacc_reports.length(), 1, msg=source)
      assert_eq(cst.diagnostics.length(), 1, msg=source)
      assert_eq(hand_reports[0].loc.start.fname, "owner.mbtx")
      assert_eq(hand_reports[0].loc.start.lnum, 5)
      assert_eq(hand_reports[0].loc, yacc_reports[0].loc)
      assert_eq(hand_reports[0].loc, cst.diagnostics[0].loc)
      assert_true(
        hand.body.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
      )
      assert_true(cst.body.to_impls().0.is_empty())
      assert_eq(@fmt.format_mbtx(source, block_line=false), source)
    }
  }
}
