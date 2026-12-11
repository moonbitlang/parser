///|
test "extenum owners retain their visibility and source locations" {
  for
    source in [
      "extenum E", "priv extenum E", "pub(all) extenum E", "extenum E[T]", "declare extenum E",
      "declare priv extenum E", "declare pub(all) extenum E", "#deprecated\npriv extenum E",
      "pub( // keep\n all) extenum E",
    ] {
    @basic.show_loc.protect(Json, () => expect_accepted(source, source))
  }
  for owner in ["extenum E", "priv extenum E", "pub(all) extenum E"] {
    let source = "// 😀\n" + owner + "\nfn after() { 42 }"
    @basic.show_loc.protect(Json, () => expect_accepted(source, source))
    let parsed = @untyped_cst.parse_structure(source)
    assert_eq(parsed.root().source_span, (0, source.length()))
    let (impls, _) = parsed.to_impls()
    guard impls.head() is Some(TopTypeDef(decl)) else { fail(owner) }
    assert_true(decl.components is ExtensibleEnum)
    assert_eq(decl.tycon, "E")
    match (owner, decl.type_vis) {
      ("extenum E", Default) => assert_eq(decl.tycon_loc.start.column(), 9)
      ("priv extenum E", Priv(loc~))
      | ("pub(all) extenum E", Pub(attr=Some("all"), loc~)) => {
        assert_eq(loc.start.lnum, 2)
        assert_eq(loc.start.column(), 1)
        assert_eq(
          loc.end.cnum - loc.start.cnum,
          owner.length() - " extenum E".length(),
        )
      }
      _ => fail(owner)
    }
    let formatted = @fmt.format(source, block_line=false)
    assert_true(formatted.contains(owner))
    assert_eq(@fmt.format(formatted, block_line=false), formatted)
  }
}

///|
test "invalid extenum bodies and derive suffixes keep one recovery error" {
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
test "other extenum owners and extension visibilities preserve AST locations" {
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
