///|
fn visibility_trivia_nodes(
  node : @untyped_cst.CstNode,
  nodes : Array[@untyped_cst.CstNode],
) -> Unit {
  if node.kind is Visibility_Pub {
    nodes.push(node)
  }
  for (_, child) in node.children {
    visibility_trivia_nodes(child, nodes)
  }
}

///|
test "visibility attributes retain comments at each parenthesis boundary" {
  for newline in ["\n", "\r\n"] {
    for
      (attr, declaration) in [
        ("readonly", "struct S { x: Int }"),
        ("other", "extenum E"),
        ("open", "trait T { fn value(Self) -> Int }"),
        ("other", "fn f() {}"),
        ("other", "let value = 1"),
        ("other", "type T = Int"),
      ] {
      let visibility = "pub // before 🐇" +
        newline +
        "( // attribute 🦀" +
        newline +
        attr +
        " // close 🐇" +
        newline +
        ")"
      let source = visibility + " " + declaration + newline + "fn after() {}"
      expect_accepted(source, source)
      @basic.show_loc.protect(String, () => expect_accepted(source, source))
      let parsed = @untyped_cst.parse_structure(source)
      assert_eq(parsed.root().source_span, (0, source.length()))
      let nodes = []
      visibility_trivia_nodes(parsed.root(), nodes)
      assert_eq(nodes.length(), 1, msg=source)
      let node = nodes[0]
      assert_eq(node.source_span, (0, visibility.length()), msg=source)
      assert_eq(
        source[node.source_span.0:node.source_span.1],
        visibility[:],
        msg=source,
      )
      assert_eq(
        node.children.map(entry => entry.0),
        [
          Some("kw"),
          Some("trivia"),
          Some("open"),
          Some("trivia"),
          Some("attr"),
          Some("trivia"),
          Some("close"),
        ],
        msg=source,
      )
      assert_eq(
        node.children.map(entry => {
          source[entry.1.source_span.0:entry.1.source_span.1].to_owned()
        }),
        [
          "pub", "// before 🐇", "(", "// attribute 🦀", attr, "// close 🐇",
          ")",
        ],
        msg=source,
      )
      let mut end = 0
      for (_, child) in node.children {
        assert_true(child.source_span.0 >= end, msg=source)
        assert_true(child.source_span.1 <= visibility.length(), msg=source)
        end = child.source_span.1
      }
    }
  }
}

///|
test "visibility trivia stays within field and documentation boundaries" {
  for newline in ["\n", "\r\n"] {
    let visibility = "pub( // modifier 🐇" +
      newline +
      "readonly // end 🦀" +
      newline +
      ")"
    let source = "/// first 🐇" +
      newline +
      visibility +
      " struct S { pub( // field 🐇" +
      newline +
      "readonly // field end 🦀" +
      newline +
      ") x: Int }" +
      newline +
      "/// second 🦀" +
      newline +
      "fn after() {}"
    expect_accepted(source, source)
    @basic.show_loc.protect(String, () => expect_accepted(source, source))
    let parsed = @untyped_cst.parse_structure(source)
    let (impls, reports) = parsed.to_impls()
    assert_true(reports.is_empty())
    guard impls.head() is Some(TopTypeDef(decl)) else {
      fail("expected documented struct")
    }
    assert_eq(decl.doc.content.to_array(), [" first 🐇"])
    guard impls.last() is Some(TopFuncDef(fun_decl~, ..)) else {
      fail("expected following documented function")
    }
    assert_eq(fun_decl.doc.content.to_array(), [" second 🦀"])
    let nodes = []
    visibility_trivia_nodes(parsed.root(), nodes)
    assert_eq(nodes.length(), 2)
    for node in nodes {
      assert_eq(
        node.children.filter(entry => entry.0 is Some("trivia")).length(),
        2,
      )
    }
  }
}

///|
test "plain public visibility leaves following comments outside its node" {
  for newline in ["\n", "\r\n"] {
    let source = "pub // declaration 🐇" + newline + "let value = 1"
    expect_accepted(source, source)
    @basic.show_loc.protect(String, () => expect_accepted(source, source))
    let parsed = @untyped_cst.parse_structure(source)
    let nodes = []
    visibility_trivia_nodes(parsed.root(), nodes)
    assert_eq(nodes.length(), 1)
    assert_eq(nodes[0].source_span, (0, 3))
    assert_eq(nodes[0].children.length(), 1)
    assert_eq(nodes[0].children[0].0, Some("kw"))
  }
}

///|
test "visibility trivia preserves syntax errors and deprecated owner diagnostics" {
  for newline in ["\n", "\r\n"] {
    for attribute in ["", "Other", "other,", "other extra", "other"] {
      let closing = if attribute == "other" { "" } else { ")" }
      let source = "pub( // modifier 🐇" +
        newline +
        attribute +
        " // closing 🦀" +
        newline +
        closing +
        " struct S {}"
      expect_rejected(source, source)
      let parsed = @untyped_cst.parse_structure(source)
      assert_eq(parsed.root().source_span, (0, source.length()))
      assert_true(parsed.to_impls().0.is_empty())
    }
    let source = "pub // before 🐇" +
      newline +
      "( // modifier 🦀" +
      newline +
      "all // closing 🐇" +
      newline +
      ") extenum E" +
      newline +
      "fn after() {}"
    expect_rejected(source, source)
    let (hand, hand_reports) = @parser.parse_string(
      source,
      name="visibility.mbt",
    )
    let parsed = @untyped_cst.parse_structure(source, name="visibility.mbt")
    let cst_reports = reports_from_view(parsed.diagnostics_view())
    assert_eq(hand_reports.length(), 1, msg=source)
    assert_eq(
      @basic.show_loc.protect(Json, () => Json(hand_reports)),
      @basic.show_loc.protect(Json, () => Json(cst_reports)),
      msg=source,
    )
    assert_true(
      hand.last()
      is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
      msg=source,
    )
    assert_true(
      parsed.root().children.any(entry => {
        entry.1.kind is Impl_Function &&
        source[entry.1.source_span.0:entry.1.source_span.1].contains(
          "fn after()",
        )
      }),
      msg=source,
    )
  }
}
