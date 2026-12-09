///|
test "statement attributes cover tails and continuations in nested blocks" {
  let statements = [
    "let x : Int = 1", "let mut x : Int = 1", "letrec f : (Int) -> Int = n => n and g = n => n",
    "fn local_value(x : Int) -> Int { x }", "async fn local_value(x : Int) -> Int { x }",
    "guard x > 0", "guard x > 0 else { return }", "guard! x > 0", "defer cleanup()",
    "errdefer cleanup()", "proof_assert ∀ i : Int, i == i", "proof_assert x == x",
    "proof_let witness = x", "x = 1", "x += 1", "values[0] = 1", "values[0] += 1",
    "object.field = 1", "call()", "...", "return x", "raise Failure(\"message\")",
    "break", "continue",
  ]
  for stmt in statements {
    for tail in ["", "; tail()"] {
      let body = "#first(\"raw payload\", [a, b])\n// between attributes\n#second\n// before statement\n" +
        stmt +
        tail
      assert_ast_equiv("fn f() { while true { " + body + "\n} }")
      assert_ast_equiv("fn f() { while true { if true { " + body + "\n} } }")
    }
  }
}

///|
test "CST statement attributes and comments remain ordered" {
  for (stmt, is_expression) in [("let x = 1", false), ("call()", true)] {
    let source = "fn f() {\n#first\n// middle 🐇\n#second(\"raw\")\n// before body\n" +
      stmt +
      "\n}"
    assert_ast_equiv(source)
    let parsed = @untyped_cst.parse_structure(source)
    let kind : (@node.NodeKind) -> Bool = if is_expression {
      kind => kind is Expr_Attributes
    } else {
      kind => kind is Expr_Let
    }
    let node = api_find_node(parsed.root(), node => kind(node.kind)).unwrap()
    let attrs = node.children_with_label("attrs")
    @test.assert_eq(attrs.length(), 2)
    @test.assert_eq(attrs[0].text(source), "#first"[:])
    @test.assert_eq(attrs[1].text(source), "#second(\"raw\")"[:])
    @test.assert_eq(node.loc.start, attrs[0].loc.start)
    @test.assert_eq(node.source_span.0, attrs[0].source_span.0)
    let mut previous_end = node.source_span.0
    for (label, child) in node.children {
      if label is Some("attrs" | "trivia") {
        assert_true(child.source_span.0 >= previous_end)
        previous_end = child.source_span.1
      }
    }
    if is_expression {
      let body = node.first_child_with_label("body").unwrap()
      @test.assert_eq(body.text(source), stmt[:])
      assert_true(body.loc.start.cnum > attrs[1].loc.end.cnum)
    }
  }
}

///|
test "AST attribute spans preserve guard and inner expression locations" {
  let source = "fn f() {\n#first\n#second\nguard! ready\n#last\nfinish()\n}"
  assert_ast_equiv(source)
  let (impls, _) = @parser.parse_string(source)
  guard impls.head()
    is Some(
      TopFuncDef(
        decl_body=DeclBody(
          expr=Guard(attrs~, guard_loc~, cond~, body~, loc~, ..),
        ),
        ..
      ),
    ) else {
    fail("expected attributed guard")
  }
  @test.assert_eq(attrs.to_array().map(attr => attr.raw), ["#first", "#second"])
  @test.assert_eq(loc.start.lnum, 2)
  @test.assert_eq(guard_loc.start.lnum, 4)
  @test.assert_eq(guard_loc.end.cnum - guard_loc.start.cnum, 6)
  @test.assert_eq(cond.loc().start.lnum, 4)
  guard body is Attributes(attrs=last, body=inner, loc=wrapper_loc) else {
    fail("expected attributed tail expression")
  }
  @test.assert_eq(last.head().unwrap().raw, "#last")
  @test.assert_eq(wrapper_loc.start.lnum, 5)
  @test.assert_eq(inner.loc().start.lnum, 6)
}

///|
test "dangling statement attributes report errors and retain the next declaration" {
  for body in ["#dangling\n", "#first\n// retained\n#second\n", "#dangling;\n"] {
    let source = "fn broken() {\n" + body + "}\nfn next() { 42 }"
    assert_all_parsers_reject(source)
    let parsed = @untyped_cst.parse_structure(source)
    @test.assert_eq(parsed.root().text(source), source[:])
    let next = recovery_root_item_at(parsed.root(), 1).unwrap()
    assert_true(next.text(source).contains("fn next"))
    let (impls, reports) = @parser.parse_string(source)
    assert_true(!reports.is_empty())
    @test.assert_eq(impls.length(), 2)
  }
  // Attributes do not enable deprecated syntax.
  assert_all_parsers_reject("fn f() { #attr\nvar x = 1 }")
}
