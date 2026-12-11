///|
fn operator_method_names() -> Array[String] {
  ["op_get", "op_set", "op_as_view"]
}

///|
test "operator method calls and references preserve AST locations" {
  for name in operator_method_names() {
    for
      expr in [
        "value.\{name}(0)",
        "value..\{name}(0)",
        "T::\{name}",
        "T::\{name}(value, 0)",
        "@pkg.T::\{name}",
        "&T::\{name}",
        "(T::\{name})(value)",
        "(value // 😀\n).\{name}(0)",
        "value.. // 😀\n\{name}(0)",
        "T:: // 😀\n\{name}",
      ] {
      let source = "fn f() { " + expr + " }"
      @basic.show_loc.protect(Json, () => expect_accepted(source, expr))
      ignore(expect_expression(expr))
    }
  }
}

///|
test "operator method declarations preserve AST locations" {
  for name in operator_method_names() {
    for
      source in [
        "fn T::\{name}(self: T) {}",
        "fn[T] @pkg.Box::\{name}(value: T) {}",
        "fn &T::\{name}() {}",
        "pub async fn T::\{name}() {}",
        "declare fn T::\{name}() -> Int",
        "extern \"C\" fn T::\{name}() = \"op\"",
        "#alias(\"_[_]\")\nfn T::\{name}(self: T) {}",
        "fn T:: // 😀\n\{name}() {}",
      ] {
      @basic.show_loc.protect(Json, () => expect_accepted(source, source))
    }
  }
}

///|
test "operator names remain ordinary identifiers outside method syntax" {
  for name in operator_method_names() {
    for
      source in [
        "fn \{name}() {}",
        "declare fn \{name}() -> Int",
        "extern \"C\" fn \{name}() = \"op\"",
        "let \{name} = 0",
        "fn f(\{name}: Int) { \{name} }",
        "fn f() { @pkg.\{name}(0); \{name}(0) }",
        "fn f() { value.\{name}; (value.\{name})(0); ({\{name}: fn(x) { x }}).\{name} }",
        "fn f() { value.\{name} // 😀\n(0) }",
        "trait Trait { fn \{name}(Self) -> Unit }\nimpl Trait for Int with fn \{name}(self: Int) {}",
        "#alias(\"_[_]\")\nfn T::get(self: T, index: Int) -> Int { index }",
        "fn f() { value.get // 😀\n(0); value.. // 😀\nset(0, 1) }",
      ] {
      expect_accepted(source, source)
      @basic.show_loc.protect(String, () => expect_accepted(source, source))
    }
  }
}

///|
test "nested operator methods and references preserve method names" {
  let file = "fn f() { value.op_get(0); value..op_set(0, 1); T::op_as_view }"
  @basic.show_loc.protect(Json, () => expect_accepted(file, file))
  for
    expr in [
      "value.op_get(other.op_set(0, 1))", "value..op_get(other..op_set(0, 1))",
    ] {
    assert_true(
      expect_expression(expr)
      is DotApply(method_name={ name: "op_get", .. }, ..),
    )
  }
  assert_true(
    expect_expression("T::op_as_view")
    is Method(method_name={ name: "op_as_view", .. }, ..),
  )
}
