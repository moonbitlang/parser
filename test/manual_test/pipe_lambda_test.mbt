///|
test "single parameter functions preserve pipeline ASTs and locations" {
  for
    expr in [
      "value |> fn(x) { x }", "value |> async fn(x) { x }", "value |> fn(x: Int) -> Int { x }",
      "value |> (fn(x) { x })", "value |> (((fn(x) { x })))", "value |> ((x: Int) => x)",
      "value |> (((x: Int) => { x }))", "value |> { fn(x) { x } }", "value |> ({ fn(x) { x } })",
      "value |> { (x: Int) => x }",
    ] {
    let source = "fn f() { " + expr + " }"
    @basic.show_loc.protect(Json, () => expect_accepted(source, expr))
    assert_true(expect_expression(expr) is Pipe(..), msg=expr)
  }
  assert_true(
    expect_expression("value |> fn(x) { x } |> fn(y) { y }")
    is Pipe(lhs=Pipe(rhs=Function(..), ..), rhs=Function(..), ..),
  )
}

///|
test "pipelines preserve other lambdas and expression contexts" {
  for
    expr in [
      "value |> x => { x }", "value |> (x => x)", "value |> (((x) => x))", "value |> fn() { value }",
      "value |> fn(a, b) { a }", "value |> fn(_) { value }", "value |> ((_ : Int) => value)",
      "value |> fn(x~) { x }", "value |> fn(x? = 1) { x }", "value |> transform",
      "value |> @pkg.transform", "value |> T::transform", "value |> ((fn(x) { x })())",
      "value |> (fn(x) { x }: (Int) -> Int)", "value |> (if flag { fn(x) { x } } else { fn(x) { x } })",
      "value |> { before(); fn(x) { x } }", "value |> fn(x) { x } + 1", "value <| fn(x) { x }",
      "value <| ((x: Int) => x)", "fn(x) { x }", "((x: Int) => x)", "consume(fn(x) { x })",
      "value |> x => { consume(fn(y) { y }) }", "value |> fn(a, b) { a |> x => { x } }",
      "value |> x => { x } |> transform",
    ] {
    let source = "fn f() { " + expr + " }"
    expect_accepted(source, expr)
    @basic.show_loc.protect(String, () => expect_accepted(source, expr))
  }
}
