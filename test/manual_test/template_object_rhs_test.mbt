///|
test "template objects and conditional writes are rejected" {
  for
    expr in [
      "writer <+ { \"key\": value }", "writer <? { \"key\": value }", "writer <? \"text\"",
    ] {
    expect_rejected("fn f() { " + expr + " }", "removed_template.mbt")
  }
}
