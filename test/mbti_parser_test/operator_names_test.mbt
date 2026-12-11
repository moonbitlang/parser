///|
test "interface operator names retain their representation" {
  for name in ["op_get", "op_set", "op_as_view"] {
    let source = "package \"sample\"; pub fn T::\{name}(T) -> Int"
    let (_, reports) = @mbti_parser.parse_string(source)
    assert_true(reports.is_empty(), msg=source)
  }
}
