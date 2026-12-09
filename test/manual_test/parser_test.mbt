///|
test "hello_world" (t : @test.Test) {
  t.run()
}

///|
test "typealias_use_equal" (t : @test.Test) {
  t.run()
}

///|
test "using renames are rejected" {
  let source = @fs.read_file_to_string(
    "test/manual_test/__snapshot__/using.mbt",
  )
  expect_rejected(source, "using.mbt")
}

///|
test "nobreak" (t : @test.Test) {
  t.run()
}
