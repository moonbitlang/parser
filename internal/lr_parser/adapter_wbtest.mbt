///|
fn adapter_pos(offset : Int32) -> @basic.Position {
  { fname: "adapter.mbt", lnum: 1, bol: 0, cnum: offset, }
}

///|
test "LR token adaptation preserves public values kinds and positions" {
  for
    source in [
      "#derive(Eq)\nstruct S { value: Int }\nfn f(value~: Int, other? = 1) { try value |> x => { x.method() } catch { _ => 0 } noraise {} }",
      "pub extenum E\nextenum E += { Item }\nfn T::method() where { proof_reasoning: \"ok\" } {}",
      "// comment\nlet text = \"a\\{value}b\"\nlet bytes = b\"a\\{value}b\"\nlet regex = re\"[a-z]\"\nlet byte_regex = reb\"[a-z]\"",
      "let char = 'a'\nlet byte = b'a'\nlet integer = 42UL\nlet number = 1.0F\nlet tuple = (true, false)\nlet array = [1, 2]\nlet slice = array[0:]",
      "fn f() { label~~: { break label~~ }; for i = 0; i < 1; i += 1 {}; x..method(); x =~ (re\"a\", after=rest) }",
    ] {
    let original = @lexer.tokens_from_string(source, comment=true).tokens
    let context = @engine.ReductionContext::new()
    let adapted = engine_tokens(original, context)
    assert_eq(adapted.length(), original.length())
    for index, (token, start, end) in original {
      let (converted, converted_start, converted_end) = adapted[index]
      assert_eq(converted_start, start)
      assert_eq(converted_end, end)
      assert_eq(Json(public_token(converted)), Json(token))
      assert_eq(public_token_kind(converted.kind()), token.kind())
    }
    assert_true(context.failure() is None)
  }
}

///|
test "LR parser errors retain public tokens and expected kinds" {
  let tokens = [
    (@tokens.FN, adapter_pos(0), adapter_pos(2)),
    (@tokens.RPAREN, adapter_pos(3), adapter_pos(4)),
    (@tokens.EOF, adapter_pos(4), adapter_pos(4)),
  ]
  let rejected = try {
    ignore(expression(tokens))
    false
  } catch {
    UnexpectedToken(RPAREN, (start, end), expected) => {
      assert_eq(start, adapter_pos(3))
      assert_eq(end, adapter_pos(4))
      assert_true(expected.contains(@tokens.TK_LPAREN))
      true
    }
    _ => false
  }
  assert_true(rejected)
  let empty_rejected = try {
    ignore(expression([], initial_pos=adapter_pos(17)))
    false
  } catch {
    UnexpectedEndOfInput(pos, expected) => {
      assert_eq(pos, adapter_pos(17))
      assert_false(expected.is_empty())
      true
    }
    _ => false
  }
  assert_true(empty_rejected)
}

///|
test "LR reduction diagnostics belong to one invocation and retain first failure" {
  let context = @engine.ReductionContext::new()
  let independent = @engine.ReductionContext::new()
  context.reject(@tokens.LIDENT("first"), (adapter_pos(0), adapter_pos(5)), [
    @tokens.TK_LIDENT,
  ])
  context.reject(@tokens.LIDENT("second"), (adapter_pos(7), adapter_pos(13)), [])
  assert_true(independent.failure() is None)
  assert_eq(finish(independent, 42), 42)
  // Parsing another expression while a context has a failure must not observe it.
  let tokens = @lexer.tokens_from_string("1", comment=false).tokens
  assert_true(expression(tokens) is Constant(c=Int("1"), ..))
  let rejected = try {
    ignore(finish(context, 42))
    false
  } catch {
    UnexpectedToken(LIDENT("first"), (start, end), expected) => {
      assert_eq(start, adapter_pos(0))
      assert_eq(end, adapter_pos(5))
      assert_eq(expected, [@tokens.TK_LIDENT])
      true
    }
    _ => false
  }
  assert_true(rejected)
}
