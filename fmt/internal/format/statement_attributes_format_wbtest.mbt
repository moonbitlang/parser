///|
test "statement attributes format with stable semantics and order" {
  let source =
    #|fn  f(){
    #|#first("payload",[a,b])
    #|#second
    #|let x=1
    #|#mutable
    #|let mut y=2
    #|#recursive
    #|letrec f=n=>n and g=n=>n
    #|#local
    #|fn local_value(a:Int)->Int{a}
    #|#async_local
    #|async fn async_local(a:Int)->Int{a}
    #|#guard_plain
    #|guard x>0
    #|#guard_else
    #|guard y>0 else{return}
    #|#guard_bang
    #|guard! x>0
    #|#deferred
    #|defer cleanup()
    #|#error_deferred
    #|errdefer cleanup()
    #|#proof_quantifier
    #|proof_assert ∀ i:Int,i==i
    #|#proof_infix
    #|proof_assert x==x
    #|#proof_binding
    #|proof_let witness=x
    #|#assignment
    #|y=3
    #|#augmented
    #|y+=1
    #|#nested
    #|if true{
    #|#inner
    #|local_value(x)
    #|}
    #|#tail
    #|...
    #|}
  let formatted = assert_modern_syntax_format_pipeline(source)
  assert_true(
    formatted.contains("#first(\"payload\", [a, b])\n  #second\n  let x"),
  )
  assert_true(formatted.contains("#tail\n  ..."))
}

///|
test "statement attributes preserve comments through formatting" {
  let source =
    #|fn  f(){
    #|// before attributes
    #|#first
    #|// between attributes
    #|#second
    #|// before binding
    #|let x=1 // after binding
    #|#expression
    #|// before call
    #|call(x)
    #|}
  let formatted = assert_modern_syntax_format_pipeline(source)
  assert_true(
    formatted.contains(
      "#first\n  // between attributes\n  #second\n  // before binding\n  let x",
    ),
  )
  for
    comment in [
      "before attributes", "between attributes", "before binding", "after binding",
      "before call",
    ] {
    assert_true(formatted.contains(comment))
  }
}

///|
test "attributed assignments control flow and statement tails format safely" {
  for
    stmt in [
      "x=1", "x+=1", "x-=1", "object.field=1", "object.field+=1", "values[0]=1",
      "values[0]+=1", "values[0]-=1", "call()", "...", "return", "raise Failure(\"message\")",
      "break", "continue", "let x=1", "let mut x=1", "guard! ready", "guard ready else {return}",
      "defer cleanup()", "errdefer cleanup()", "fn nested(){42}", "letrec f=n=>n",
      "letrec f=fn(n:Int)->Int{n}",
    ] {
    for tail in ["", "; finish()"] {
      let source = if stmt == "break" || stmt == "continue" {
        "fn  f(){while true{\n#first\n#second\n" + stmt + tail + "\n}}"
      } else {
        "fn  f(){\n#first\n#second\n" + stmt + tail + "\n}"
      }
      let formatted = assert_modern_syntax_format_pipeline(source)
      assert_true(
        formatted.contains(
          if stmt == "break" || stmt == "continue" {
            "#first\n    #second\n"
          } else {
            "#first\n  #second\n"
          },
        ),
      )
    }
  }
}
