///|
test "extend is reserved in each identifier position" {
  for
    source in [
      "let extend = 0", "declare let extend : Int", "fn extend() {}", "fn T::extend() {}",
      "fn f(extend : Int) {}", "fn f(extend? : Int) {}", "fn f(extend~ : Int) {}",
      "fn f() { let extend = 0; () }", "fn f() { letrec extend = fn() {} }", "fn f() { fn extend() {} }",
      "fn f() { async fn extend() {} }", "fn f() { match x { extend => () } }", "fn f() { match x { extend(v) => () } }",
      "fn f() { match x { _ as extend => () } }", "fn f() { match x { C(extend=v) => () } }",
      "struct S { extend : Int }", "let x = { extend: 0 }", "let x = { extend }",
      "using @pkg { extend }", "pub(extend) fn f() {}", "let f = extend => 0", "let f = (extend) => 0",
      "let x = f(extend=0)", "let x = f(extend?=0)", "let x = f(extend?)", "let x = f(extend~)",
      "fn f() { extend~: while true {} }", "fn f() { extend~~: {} }", "let x = obj..extend()",
      "let x = T::extend", "fn f() { s =~ (re\"a\", extend=token) }", "fn f() { for extend in xs {} }",
      "fn f() { proof_let extend = 0 }", "fn f() { proof_assert ∀ extend: Int, true }",
      "extend T with Trait::{extend}", "extend T with Trait::{f as extend}", "trait T { extend(Self) -> Unit }",
      "impl Trait for T with fn extend(self : T) {}",
    ] {
    // Each input contains just the reserved name; its ordinary-name counterpart
    // must parse successfully so another grammar error cannot mask the result.
    let ordinary = if source.has_prefix("extend ") {
      "extend " + source[7:].to_owned().replace(old="extend", new="value")
    } else {
      source.replace(old="extend", new="value")
    }
    expect_accepted(ordinary, source)
    expect_rejected(source, source)
  }
}

///|
test "extend declarations and dot names remain accepted" {
  for newline in ["\n", "\r\n"] {
    for gap in [newline, " // keep 🐇" + newline + "// comment" + newline] {
      expect_accepted(
        "#deprecated" +
        newline +
        "pub extend" +
        gap +
        "T with Trait::{f, g as h}" +
        newline +
        "fn after() {}",
        "extend declaration",
      )
    }
    expect_accepted(
      "fn f(x) { x.extend()" + newline + "@pkg.extend()" + newline + "}",
      "extend dot names",
    )
  }
}
