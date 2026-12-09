///|
struct BinderCounter {
  mut count : Int32
}

///|
extend BinderCounter with IterVisitor::{visit_Pattern}

///|
impl IterVisitor for BinderCounter with fn visit_Binder(self, _) {
  self.count += 1
}

///|
test "IterVisitor defaults delegate through base" {
  let visitor : BinderCounter = { count: 0, }
  let pattern : Pattern = Alias(
    pat=Any(loc=dummy_loc),
    alias_={ name: "alias", loc: dummy_loc, },
    loc=dummy_loc,
  )
  visitor.visit_Pattern(pattern)
  @test.assert_eq(visitor.count, 1)
}

///|
struct StatementExprCounter {
  mut count : Int32
}

///|
extend StatementExprCounter with IterVisitor::{visit_Expr}

///|
impl IterVisitor for StatementExprCounter with fn visit_Expr_Ident(
  self,
  id~,
  loc~,
) {
  ignore((id, loc))
  self.count += 1
}

///|
test "IterVisitor traverses attributed statements and their continuations" {
  for i, expr in attributed_test_exprs() {
    let visitor : StatementExprCounter = { count: 0, }
    visitor.visit_Expr(expr)
    @test.assert_eq(visitor.count, if i == 7 { 1 } else { 2 })
  }
}
