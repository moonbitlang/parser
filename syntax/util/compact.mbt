///|
/// The `Statement` type is not part of MoonBit's AST.
/// In fact, a statement in MoonBit is simply an incomplete expression. For example, consider a
/// block with a let statement:
///
/// ```skip
/// {
///   let _ = a
/// }
/// ```
///
/// The resulting AST is `Expr::Let(pattern=Any, expr=Ident("a"), body=Unit)`,
/// where the result value is the body. Since the body part is missing, we fill it with a `Unit`.
/// 
/// This type provides methods to convert an `Array[Statement]` into an `Expr`.
pub(all) enum Statement {
  /// Single expression
  StmtExpr(Expr)
  /// let statement
  /// 
  /// ```skip
  /// let pat = expr
  /// ```
  StmtLet(
    pat~ : Pattern,
    expr~ : Expr,
    loc~ : Location,
    attrs~ : @list.List[@attribute.Attribute],
  )
  /// guard statement
  ///
  /// ```skip
  /// guard cond else { otherwise }
  /// ```
  StmtGuard(
    cond~ : Expr,
    otherwise~ : Expr?,
    exclamation~ : Bool,
    guard_loc~ : Location,
    loc~ : Location,
    attrs~ : @list.List[@attribute.Attribute],
  )
  /// let mut statement
  ///
  /// ```skip
  /// let mut binder : ty_opt = expr
  /// ```
  StmtLetmut(
    binder~ : Binder,
    ty_opt~ : Type?,
    expr~ : Expr,
    loc~ : Location,
    attrs~ : @list.List[@attribute.Attribute],
  )
  /// local function
  /// 
  /// ```skip
  /// fn local() { ... }
  /// ```
  StmtFunc(
    binder~ : Binder,
    func~ : Func,
    loc~ : Location,
    attrs~ : @list.List[@attribute.Attribute],
  )
  /// letand statement
  StmtLetand(
    bindings~ : @list.List[(Binder, Type?, Func)],
    loc~ : Location,
    attrs~ : @list.List[@attribute.Attribute],
  )
  /// defer statement
  StmtDefer(
    expr~ : Expr,
    loc~ : Location,
    attrs~ : @list.List[@attribute.Attribute],
  )
  /// errdefer statement
  StmtErrdefer(
    expr~ : Expr,
    loc~ : Location,
    attrs~ : @list.List[@attribute.Attribute],
  )
}

///|
pub fn Statement::compact_rev(
  ls : @list.List[Statement],
  loc~ : Location,
) -> Expr {
  match ls {
    More(StmtExpr(expr), tail=rest) => Statement::collect_rev(rest, expr)
    rest => {
      let loc = match rest {
        Empty => loc
        More(
          StmtLet(loc~, ..)
          | StmtLetmut(loc~, ..)
          | StmtFunc(loc~, ..)
          | StmtLetand(loc~, ..)
          | StmtDefer(loc~, ..)
          | StmtErrdefer(loc~, ..)
          | StmtGuard(loc~, ..),
          ..
        ) => loc
        More(StmtExpr(_), ..) => panic()
      }
      Statement::collect_rev(rest, Unit(loc~, faked=true))
    }
  }
}

///|
pub fn Statement::collect_rev(
  rest : @list.List[Statement],
  cont : Expr,
) -> Expr {
  match rest {
    Empty => cont
    More(x, tail=xs) =>
      match x {
        StmtFunc(binder~, func~, loc~, attrs~) => {
          let loc = loc.merge(loc_of_expression(cont))
          Statement::collect_rev(
            xs,
            LetFn(name=binder, func~, loc~, body=cont, attrs~),
          )
        }
        StmtExpr(_) =>
          Statement::collect_sequence(
            loc=loc_of_expression(cont),
            List([]),
            rest,
            cont,
          )
        _ => {
          let acc = match x {
            StmtLet(pat~, expr~, loc~, attrs~) => {
              let loc = loc.merge(cont.loc())
              Expr::Let(pattern=pat, expr~, loc~, body=cont, attrs~)
            }
            StmtGuard(cond~, otherwise~, exclamation~, guard_loc~, loc~, attrs~) => {
              let loc = loc.merge(cont.loc())
              Guard(
                cond~,
                otherwise~,
                exclamation~,
                guard_loc~,
                loc~,
                body=cont,
                attrs~,
              )
            }
            StmtLetmut(binder~, ty_opt~, expr~, loc~, attrs~) => {
              let loc = loc.merge(cont.loc())
              LetMut(binder~, ty=ty_opt, expr~, loc~, body=cont, attrs~)
            }
            StmtLetand(bindings~, loc~, attrs~) => {
              let loc = loc.merge(loc_of_expression(cont))
              LetAnd(bindings~, loc~, body=cont, attrs~)
            }
            StmtDefer(expr~, loc~, attrs~) => {
              let loc = loc.merge(loc_of_expression(cont))
              Defer(expr~, loc~, body=cont, attrs~)
            }
            StmtErrdefer(expr~, loc~, attrs~) => {
              let loc = loc.merge(loc_of_expression(cont))
              ErrDefer(expr~, loc~, body=cont, attrs~)
            }
            StmtExpr(_) | StmtFunc(..) => panic()
          }
          Statement::collect_rev(xs, acc)
        }
      }
  }
}

///|
fn Statement::collect_sequence(
  loc~ : Location,
  acc : @list.List[Expr],
  todo : @list.List[Statement],
  cont : Expr,
) -> Expr {
  match todo {
    More(StmtExpr(expr), tail=rest) => {
      let loc = loc.merge(expr.loc())
      Statement::collect_sequence(loc~, acc.prepend(expr), rest, cont)
    }
    _ => Statement::collect_rev(todo, Sequence(exprs=acc, last_expr=cont, loc~))
  }
}

///|
/// Attach a statement prefix while preserving the locations of its inner expressions.
pub fn Statement::with_attrs(
  self : Self,
  attrs : @list.List[@attribute.Attribute],
) -> Self {
  guard attrs.head() is Some(first) else { self }
  match self {
    StmtExpr(body) =>
      StmtExpr(Attributes(attrs~, body~, loc=first.loc.merge(body.loc())))
    StmtLet(pat~, expr~, loc~, attrs=_) =>
      StmtLet(pat~, expr~, attrs~, loc=first.loc.merge(loc))
    StmtLetmut(binder~, ty_opt~, expr~, loc~, attrs=_) =>
      StmtLetmut(binder~, ty_opt~, expr~, attrs~, loc=first.loc.merge(loc))
    StmtFunc(binder~, func~, loc~, attrs=_) =>
      StmtFunc(binder~, func~, attrs~, loc=first.loc.merge(loc))
    StmtLetand(bindings~, loc~, attrs=_) =>
      StmtLetand(bindings~, attrs~, loc=first.loc.merge(loc))
    StmtDefer(expr~, loc~, attrs=_) =>
      StmtDefer(expr~, attrs~, loc=first.loc.merge(loc))
    StmtErrdefer(expr~, loc~, attrs=_) =>
      StmtErrdefer(expr~, attrs~, loc=first.loc.merge(loc))
    StmtGuard(cond~, otherwise~, exclamation~, guard_loc~, loc~, attrs=_) =>
      StmtGuard(
        cond~,
        otherwise~,
        exclamation~,
        guard_loc~,
        attrs~,
        loc=first.loc.merge(loc),
      )
  }
}
