# Modern syntax and AST migration

The source parsers report lexical and grammar errors. The shared post-parse
validation framework has been removed, including its declaration, literal,
pattern and control-flow checks. A successful parse produces a syntax tree;
it does not establish that the compiler will accept the program.

CST diagnostics are available immediately. Lowering a result with diagnostics
returns no AST. A successful CST parse is lowered only when `to_impls` or
`to_expr` is called. `.mbtx` body diagnostics retain original file locations.

## Grammar removals

The following forms remain rejected by the parser implementations themselves:

| Removed source form | Replacement |
| --- | --- |
| Array rest alias `[.. as rest]`, including `[head, .. as rest, tail]` | Use `[.. rest]` or `[head, .. rest, tail]` |
| `extend` as an identifier, named argument or label (`extend~`, `extend~~`) | Rename the identifier; `extend` is a hard keyword |
| `struct S { ... } derive(Eq)` | Put `#derive(Eq)` before the declaration |
| `extenum E { A }` | Use `pub extenum E`, followed by `extenum E += { A }` |
| Owner declarations `extenum E`, `priv extenum E`, `pub(all) extenum E` | Use `pub extenum E` or a normal enum; `+=` extensions are unchanged |
| `writer <? "text"` | Use explicit control flow and ordinary `<+` writing |
| `writer <+ { "key": value }` | Construct the value explicitly and use the appropriate writing API |
| A direct parenthesized arrow after `\|>`, such as `value \|> (x) => { ... }` | Use `value \|> x => { ... }`, or group the entire function expression |
| A single named parameter using `fn` or a type annotation on the right of `\|>`, including grouped forms | Use an untyped arrow such as `value \|> x => { ... }` |
| `try? expr`, `f!()` or `fn f!()` | Use the current error-handling syntax |
| Functional `loop` expressions or `for { ... }` | Use a `for` loop with explicit binders or `for ;; { ... }` |
| `typealias`, `traitalias`, `fnalias`, `type!`, or `extern type T` | Use current type declarations, imports and attributes |
| `using @pkg { value as renamed }` | Import the original name or refer to `@pkg.value` |
| Bare `try! f() catch { ... }` or `try! f() noraise { ... }` | Group the try operator or its operand explicitly |
| `try ... catch { ... } else { ... }`, including the form omitting `try` | Use `noraise` for the success cases |
| `where { reasoning: expr }` | Use `proof_reasoning` for that field |
| `fn T::op_get`, `fn T::op_set`, `fn T::op_as_view`, their dot/dotdot calls and `T::` references | Use an operator or an ordinary method name with `#alias` |

The `reasoning` restriction applies only to direct `where` field labels.
Ordinary identifiers, record fields, other `where` fields and empty clauses
remain accepted; no proof-field schema or type validation is performed.

The lexer also rejects Char/String hex and octal escapes, String surrogate-pair
escape spellings, and Bytes Unicode escapes. Use scalar Unicode escapes in
Char/String and byte escapes in Bytes instead.

Removing post-parse validation does not restore productions that have already
been removed from the grammars. It does allow grammar-valid trees previously
rejected by that validation, including partial-application placeholders and
declarations with compiler-invalid signatures or modifiers.
Patterns and control transfers are preserved without checking their semantic
constraints. Interpolation source is retained without the removed validation
pass reparsing it.

Forward-pipe restrictions are checked as each pipe is parsed or reduced, after
peeling only the right operand's grouping shells. Ordinary function expressions,
zero/multiple parameters, discarded parameters, untyped grouped arrows and
reverse pipes remain accepted. The checks do not inspect call arguments or
function bodies and do not require CST lowering or an AST validation pass.

The removed operator names are rejected only while parsing method declaration,
dot/dotdot invocation or type-qualified method-reference syntax. Free function,
variable, parameter, package-function and field names remain ordinary identifiers;
an explicitly grouped field value such as `(value.op_get)(index)` remains an
ordinary function application. Interface `.mbti` names are unchanged.

Literal escape removals are checked while scanning the original spelling, with
separate rules for Char, Byte, String, Bytes and regex text. Byte/Bytes hex and
octal escapes, regex escapes, raw multiline text and escaped backslashes remain
accepted. The lexer retains recovery token contents and reports removed
spellings at their source spans, including within the existing interpolation
scanner. It does not decode literals or add a second interpolation parse.

Array patterns continue to accept `.. rest`, `..`, `.._`, constant/String/Bytes
spreads and ordinary pattern aliases such as `pattern as name`. Historical
`DotDotBinder::BinderAs` and CST constructors remain available for existing
trees, but successful source parsing no longer produces them.

The `extend` token remains available for declarations, including declarations
with comments and line breaks after the keyword. Dot names `x.extend()` and
`@pkg.extend()` remain accepted; `x..extend()` and `T::extend` are rejected.
The same identifier restriction applies to `.mbti` files and attribute payloads.
An unparseable attribute payload retains its `raw` text with `parsed=None`.
These boundaries are enforced by the lexer and grammars without a shared
post-parse validation pass, and do not change the public parser interfaces.

Interface `.mbti` derivation suffixes and enum representations are unchanged.
CST lowering preserves the distinction between an omitted `noraise` branch
(`try_else=None`) and a present empty branch (`try_else=Some([])`). The historical
`try_else` AST/JSON name is unchanged.

`where` clauses require braces and explicit `label: expression` fields. Record
field puns are not accepted in this context. Missing syntax is diagnosed during
parsing, before CST lowering, while recovery retains the source and later
declarations.

C-style `for` update values and `for ... in ...` iteration targets require
infix expressions. Parenthesize control-flow expressions, arrow functions or
pipelines in those positions. C-style initialization values and the extra
initialization/update values of `for ... in ...` retain their existing syntax.

## API changes

`handrolled_parser.parse` now takes only the token array; its `validate` option
has been removed. `yacc_parser.structure` and `yacc_parser.expression` keep their
signatures, including `initial_pos`, but their `ParseError` no longer contains
`InvalidSyntax`. They report `UnexpectedToken` or `UnexpectedEndOfInput` for
grammar errors. The LR entry points remain in `internal/lr_parser`; the generated
implementation and its source grammar live in `internal/lr_parser/engine`.
The engine uses private tokens carrying a context local to each parse call for
syntax failures detected by reductions. Public lexer tokens and parse errors
retain their existing representation. Returning a recorded failure does not
traverse or validate the resulting AST.

The lexer adds `LexicalError::RemovedLiteralEscape`, containing the literal kind
and original escape spelling. Source parsing reports this diagnostic directly.
Token-level parser entry points continue to consume the tokens they are given;
they do not repeat lexical validation.

Source AST changes:

- Remove `DerivingDirective` and `TypeDecl.deriving` and their visitor hooks.
- `TypeDesc::ExtensibleEnum` has no constructor payload.
- `Expr::TemplateWriting` contains only `expr`, `template` and `loc`.
- Remove `TryOperatorKind`; `Expr::TryOperator` contains `body`, `try_loc` and
  `loc`.

JSON removes `TypeDecl.children.deriving`,
`Expr::TemplateWriting.children.is_conditional`,
`Expr::TryOperator.children.kind`, `Expr::Try.children.catch_all`, and the
obsolete `has_error` fields on functions, trait methods and impl methods.
`TypeDesc::ExtensibleEnum.children` is now an empty object.

CST removes the derivation directive/list constructors, conditional flag and
try-operator kind marker. The template-writing and try-operator constructors
no longer accept the corresponding optional children. Update exhaustive
`NodeKind` matches and constructor calls accordingly.

The formatter uses parsing diagnostics and AST preservation checks. It no longer
runs the removed contextual validation or promises unchanged-source fallback for
forms rejected only by that validation. Grammar errors still trigger fallback.
It does not migrate extensible-enum bodies or derivation suffixes.
