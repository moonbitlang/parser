///|
let dummy_loc : @basic.Location = {
  let pos = @basic.Position::{ fname: "", lnum: 0, bol: 0, cnum: 0, }
  { start: pos, end: pos, }
}

///|
test "attribute payload rejects extend identifiers and retains raw text" {
  for
    payload in [
      "(extend)", "(extend=true)", "(extend(value))", "(extend.field)",
    ] {
    let lex = @lexer.tokens_from_string(payload, comment=false)
    assert_eq(lex.errors.length(), 0)
    let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE))
    let accepted = try {
      ignore(@attribute.payloads(tokens, initial_pos=dummy_loc.start))
      true
    } catch {
      _ => false
    }
    assert_false(accepted, msg=payload)
    let attr = @attribute.Attribute::new(
      loc=dummy_loc,
      ("check", None, payload),
    )
    assert_eq(attr.raw, "#check" + payload)
    assert_true(attr.parsed is None, msg=payload)
    let ordinary = @attribute.Attribute::new(
      loc=dummy_loc,
      ("check", None, payload.replace(old="extend", new="value")),
    )
    assert_true(ordinary.parsed is Some(_), msg=payload)
  }
}

///|
test "attribute payload accepts ordinary identifiers" {
  let pos = dummy_loc.start
  let tokens : Array[(@tokens.Token, @basic.Position, @basic.Position)] = [
    (LPAREN, pos, pos),
    (LIDENT("value"), pos, pos),
    (COMMA, pos, pos),
    (LIDENT("value"), pos, pos),
    (EQUAL, pos, pos),
    (TRUE, pos, pos),
    (COMMA, pos, pos),
    (LIDENT("value"), pos, pos),
    (LPAREN, pos, pos),
    (LIDENT("value"), pos, pos),
    (RPAREN, pos, pos),
    (COMMA, pos, pos),
    (LIDENT("value"), pos, pos),
    (DOT_LIDENT("field"), pos, pos),
    (RPAREN, pos, pos),
    (EOF, pos, pos),
  ]
  try @attribute.payloads(tokens, initial_pos=pos) catch {
    _ => fail("expected ordinary identifiers in attribute payload to parse")
  } noraise {
    props =>
      debug_inspect(
        props,
        content=(
          #|<List:
          #|  [
          #|    Expr(Ident(value)),
          #|    Labeled("value", Bool(true)),
          #|    Expr(Apply(value, <List: [Expr(Ident(value))]>)),
          #|    Expr(Ident(value.field)),
          #|  ]>
        ),
      )
  }
}

///|
test "attribute" {
  let attr = @attribute.Attribute::new(
    loc=dummy_loc,
    ("qual", Some("name"), "(a,b,c)"),
  )
  debug_inspect(
    attr,
    content=(
      #|{
      #|  loc: {
      #|    start: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|    end: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|  },
      #|  raw: "#qual.name(a,b,c)",
      #|  parsed: Some(
      #|    Apply(
      #|      qual.name,
      #|      <List: [Expr(Ident(a)), Expr(Ident(b)), Expr(Ident(c))]>,
      #|    ),
      #|  ),
      #|}
    ),
  )
  let attr = @attribute.Attribute::new(
    loc=dummy_loc,
    ("qual", Some("name"), "(label1=abc, label2=cde)"),
  )
  debug_inspect(
    attr,
    content=(
      #|{
      #|  loc: {
      #|    start: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|    end: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|  },
      #|  raw: "#qual.name(label1=abc, label2=cde)",
      #|  parsed: Some(
      #|    Apply(
      #|      qual.name,
      #|      <List: [Labeled("label1", Ident(abc)), Labeled("label2", Ident(cde))]>,
      #|    ),
      #|  ),
      #|}
    ),
  )
  let attr = @attribute.Attribute::new(
    loc=dummy_loc,
    ("qual", Some("name"), "(f(false), g(true))"),
  )
  debug_inspect(
    attr,
    content=(
      #|{
      #|  loc: {
      #|    start: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|    end: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|  },
      #|  raw: "#qual.name(f(false), g(true))",
      #|  parsed: Some(
      #|    Apply(
      #|      qual.name,
      #|      <List:
      #|        [
      #|          Expr(Apply(f, <List: [Expr(Bool(false))]>)),
      #|          Expr(Apply(g, <List: [Expr(Bool(true))]>)),
      #|        ]>,
      #|    ),
      #|  ),
      #|}
    ),
  )
  let attr = @attribute.Attribute::new(
    loc=dummy_loc,
    ("qual", Some("name"), "(\"abcdef\", g(true))"),
  )
  debug_inspect(
    attr,
    content=(
      #|{
      #|  loc: {
      #|    start: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|    end: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|  },
      #|  raw: "#qual.name(\"abcdef\", g(true))",
      #|  parsed: Some(
      #|    Apply(
      #|      qual.name,
      #|      <List:
      #|        [Expr(String("abcdef")), Expr(Apply(g, <List: [Expr(Bool(true))]>))]>,
      #|    ),
      #|  ),
      #|}
    ),
  )
  let attr = @attribute.Attribute::new(
    loc=dummy_loc,
    ("qual", Some("name"), ""),
  )
  debug_inspect(
    attr,
    content=(
      #|{
      #|  loc: {
      #|    start: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|    end: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|  },
      #|  raw: "#qual.name",
      #|  parsed: Some(Ident(qual.name)),
      #|}
    ),
  )
  let attr = @attribute.Attribute::new(
    loc=dummy_loc,
    ("qual", Some("name"), "(Debug)"),
  )
  debug_inspect(
    attr,
    content=(
      #|{
      #|  loc: {
      #|    start: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|    end: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|  },
      #|  raw: "#qual.name(Debug)",
      #|  parsed: Some(Apply(qual.name, <List: [Expr(Ident(Debug))]>)),
      #|}
    ),
  )
  let attr = @attribute.Attribute::new(
    loc=dummy_loc,
    ("qual", Some("name"), "("),
  )
  debug_inspect(
    attr,
    content=(
      #|{
      #|  loc: {
      #|    start: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|    end: { fname: "", lnum: 0, bol: 0, cnum: 0 },
      #|  },
      #|  raw: "#qual.name(",
      #|  parsed: None,
      #|}
    ),
  )
}
