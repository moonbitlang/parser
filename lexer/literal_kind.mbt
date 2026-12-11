///|
// Literal kinds describe only source spelling; the lexer never decodes values.
priv enum LiteralKind {
  Character
  ByteCharacter
  Text
  BytesText
  RegexText
}

///|
fn removed_literal_escape_prefix(
  input : StringView,
  kind : LiteralKind,
) -> StringView? {
  if kind is (ByteCharacter | RegexText) || !input.has_prefix("\\") {
    return None
  }
  lexmatch input with longest {
    (re"^" + (RE_SURROGATE_PAIR_ESCAPE as raw), after=_) =>
      if kind is (Text | BytesText) {
        Some(raw)
      } else {
        None
      }
    (re"^" + ((RE_HEX_ESCAPE | RE_OCTAL_ESCAPE) as raw), after=_) =>
      if kind is (Character | Text) {
        Some(raw)
      } else {
        None
      }
    (
      re"^" +
      ((RE_SHORT_UNICODE_ESCAPE | RE_BRACED_UNICODE_ESCAPE) as raw),
      after=_,
    ) => if kind is BytesText { Some(raw) } else { None }
    _ => None
  }
}

///|
fn LexEnv::report_removed_literal_escape(
  self : LexEnv,
  kind : LiteralKind,
  raw : StringView,
  start~ : Int32,
) -> Unit {
  let literal = match kind {
    Character => "Char"
    Text => "String"
    BytesText => "Bytes"
    ByteCharacter | RegexText => return
  }
  self.add_lexing_error(
    RemovedLiteralEscape(literal~, escape=raw.to_owned()),
    start~,
    end=start + raw.length(),
  )
}
