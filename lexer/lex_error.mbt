///|
pub enum LexicalError {
  IllegalCharacter(Char)
  IllegalLineBreak(Char)
  UnterminatedString
  UnterminatedStringInVariableInterploation
  InterpInvalidMultilineString
  InterpInvalidComment
  InterpInvalidAttribute
  InterpMissingExpression
  InterpInvalidNewline
  InterpUnbalancedBrace
  InvalidDotInt(String)
  MissingIdentifierAfterDot
  InvalidByteLiteral(String)
  Reserved_keyword(String)
  InvalidMetavarSyntax(String)
  RemovedLiteralEscape(literal~ : String, escape~ : String)
}

///|
pub impl Show for LexicalError with fn output(self, logger) {
  logger.write_string(
    match self {
      InvalidDotInt(s) => "invalid byte literal: \{s}"
      InterpMissingExpression => "missing expression in string interpolation"
      InterpInvalidNewline =>
        "Line breaks are not allowed in string interpolation. Hint: assign the expression to a variable (e.g., `let x = ...`) and refer to that variable instead."
      InterpUnbalancedBrace => "unbalanced `{` in string interpolation"
      InterpInvalidAttribute => "invalid attribute in string interpolation"
      InterpInvalidComment => "invalid comment in string interpolation"
      InterpInvalidMultilineString =>
        "invalid multiline string in string interpolation"
      UnterminatedStringInVariableInterploation =>
        "(unterminated string in variable interpolation)"
      UnterminatedString => "(unterminated string literal)"
      IllegalLineBreak(c) => {
        let what = match c {
          '\r' => "a carriage return (U+000D) without a following line feed"
          '\u2028' => "U+2028 LINE SEPARATOR"
          _ => "U+2029 PARAGRAPH SEPARATOR"
        }
        "\{what} is not allowed: a MoonBit line ends only with `\\n` or `\\r\\n`. Inside a string literal, write it as an escape instead."
      }
      IllegalCharacter(c) => "unrecognized character u32: \{c}"
      MissingIdentifierAfterDot => "missing identifier after dot"
      InvalidByteLiteral(s) => "invalid byte literal: \{s}"
      Reserved_keyword(s) => "reserved keyword: \{s}"
      InvalidMetavarSyntax(s) => "invalid metavariable syntax: \{s}"
      RemovedLiteralEscape(literal~, escape~) => {
        let replacement = if literal == "Bytes" { "\\xHH" } else { "\\u{...}" }
        "The escape `\{escape}` is no longer supported in \{literal} literals; use `\{replacement}`."
      }
    },
  )
}

///|
#deprecated
#doc(hidden)
pub extend LexicalError with Show::{to_string, output}
