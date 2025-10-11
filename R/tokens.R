keywords <- c(
  # "eof" = "EOF",
  "and" = "AND",
  "class" = "CLASS",
  "else" = "ELSE",
  "false" = "FALSE",
  "fun" = "FUN",
  "for" = "FOR",
  "if" = "IF",
  "nil" = "NIL",
  "or" = "OR",
  "print" = "PRINT",
  "return" = "RETURN",
  "super" = "SUPER",
  "this" = "THIS",
  "true" = "TRUE",
  "var" = "VAR",
  "while" = "WHILE"
)
# 1 char tokens - "/" is handled separately
operators_1 <- c(
  "(" = "LEFT_PAREN",
  ")" = "RIGHT_PAREN",
  "{" = "LEFT_BRACE",
  "}" = "RIGHT_BRACE",
  "," = "COMMA",
  "." = "DOT",
  "-" = "MINUS",
  "+" = "PLUS",
  ";" = "SEMICOLON",
  "*" = "STAR"
)

# operators
operators_x <- c(
  "!" = "BANG",
  "!=" = "BANG_EQUAL",
  "=" = "EQUAL",
  "==" = "EQUAL_EQUAL",
  ">" = "GREATER",
  ">=" = "GREATER_EQUAL",
  "<" = "LESS",
  "<=" = "LESS_EQUAL"
)
operators_x_starts <- c("!", "=", ">", ">", "<")

white_spaces <- c(" ", "\r", "\t", "\n")


token_types <- list(
  # Single-character tokens.
  "LEFT_PAREN",
  "RIGHT_PAREN",
  "LEFT_BRACE",
  "RIGHT_BRACE",
  "COMMA",
  "DOT",
  "MINUS",
  "PLUS",
  "SEMICOLON",
  "SLASH",
  "STAR",
  # One or two character tokens. "BANG", "BANG_EQUAL",
  "EQUAL",
  "EQUAL_EQUAL",
  "GREATER",
  "GREATER_EQUAL",
  "LESS",
  "LESS_EQUAL",
  # Literals.
  "IDENTIFIER",
  "STRING",
  "NUMBER",
  # Keywords.
  "AND",
  "CLASS",
  "ELSE",
  "FALSE",
  "FUN",
  "FOR",
  "IF",
  "NIL",
  "OR",
  "PRINT",
  "RETURN",
  "SUPER",
  "THIS",
  "TRUE",
  "VAR",
  "WHILE",
  "EOF"
)
