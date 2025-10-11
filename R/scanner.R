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
terminators <- c(white_spaces, ";")

is_alpha <- function(char) char %in% c(LETTERS, letters)
is_digit <- function(char) char %in% as.character(0:9)
is_id_allowed <- function(char) char == "_" || is_alpha(char) || is_digit(char)

add_token <- function(state, type, lexem = NA, literal = NA, line = NA) {
  line <- if (is.na(line)) state$line else line
  token <- list(type = type, lexem = lexem, literal = literal, line = line)
  state$tokens <- c(state$tokens, list(token))
  state
}

scan_comment <- function(state) {
  if (paste0(state$chars[c(state$pos, state$pos + 1)], collapse = "") != "//") {
    stop("Not a comment")
  }
  pos <- state$pos
  while (pos <= length(state$chars) && state$chars[pos] != "\n") {
    pos <- pos + 1
  }
  state$pos <- pos - 1
  state
}

scan_identifier <- function(state) {
  ident <- state$chars[state$pos]
  if (!is_alpha(ident)) {
    stop("Not an identifier")
  }
  pos <- state$pos + 1
  while (pos <= length(state$chars) && is_id_allowed(state$chars[pos])) {
    ident <- c(ident, state$chars[pos])
    pos <- pos + 1
  }

  ident <- paste0(ident, collapse = "")
  if (ident %in% names(keywords)) {
    state <- add_token(state, unname(keywords[ident]), ident)
  } else {
    state <- add_token(state, "IDENTIFIER", ident)
  }

  state$pos <- pos - 1
  state
}

scan_string <- function(state) {
  if (state$chars[state$pos] != "\"") {
    stop("Not a string")
  }
  pos <- state$pos + 1
  escaped <- FALSE
  lines <- 1

  while (pos <= length(state$chars)) {
    if (state$chars[pos] == "\\") {
      escaped <- TRUE
    } else if (state$chars[pos] == "\n") {
      lines <- lines + 1
      escaped <- FALSE
    } else if (!escaped && state$chars[pos] == '"') {
      break
    } else {
      escaped <- FALSE
    }
    pos <- pos + 1
  }

  string <- paste0(state$chars[state$pos:pos], collapse = "")
  string_lit <- strsplit(string, "")[[1]]
  string_lit <- string_lit[-c(1, length(string_lit))]
  string_lit <- paste0(string_lit, collapse = "")
  state <- add_token(state, "STRING", string, string_lit)

  state$pos <- pos
  state$line <- state$line + lines - 1
  state
}

scan_number <- function(state) {
  if (!is_digit(state$chars[state$pos])) {
    stop("Not a number")
  }
  pos <- state$pos + 1
  decimal <- FALSE

  # browser()
  while (pos <= length(state$chars)) {
    if (!decimal && state$chars[pos] == ".") {
      decimal <- TRUE
    } else if (!is_digit(state$chars[pos])) {
      break
    }
    pos <- pos + 1
  }

  string <- paste0(state$chars[state$pos:(pos - 1)], collapse = "")
  state <- add_token(state, "NUMBER", string, as.numeric(string))

  state$pos <- pos - 1
  state
}

is_next_char <- function(state, char) {
  length(state$chars) > state$pos && state$chars[state$pos + 1] == char
}

scan_token <- function(state) {
  if (state$pos > length(state$chars)) {
    state <- add_token(state, "EOF")
    state$done <- TRUE
    return(state)
  }

  char <- state$chars[state$pos]
  if (char %in% names(operators_1)) {
    state <- add_token(state, unname(operators_1[char]), char)
  } else if (char == "/") {
    if (is_next_char(state, "/")) {
      state <- scan_comment(state)
    } else {
      state <- add_token(state, "SLASH", char)
    }
  } else if (char %in% operators_x_starts) {
    if (is_next_char(state, "=")) {
      char <- paste0(char, "=")
      state$pos <- state$pos + 1
    }
    state <- add_token(state, unname(operators_x[char]), char)
  } else if (char %in% white_spaces) {
    if (char == "\n") {
      state$line <- state$line + 1
    }
  } else if (char == "\"") {
    state <- scan_string(state)
  } else if (is_digit(char)) {
    state <- scan_number(state)
  } else if (is_alpha(char)) {
    state <- scan_identifier(state)
  } else {
    report_error("Invalid char", state$line)
  }

  state$pos <- state$pos + 1
  state
}

lox_scan_file <- function(file_path) {
  lox_scan(paste0(readLines(file_path), collapse = "\n"))
}

lox_scan <- function(lines) {
  state <- list(
    done = FALSE,
    chars = strsplit(lines, "")[[1]],
    pos = 1,
    line = 1,
    tokens = list()
  )
  while (!state$done) {
    state <- scan_token(state)
  }
  state$tokens
}


# TODO: line count does not work
source = ".
,+,.  == >  != . / <= !
== \" some string
and some test
 as\" // comments
var univ = 10.4;
10.3 \"\""

source = "print 12.44.abs() // prints the abs val of the number"

lox_scan(source)
lox_scan_file("./inst/test.lox")
