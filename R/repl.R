lox_repl <- function() {
  while (TRUE) {
    cat("lox> ")
    curr_line <- readLines(file("stdin"), n = 1)
    if (curr_line == "quit();") break
    tokens <- lox_scan(curr_line)[[1]]
    print(tokens)
  }
}

lox_script <- function(script_path) {
  lines <- readLines(script_path) |>
    paste0(collapse = "\n") |>
    sub(pattern = '\"', '"')

  tokens <- lox_scan(lines)
  print(tokens)
}
