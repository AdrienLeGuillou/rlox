devtools::load_all("./")

call_args <- commandArgs(trailingOnly = TRUE)
if (length(call_args) > 1) {
  cat("Usage: rlox [script]\n")
} else if (length(call_args) == 0) {
  lox_repl()
} else {
  lox_script(call_args[1])
}
