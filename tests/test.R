# 2 options:
#   - Run script
#   - Interactive: one line at a time

# REPL
while (TRUE) {
  curr_line <- readline(prompt = "lox> ")
  if (curr_line == "quit();") break
  print(curr_line)
}

# Script
lox_lines <- readLines("inst/test.lox")
