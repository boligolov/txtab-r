# Writes R/extendr-wrappers.R from the functions of src/rust/src/lib.rs. After a change there: Rscript tools/wrappers.R
source <- paste(readLines("src/rust/src/lib.rs"), collapse = "\n")
found <- regmatches(source, gregexpr("#\\[extendr\\]\nfn \\w+\\([^)]*\\)", source))[[1]]
wrapper <- function(x) {
  name <- sub("(?s).*fn (\\w+)\\(.*", "\\1", x, perl = TRUE)
  args <- trimws(gsub("mut |:[^,]*(<[^>]*>)?[^,]*", "", sub("(?s).*fn \\w+\\((.*)\\)", "\\1", x, perl = TRUE)))
  sprintf("%s <- function(%s) .Call(%s)", name, args, paste(c(paste0("wrap__", name), args[args != ""]), collapse = ", "))
}
writeLines(c("# Made by tools/wrappers.R from src/rust/src/lib.rs. Do not edit.", "#' @useDynLib txtab, .registration = TRUE", "NULL", "", vapply(found, wrapper, "")), "R/extendr-wrappers.R")
