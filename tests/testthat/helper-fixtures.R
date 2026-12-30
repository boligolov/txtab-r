# The shared fixtures of the specification: TXTAB_SPEC, or the repository next to this one.
spec <- function() {
  at <- Sys.getenv("TXTAB_SPEC", file.path("..", "..", "..", "texttables"))
  if (!dir.exists(file.path(at, "fixtures", "core"))) skip("no fixtures: set TXTAB_SPEC to a copy of github.com/boligolov/txtab")
  at
}

suite <- function(name) file.path(spec(), "fixtures", name)

manifest <- function(name) {
  skip_if_not_installed("jsonlite")
  all <- jsonlite::fromJSON(file.path(suite(name), "fixtures.json"), simplifyVector = FALSE)$entries
  Filter(function(e) is.null(e$superseded_by), all)
}

strings <- function(v) as.character(unlist(v))

# What JSON has, of a value of R: an array, or one value.
arr <- function(x) lapply(unname(x), one)
one <- function(x) if (is.null(x) || is.na(x)) NULL else if (is.numeric(x)) as.integer(x) else unname(x)

# Empty things are alike, and the order of names does not matter.
plain <- function(x) {
  if (!is.list(x)) return(if (is.numeric(x)) as.integer(x) else x)
  if (!length(x)) return(list())
  if (!is.null(names(x))) x <- x[order(names(x), method = "radix")]
  lapply(x, plain)
}

same <- function(what, got, want) {
  if (!identical(plain(got), plain(want))) {
    text <- function(x) paste(utils::capture.output(dput(plain(x))), collapse = " ")
    stop(what, ": ", text(got), " instead of ", text(want), call. = FALSE)
  }
}

# Runs a check on every fixture, and fails with all that is wrong.
each <- function(entries, check) {
  wrong <- unlist(lapply(entries, function(e) tryCatch({
    check(e)
    NULL
  }, error = function(x) paste0(e$id, ": ", conditionMessage(x)))))
  expect(length(entries) > 0, "no fixtures")
  expect(!length(wrong), paste(c(paste(length(wrong), "of", length(entries), "fixtures:"), wrong), collapse = "\n"))
}
