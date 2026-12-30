# fixtures/core and fixtures/extensions

read <- function(name, e, extensions) txtab_read(file.path(suite(name), e$id), extensions)

attrs <- function(a, want) {
  for (k in names(want)) same(k, if (is.list(want[[k]])) arr(a[[k]]) else one(a[[k]][1]), want[[k]])
}

# The entries of a map that `want` names; all of them when it is empty.
some_of <- function(what, got, want) {
  if (!length(want)) return(same(what, as.list(got), want))
  for (k in names(want)) same(k, got[[k]], want[[k]])
}

check <- function(e, doc) {
  x <- e$expect
  if (isFALSE(x$recognized)) return(same("recognized", doc$recognized, FALSE))
  if (identical(x$parse, "fail")) return(same("error", startsWith(doc$error, x$error_kind) || x$error_kind %in% doc$diagnostics$code, TRUE))
  if (!doc$ok) stop(doc$error)
  d <- doc$diagnostics
  codes <- function(v) as.list(sort(as.character(v), method = "radix"))
  if ("warnings" %in% names(x)) same("warnings", codes(d$code[d$severity == "warning"]), codes(strings(x$warnings)))
  same("verify_errors", codes(d$code[d$severity == "verify"]), codes(strings(x$verify_errors)))
  same("verify", doc$verified, is.null(x$verify) || x$verify == "ok")
  if ("version" %in% names(x)) same("version", doc$version, x$version)
  attrs(doc$first_line, x$first_line)
  if ("meta" %in% names(x)) some_of("meta", as.list(doc$meta), x$meta)
  if ("notes" %in% names(x)) {
    same("notes", nrow(doc$notes), length(x$notes))
    for (i in seq_along(x$notes)) for (k in names(want <- x$notes[[i]])) {
      n <- doc$notes[i, ]
      v <- want[[k]]
      got <- if (k == "table") one(n$table - 1L) else if (k == "text") n$text
        else if (k == "row" && !is.character(v)) one(n$row - 1L)
        else if (is.list(v)) arr(n$keys[[1]][[k]]) else one(n$keys[[1]][[k]][1])
      same(k, got, v)
    }
  }
  if ("sql" %in% names(x)) {
    got <- lapply(seq_len(nrow(doc$sql)), function(i) {
      s <- doc$sql[i, ]
      out <- list(table = one(s$table - 1L), keyword = s$keyword, dialect = s$dialect)
      c(out, if (is.na(s$statement)) list(reference = s$reference) else list(statement = s$statement))
    })
    same("sql", got, x$sql)
  }
  if ("table_count" %in% names(x)) same("table_count", length(doc$tables), x$table_count)
  if (length(doc$tables) < length(x$tables)) stop(length(doc$tables), " tables")
  for (i in seq_along(x$tables)) check_table(doc, i, x$tables[[i]])
}

described <- function(t, name) {
  for (c in t$columns) if (identical(c$attrs$name, name)) return(c)
  for (c in t$columns) if (grepl("^[0-9]+$", name) && identical(c$position, as.integer(name) + 1L)) return(c)
  stop("no such column: ", name)
}

parsed <- function(doc, i, name) {
  c <- described(doc$tables[[i]], name)
  if (!c$parsed) return(list())
  if (is.null(c$attrs$separator)) return(arr(rs_column(doc$pointer, i - 1L, c$position - 1L, "text", TRUE)))
  p <- rs_parts(doc$pointer, i - 1L, c$position - 1L)
  last <- cumsum(ifelse(is.na(p$sizes), 0L, p$sizes))
  lapply(seq_along(p$sizes), function(r) if (!is.na(p$sizes[r])) arr(p$values[seq_len(p$sizes[r]) + last[r] - p$sizes[r]]))
}

check_table <- function(doc, i, want) {
  t <- doc$tables[[i]]
  foreign <- function(all) all[order(vapply(all, function(f) paste(unlist(f[c("columns", "table", "target", "on_delete", "on_update")]), collapse = " "), ""))]
  for (k in names(want)) {
    v <- want[[k]]
    if (k == "records") {
      if (length(v)) data <- txtab_data(doc, i, convert = FALSE)
      for (n in names(v)) same(paste("record", n), arr(vapply(data, `[`, "", as.integer(n) + 1L)), v[[n]])
    } else if (k == "bindings") {
      for (n in names(v)) same(n, one(described(t, n)$position - 1L), v[[n]])
    } else if (k == "attrs") {
      for (n in names(v)) attrs(described(t, n)$attrs, v[[n]])
    } else if (k == "parsed") {
      for (n in names(v)) same(n, parsed(doc, i, n), v[[n]])
    } else if (k == "meta") {
      some_of("meta", as.list(t$meta), v)
    } else {
      got <- switch(k,
        name = one(t$name), rows = one(t$rows), rows_read = one(t$nrow), header = as.integer(t$header),
        header_cells = if (!is.null(t$cells)) arr(t$cells),
        primary_key = if (length(t$primary_key)) arr(t$primary_key),
        unique = lapply(t$unique, arr), index = lapply(t$index, arr),
        labels = lapply(t$labels, as.list), links = lapply(t$links, arr),
        foreign_keys = foreign(lapply(t$foreign_keys, function(f) c(list(columns = arr(f$columns), table = f$table, target = arr(f$target)), if (!is.na(f$on_delete)) list(on_delete = f$on_delete), if (!is.na(f$on_update)) list(on_update = f$on_update)))),
        stop("the runner does not check ", k)
      )
      same(k, got, if (k == "foreign_keys") foreign(v) else v)
    }
  }
}

test_that("core", each(manifest("core"), function(e) check(e, read("core", e, character()))))

test_that("core with all extensions", each(manifest("core"), function(e) check(e, read("core", e, NULL))))

test_that("extensions", each(manifest("extensions"), function(e) check(e, read("extensions", e, strings(e$extensions)))))

# Whatever a file says, its data becomes a data frame that is written and read back as the same data.
# In these 1.0 and 1.00 are different texts of a unique column, and the same number.
SAME_NUMBERS <- c("valid/212_unique_nulls_and_text.txtab", "constraints/005_unique_as_text.txtab")

test_that("every file goes through a data frame", {
  for (name in c("core", "extensions")) each(manifest(name), function(e) {
    doc <- read(name, e, NULL)
    if (!doc$ok || !doc$verified || e$id %in% SAME_NUMBERS) return()
    for (i in which(!is.na(vapply(doc$tables, `[[`, 1, "nrow")))) {
      d <- suppressWarnings(txtab_data(doc, i))
      if (!length(d) || any(vapply(d, is.list, NA))) next
      same("rows", nrow(d), doc$tables[[i]]$nrow)
      again <- txtab_parse(txtab_text(d, "t"))
      if (!again$verified) stop(paste(again$diagnostics$message, collapse = "; "), "\n", txtab_text(d, "t"))
      back <- suppressWarnings(txtab_data(again))
      for (c in seq_along(d)) if (!identical(as.vector(d[[c]]), as.vector(back[[c]]))) stop("column ", names(d)[c], " is not the same:\n", txtab_text(d, "t"))
    }
  })
})
