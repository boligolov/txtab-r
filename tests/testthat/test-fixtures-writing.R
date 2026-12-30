# fixtures/sql and fixtures/write

text_of <- function(path) {
  out <- readChar(path, file.size(path), useBytes = TRUE)
  Encoding(out) <- "UTF-8"
  out
}

same_text <- function(got, path) if (!identical(got, text_of(path))) stop(got, "\n--- instead of\n", text_of(path), call. = FALSE)

test_that("sql", {
  dialects <- txtab_dialects()
  expect_length(dialects, 8)
  each(manifest("sql"), function(e) {
    path <- file.path(suite("sql"), e$id)
    doc <- txtab_read(path)
    schemas <- isTRUE(e$schemas)
    for (db in dialects) {
      if (db %in% strings(e$refused)) {
        if (!inherits(try(txtab_sql(doc, db, schemas = schemas), silent = TRUE), "try-error")) stop(db, ": not refused")
        next
      }
      s <- txtab_sql(doc, db, schemas = schemas)
      lines <- paste0(s, rep(";\n", length(s)))
      before <- seq_along(s) < attr(s, "after")
      same_text(paste(c(lines[before], "-- data\n", lines[!before]), collapse = ""), sub("\\.txtab$", paste0(".", db, ".sql"), path))
      general <- rs_script(doc$pointer, db, schemas)$general
      if ((length(attr(s, "notes")) > general) != (db %in% strings(e$reported))) stop(db, ": reported ", paste(attr(s, "notes"), collapse = "; "))
    }
    for (db in names(e$before)) {
      s <- txtab_sql(doc, db)
      same(db, arr(s[seq_along(s) < attr(s, "after")]), e$before[[db]])
    }
    for (db in names(e$extract)) for (k in c("sql-pre-data", "sql-post-data", "sql-dql")) {
      same(paste(db, k), arr(txtab_sql_written(doc, db, k)), as.list(e$extract[[db]][[k]]))
    }
    for (db in strings(e$extract_error)) if (!inherits(try(txtab_sql_written(doc, db), silent = TRUE), "try-error")) stop(db, ": extracted")
  })
})

# Keys with their values: a map, or a list of pairs. true is 1; without a value the key goes.
pairs <- function(v) {
  if (is.null(names(v))) v <- structure(lapply(v, `[[`, 2), names = vapply(v, `[[`, "", 1))
  attribute_values(lapply(v, unlist))
}

cells <- function(rows, i) vapply(rows, function(r) if (is.null(r[[i]])) NA_character_ else r[[i]], "")

new <- function(e) {
  tables <- lapply(e$tables, function(t) list(
    name = t$name, columns = lapply(t$columns, pairs), keys = pairs(t$keys), lines = strings(t$lines),
    values = lapply(seq_along(t$columns), function(i) cells(t$rows, i)), nrow = length(t$rows)
  ))
  rawToChar(checked(rs_write(NULL, tables, strings(e$lines))))
}

changed <- function(e, path) {
  f <- txtab_edit(path)
  column <- function(c) if (grepl("^[0-9]+$", c)) as.integer(c) + 1L else c
  for (x in e$edits) {
    t <- x$table + 1L
    rows <- rs_edit_tables(f$pointer)$nrow[t]
    if (!is.null(x$order)) {
      txtab_edit_rows(f, t, as.integer(unlist(x$order)) + 1L)
    } else if (!is.null(x$remove)) {
      txtab_edit_rows(f, t, -(x$remove + 1L))
    } else if ("add" %in% names(x)) {
      at <- if (is.null(x$at)) NULL else x$at + 1L
      txtab_edit_add(f, t, at = at)
      for (c in names(x$add)) txtab_edit_set(f, t, if (is.null(at)) rows + 1L else at, column(c), if (is.null(x$add[[c]])) NA_character_ else x$add[[c]])
    } else if ("set" %in% names(x)) {
      for (c in names(x$set)) txtab_edit_set(f, t, x$row + 1L, column(c), if (is.null(x$set[[c]])) NA_character_ else x$set[[c]])
    } else if (!is.null(x$column)) {
      do.call(txtab_edit_column, c(list(f, t, column(x$column)), pairs(x$keys)))
    } else {
      do.call(txtab_edit_table, c(list(f, t), pairs(x$keys)))
    }
  }
  txtab_edit_text(f)
}

test_that("write", each(manifest("write"), function(e) {
  if (e$id == "new/012_zero_character.txtab") return() # a text of R cannot have it
  path <- file.path(suite("write"), e$id)
  is_new <- startsWith(e$id, "new/")
  got <- tryCatch(if (is_new) new(e) else changed(e, path), error = identity)
  if (isTRUE(e$error)) {
    if (!inherits(got, "error")) stop("not refused")
    return()
  }
  if (inherits(got, "error")) stop(got)
  Encoding(got) <- "UTF-8"
  same_text(got, if (is_new) path else sub("\\.txtab$", ".expected.txtab", path))
  doc <- txtab_parse(got, dirname(path))
  if (!doc$ok || is_new && nrow(doc$diagnostics)) stop(paste(doc$diagnostics$message, collapse = "; "))
}))
