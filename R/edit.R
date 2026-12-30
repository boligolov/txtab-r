#' Change a file and keep the rest of it
#'
#' Comments, notes, unknown lines and the way values are written stay. Notes follow their records; `rows=`, totals and
#' other claims about the data are corrected or dropped. A file that is not changed is written byte for byte the same.
#'
#' The functions change the editor in place and return it, so that they can be put in a pipe. Rows count from 1.
#'
#' @param path A `.txtab`.
#' @param editor What `txtab_edit()` gave.
#' @param table Name of the table, or its position from 1.
#' @param rows `txtab_edit_set()`: numbers of the rows to change. `txtab_edit_rows()`: numbers of the rows to keep, in
#'   their new order: `order(x)` sorts, `-3` removes the third row.
#' @param column Name of the column, the text of its header cell, or its position from 1.
#' @param values New values, one for each row or one for all: texts as the file has them, or values of R. `NA` is null.
#' @param ... `txtab_edit_add()`: values of the new row, by column; the others are null. `txtab_edit_column()` and
#'   `txtab_edit_table()`: attributes to change, `unit = "EUR"`. `TRUE` is `1`; `NULL` and
#'   `FALSE` take an attribute away.
#' @param at Number that the new row gets; by default it is the last one.
#' @return The editor. `txtab_edit_values()`: a character vector. `txtab_edit_text()`: the text of the file.
#' @examples
#' f <- tempfile(fileext = ".txtab")
#' writeLines(c("# texttables=1", "# table name=orders rows=2", "# column name=amount type=decimal",
#'   "id;amount", "1;5.00", "# note Paid twice", "2;7.00"), f)
#' txtab_edit(f) |>
#'   txtab_edit_set("orders", 1, "amount", "5.50") |>
#'   txtab_edit_add("orders", id = 3) |>
#'   txtab_edit_column("orders", "amount", unit = "EUR") |>
#'   txtab_edit_text() |>
#'   cat()
#' @export
txtab_edit <- function(path) structure(list(path = file_path(path), pointer = checked(rs_edit(file_path(path)))), class = "txtab_editor")

editing <- function(editor) {
  if (!inherits(editor, "txtab_editor")) stop("not a result of txtab_edit()", call. = FALSE)
  if (!is_live(editor$pointer)) stop("this editor is from another session: open the file again", call. = FALSE)
  editor$pointer
}

at_table <- function(p, table) which_table(table, rs_edit_tables(p)$name) - 1L

column_ref <- function(x) if (is.numeric(x) && length(x) == 1 && !is.na(x)) paste0("#", as.integer(x) - 1L) else one_text(x, "column")

# Values as the file has them.
as_text <- function(x) if (is.character(x)) enc2utf8(as.vector(x)) else values_of(x, if (is.double(x) && !is.object(x)) "decimal" else "", "the new value")$values

positions <- function(rows, n) {
  out <- if (is.numeric(rows) && all(rows > 0, na.rm = TRUE)) as.integer(rows) else seq_len(n)[rows]
  if (anyNA(out)) stop("a row number that is NA", call. = FALSE)
  out - 1L
}

#' @rdname txtab_edit
#' @export
txtab_edit_values <- function(editor, table, column) {
  p <- editing(editor)
  checked(rs_edit_values(p, at_table(p, table), column_ref(column)))
}

#' @rdname txtab_edit
#' @export
txtab_edit_set <- function(editor, table, rows, column, values) {
  p <- editing(editor)
  t <- at_table(p, table)
  rows <- positions(rows, rs_edit_tables(p)$nrow[t + 1L])
  values <- as_text(values)
  if (!length(values) %in% c(1L, length(rows))) stop(length(values), " values for ", length(rows), " rows", call. = FALSE)
  checked(rs_edit_set(p, t, rows, column_ref(column), rep_len(values, length(rows))))
  invisible(editor)
}

#' @rdname txtab_edit
#' @export
txtab_edit_rows <- function(editor, table, rows) {
  p <- editing(editor)
  t <- at_table(p, table)
  checked(rs_edit_rows(p, t, positions(rows, rs_edit_tables(p)$nrow[t + 1L])))
  invisible(editor)
}

#' @rdname txtab_edit
#' @export
txtab_edit_add <- function(editor, table, ..., at = NULL) {
  p <- editing(editor)
  new <- list(...)
  if (length(new) && (is.null(names(new)) || any(names(new) == "") || any(lengths(new) != 1))) stop("one value for each column: id = 3", call. = FALSE)
  values <- vapply(new, as_text, "")
  checked(rs_edit_add(p, at_table(p, table), enc2utf8(as.character(names(new))), as.character(values), if (is.null(at)) -1L else as.integer(at) - 1L))
  invisible(editor)
}

changes <- function(...) {
  all <- list(...)
  if (!length(all) || is.null(names(all)) || any(names(all) == "")) stop("name the attributes: unit = \"EUR\"", call. = FALSE)
  attribute_values(all)
}

#' @rdname txtab_edit
#' @export
txtab_edit_column <- function(editor, table, column, ...) {
  p <- editing(editor)
  checked(rs_edit_keys(p, at_table(p, table), column_ref(column), changes(...)))
  invisible(editor)
}

#' @rdname txtab_edit
#' @export
txtab_edit_table <- function(editor, table, ...) {
  p <- editing(editor)
  checked(rs_edit_keys(p, at_table(p, table), NULL, changes(...)))
  invisible(editor)
}

#' @rdname txtab_edit
#' @export
txtab_edit_text <- function(editor) {
  out <- rawToChar(checked(rs_edit_bytes(editing(editor))))
  Encoding(out) <- "UTF-8"
  out
}

#' @rdname txtab_edit
#' @export
txtab_edit_save <- function(editor, path = editor$path) {
  data <- checked(rs_edit_bytes(editing(editor)))
  path <- file_path(path)
  new <- tempfile(".txtab-", dirname(path)) # what was there stays when this fails
  on.exit(unlink(new))
  writeBin(data, new)
  if (!file.rename(new, path)) stop(path, ": cannot be written", call. = FALSE)
  invisible(editor)
}

#' @export
print.txtab_editor <- function(x, ...) {
  t <- rs_edit_tables(editing(x))
  cat("<txtab editor> ", x$path, "\n", sprintf("  %s: %d rows\n", ifelse(is.na(t$name), "(no name)", t$name), t$nrow), sep = "")
  invisible(x)
}
