# A failure of the Rust side is list(error = "...").
checked <- function(x) {
  if (is.list(x) && identical(names(x), "error")) stop(x$error, call. = FALSE)
  x
}

one_text <- function(x, what) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) stop(what, " has to be one text", call. = FALSE)
  enc2utf8(x)
}

# NULL, or one text
or_null <- function(x, what) if (is.null(x)) NULL else one_text(x, what)

file_path <- function(x) enc2utf8(path.expand(one_text(x, "the path")))

#' Read a Text Tables file
#'
#' `txtab_read()` reads a `.txtab` or a `.txtab.zip` from a disk, with the CSV files it refers to. `txtab_parse()` reads
#' a text or bytes.
#'
#' A bad file is no error: look at `ok`, `verified` and `diagnostics`. The error is that of the disk.
#'
#' @param path Path of the file.
#' @param x A character vector with the lines, or a raw vector with the bytes, of a `.txtab`; or the bytes of a
#'   `.txtab.zip`.
#' @param extensions Names of the extensions of the format to know; all of them by default. Lines and keys of the others
#'   are reported as unknown.
#' @param directory Where the files are that `x` refers to. Without it they are not read.
#' @return An object of class `txtab`, a list with
#'   - `ok`: was the file read? If not, `error` says why. `recognized` is `FALSE` for a file that is no Text Tables file.
#'   - `verified`: does nothing in the file break its own description?
#'   - `diagnostics`: a data frame of what is wrong, with codes of the specification.
#'   - `tables`: the descriptions of the tables. The data comes from [txtab_data()].
#'   - `notes`: a data frame with the notes. `row` counts from 1.
#'   - `sql`: a data frame with the SQL that is written in the file. Nothing here runs it.
#'   - `meta`: the metadata of the file.
#'
#' The object cannot be saved with [saveRDS()] and used in another session: read the file again there.
#' @examples
#' doc <- txtab_parse(c(
#'   "# texttables=1",
#'   "# table name=orders primary-key=id",
#'   "# column name=id type=int",
#'   "# column name=amount type=decimal(12,2) unit=USD description=\"VAT included\"",
#'   "id;amount",
#'   "1;500.00",
#'   "# note Paid twice",
#'   "2;"
#' ))
#' doc
#' txtab_data(doc, "orders")
#' doc$notes
#' @export
txtab_read <- function(path, extensions = NULL) {
  document(rs_load(file_path(path), known(extensions)))
}

#' @rdname txtab_read
#' @export
txtab_parse <- function(x, directory = NULL, extensions = NULL) {
  document(rs_parse(bytes(x), known(extensions), if (!is.null(directory)) file_path(directory)))
}

known <- function(extensions) {
  all <- rs_extensions()
  if (is.null(extensions)) return(all)
  if (length(wrong <- setdiff(extensions, all))) {
    stop("no such extension: ", paste(wrong, collapse = ", "), "; there are ", paste(all, collapse = ", "), call. = FALSE)
  }
  as.character(extensions)
}

bytes <- function(x) {
  if (is.raw(x)) return(x)
  if (!is.character(x) || anyNA(x)) stop("not a text and not a raw vector", call. = FALSE)
  charToRaw(paste(enc2utf8(x), collapse = "\n"))
}

frame <- function(x) structure(x, class = "data.frame", row.names = .set_row_names(length(x[[1]])))

document <- function(x) {
  checked(x)
  doc <- x$doc
  doc$diagnostics <- frame(doc$diagnostics)
  names(doc$tables) <- vapply(doc$tables, function(t) if (is.na(t$name)) "" else t$name, "")
  doc$notes <- frame(doc$notes)
  doc$sql <- frame(doc$sql)
  doc$pointer <- x$pointer
  structure(doc, class = "txtab")
}

is_live <- function(p) typeof(p) == "externalptr" && !identical(p, methods::new("externalptr"))

pointer <- function(doc) {
  if (!inherits(doc, "txtab")) stop("not a result of txtab_read()", call. = FALSE)
  if (!is_live(doc$pointer)) stop("this document is from another session: read the file again", call. = FALSE)
  doc$pointer
}

# The position of a table, from 1.
which_table <- function(table, names) {
  if (length(table) != 1 || is.na(table)) stop("name one table", call. = FALSE)
  at <- if (is.character(table)) match(table, names) else if (table %in% seq_along(names)) as.integer(table) else NA
  if (is.na(at)) {
    there <- if (length(names)) paste0("; there are: ", paste(ifelse(is.na(names) | names == "", "(no name)", names), collapse = ", ")) else ""
    stop("no table ", table, there, call. = FALSE)
  }
  at
}

#' The description of a file without its data
#'
#' @inheritParams txtab_read
#' @return The system lines above the data, as they are written: one text. `NA` when it is no Text Tables file.
#' @export
txtab_peek <- function(path) checked(rs_peek(file_bytes(path)))

file_bytes <- function(path) {
  path <- file_path(path)
  size <- file.size(path)
  if (is.na(size) || dir.exists(path)) stop(path, ": no such file", call. = FALSE)
  readBin(path, "raw", size)
}

#' Documentation of a file, in Markdown
#'
#' @param doc A document from [txtab_read()].
#' @param title The heading of the page.
#' @return One text.
#' @export
txtab_markdown <- function(doc, title = "Tables") rs_markdown(pointer(doc), one_text(title, "title"))

#' @export
print.txtab <- function(x, ...) {
  if (!x$recognized) {
    cat("<txtab> not a Text Tables file\n")
    return(invisible(x))
  }
  if (!x$ok) {
    cat("<txtab> cannot be read: ", x$error, "\n", sep = "")
    return(invisible(x))
  }
  d <- x$diagnostics
  failed <- sum(d$fails_verify)
  state <- if (!nrow(d)) "verified" else sprintf("%s, %d diagnostic%s", if (failed) "breaks its description" else "verified", nrow(d), if (nrow(d) == 1) "" else "s")
  cat("<txtab> ", length(x$tables), if (length(x$tables) == 1) " table, " else " tables, ", state, "\n", sep = "")
  for (i in seq_along(x$tables)) {
    t <- x$tables[[i]]
    size <- if (is.na(t$nrow)) paste("data in", t$reference, "was not read") else paste(t$nrow, "x", if (is.na(t$width)) 0 else t$width)
    cat("  ", if (is.na(t$name)) paste0("[", i, "]") else t$name, ": ", size, "\n", sep = "")
  }
  if (nrow(x$notes)) cat("  notes:", nrow(x$notes), "\n")
  if (nrow(x$sql)) cat("  sql:", nrow(x$sql), "\n")
  invisible(x)
}
