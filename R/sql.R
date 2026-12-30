#' SQL that creates the tables of a file
#'
#' `txtab_sql()` makes `CREATE TABLE` from the description, with keys, indexes and comments; SQL that is written in the
#' file takes its place in it. `txtab_sql_written()` gives only what is written in the file.
#'
#' Nothing here connects to a database or runs SQL. A file may come from anyone: look at the SQL that is written in it
#' before you run it.
#'
#' @param doc A document from [txtab_read()].
#' @param dialect The database, one of `txtab_dialects()`, with a version if it matters: `"postgres-17"`, `"mysql-8-4"`.
#' @param data `TRUE`: also the statements that fill the tables.
#' @param schemas `TRUE`: each table goes to the schema that `schema=` names, and the schemas that are not there are made.
#'   Otherwise the tables go where the connection points.
#' @param keyword Only these lines: `"sql-pre-data"`, `"sql-post-data"` or `"sql-dql"`.
#' @return `txtab_sql()`: a character vector with one statement each, in the order to run them. Without the data, the
#'   attribute `after` is the position of the first statement that runs after the data is loaded. The attribute `notes`
#'   says what the database cannot do. `txtab_sql_written()`: a character vector.
#' @examples
#' doc <- txtab_parse(c("# texttables=1", "# table name=t primary-key=id", "# column name=id type=long", "id", "1"))
#' txtab_sql(doc, "postgres", data = TRUE)
#' @export
txtab_sql <- function(doc, dialect, data = FALSE, schemas = FALSE) {
  p <- pointer(doc)
  dialect <- one_text(dialect, "dialect")
  s <- checked(rs_script(p, dialect, isTRUE(schemas)))
  if (data) return(structure(checked(rs_statements(p, dialect, isTRUE(schemas))), notes = s$notes))
  structure(c(s$before, s$after), after = length(s$before) + 1L, notes = s$notes)
}

#' @rdname txtab_sql
#' @export
txtab_sql_written <- function(doc, dialect, keyword = NULL) {
  checked(rs_sql_for(pointer(doc), one_text(dialect, "dialect"), or_null(keyword, "keyword")))
}

#' @rdname txtab_sql
#' @export
txtab_dialects <- function() rs_dialects()

#' Describe a CSV file
#'
#' Makes a `.txtab` that describes a CSV file next to it, without changing the CSV: names, types, null markers.
#'
#' @param path Path of the CSV file.
#' @param to Where to write the description; `NULL` writes nothing. An existing file is not replaced.
#' @param encoding Encoding of the CSV, such as `"windows-1251"`; UTF-8 by default.
#' @param delim The delimiter: a character, or `"comma"`, `"tab"`, `"semicolon"`, `"pipe"`. It is guessed by default.
#' @return The text of the description, invisibly when it is written to a file.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(c("id,amount", "1,500.00"), f)
#' cat(txtab_describe(f))
#' @export
txtab_describe <- function(path, to = NULL, encoding = NULL, delim = NULL) {
  text <- checked(rs_describe(file_bytes(path), enc2utf8(basename(path)), or_null(encoding, "encoding"), or_null(delim, "delim")))
  if (is.null(to)) return(text)
  to <- file_path(to)
  if (file.exists(to)) stop(to, " is there already", call. = FALSE)
  if (normalizePath(dirname(to)) != normalizePath(dirname(path))) stop("the description has to be next to the CSV file", call. = FALSE)
  writeBin(charToRaw(enc2utf8(text)), to)
  invisible(text)
}
