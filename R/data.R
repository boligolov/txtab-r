#' The data of a table as a data frame
#'
#' `txtab_data()` gives one table, `txtab_tables()` all of them, as a named list.
#'
#' | Type in the file | In R |
#' | --- | --- |
#' | `byte`, `short`, `int` | integer |
#' | `long`, `decimal`, `float`, `double`, unsigned integers | double |
#' | `boolean` | logical |
#' | `date` | [Date] |
#' | `datetime`, `datetimetz` | [POSIXct] in UTC. A `datetime` has no time zone: its clock shows the same time in UTC |
#' | `time` | `hms`, a [difftime] in seconds |
#' | `string` with `enum` | [factor] |
#' | everything else, arrays and `json` too | character |
#'
#' Columns with `parse-as` are converted to the type that they are read as, and those with `separator` are lists.
#'
#' **Nothing is lost silently.** When R cannot hold all the values of a column exactly, such as whole numbers above 2^53 or
#' decimals of more than 15 digits, or when a value does not fit the type, the column stays text, with a warning.
#'
#' Columns have attributes: `label` is the `description` (or the `title`), `labels` are the meanings of codes, and `txtab`
#' has what the file says of the column. [txtab_write()] uses all of them.
#'
#' @param doc A document from [txtab_read()].
#' @param table Name of the table, or its position from 1.
#' @param convert `FALSE`: all values are texts, as in the file.
#' @param labelled `TRUE`: columns with meanings of codes get the class `haven_labelled`, for the packages haven and
#'   labelled, and no factors are made of them.
#' @return A data frame. A field that is null is `NA`.
#' @examples
#' doc <- txtab_parse(c("# texttables=1", "# column name=placed type=date", "placed;n", "2026-11-01;1"))
#' str(txtab_data(doc))
#' @export
txtab_data <- function(doc, table = 1L, convert = TRUE, labelled = FALSE) {
  p <- pointer(doc)
  if (!doc$ok) stop("the file cannot be read: ", if (doc$recognized) doc$error else "not a Text Tables file", call. = FALSE)
  at <- which_table(table, vapply(doc$tables, `[[`, "", "name"))
  t <- doc$tables[[at]]
  if (is.na(t$nrow)) stop("the data of the table is in ", t$reference, ", which was not read: see diagnostics", call. = FALSE)
  width <- if (is.na(t$width)) 0L else t$width
  described <- vector("list", width)
  for (c in t$columns) if (!is.na(c$position)) described[[c$position]] <- c
  names <- vapply(seq_len(width), function(i) {
    name <- described[[i]]$attrs$name
    if (length(name)) name else if (length(t$cells)) t$cells[i] else paste0("V", i)
  }, "")
  out <- lapply(seq_len(width), function(i) column(p, at - 1L, i - 1L, described[[i]], t$labels, names[i], convert, labelled))
  if (!width && length(t$columns)) { # described, without a header row
    names <- vapply(t$columns, function(c) c(c$attrs$name, NA)[1], "")
    out <- lapply(t$columns, function(c) convert_text(character(), c$attrs))
  }
  unnamed <- is.na(names) | names == ""
  names[unnamed] <- paste0("V", seq_along(names))[unnamed]
  names(out) <- make.unique(as.character(names))
  out <- structure(out, class = "data.frame", row.names = .set_row_names(t$nrow))
  attr(out, "txtab") <- table_description(t)
  out
}

#' @rdname txtab_data
#' @export
txtab_tables <- function(doc, convert = TRUE, labelled = FALSE) {
  pointer(doc)
  out <- lapply(seq_along(doc$tables), function(i) txtab_data(doc, i, convert, labelled))
  names(out) <- names(doc$tables)
  out
}

# What txtab_write() needs to write the table as it was described.
table_description <- function(t) {
  keep <- setdiff(names(t$keys), c("name", "rows", "header", "delim", "quote", "null", "reference", "encoding", "storage", "section-size", "columns", "data-size", "texttables", "tables"))
  list(keys = t$keys[keep], meta = t$meta, foreign_keys = t$foreign_keys, unique = t$unique, index = t$index)
}

base_type <- function(attrs) sub("\\(.*", "", c(attrs$type, "")[1])

# How the values of a type come to R; NULL: as texts
kind_of <- function(type, unsigned = FALSE) {
  if (endsWith(type, "[]")) return(NULL)
  type <- sub("\\(.*", "", type)
  if (type == "int" && unsigned) return("whole")
  switch(type,
    byte = , short = , int = "integer", long = "whole", decimal = "decimal", float = , double = "double", boolean = "logical",
    date = "days", datetime = , datetimetz = "seconds", time = "clock", NULL
  )
}

with_class <- function(x, kind) {
  switch(kind,
    days = structure(x, class = "Date"),
    seconds = structure(x, class = c("POSIXct", "POSIXt"), tzone = "UTC"),
    clock = structure(x, class = c("hms", "difftime"), units = "secs"),
    x
  )
}

convert_text <- function(x, attrs) {
  kind <- kind_of(c(attrs$`parse-as`, attrs$type, "")[1])
  y <- if (!is.null(kind)) rs_convert(x, kind)
  if (is.null(y)) x else with_class(y, kind)
}

column <- function(p, table, position, described, labels, name, convert, labelled) {
  attrs <- described$attrs
  if (!convert || is.null(described)) {
    x <- rs_column(p, table, position, "text", FALSE)
    return(if (convert) x else structure(x, txtab = attrs))
  }
  parsed <- described$parsed && !is.null(attrs$`parse-as`)
  type <- c(if (parsed) attrs$`parse-as`, attrs$type, "")[1]
  if (described$parsed && !is.null(attrs$separator)) {
    parts <- rs_parts(p, table, position)
    values <- convert_text(parts$values, attrs)
    x <- vector("list", length(parts$sizes))
    of <- rep(seq_along(parts$sizes), ifelse(is.na(parts$sizes), 0L, parts$sizes))
    found <- split(values, factor(of, levels = seq_along(x)))
    x <- unname(found)
    x[is.na(parts$sizes)] <- list(NULL)
  } else {
    x <- NULL
    kind <- kind_of(type, identical(attrs$unsigned, "1"))
    if (!is.null(kind)) {
      x <- rs_column(p, table, position, kind, parsed)
      if (is.null(x)) {
        why <- if (kind %in% c("days", "logical")) paste("a value that is not a", type) else "a value that R cannot hold exactly, or that does not fit the type"
        warning(name, ": ", why, "; the column stays text", call. = FALSE)
      } else {
        x <- with_class(x, kind)
      }
    }
    if (is.null(x)) x <- rs_column(p, table, position, "text", FALSE)
    x <- with_labels(x, labels[[c(attrs$name, "")[1]]], labelled)
    if (is.character(x) && !inherits(x, "haven_labelled") && base_type(attrs) == "string" && !endsWith(attrs$type, "[]") && !is.null(attrs$enum)) {
      x <- as_factor(x, strsplit(paste0(attrs$enum, "|"), "|", fixed = TRUE)[[1]], name)
    }
  }
  attr(x, "label") <- c(attrs$description, attrs$title)[1]
  attr(x, "txtab") <- attrs
  x
}

as_factor <- function(x, levels, name) {
  if (length(setdiff(x, c(levels, NA)))) {
    warning(name, ": a value that is not in enum=; the column stays text", call. = FALSE)
    return(x)
  }
  labels <- attr(x, "labels")
  structure(factor(x, levels = unique(levels)), labels = labels)
}

# labels: value -> meaning. The attribute has them the other way round, as haven does.
with_labels <- function(x, labels, labelled) {
  if (!length(labels) || !typeof(x) %in% c("integer", "double", "character")) return(x)
  values <- names(labels)
  if (is.numeric(x) && !is.object(x)) {
    values <- suppressWarnings(as.numeric(values))
    if (is.integer(x) && !anyNA(values)) values <- as.integer(values)
  } else if (is.object(x)) {
    return(x)
  }
  known <- !is.na(values) # a null marker can have a label too
  attr(x, "labels") <- structure(values[known], names = unname(labels)[known])
  if (labelled) class(x) <- c("haven_labelled", "vctrs_vctr", typeof(x))
  x
}
