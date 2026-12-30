#' Write data frames to a Text Tables file
#'
#' The description comes from the data frames: types from the classes of the columns, and what [txtab_data()] and
#' [txtab_describe_as()] put into attributes. So a table that was read, and written again, keeps its description.
#'
#' | In R | Type in the file |
#' | --- | --- |
#' | logical | `boolean` |
#' | integer | `int` |
#' | double | `double` |
#' | `integer64` | `long` |
#' | character | `string` |
#' | [factor] | `string` with `enum` |
#' | [Date] | `date` |
#' | [POSIXct], [POSIXlt] | `datetimetz` in UTC |
#' | `hms` | `time` |
#'
#' A column that was read keeps the type it had, when its class still goes with it. The attribute `label` becomes the
#' `description`, and `labels`, as haven has them, become `# value` lines. A name that the format does not allow is
#' replaced, and stays as the `title`: `Order No.` is `name=Order_No title="Order No."`.
#'
#' Notes, comments and SQL of a file that was read are not in its data frames, and do not come back this way: change such
#' a file with [txtab_edit()].
#'
#' @param tables A data frame, or a named list of data frames.
#' @param path A `.txtab` or a `.txtab.zip`. The file appears when it is complete.
#' @param name Name of the table when `tables` is one data frame; by default the name of the file.
#' @param meta Metadata of the file: a named character vector, `c(source = "crm export")`.
#' @param notes Notes about the file: a character vector.
#' @return `txtab_write()`: the path, invisibly. `txtab_text()`: the text of the file.
#' @examples
#' orders <- data.frame(id = 1:2, amount = c(500, NA), placed = as.Date("2026-11-01"))
#' orders <- txtab_describe_as(orders, primary_key = "id",
#'   columns = list(amount = list(type = "decimal(12,2)", unit = "USD", description = "VAT included")))
#' cat(txtab_text(orders, "orders"))
#' @export
txtab_write <- function(tables, path, name = NULL, meta = NULL, notes = NULL) {
  path <- file_path(path)
  if (is.null(name)) name <- rs_identifiers(sub("\\.txtab(\\.zip)?$", "", basename(path), ignore.case = TRUE))
  checked(rs_write(path, new_tables(tables, name), file_lines(meta, notes)))
  invisible(path)
}

#' @rdname txtab_write
#' @export
txtab_text <- function(tables, name = "data", meta = NULL, notes = NULL) {
  out <- rawToChar(checked(rs_write(NULL, new_tables(tables, name), file_lines(meta, notes))))
  Encoding(out) <- "UTF-8"
  out
}

#' Say what a table and its columns are
#'
#' Adds to a data frame what R does not know of it, for [txtab_write()].
#'
#' @param data A data frame.
#' @param primary_key Names of the columns whose values, together, identify a row.
#' @param description What the table holds.
#' @param meta Metadata of the table: a named character vector, `c(grain = "one row per order")`.
#' @param columns A named list: for each column a list of attributes of the format, such as `type`, `unit`, `description`
#'   or `references`. `TRUE` is `1`; `NULL` and `FALSE` take an attribute away.
#' @param foreign_keys A list of foreign keys of several columns, each `list(columns =, table =, target =)`, and `on_delete =` and
#'   `on_update =` if they matter.
#' @return The data frame, with the description in attributes.
#' @seealso The [attributes of columns](https://texttables.dev/spec/core/#columns) in the specification.
#' @export
txtab_describe_as <- function(data, primary_key = NULL, description = NULL, meta = NULL, columns = list(), foreign_keys = NULL) {
  if (!is.data.frame(data)) stop("not a data frame", call. = FALSE)
  d <- attr(data, "txtab")
  if (is.null(d)) d <- list(keys = list())
  absent <- setdiff(c(primary_key, names(columns)), names(data))
  if (length(absent)) stop("no such column: ", paste(absent, collapse = ", "), call. = FALSE)
  if (!is.null(primary_key)) d$keys$`primary-key` <- paste(primary_key, collapse = ",")
  if (!is.null(description)) d$keys$description <- one_text(description, "description")
  if (!is.null(meta)) d$meta <- c(d$meta[setdiff(names(d$meta), names(meta))], meta)
  if (!is.null(foreign_keys)) {
    d$foreign_keys <- lapply(foreign_keys, function(f) list(columns = f$columns, table = f$table, target = f$target, on_delete = c(f$on_delete, NA)[1], on_update = c(f$on_update, NA)[1]))
  }
  attr(data, "txtab") <- d
  for (n in names(columns)) {
    given <- columns[[n]]
    if (!is.list(given) || is.null(names(given))) stop("columns$", n, " has to be a named list", call. = FALSE)
    a <- as.list(attr(data[[n]], "txtab"))
    a[names(given)] <- NULL
    given <- Filter(length, attribute_values(given))
    a[names(given)] <- given
    x <- data[[n]]
    if ("description" %in% names(columns[[n]])) attr(x, "label") <- a$description
    attr(x, "txtab") <- a
    data[[n]] <- x
  }
  data
}

attribute_values <- function(x) lapply(x, function(v) if (is.logical(v)) if (isTRUE(v)) "1" else character() else enc2utf8(as.character(v)))

file_lines <- function(meta, notes) c(meta_lines(meta), if (length(notes)) paste("note --", one_line(notes)))

one_line <- function(x) gsub("[\r\n]+", " ", enc2utf8(as.character(x)))

meta_lines <- function(meta) {
  if (!length(meta)) return(character())
  if (is.null(names(meta)) || any(names(meta) == "")) stop("meta has to have names", call. = FALSE)
  trimws(paste0("meta-", gsub("_", "-", names(meta), fixed = TRUE), " ", one_line(unlist(meta))), "right")
}

new_tables <- function(tables, name) {
  if (is.data.frame(tables)) tables <- structure(list(tables), names = one_text(name, "name"))
  if (!is.list(tables) || !all(vapply(tables, is.data.frame, NA))) stop("not a data frame and not a list of data frames", call. = FALSE)
  if (length(tables) && (is.null(names(tables)) || any(names(tables) %in% c("", NA)))) stop("every table needs a name", call. = FALSE)
  names <- rs_identifiers(enc2utf8(as.character(names(tables))))
  columns <- lapply(tables, function(d) rs_identifiers(enc2utf8(names(d))))
  names(columns) <- names
  Map(function(d, n) new_table(d, n, columns), unname(tables), names)
}

# A name that the format allows, for one that the data frame has.
renamed <- function(x, from, to) ifelse(is.na(match(x, from)), x, to[match(x, from)])

token <- function(x) {
  quoted <- x == "" | grepl("[ \"]", x)
  ifelse(quoted, paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\""), x)
}

new_table <- function(d, name, all) {
  names <- all[[name]]
  if (!length(names)) stop(name, ": a table without columns", call. = FALSE)
  described <- attr(d, "txtab")
  keys <- as.list(described$keys)
  if (!is.null(keys$`primary-key`)) {
    key <- renamed(strsplit(keys$`primary-key`, ",", fixed = TRUE)[[1]], names(d), names)
    keys$`primary-key` <- if (all(key %in% names)) paste(key, collapse = ",")
  }
  new <- Map(function(x, own, n) new_column(x, own, n, all, name, names(d)), unname(as.list(d)), names(d), names)
  sets <- function(keyword, all) {
    lines <- lapply(all, function(s) if (all((s <- renamed(s, names(d), names)) %in% names)) paste0(keyword, " columns=", paste(s, collapse = ",")))
    as.character(unlist(lines))
  }
  # those of one column are references= of the column
  foreign <- lapply(described$foreign_keys, function(f) {
    from <- renamed(f$columns, names(d), names)
    here <- vapply(new, function(c) !is.null(c$attrs$references), NA)
    if (length(from) == 1 && from %in% names[here] && is.na(f$on_delete) && is.na(f$on_update)) return(NULL)
    if (!all(from %in% names) || !f$table %in% names(all) || !all(f$target %in% all[[f$table]])) return(NULL)
    paste0("foreign-key columns=", paste(from, collapse = ","), " references=", f$table, if (length(f$target)) paste0(".", paste(f$target, collapse = ",")),
      if (!is.na(f$on_delete)) paste0(" on-delete=", f$on_delete), if (!is.na(f$on_update)) paste0(" on-update=", f$on_update))
  })
  lines <- c(meta_lines(described$meta), unlist(lapply(new, `[[`, "lines")), sets("unique", described$unique), as.character(unlist(foreign)), sets("index", described$index))
  list(name = name, columns = lapply(new, `[[`, "attrs"), keys = lapply(keys, as.character), lines = enc2utf8(as.character(lines)), values = lapply(new, `[[`, "values"), nrow = nrow(d))
}

# Attributes that say how the values were written in the file they came from, or what was true of its data.
WRITTEN <- c("name", "title", "index", "null", "true", "false", "escape", "parse-as", "format", "decimal-mark", "group-mark", "separator", "order", "max-value-length")

# A default stands in the file as its values do; the library escapes it again when it has to.
unescaped <- function(x) {
  parts <- strsplit(paste0(x, "."), "\\\\", fixed = TRUE)[[1]]
  out <- paste(gsub("\\t", "\t", gsub("\\r", "\r", gsub("\\n", "\n", parts, fixed = TRUE), fixed = TRUE), fixed = TRUE), collapse = "\\")
  substr(out, 1, nchar(out) - 1L)
}

# The columns that a link takes values from can have other names now. NULL when one of them is not in the table.
link_to <- function(link, from, to) {
  found <- gregexpr("\\{\\{|\\{[^}]*\\}", link)
  used <- regmatches(link, found)[[1]]
  inner <- substr(used, 2, nchar(used) - 1L)
  column <- !used %in% c("{{", "{$}")
  at <- match(inner, from)
  number <- is.na(at) & grepl("^[0-9]{1,9}$", inner)
  at[number] <- as.integer(inner[number]) + 1L
  if (anyNA(to[at[column]])) return(NULL)
  used[column] <- paste0("{", to[at[column]], "}")
  regmatches(link, found) <- list(used)
  link
}

new_column <- function(x, own, name, all, table, from) {
  attrs <- as.list(attr(x, "txtab"))
  if (identical(attrs$escape, "backslash") && !is.null(attrs$default)) attrs$default <- unescaped(attrs$default)
  title <- if (own != name) enc2utf8(own) else attrs$title
  type <- if (is.null(attrs$`parse-as`)) attrs$type else attrs$`parse-as`
  attrs <- attrs[setdiff(names(attrs), WRITTEN)]
  what <- paste0(table, ".", name)
  labels <- attr(x, "labels")
  if (inherits(x, "haven_labelled")) x <- structure(unclass(x), labels = NULL)
  made <- values_of(x, if (length(type)) type else "", what)
  attrs$type <- made$type
  if (!made$type %in% c("byte", "short", "int", "long")) attrs$unsigned <- NULL
  if (is.factor(x)) {
    levels <- enc2utf8(levels(x))
    attrs$enum <- if (length(levels) && !any(grepl("|", levels, fixed = TRUE)) && !any(grepl("[\r\n]", levels))) paste(levels, collapse = "|")
  }
  if (!is.null(attrs$link)) attrs$link <- link_to(attrs$link, from, all[[table]])
  # a table that is not written cannot be referred to
  to <- attrs$references
  if (!is.null(to) && !sub("\\..*", "", to) %in% names(all)) attrs$references <- NULL
  label <- attr(x, "label", exact = TRUE)
  if (is.character(label) && length(label) == 1 && !is.na(label) && !identical(label, title)) attrs$description <- one_line(label)
  head <- list(name = name)
  if (!is.null(title) && !identical(title, name)) head$title <- one_line(title)
  attrs <- lapply(c(head, attrs), function(v) enc2utf8(as.character(v)))
  list(attrs = attrs, values = made$values, lines = label_lines(labels, name))
}

label_lines <- function(labels, name) {
  if (!length(labels) || is.null(names(labels))) return(character())
  values <- if (is.numeric(labels)) rs_format(as.double(labels), "decimal") else enc2utf8(as.character(labels))
  text <- one_line(names(labels))
  kept <- !is.na(values) & !grepl("[\r\n]", values) & nzchar(trimws(text))
  paste0("value col=", name, " ", token(values[kept]), " ", text[kept])
}

# The values as texts, and their type: the one from before (`was`) when it still goes with the class.
values_of <- function(x, was, what) {
  base <- sub("\\(.*", "", was)
  array <- endsWith(was, "[]")
  keep <- function(types, else_) if (!array && base %in% types) was else else_
  made <- function(type, values) list(type = type, values = values)
  number <- function(x, plain) rs_format(as.double(x), if (plain) "decimal" else "double")
  refuse <- function(why) stop(what, ": ", why, call. = FALSE)
  whole <- c("byte", "short", "int", "long")
  if (is.factor(x)) return(made(keep("string", "string"), enc2utf8(as.character(x))))
  if (inherits(x, "Date")) return(made("date", fitting(rs_format(as.double(x), "days"), x, refuse)))
  if (inherits(x, "POSIXt")) {
    x <- as.POSIXct(x)
    type <- keep(c("datetime", "datetimetz"), "datetimetz")
    return(made(type, fitting(rs_format(as.double(x), if (startsWith(type, "datetimetz")) "moment" else "seconds"), x, refuse)))
  }
  if (inherits(x, "hms")) return(made(keep("time", "time"), fitting(rs_format(as.double(x, units = "secs"), "clock"), x, refuse)))
  if (inherits(x, "difftime")) return(made("double", number(x, FALSE)))
  if (inherits(x, "integer64")) return(made(keep(whole, "long"), as.character(x)))
  if (is.logical(x)) return(made("boolean", c("false", "true")[x + 1L]))
  if (is.integer(x)) return(made(keep(c(whole, "decimal", "float", "double"), "int"), number(x, TRUE)))
  if (is.double(x)) {
    type <- keep(c(whole, "decimal", "float", "double"), "double")
    plain <- !type %in% c("float", "double")
    if (plain && any(!is.finite(x) & !(is.na(x) & !is.nan(x)))) refuse(paste("NaN or Inf in a", type))
    return(made(type, number(x, plain)))
  }
  if (is.character(x)) return(made(if (nzchar(was)) was else "string", enc2utf8(as.vector(x))))
  if (is.list(x)) refuse("a column of lists cannot be written: paste the values together, or write them as JSON")
  refuse(paste("no type for", class(x)[1]))
}

fitting <- function(text, x, refuse) {
  if (any(is.na(text) & !is.na(as.double(x)))) refuse("a date or a time that the format cannot write")
  text
}
