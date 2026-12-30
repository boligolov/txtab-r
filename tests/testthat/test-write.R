back <- function(d) txtab_data(txtab_parse(txtab_text(d)))

test_that("data frames come back", {
  d <- data.frame(
    i = c(1L, NA), n = c(0.1 + 0.2, NaN), b = c(TRUE, NA), s = c("a;\"b\"\nc", ""), f = factor(c("x", NA), levels = c("y", "x")),
    d = as.Date(c("1900-03-01", NA)), t = as.POSIXct(c("2026-11-01 10:00:00.123456", NA), tz = "Europe/Berlin")
  )
  doc <- txtab_parse(txtab_text(d))
  expect_true(doc$verified)
  b <- txtab_data(doc)
  for (n in c("i", "n", "b", "s")) expect_identical(as.vector(b[[n]]), d[[n]])
  expect_identical(as.character(b$f), as.character(d$f))
  expect_identical(levels(b$f), levels(d$f))
  expect_equal(as.double(b$d), as.double(d$d))
  expect_equal(as.double(b$t), as.double(d$t), tolerance = 1e-15)
})

test_that("a description is added", {
  d <- data.frame(`Order No.` = 1:2, amount = c(1.5, NA), check.names = FALSE)
  d <- txtab_describe_as(d, primary_key = "Order No.", description = "All orders", meta = c(source_system = "crm"),
    columns = list(amount = list(type = "decimal(12,2)", unit = "USD", description = "VAT included", optional = FALSE)))
  expect_identical(strsplit(txtab_text(d, "orders", meta = c(owner = "me"), notes = "For tests"), "\n")[[1]], c(
    "# texttables=1", "# meta-owner me", "# note -- For tests", "# table name=orders rows=2 primary-key=Order_No description=\"All orders\"",
    "# column name=Order_No title=\"Order No.\" type=int", "# column name=amount type=decimal(12,2) unit=USD description=\"VAT included\"",
    "# meta-source-system crm", "Order No.;amount", "1;1.5", "2;"
  ))
  expect_error(txtab_describe_as(d, primary_key = "x"), "no such column")
})

test_that("a key to a table that is not written goes", {
  a <- txtab_describe_as(data.frame(id = 1L), primary_key = "id")
  b <- txtab_describe_as(data.frame(a = 1L), columns = list(a = list(references = "a.id")))
  expect_match(txtab_text(list(a = a, b = b)), "references=a.id", fixed = TRUE)
  expect_no_match(txtab_text(list(b = b)), "references", fixed = TRUE)
})

test_that("what is for databases stays", {
  text <- c("# texttables=1", "# table name=a rows=1 schema=\"H R\" primary-key=id", "# column name=id type=int sql-name=\"Client id\" sql-type-postgres-17-1=smallint",
    "id", "1", "# table name=b rows=1", "# column name=a type=int", "# foreign-key columns=a references=a.id on-update=cascade", "a", "1")
  doc <- txtab_parse(text)
  again <- txtab_text(list(a = txtab_data(doc, "a"), b = txtab_data(doc, "b")))
  for (s in c("schema=\"H R\"", "sql-name=\"Client id\"", "sql-type-postgres-17-1=smallint", "references=a.id on-update=cascade")) expect_match(again, s, fixed = TRUE)
  s <- txtab_sql(txtab_parse(again), "postgres-17-1", schemas = TRUE)
  expect_match(paste(s, collapse = "\n"), "create table \"H R\".\"a\" (\n  \"Client id\" smallint", fixed = TRUE)
  expect_error(txtab_sql(txtab_parse(again), "mysql-8.4"), "mysql-8-4")
})

test_that("what cannot be written is refused", {
  expect_error(txtab_text(data.frame(x = as.Date(1e8))), "cannot write")
  expect_error(txtab_text(data.frame(x = I(list(1:2)))), "lists")
  expect_error(txtab_text(data.frame(x = 1i)), "no type")
  d <- txtab_describe_as(data.frame(x = Inf), columns = list(x = list(type = "decimal")))
  expect_error(txtab_text(d), "Inf")
  d <- txtab_describe_as(data.frame(x = 1.5), columns = list(x = list(type = "int")))
  expect_error(txtab_text(d))
  expect_error(txtab_text(list(data.frame(x = 1))), "name")
})

test_that("files: a table, an archive, a description of a CSV", {
  dir <- tempfile()
  dir.create(dir)
  d <- data.frame(x = 1:3)
  for (f in c("numbers.txtab", "numbers.txtab.zip")) {
    path <- file.path(dir, f)
    expect_identical(basename(txtab_write(d, path)), f)
    doc <- txtab_read(path)
    expect_named(doc$tables, "numbers")
    expect_identical(as.vector(txtab_data(doc)$x), 1:3)
  }
  csv <- file.path(dir, "t.csv")
  writeLines(c("id,amount", "1,500.00"), csv)
  to <- file.path(dir, "t.txtab")
  txtab_describe(csv, to)
  expect_identical(as.vector(txtab_data(txtab_read(to))$amount), 500)
  expect_error(txtab_describe(csv, to), "already")
  expect_match(txtab_peek(to), "reference")
})

test_that("integer64 and hms", {
  skip_if_not_installed("bit64")
  expect_match(txtab_text(data.frame(x = bit64::as.integer64("9223372036854775807"))), "type=long\nx\n9223372036854775807")
  x <- structure(36000.5, class = c("hms", "difftime"), units = "secs")
  expect_match(txtab_text(data.frame(x = x)), "type=time\nx\n10:00:00.5")
})
