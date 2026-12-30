source_file <- function() {
  path <- tempfile(fileext = ".txtab")
  writeLines(c("# texttables=1", "# a comment", "# table name=orders rows=2", "# column name=amount type=decimal", "id;amount", "1;5.00", "# note Paid twice", "2;7.00"), path)
  path
}

test_that("edits keep the rest", {
  path <- source_file()
  before <- readLines(path)
  txtab_edit(path) |> txtab_edit_save()
  expect_identical(readLines(path), before)
  e <- txtab_edit(path)
  expect_identical(txtab_edit_values(e, "orders", "amount"), c("5.00", "7.00"))
  expect_identical(txtab_edit_values(e, 1, 2), c("5.00", "7.00"))
  txtab_edit_rows(e, 1, order(txtab_edit_values(e, 1, "amount"), decreasing = TRUE))
  txtab_edit_set(e, "orders", 1, "amount", 7.5)
  txtab_edit_add(e, "orders", id = 3L, amount = NA, at = 1)
  txtab_edit_column(e, "orders", "amount", unit = "EUR")
  txtab_edit_table(e, "orders", description = "All of them")
  txtab_edit_save(e)
  expect_identical(readLines(path), c("# texttables=1", "# a comment", "# table name=orders rows=3 description=\"All of them\"",
    "# column name=amount type=decimal unit=EUR", "id;amount", "3;", "2;7.5", "1;5.00", "# note Paid twice"))
  expect_output(print(e), "orders: 3 rows")
})

test_that("mistakes are errors", {
  e <- txtab_edit(source_file())
  expect_error(txtab_edit_set(e, 1, 3, "amount", 1), "no record 3")
  expect_error(txtab_edit_set(e, 1, 1:2, "amount", 1:3), "3 values")
  expect_error(txtab_edit_set(e, 1, 1, "x", 1), "no column x")
  expect_error(txtab_edit_rows(e, 1, c(1, 1)), "twice")
  expect_error(txtab_edit_add(e, 1, id = 1, at = 9), "no place")
  expect_error(txtab_edit_column(e, 1, "amount"), "name the attributes")
  expect_error(txtab_edit(tempfile()))
})
