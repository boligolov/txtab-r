orders <- c(
  "# texttables=1", "# table name=orders primary-key=id", "# meta-grain one row per order",
  "# column name=id type=int", "# column name=amount type=decimal(12,2) unit=USD description=\"VAT included\"",
  "# column name=status type=string enum=new|paid", "# column name=code type=int", "# value col=code 1 Cash", "# value col=code 2 Card",
  "id;amount;status;code", "1;500.00;new;1", "# note Paid twice", "2;;paid;2"
)

one_column <- function(attrs, ...) txtab_data(txtab_parse(c("# texttables=1", paste0("# column name=x ", attrs), "x;n", paste0(c(...), ";1"))))$x

test_that("types become classes", {
  expect_identical(as.vector(one_column("type=int", 1, "", 3)), c(1L, NA, 3L))
  expect_identical(as.vector(one_column("type=long", "9007199254740992")), 2^53)
  expect_equal(as.vector(one_column("type=double", "NaN", "Infinity", "-Infinity", "1e3")), c(NaN, Inf, -Inf, 1000))
  expect_identical(as.vector(one_column("type=boolean true=Y false=N", "Y", "N", "")), c(TRUE, FALSE, NA))
  expect_equal(one_column("type=date", "2024-02-29", "0001-01-01"), as.Date(c("2024-02-29", "0001-01-01")), ignore_attr = TRUE)
  expect_equal(one_column("type=datetimetz", "2026-11-01T10:00:00+02:00"), as.POSIXct("2026-11-01 08:00:00", tz = "UTC"), ignore_attr = c("txtab", "label"))
  expect_equal(one_column("type=datetime", "1969-12-31T23:59:59.5"), as.POSIXct(-0.5, tz = "UTC"), ignore_attr = c("txtab", "label"))
  expect_equal(as.double(one_column("type=time", "10:00:01.25"), units = "secs"), 36001.25)
  expect_identical(levels(one_column("type=string enum=b|a null=-", "a", "-")), c("b", "a"))
  expect_equal(one_column("type=string parse-as=int separator=, null=-", "1,2", "-"), list(1:2, NULL), ignore_attr = TRUE)
  expect_identical(as.vector(one_column("type=string parse-as=date format=dd.MM.yyyy", "01.11.2026") == as.Date("2026-11-01")), TRUE)
})

test_that("what does not fit stays text, with a warning", {
  expect_warning(x <- one_column("type=long", "9007199254740993"), "stays text")
  expect_identical(as.vector(x), "9007199254740993")
  expect_warning(x <- one_column("type=decimal", "0.12345678901234567"), "stays text")
  expect_warning(x <- one_column("type=int", "-2147483648"), "stays text")
  expect_warning(x <- one_column("type=date", "2026-02-30"), "stays text")
  expect_warning(x <- one_column("type=string enum=a", "b"), "enum")
  expect_identical(as.vector(x), "b")
})

test_that("NA is null, and the text NA is a text", {
  expect_identical(as.vector(one_column("type=string null=-", "NA", "-", "")), c("NA", NA, ""))
  d <- data.frame(x = c("NA", NA, "", "\u044f"))
  expect_identical(as.vector(txtab_data(txtab_parse(txtab_text(d)))$x), d$x)
})

test_that("descriptions become attributes", {
  doc <- txtab_parse(orders)
  d <- txtab_data(doc, "orders")
  expect_identical(attr(d$amount, "label"), "VAT included")
  expect_identical(attr(d$code, "labels"), c(Cash = 1L, Card = 2L))
  expect_s3_class(txtab_data(doc, labelled = TRUE)$code, "haven_labelled")
  expect_identical(doc$notes$row, 1L)
  expect_identical(doc$tables$orders$meta[["grain"]], "one row per order")
  expect_identical(names(txtab_tables(doc)), "orders")
  expect_error(txtab_data(doc, "x"), "there are: orders")
  expect_match(txtab_markdown(doc), "VAT included")
})

test_that("a table that was read is written as it was described", {
  text <- txtab_text(txtab_tables(txtab_parse(orders)))
  expect_identical(strsplit(text, "\n")[[1]], c(
    "# texttables=1", "# table name=orders rows=2 primary-key=id", orders[4:7], "# meta-grain one row per order", orders[8:9],
    "id;amount;status;code", "1;500;new;1", "2;;paid;2"
  ))
  expect_identical(txtab_text(txtab_tables(txtab_parse(orders), labelled = TRUE)), text)
})

test_that("a document does not outlive its session", {
  doc <- unserialize(serialize(txtab_parse(orders), NULL))
  expect_error(txtab_data(doc), "another session")
})

test_that("a bad file is no error, a missing one is", {
  doc <- txtab_parse("a,b\n1,2")
  expect_false(doc$recognized)
  expect_output(print(doc), "not a Text Tables file")
  expect_error(txtab_data(doc))
  expect_error(txtab_read(tempfile()), "No such file|cannot find|os error 2")
  expect_error(txtab_parse(orders, extensions = "x"), "no such extension")
})
