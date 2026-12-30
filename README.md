# txtab-r

R package for **Text Tables** (`.txtab`), CSV that describes itself. It reads all of [Text Tables 1](https://github.com/boligolov/txtab) with its extensions into data frames with the right types, checks files, writes data frames with a description, changes existing files, and makes SQL tables from them. It has no database drivers and never runs SQL.

It is a binding to the library [txtab-rust](https://github.com/boligolov/txtab-rust), so it reads every file as the library does.

## Install

```r
# install.packages("remotes")
remotes::install_github("boligolov/txtab-r")
```

The package is compiled on your computer: it needs [Rust](https://www.rust-lang.org/tools/install) 1.89 or newer, and on Windows also [Rtools](https://cran.r-project.org/bin/windows/Rtools/) and the target `rustup target add x86_64-pc-windows-gnu`. It is not on CRAN yet, and was tested on Linux only so far.

## Read and check

```r
library(txtab)

doc <- txtab_read("orders.txtab")       # or .txtab.zip; the error is that of the disk
doc$verified                            # does nothing in the file break its own description?
doc$diagnostics                         # what is wrong: line, code, severity, message
doc$notes                               # notes on tables, rows and cells
orders <- txtab_data(doc, "orders")     # a data frame
attr(orders$amount, "label")            # the description of the column
attr(orders$amount, "txtab")$unit       # "USD"
```

| Type in the file | In R |
| --- | --- |
| `byte`, `short`, `int` | integer |
| `long`, `decimal`, `float`, `double` | double |
| `boolean` | logical |
| `date` | Date |
| `datetime`, `datetimetz` | POSIXct in UTC |
| `time` | hms |
| `string` with `enum` | factor |
| the others | character |

**Nothing is lost silently.** When R cannot hold all the values of a column exactly, such as whole numbers above 2^53 or decimals of more than 15 digits, the column stays text, with a warning. A null is `NA`; the text `NA` is a text. `convert = FALSE` gives every value as it is written, and `labelled = TRUE` makes columns for the packages haven and labelled.

## Write

```r
orders <- data.frame(id = 1:2, amount = c(500, NA), placed = as.Date("2026-11-01"))
orders <- txtab_describe_as(orders,
  primary_key = "id",
  description = "Orders of the shop",
  columns = list(amount = list(type = "decimal(12,2)", unit = "USD", description = "VAT included"))
)
txtab_write(list(orders = orders), "orders.txtab", meta = c(source = "crm export"))
```

```
# texttables=1
# meta-source crm export
# table name=orders rows=2 primary-key=id description="Orders of the shop"
# column name=id type=int
# column name=amount type=decimal(12,2) unit=USD description="VAT included"
# column name=placed type=date
id;amount;placed
1;500;2026-11-01
2;;2026-11-01
```

Types come from the classes of the columns. Data that was read keeps its description when it is written again.

## Change

```r
txtab_edit("orders.txtab") |>
  txtab_edit_set("orders", 1, "amount", "7.50") |>
  txtab_edit_add("orders", id = 3) |>
  txtab_edit_rows("orders", -2) |>
  txtab_edit_column("orders", "amount", unit = "EUR") |>
  txtab_edit_save()
```

Comments, notes and the way other values are written stay; `rows=`, totals and the addresses of notes follow the data.

## SQL, documentation, CSV

```r
txtab_sql(doc, "postgres")                      # create table, keys, indexes, comments; data = TRUE adds the data
txtab_sql(doc, "postgres", schemas = TRUE)      # each table in the schema that the file names
txtab_dialects()
txtab_markdown(doc, "Orders")                   # documentation
txtab_describe("export.csv", "export.txtab")    # describes a CSV and leaves it as it is
```

SQL that is written in a file comes from whoever wrote the file: look at it before you run it.

## Develop

`R/extendr-wrappers.R` is made by `Rscript tools/wrappers.R` from `src/rust/src/lib.rs`. With `NOT_CRAN=1` a build keeps what it compiled. The tests need the [specification](https://github.com/boligolov/txtab) next to this repository, or its place in `TXTAB_SPEC`; without it the shared fixtures are skipped.

To take a newer txtab-rust: `cargo update -p txtab --manifest-path src/rust/Cargo.toml`.
