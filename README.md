# Text Tables for R

**[txtab.dev](https://txtab.dev)** · [Guide](https://txtab.dev/guide/) · [Playground](https://txtab.dev/playground/) · [Specification](https://txtab.dev/spec/)

A CSV tells you the rows. It doesn't tell you whether `amount` is in dollars, why one value is empty, or which query made the file.

[Text Tables](https://txtab.dev) (`.txtab`) is a CSV with a few `#` lines that do. This package reads such files into data frames with the right types, checks them, writes and changes them, and makes database tables from them.

Here is a whole file, `orders.txtab`. The examples below use it:

```
# texttables=1
# meta-source shop database
# table name=orders primary-key=id
# column name=id type=long
# column name=placed type=date
# column name=amount type=decimal(12,2) unit=USD
# column name=customer type=string
# note col=amount Empty until the invoice is issued
id;placed;amount;customer
1;2026-10-30;500.00;Smith, Ann
2;2026-10-31;550.50;Lee, Bo
# note Paid twice, refund pending
3;2026-11-01;;Doe, Jo
```

## Install

```r
# install.packages("remotes")
remotes::install_github("boligolov/txtab-r")
```

The package is not on CRAN yet, so it is compiled on your computer. For that you need:

- [Rust](https://www.rust-lang.org/tools/install) 1.89 or later;
- on Windows also [Rtools](https://cran.r-project.org/bin/windows/Rtools/), and one command: `rustup target add x86_64-pc-windows-gnu`.

## Read a file

```r
library(txtab)

doc <- txtab_read("orders.txtab")       # .txtab.zip works too
orders <- txtab_data(doc, "orders")     # an ordinary data frame
str(orders$placed)                      # Date
sum(orders$amount, na.rm = TRUE)        # 1050.5
attr(orders$amount, "txtab")$unit       # "USD"
doc$notes                               # the notes, with what each is about
```

Columns get the R type that fits:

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

**Nothing is lost silently.** R can't hold every number exactly, for example whole numbers above 2^53 or decimals of more than 15 digits. Such a column stays text, and you get a warning. An empty value is `NA`, while the text `NA` stays a text.

With `convert = FALSE` you get every value as it is written. With `labelled = TRUE` you get columns for the packages haven and labelled.

## Check a file

Does the data agree with what the file says about itself?

```r
doc$verified                            # TRUE
doc$diagnostics                         # what is wrong: line, code, severity, message
```

## Describe a CSV you already have

```r
writeLines(c("id,price", "1,9.99", "2,12.50"), "export.csv")
txtab_describe("export.csv", "export.txtab")
```

This guesses the types and writes a small file next to the CSV. The CSV itself doesn't change. Look through the guesses, then add the units and notes that only you know.

## Write a data frame

```r
sales <- data.frame(id = 1:2, amount = c(500, NA), placed = as.Date("2026-11-01"))
sales <- txtab_describe_as(sales,
  primary_key = "id",
  description = "Sales of the shop",
  columns = list(amount = list(type = "decimal(12,2)", unit = "USD", description = "VAT included"))
)
txtab_write(list(sales = sales), "sales.txtab", meta = c(source = "crm export"))
```

The file looks like this:

```
# texttables=1
# meta-source crm export
# table name=sales rows=2 primary-key=id description="Sales of the shop"
# column name=id type=int
# column name=amount type=decimal(12,2) unit=USD description="VAT included"
# column name=placed type=date
id;amount;placed
1;500;2026-11-01
2;;2026-11-01
```

You only describe what R doesn't know: the other types come from the columns. Data that was read from a `.txtab` keeps its description when you write it again.

## Change a file

```r
txtab_edit("orders.txtab") |>
  txtab_edit_set("orders", 3, "amount", "75.00") |>
  txtab_edit_add("orders", id = 4, customer = "Roe, Sam") |>
  txtab_edit_column("orders", "amount", description = "With VAT") |>
  txtab_edit_save()
```

Comments, notes and the way other values are written stay as they were. A note moves together with its record. `txtab_edit_rows("orders", -2)` takes out the second record.

## Make a database table

```r
cat(txtab_sql(doc, "postgres"), sep = "\n")     # CREATE TABLE, keys, indexes, comments
txtab_sql(doc, "postgres", data = TRUE)         # the same with the data
txtab_dialects()                                # the databases you can name here
```

The package only gives you the statements and never runs them. `schemas = TRUE` puts each table in the schema that the file names.

A file can also carry its own SQL, and `txtab_sql_written(doc, "postgres")` shows it. Read it before you run it: a file may come from anyone.

`txtab_markdown(doc, "Orders")` makes a page of documentation.

## Learn more

- In R, `help(package = "txtab")` lists every function.
- [The guide](https://txtab.dev/guide/) explains the format, and the [playground](https://txtab.dev/playground/) lets you try it in the browser.
- [The `txtab` command](https://github.com/boligolov/txtab-rust/blob/master/cli/README.md) works with files and databases from the terminal.
- Something is unclear or broken? [Open an issue](https://github.com/boligolov/txtab-r/issues).
- Want to change the package? See [CONTRIBUTING.md](CONTRIBUTING.md).

The package is built on [txtab-rust](https://github.com/boligolov/txtab-rust), so both read files in the same way. The format and the package are drafts: details may still change before 1.0. License: MIT.
