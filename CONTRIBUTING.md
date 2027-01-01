# Contributing

Bug reports and questions are as welcome as code: [open an issue](https://github.com/boligolov/txtab-r/issues). A small file that shows the problem helps most.

What the format means is decided in the [specification](https://github.com/boligolov/txtab). If you would like the format itself to change, open the issue there. How files are read and written is the work of [txtab-rust](https://github.com/boligolov/txtab-rust): this package is a binding to it.

## Get the code

The tests use the files of the specification, so keep the two repositories side by side:

```sh
git clone https://github.com/boligolov/txtab texttables
git clone https://github.com/boligolov/txtab-r
```

If the specification is somewhere else, put its path in `TXTAB_SPEC`. Without it the shared tests are skipped.

## Good to know

- `R/extendr-wrappers.R` is made by `Rscript tools/wrappers.R` from `src/rust/src/lib.rs`.
- With `NOT_CRAN=1` a build keeps what it compiled, so the next one is faster.
- To take a newer txtab-rust: `cargo update -p txtab --manifest-path src/rust/Cargo.toml`.
