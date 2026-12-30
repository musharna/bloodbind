# bloodbind

Call [Blood](https://github.com/anomalyco/blood) code from R. bloodbind compiles Blood functions,
converts the arguments and results, and turns a Blood runtime error into an R error.

Early version, tested with Blood 0.0.27 and 0.0.28, which is itself pre-alpha. Runs on Linux and macOS, not Windows.

## Install

Install [Blood](https://github.com/anomalyco/blood#readme), Clang 16 or later and a C compiler, then:

```r
# install.packages("remotes")
remotes::install_github("musharna/bloodbind")
```

## In a session

```r
library(bloodbind)
blood_source('
/// Running total.
/// @r out: size length(xs)
@export("running_total")
pub fn running_total(xs: [f64], mut out: [f64]) {
    let total: f64 = 0.0
    for i in 0..xs.len() {
        total += xs[i]
        out[i] = total
    }
}')
running_total(c(1, 2, 3))
#> [1] 1 3 6
```

## In a package

`use_blood()` adds a `src/blood` folder and an example function to an R package. After changing an
exported function or an `@r` line, run `blood_register()`. The finished package does not need
bloodbind, but installing it from source needs Blood.

- Exported names start with the package's name: `mypkg_mean`.
- Packages that use Rcpp or cpp11 are refused, because both register the compiled code themselves.
- `R CMD check` warns about `_exit` and `printf`, which are in Blood's runtime.

## Types

| Blood | R |
|---|---|
| `f64`, `f32` | numeric; `NA` arrives as a NaN |
| `i8` to `i32`, `u8`, `u16` | integer |
| `i64`, `u32`, `u64` | numeric; 2^53 or larger is an error |
| `bool` | logical |
| `[u8]` | a string (as UTF-8) or a raw vector |
| `[T]`, `mut [T]` | a vector; a `mut` one is copied, and the changed copy is returned (raw for `mut [u8]`) |
| returned struct of numbers and `bool` | named list |

`NA` is an error for integers, `bool` and strings. Pointers, callbacks and struct arguments are refused.

A comment `/// @r name: spec` above a function changes how one parameter is handled:

| Spec | Meaning |
|---|---|
| `size <R expression>` | `mut` slice that is only a result; its length, computed from the other arguments |
| `string`, `raw` | `mut [u8]` result of unknown length; the function returns the length it needs and may be called twice |
| `strings` | character vector, as `name: [u8]` followed by its offsets `[u64]` |
| `allow-na` | `i32` that accepts `NA`, as the smallest `i32` |

## Limits

- R cannot interrupt a Blood function while it runs.
- Very deep recursion overflows the stack, which can end the R session.
- After a runtime error, memory that Blood had allocated is not freed.

`inst/examples/align.blood` calls the protein aligner of [gyrase](https://github.com/zaydiscold/gyrase).

Written by Claude (Anthropic) under the direction of Jaret Arnold. MIT license.
