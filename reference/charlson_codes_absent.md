# Charlson codes that no observed diagnosis matches

`charlson_codes_absent()` returns the codes of a Charlson version that
no observed diagnosis code starts with. Use it to find the codes that
your data does not hold, then decide which of them to pass to `drop`.

## Usage

``` r
charlson_codes_absent(codes, version, drop = NULL)
```

## Arguments

- codes:

  A character vector of observed ICD-10 diagnosis codes, for example
  every code in the diagnosis columns of your data. `NA` values are
  ignored.

- version:

  The Charlson version. The one version is `"ludvigsson_2021"`.

- drop:

  `NULL`, or a character vector of codes to remove from the lists. Each
  code MUST be a code of the version, written as the lists write it. The
  function stops on a code that is not in the lists. It also stops when
  `drop` removes every code of a condition.

## Value

A character vector of the version's codes that no element of `codes`
starts with, in the order of
[`charlson_codes()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes.md).
When `drop` is given, the dropped codes are not in the result.

## Details

The function does not drop a code itself. A code can be absent because
the condition is rare in your population, and then you keep it.

## See also

[`vignette("charlson")`](https://papadopoulos-lab.github.io/swereg/articles/charlson.md).

Other charlson:
[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md),
[`charlson_codes()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes.md)

## Examples

``` r
observed <- c("I219", "E110", "C509")
absent <- charlson_codes_absent(observed, "ludvigsson_2021")
length(absent)
#> [1] 266
"I21" %in% absent
#> [1] FALSE
```
