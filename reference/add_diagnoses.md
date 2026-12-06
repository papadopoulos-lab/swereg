# Add diagnosis data to skeleton

Searches for specific ICD diagnosis codes in Swedish hospital registry
data and adds corresponding boolean variables to the skeleton. Can
search in main diagnoses only or both main and secondary diagnoses.

## Usage

``` r
add_diagnoses(
  skeleton,
  dataset,
  id_name,
  diag_type = "both",
  codes = list(icd10_F64_0 = c("F640"), icd10_F64_89 = c("F6489"), icd10_F64_089 =
    c("F640", "F648", "F649")),
  diags = NULL
)
```

## Arguments

- skeleton:

  A data.table containing the main skeleton structure created by
  [`create_skeleton`](https://papadopoulos-lab.github.io/swereg/reference/create_skeleton.md)

- dataset:

  A data.table containing hospital registry data with diagnosis codes.
  Must have columns for person ID, admission date (`indatum`), and at
  least one diagnosis code column. Expected diagnosis columns after
  [`make_lowercase_names()`](https://papadopoulos-lab.github.io/swereg/reference/make_lowercase_names.md):
  `hdia` (main), `dia1`/`dia2`/etc (secondary), `ekod1`/`ekod2`/etc
  (external causes), `icd7*`, `icd9*`

- id_name:

  Character string specifying the name of the ID variable in the dataset

- diag_type:

  Character string specifying which diagnosis types to search:

  - "both" (default) - Search in main (`hdia`), secondary (`dia*`),
    external cause (`ekod*`), and historical ICD version columns
    (`icd7*`, `icd9*`)

  - "main" - Search only in main diagnosis column (`hdia`)

- codes:

  Named list of ICD code patterns. Names become column names in the
  skeleton; values are character vectors of code prefixes. A name MUST
  NOT be a column the skeleton already has; the function stops if it is.

  Matching is **prefix-only** via
  [`startsWith()`](https://rdrr.io/r/base/startsWith.html). A pattern
  like `"F32"` matches `"F32"`, `"F320"`, `"F321"`, etc. This is not
  regex – characters such as `^`, `$` and `*` are taken literally and
  will not match anything. A bracket group such as `"I2[0-5]"` expands
  to its literal prefixes before the match.

  Prefixing a pattern with `"!"` turns it into a *row-level veto*: any
  source row whose code matches the (un-prefixed) pattern is masked out
  and does not contribute. The veto applies per source row across all
  scanned columns (`hdia` + `dia*` + `ekod*` + ...), and is reset
  between code names. Important: the veto operates on the raw source
  row, not on the (id, isoyearweek) bucket – if a person has both a
  vetoed code and a non-vetoed code in the same week, the non-vetoed
  code still triggers TRUE for that week.

  Examples:

  - `list(depression = c("F32", "F33"))` – any depression code.

  - `list(f64_minus_640 = c("F64", "!F640"))` – any F64\* code except
    literal F640.

- diags:

  Deprecated. Use `codes` instead.

## Value

The skeleton data.table is modified by reference with diagnosis
variables added. New boolean variables are created for each diagnosis
pattern, TRUE when diagnosis is present.

The function also returns the skeleton, invisibly. The return is the
object the caller passed, while that object has a free column slot for
every new column. Past that point data.table cannot grow the column list
in place, so the new columns land on the returned table alone. A caller
that passes an expression rather than a variable MUST use the return
value.

Any other name that pointed at the same table before the call is stale
afterwards. R cannot grow a list in place. A growth therefore leaves the
caller's binding on a NEW object, and every other name on the old one.
Take an alias after the call, never before it.

## Details

The function searches across different diagnosis code column types based
on the `diag_type` parameter:

- When `diag_type = "both"`: Searches in `hdia` (main diagnosis),
  `dia1, dia2, ...` (secondary diagnoses), `ekod1, ekod2, ...` (external
  cause codes), `icd7*` (ICD-7 codes), and `icd9*` (ICD-9 codes)

- When `diag_type = "main"`: Searches only in `hdia` (main diagnosis)

### Filtering by source (inpatient/outpatient/cancer)

The diagnosis dataset must contain a `source` column with valid values
("inpatient", "outpatient", or "cancer"). To track diagnoses separately
by source, filter the dataset before calling this function:

    # Inpatient diagnoses only
    inpatient_data <- diagnoses[source == "inpatient"]
    add_diagnoses(skeleton, inpatient_data, "lopnr", diags = list(
      "depression_inpatient" = c("F32", "F33")
    ))

    # Outpatient diagnoses only
    outpatient_data <- diagnoses[source == "outpatient"]
    add_diagnoses(skeleton, outpatient_data, "lopnr", diags = list(
      "depression_outpatient" = c("F32", "F33")
    ))

    # Combined (any source) - default behavior
    add_diagnoses(skeleton, diagnoses, "lopnr", diags = list(
      "depression_any" = c("F32", "F33")
    ))

## See also

[`create_skeleton`](https://papadopoulos-lab.github.io/swereg/reference/create_skeleton.md)
for creating the skeleton structure,
[`add_operations`](https://papadopoulos-lab.github.io/swereg/reference/add_operations.md)
for surgical procedures,
[`add_rx`](https://papadopoulos-lab.github.io/swereg/reference/add_rx.md)
for prescription data,
[`make_lowercase_names`](https://papadopoulos-lab.github.io/swereg/reference/make_lowercase_names.md)
for data preprocessing

Other data_integration:
[`add_annual()`](https://papadopoulos-lab.github.io/swereg/reference/add_annual.md),
[`add_cancer_without_morphology()`](https://papadopoulos-lab.github.io/swereg/reference/add_cancer_without_morphology.md),
[`add_cods()`](https://papadopoulos-lab.github.io/swereg/reference/add_cods.md),
[`add_onetime()`](https://papadopoulos-lab.github.io/swereg/reference/add_onetime.md),
[`add_operations()`](https://papadopoulos-lab.github.io/swereg/reference/add_operations.md),
[`add_quality_registry()`](https://papadopoulos-lab.github.io/swereg/reference/add_quality_registry.md),
[`add_rx()`](https://papadopoulos-lab.github.io/swereg/reference/add_rx.md)

## Examples

``` r
# Load fake data
data("fake_person_ids", package = "swereg")
data("fake_diagnoses", package = "swereg")
swereg::make_lowercase_names(fake_diagnoses, date_columns = "indatum")
#> Found additional date columns not in date_columns: utdatum. Consider adding them for automatic date parsing.

# Create skeleton
skeleton <- create_skeleton(fake_person_ids[1:10], 2020, "2020-53")

# Add diagnoses
diag_patterns <- list(
  "depression" = c("F32", "F33"),
  "anxiety" = c("F40", "F41")
)
add_diagnoses(skeleton, fake_diagnoses, "lopnr", "both", diag_patterns)
```
