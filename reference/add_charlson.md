# Add a Charlson comorbidity score to a skeleton

`add_charlson()` writes an integer Charlson comorbidity index on every
row of a skeleton. The score on a row uses only the diagnoses of earlier
rows of the same person.

## Usage

``` r
add_charlson(skeleton, version, prefix = "os_", name = "charlson")
```

## Arguments

- skeleton:

  A skeleton data.table with the columns `id`, `isoyear`, `isoyearweek`,
  `is_isoyear` and one logical column per condition.

- version:

  The Charlson version. The one version is `"ludvigsson_2021"`.

- prefix:

  The prefix of the condition columns. The default `"os_"` matches a
  [RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)
  registration on outpatient and inpatient diagnoses.

- name:

  The name of the score column.

## Value

The skeleton, invisibly, with the integer column `name`. The function
modifies the skeleton by reference. A caller that passes an expression
rather than a variable MUST use the return value.

## Details

The function reads one logical column per condition, named
`<prefix><condition>`, for every condition of
[`charlson_codes()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes.md).
Build these columns first, with
[`add_diagnoses()`](https://papadopoulos-lab.github.io/swereg/reference/add_diagnoses.md)
or with a
[RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)
registration of
[`charlson_codes()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes.md).
A condition counts on a row when its column is `TRUE` on an earlier row
of the same person. A diagnosis on the current row counts from the next
row on. Annual rows come before weekly rows, as
[`create_skeleton()`](https://papadopoulos-lab.github.io/swereg/reference/create_skeleton.md)
orders them.

For `"ludvigsson_2021"`, the weights are those of the original Charlson
index as Ludvigsson et al. 2021 state them (p. 22), with no age points:

- 1: myocardial infarction, congestive heart failure, peripheral
  vascular disease, cerebrovascular disease, dementia, chronic pulmonary
  disease, rheumatic disease, peptic ulcer disease, mild liver disease,
  diabetes.

- 2: hemiplegia, moderate or severe kidney disease, diabetes with
  end-organ damage, any malignancy.

- 3: moderate or severe liver disease.

- 6: metastatic cancer, HIV/AIDS.

The function applies the standard hierarchy:

- Chronic pulmonary disease gives 1 point when either `charlson_copd` or
  `charlson_pulmonary_other` is present.

- R18 (ascites) counts as moderate or severe liver disease only with a
  mild liver disease code (Ludvigsson et al. 2021, p. 39). Alone, R18
  gives 0 points.

- Moderate or severe liver disease replaces mild liver disease.

- Diabetes with end-organ damage replaces diabetes.

- Metastatic cancer replaces any malignancy.

The function stops when a condition column is missing or an input column
holds `NA`. It also stops when the rows of a person are not unique and
chronological.

## References

Ludvigsson JF, Appelros P, Askling J, et al. Adaptation of the Charlson
Comorbidity Index for register-based research in Sweden. Clinical
Epidemiology. 2021;13:21-41.
[doi:10.2147/CLEP.S282475](https://doi.org/10.2147/CLEP.S282475)

## See also

[`vignette("charlson")`](https://papadopoulos-lab.github.io/swereg/articles/charlson.md)
for a worked example.

Other charlson:
[`charlson_codes()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes.md),
[`charlson_codes_absent()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes_absent.md)

## Examples

``` r
data("fake_person_ids", package = "swereg")
data("fake_diagnoses", package = "swereg")
diagnoses <- data.table::copy(fake_diagnoses)
make_lowercase_names(diagnoses, date_columns = "indatum")
#> Found additional date columns not in date_columns: utdatum. Consider adding them for automatic date parsing.
skeleton <- create_skeleton(fake_person_ids[1:10], 2015, "2016-52")
codes <- charlson_codes("ludvigsson_2021")
names(codes) <- paste0("os_", names(codes))
add_diagnoses(skeleton, diagnoses, "lopnr", "both", codes)
add_charlson(skeleton, "ludvigsson_2021")
table(skeleton$charlson)
#> 
#>    0    1    2    3    4 
#> 1689   75  296    9  131 
```
