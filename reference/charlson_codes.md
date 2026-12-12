# Charlson comorbidity code lists

`charlson_codes()` returns the ICD-10 code lists of one Charlson
comorbidity index version, one list per condition. `drop` removes codes
that your data does not hold.

## Usage

``` r
charlson_codes(version, drop = NULL)
```

## Arguments

- version:

  The Charlson version. The one version is `"ludvigsson_2021"`.

- drop:

  `NULL`, or a character vector of codes to remove from the lists. Each
  code MUST be a code of the version, written as the lists write it. The
  function stops on a code that is not in the lists. It also stops when
  `drop` removes every code of a condition.

## Value

A named list of character vectors. The names start with `charlson_`.

## Details

The one version is `"ludvigsson_2021"`: Ludvigsson et al. 2021, Table 1,
ICD-10 column. It has 19 condition lists with 269 codes in total. Table
1 holds chronic obstructive pulmonary disease and other chronic
pulmonary disease as two rows, so they are two lists, `charlson_copd`
and `charlson_pulmonary_other`.
[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
scores them as one condition. Table 1 puts R18 (ascites) in the row
"Moderate or severe liver disease", but R18 counts only together with a
mild liver disease code. So R18 is its own list, `charlson_r18`.

Each code is a prefix, as in
[`add_diagnoses()`](https://papadopoulos-lab.github.io/swereg/reference/add_diagnoses.md):
`"I21"` matches I21 and every subcode. Use the list as the `codes`
argument of
[`add_diagnoses()`](https://papadopoulos-lab.github.io/swereg/reference/add_diagnoses.md),
or register it with a
[RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md).

## References

Ludvigsson JF, Appelros P, Askling J, et al. Adaptation of the Charlson
Comorbidity Index for register-based research in Sweden. Clinical
Epidemiology. 2021;13:21-41.
[doi:10.2147/CLEP.S282475](https://doi.org/10.2147/CLEP.S282475)

## See also

[`vignette("charlson")`](https://papadopoulos-lab.github.io/swereg/articles/charlson.md)
for the lists, the weights and a worked example.

Other charlson:
[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md),
[`charlson_codes_absent()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes_absent.md)

## Examples

``` r
codes <- charlson_codes("ludvigsson_2021")
lengths(codes)
#>                   charlson_mi        charlson_heart_failure 
#>                             3                            11 
#>  charlson_peripheral_vascular      charlson_cerebrovascular 
#>                             9                             8 
#>                 charlson_copd      charlson_pulmonary_other 
#>                             2                            16 
#>            charlson_rheumatic             charlson_dementia 
#>                            22                             8 
#>           charlson_hemiplegia             charlson_diabetes 
#>                             9                            10 
#> charlson_diabetes_complicated               charlson_kidney 
#>                            29                            25 
#>           charlson_liver_mild         charlson_liver_severe 
#>                             9                             4 
#>                  charlson_r18                charlson_ulcer 
#>                             1                             4 
#>           charlson_malignancy           charlson_metastatic 
#>                            84                             4 
#>                  charlson_hiv 
#>                            11 

# A data set without the code Z711
codes <- charlson_codes("ludvigsson_2021", drop = "Z711")
codes$charlson_hiv
#>  [1] "B20"  "B21"  "B22"  "B23"  "B24"  "F024" "O987" "R75"  "Z114" "Z219"
```
