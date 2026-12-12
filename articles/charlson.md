# Charlson comorbidity index: Swedish adaptation

``` r
library(data.table)
library(swereg)
```

swereg computes the Charlson comorbidity index on a skeleton with three
functions:

- [`charlson_codes()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes.md)
  returns the ICD-10 code lists of one version.
- [`charlson_codes_absent()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes_absent.md)
  finds the codes that your data does not hold.
- [`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
  writes the score on every skeleton row, from strictly prior diagnoses.

Each function takes a `version` argument. The one version is
`"ludvigsson_2021"`, the Swedish adaptation of Ludvigsson et al. (2021),
Table 1, ICD-10 column.

## The code lists

`charlson_codes("ludvigsson_2021")` returns 19 condition lists with 269
codes in total. Each code is a prefix, as in
[`add_diagnoses()`](https://papadopoulos-lab.github.io/swereg/reference/add_diagnoses.md):
`"I21"` matches I21 and every subcode.

``` r
codes <- charlson_codes("ludvigsson_2021")
knitr::kable(data.frame(
  condition = names(codes),
  n_codes = lengths(codes),
  codes = vapply(codes, paste, character(1), collapse = " "),
  row.names = NULL
))
```

| condition | n_codes | codes |
|:---|---:|:---|
| charlson_mi | 3 | I21 I22 I252 |
| charlson_heart_failure | 11 | I110 I130 I132 I255 I420 I426 I427 I428 I429 I43 I50 |
| charlson_peripheral_vascular | 9 | I70 I71 I731 I738 I739 I771 I790 I792 K55 |
| charlson_cerebrovascular | 8 | G45 I60 I61 I62 I63 I64 I67 I69 |
| charlson_copd | 2 | J43 J44 |
| charlson_pulmonary_other | 16 | J41 J42 J45 J46 J47 J60 J61 J62 J63 J64 J65 J66 J67 J68 J69 J70 |
| charlson_rheumatic | 22 | M05 M06 M070 M071 M072 M073 M08 M123 M13 M30 M313 M314 M315 M316 M32 M33 M34 M350 M351 M353 M45 M46 |
| charlson_dementia | 8 | F00 F01 F02 F03 F051 G30 G311 G319 |
| charlson_hemiplegia | 9 | G114 G80 G81 G82 G830 G831 G832 G833 G838 |
| charlson_diabetes | 10 | E100 E101 E110 E111 E120 E121 E130 E131 E140 E141 |
| charlson_diabetes_complicated | 29 | E102 E103 E104 E105 E107 E112 E113 E114 E115 E116 E117 E122 E123 E124 E125 E126 E127 E132 E133 E134 E135 E136 E137 E142 E143 E144 E145 E146 E147 |
| charlson_kidney | 25 | N032 N033 N034 N035 N036 N037 N052 N053 N054 N055 N056 N057 N11 N18 N19 N250 I120 I131 Q611 Q612 Q613 Q614 Z49 Z940 Z992 |
| charlson_liver_mild | 9 | B15 B16 B17 B18 B19 K703 K73 K746 K754 |
| charlson_liver_severe | 4 | I850 I859 I982 I983 |
| charlson_r18 | 1 | R18 |
| charlson_ulcer | 4 | K25 K26 K27 K28 |
| charlson_malignancy | 84 | C00 C01 C02 C03 C04 C05 C06 C07 C08 C09 C10 C11 C12 C13 C14 C15 C16 C17 C18 C19 C20 C21 C22 C23 C24 C25 C26 C30 C31 C32 C33 C34 C37 C38 C39 C40 C41 C43 C45 C46 C47 C48 C49 C50 C51 C52 C53 C54 C55 C56 C57 C58 C60 C61 C62 C63 C64 C65 C66 C67 C68 C69 C70 C71 C72 C73 C74 C75 C76 C81 C82 C83 C84 C85 C86 C88 C90 C91 C92 C93 C94 C95 C96 C97 |
| charlson_metastatic | 4 | C77 C78 C79 C80 |
| charlson_hiv | 11 | B20 B21 B22 B23 B24 F024 O987 R75 Z114 Z219 Z711 |

Two Table 1 rows need a note:

- Table 1 holds chronic obstructive pulmonary disease and other chronic
  pulmonary disease as two rows. They are two lists, `charlson_copd` and
  `charlson_pulmonary_other`, and
  [`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
  scores them as one condition.
- The row “Moderate or severe liver disease” holds R18 (ascites). R18
  counts only together with a mild liver disease code (Ludvigsson et
  al. 2021, p. 39), so R18 is its own list, `charlson_r18`.

## Weights and hierarchy

[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
uses the weights of the original Charlson index, as Ludvigsson et
al. (2021, p. 22) state them. It adds no age points.

| Condition list | Table 1 row | Weight |
|:---|:---|---:|
| `charlson_mi` | Myocardial infarction | 1 |
| `charlson_heart_failure` | Congestive heart failure | 1 |
| `charlson_peripheral_vascular` | Peripheral vascular disease | 1 |
| `charlson_cerebrovascular` | Cerebrovascular disease | 1 |
| `charlson_copd`, `charlson_pulmonary_other` | COPD; other chronic pulmonary disease | 1 for either or both |
| `charlson_rheumatic` | Rheumatic disease | 1 |
| `charlson_dementia` | Dementia | 1 |
| `charlson_hemiplegia` | Hemiplegia, tetraplegia | 2 |
| `charlson_diabetes` | Diabetes | 1 |
| `charlson_diabetes_complicated` | Diabetes with end organ damage | 2 |
| `charlson_kidney` | Moderate or severe kidney disease | 2 |
| `charlson_liver_mild` | Mild liver disease | 1 |
| `charlson_liver_severe` | Moderate or severe liver disease, without R18 | 3 |
| `charlson_r18` | Moderate or severe liver disease, R18 | 0 alone, see below |
| `charlson_ulcer` | (Peptic) ulcer disease | 1 |
| `charlson_malignancy` | Any malignancy, including leukemia and lymphoma | 2 |
| `charlson_metastatic` | Metastatic cancer | 6 |
| `charlson_hiv` | HIV/AIDS | 6 |

[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
applies the standard hierarchy, so a person never gets the points of
both levels of one disease:

- R18 with a mild liver disease code counts as moderate or severe liver
  disease.
- Moderate or severe liver disease replaces mild liver disease.
- Diabetes with end-organ damage replaces diabetes.
- Metastatic cancer replaces any malignancy.

A person with E101 (diabetes) and E112 (diabetes with end-organ damage)
therefore scores 2, not 3. A person with C50 and C78 scores 6, not 8.

## Strictly prior history

The score on a row uses only the diagnoses of earlier rows of the same
person. A diagnosis in the current week counts from the next week on.
Annual rows come before weekly rows, as
[`create_skeleton()`](https://papadopoulos-lab.github.io/swereg/reference/create_skeleton.md)
orders them.
[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
stops when a condition column is missing or an input column holds `NA`.
It also stops when the rows of a person are not unique and
chronological.

## Codes your data does not hold

Your data can lack some Charlson codes, for example a code that a
register did not use in your study period.
[`charlson_codes_absent()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes_absent.md)
takes the observed diagnosis codes and returns the Charlson codes that
no observed code starts with. The fake diagnoses of swereg hold few
distinct codes, so most Charlson codes are absent.

``` r
diagnoses <- copy(fake_diagnoses)
make_lowercase_names(diagnoses, date_columns = "indatum")
diagnosis_columns <- c("hdia", grep("^dia[0-9]+$", names(diagnoses), value = TRUE))
observed <- unique(unlist(diagnoses[, ..diagnosis_columns]))
absent <- charlson_codes_absent(observed, "ludvigsson_2021")
length(absent)
#> [1] 251
head(absent)
#> [1] "I252" "I110" "I130" "I132" "I255" "I420"
```

The function does not drop a code itself. A code can be absent because
the condition is rare in your population, and then you keep it. Drop a
code only when your data cannot hold it, for example because a register
did not use it in your study period. Pass those codes to `drop`:

``` r
codes <- charlson_codes("ludvigsson_2021", drop = c("O987", "Z711"))
codes$charlson_hiv
#> [1] "B20"  "B21"  "B22"  "B23"  "B24"  "F024" "R75"  "Z114" "Z219"
```

`drop` stops on a code that is not a list code, such as the subcode I219
of the list code I21. It also stops when it removes every code of a
condition:

``` r
charlson_codes("ludvigsson_2021", drop = "I219")
#> Error:
#> ! drop names codes that are not in the ludvigsson_2021 lists: I219. Write each code as charlson_codes("ludvigsson_2021") writes it.
charlson_codes("ludvigsson_2021", drop = "R18")
#> Error:
#> ! drop removes every code of charlson_r18. Each condition needs at least one code.
```

## A worked example on the fake data

Build one condition column per list with
[`add_diagnoses()`](https://papadopoulos-lab.github.io/swereg/reference/add_diagnoses.md),
named with the prefix `os_`. Then
[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
reads those columns. The skeleton below holds 200 persons from
`fake_person_ids`, with annual rows to 2014 and weekly rows from 2015-01
to 2016-52.

``` r
skeleton <- create_skeleton(fake_person_ids[1:200], 2015, "2016-52")
codes <- charlson_codes("ludvigsson_2021")
names(codes) <- paste0("os_", names(codes))
skeleton <- add_diagnoses(skeleton, diagnoses, "lopnr", "both", codes)
skeleton <- add_charlson(skeleton, "ludvigsson_2021")
```

The table counts the 200 persons by their score in the last week,
2016-52:

``` r
skeleton[isoyearweek == "2016-52", .N, keyby = charlson]
#> Key: <charlson>
#>    charlson     N
#>       <int> <int>
#> 1:        0    32
#> 2:        1    36
#> 3:        2    65
#> 4:        3    51
#> 5:        4    16
```

In a `RegistryStudy`, register `charlson_codes("ludvigsson_2021")` with
the other ICD-10 code lists on outpatient and inpatient diagnoses. That
registration writes the `os_` columns that the default `prefix = "os_"`
of
[`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
reads.

## Reference

Ludvigsson JF, Appelros P, Askling J, et al. Adaptation of the Charlson
Comorbidity Index for register-based research in Sweden. Clinical
Epidemiology. 2021;13:21-41. <https://doi.org/10.2147/CLEP.S282475>
