# Same-race teachers and high school STEM grades

Structural equation models in R (lavaan) asking whether having a math or science
teacher of the same race or ethnicity is linked to the grades of Asian, Black and
Hispanic high school students, and whether that runs through teacher or student
factors. Based on Study 2 of my dissertation, rebuilt to run from public data.

**Skills shown:** latent variable models, mediation, measurement invariance,
complex survey weights with replicate standard errors, reproducible reporting.

## Run it

You need R 4.2 or later and [Quarto](https://quarto.org). From this folder:

```r
install.packages(c("EdSurvey", "lavaan", "dplyr", "tidyr", "ggplot2", "knitr",
                   "rmarkdown"))
source("01_prepare_data.R")   # reads HSLS:09 with EdSurvey
source("02_measurement.R")    # CFA and invariance, under a minute
source("03_sem.R")            # main models; the slow step, roughly 10 minutes or more
source("04_moderation.R")     # differences by student group, about a minute
```

`01_prepare_data.R` looks for the EdSurvey files in `C:/HSLS/2009` and downloads
them if they are missing. To keep them elsewhere, change `hsls_dir` in that script.

Then in a terminal: `quarto render report.qmd`

## What's here

| File | What it does |
|---|---|
| `01_prepare_data.R` | Reads HSLS:09 with EdSurvey and builds the analytic sample |
| `02_measurement.R` | Confirmatory factor analysis and invariance tests |
| `03_sem.R` | Mediation models, unweighted and weighted |
| `04_moderation.R` | Tests whether paths differ by student group |
| `R/models.R` | Model definitions and fitting helpers |
| `report.qmd` | Write-up with tables and figures |

## Data

Public-use High School Longitudinal Study of 2009, National Center for Education
Statistics. The data is not stored here; see [data/README.md](data/README.md).

## Differences from the dissertation

The original models reused coefficient labels across equations, which made lavaan
force covariate effects to be equal, and let the errors of every indicator of some
factors correlate. Both are fixed, and `R/models.R` now stops if a label is reused.
Student age is also recalculated, and survey weights are added. Mediator
estimates therefore differ from the dissertation.
