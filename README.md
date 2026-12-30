# Same-race teachers and high school STEM grades

Structural equation models in R (lavaan) asking whether having a math or science
teacher of the same race or ethnicity is linked to the grades of Asian, Black and
Hispanic high school students, and whether that runs through teacher or student
factors. Based on Study 1 of my dissertation, updated and rebuilt to run from public data.

**[Two-minute summary](https://yjeffrey77.github.io/teacher-match-sem/summary.html)** |
**[Full article](https://yjeffrey77.github.io/teacher-match-sem/)**

**Main finding:** no sign of a benefit. With survey weights and controls, students with
a same-race teacher had slightly lower GPAs, by 0.18 points in math (SE 0.09) and 0.22
in science (SE 0.09). Unweighted gaps were smaller (0.13 and 0.06). Neither teacher nor
student factors explained the difference. These are associations, not causal effects.

**Skills shown:** latent variable models, mediation, measurement invariance,
complex survey weights with replicate standard errors, reproducible reporting.

## Run it

You need R 4.1 or later and [Quarto](https://quarto.org). From this folder:

```r
install.packages(c("EdSurvey", "lavaan", "dplyr", "tidyr", "ggplot2", "knitr",
                   "rmarkdown"))
source("01_prepare_data.R")   # reads HSLS:09 with EdSurvey
source("02_measurement.R")    # CFA and invariance, under a minute
source("03_sem.R")            # main models; the slow step, roughly 10 minutes or more
source("04_moderation.R")     # differences by student group, about a minute
source("05_regression.R")     # regressions with added controls, under a minute
```

`01_prepare_data.R` looks for the EdSurvey files in `C:/HSLS/2009` and downloads
them if they are missing. To keep them elsewhere, change `hsls_dir` in that script.

Then in a terminal: `quarto render index.qmd` and `quarto render summary.qmd`

## What's here

| File | What it does |
|---|---|
| `01_prepare_data.R` | Reads HSLS:09 with EdSurvey and builds the analytic sample |
| `02_measurement.R` | Confirmatory factor analysis and invariance tests |
| `03_sem.R` | Mediation models, unweighted and weighted |
| `04_moderation.R` | Tests whether paths differ by student group |
| `05_regression.R` | Regressions that add controls step by step, and by student group |
| `R/models.R` | Model definitions and fitting helpers |
| `R/diagrams.R` | Draws the measurement and structural model diagrams |
| `R/report_helpers.R` | Labels, number formats, and charts for the write-ups |
| `index.qmd` | Full article |
| `summary.qmd` | Executive summary |
| `references.bib`, `apa.csl` | References and citation style |

## Data

Public-use High School Longitudinal Study of 2009, National Center for Education
Statistics. The data is not stored here; see [data/README.md](data/README.md).
