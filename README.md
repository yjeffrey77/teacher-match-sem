# Same-Race Teachers and High School STEM Grades

**Whether having a math or science teacher of the same race or ethnicity is linked to the grades of Asian, Black, and Hispanic high school students, and why.** Uses structural equation models in R and nationally representative data from the High School Longitudinal Study of 2009 (HSLS:09), public-use file.

📄 **[Read the full article](https://yjeffrey77.github.io/teacher-match-sem/)** ([PDF](https://yjeffrey77.github.io/teacher-match-sem/same-race-teachers-stem-grades.pdf))

📝 **[Read the executive summary](https://yjeffrey77.github.io/teacher-match-sem/summary.html)** ([PDF](https://yjeffrey77.github.io/teacher-match-sem/same-race-teachers-stem-grades-summary.pdf))

## Questions

1. **Is there a link?** Is a same-race math or science teacher in 9th grade associated with high school GPA in that subject?
2. **Why?** Do teacher factors (such as expectations) or student factors (such as interest) account for it?
3. **For whom?** Does it differ for Asian, Black, and Hispanic students?

## Key findings

Results are for 3,639 students, with controls for student, teacher, and school characteristics.

- **Is there a link?** There was no sign of a benefit. In survey-weighted models, students with a same-race teacher had slightly lower GPAs, by 0.18 points in math (SE 0.09) and 0.22 in science (SE 0.09). Unweighted gaps were smaller (0.13 and 0.06), and the one in science was not statistically significant.
- **Why?** Neither teacher nor student factors explained the difference. Some of these factors, especially student engagement, were weakly measured.
- **For whom?** There was no clear evidence that the results differed by student group, but few students in each group had a match.

These are associations, not causal effects: students are not randomly assigned to teachers, and the public data do not identify schools.

## Methods at a glance

| | |
|---|---|
| **Data** | HSLS:09 public-use file: 9th-grade student and teacher surveys, and high school transcripts |
| **Measurement** | Confirmatory factor analysis of the teacher and student factors, with invariance tests across student groups |
| **Models** | Mediation models (`lavaan`), regressions with controls added step by step, and multigroup models with Wald tests of group differences |
| **Survey design** | Longitudinal weights with standard errors from 200 balanced repeated replication weights; unweighted results reported alongside |
| **Missing data** | Full-information maximum likelihood for the survey scales |

## Project structure

```
01_prepare_data.R       reads HSLS:09 with EdSurvey and builds the analytic sample
02_measurement.R        confirmatory factor analysis and invariance tests
03_sem.R                mediation models, unweighted and weighted
04_moderation.R         tests whether paths differ by student group
05_regression.R         regressions that add controls step by step, and by student group
R/
  models.R              model definitions and fitting helpers
  diagrams.R            draws the measurement and structural model diagrams
  report_helpers.R      labels, number formats, and charts for the write-ups
results/                saved estimates that the write-ups read
index.qmd               the full article
summary.qmd             the executive summary
render_report.sh        renders both as web pages and PDFs
styles.scss, fonts/     colors and font, matching yjeffrey77.github.io
references.bib, apa.csl references and citation style
```

## Reproduce

Requirements: R 4.1 or later, [Quarto](https://quarto.org), and Microsoft Edge or Google Chrome (for the PDFs). Open `teacher-match-sem.Rproj` in RStudio and run:

```r
install.packages(c("EdSurvey", "lavaan", "dplyr", "tidyr", "ggplot2", "knitr",
                   "rmarkdown"))
source("01_prepare_data.R")   # reads HSLS:09 with EdSurvey
source("02_measurement.R")    # CFA and invariance, under a minute
source("03_sem.R")            # main models; the slow step, roughly 10 minutes or more
source("04_moderation.R")     # differences by student group, about a minute
source("05_regression.R")     # regressions with added controls, under a minute
```

`01_prepare_data.R` looks for the EdSurvey files in `C:/HSLS/2009` and downloads them if they are missing. To keep them elsewhere, change `hsls_dir` in that script.

Then render the article and summary in Git Bash (or a Mac or Linux terminal):

```bash
bash render_report.sh            # both
bash render_report.sh index      # only the article
bash render_report.sh summary    # only the summary
```

Each one is built as a web page and then printed to PDF, so the two always match. Rendering in RStudio updates only the web page, not the PDF. If your computer has more than one version of R, tell Quarto which one has the packages first:

```bash
export QUARTO_R="C:/Program Files/R/R-4.1.1/bin"
export R_LIBS_USER="$USERPROFILE/Documents/R/win-library/4.1"
```

## Data

The data come from the National Center for Education Statistics and are not stored here. See [data/README.md](data/README.md).

## Background

This project updates and rebuilds Study 1 of my 2024 UCLA dissertation so that it runs from public data. The article's [appendix](https://yjeffrey77.github.io/teacher-match-sem/#appendix) lists what changed.

---

Jeffrey Yo, Ph.D. · [LinkedIn](https://www.linkedin.com/in/jeffrey-yo77) · [GitHub](https://github.com/yjeffrey77)
