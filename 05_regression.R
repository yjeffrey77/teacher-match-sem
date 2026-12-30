################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < 05_regression.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/30/26 >
##
################################################################################

#Goal: This file regresses math and science GPA on having a same-race teacher. It
#shows how the estimate changes as controls are added, whether it differs by
#student group, and whether teachers of color from another group matter.

################################################################################

## ---------------------------
## libraries
## ---------------------------

library(lavaan)
library(dplyr)

## ---------------------------
## directory paths
## ---------------------------

#see current directory (open teacher-match-sem.Rproj first, so that
#all paths start from the project folder)
getwd()

#create file directories
data_file_dir <- file.path(".", "data")
results_dir <- file.path(".", "results")
function_dir <- file.path(".", "R")

## ---------------------------
## helper functions
## ---------------------------

#load the covariate lists and survey weights
source(file.path(function_dir, "models.R"))

#Fit one regression and return the estimates for the terms of interest. Weighted
#standard errors come from the replicate weights.
fit_regression <- function(data, outcome, terms, covariates, weight = NULL) {
  data <- data[complete.cases(data[c(outcome, terms, covariates)]), ]
  formula <- reformulate(c(terms, covariates), outcome)

  if (is.null(weight)) {
    table <- summary(lm(formula, data))$coefficients
    est <- table[terms, "Estimate"]
    se <- table[terms, "Std. Error"]
    p <- table[terms, "Pr(>|t|)"]
  } else {
    data <- data[data[[weight]] > 0, ]
    x <- model.matrix(formula, data)
    y <- data[[outcome]]
    estimate <- function(w) lm.wfit(x, y, data[[w]])$coefficients[terms]
    replicates <- sprintf("%s%03d", weight, seq_len(n_replicates))
    reps <- matrix(sapply(replicates, estimate), nrow = length(terms))
    est <- estimate(weight)
    se <- sqrt(rowMeans((reps - est)^2))
    p <- 2 * pt(-abs(est / se), df = n_replicates - 1)
  }
  tibble(term = terms, n = nrow(data), est = unname(est), se = unname(se),
         p = unname(p))
}

## ---------------------------
## load & inspect data
## ---------------------------

#load analytic sample created in 01_prepare_data.R
analytic <- readRDS(file.path(data_file_dir, "analytic.rds"))

#check sample size by student race/ethnicity
analytic %>% count(race)

## -----------------------------------------------------------------------------
## Part 1 - Set Up
## -----------------------------------------------------------------------------

#number of replicate weights
n_replicates <- 200

#flag teachers of color who are from a different group than the student
analytic <- analytic %>%
  mutate(math_partial = as.numeric(math_match == 0 & math_tch_race != "White"),
         sci_partial = as.numeric(sci_match == 0 & sci_tch_race != "White"))

#survey weight for each subject
subject_weight <- c(math = "W3W1MATHTCH", sci = "W3W1SCITCH")

## -----------------------------------------------------------------------------
## Part 2 - Run Regressions
## -----------------------------------------------------------------------------

results <- list()

for (subject in names(subject_weight)) {
  outcome <- paste0(subject, "_gpa")
  match <- paste0(subject, "_match")
  partial <- paste0(subject, "_partial")
  controls <- c(student_covariates, paste0(subject, "_", teacher_covariates))

  for (version in c("unweighted", "weighted")) {
    weight <- if (version == "weighted") subject_weight[[subject]] else NULL
    run <- function(data, terms, covariates) {
      fit_regression(data, outcome, terms, covariates, weight)
    }

    #add controls one block at a time
    models <- list(
      none = run(analytic, match, NULL),
      race = run(analytic, match, race_covariates),
      other = run(analytic, match, controls),
      full = run(analytic, match, c(race_covariates, controls)),
      #compare same-race teachers and other teachers of color with White teachers
      partial = run(analytic, c(match, partial), c(race_covariates, controls)))

    #run the full model within each student group
    for (group in GROUPS) {
      models[[group]] <- run(analytic[analytic$race == group, ], match, controls)
    }

    results[[paste(subject, version)]] <- bind_rows(models, .id = "model") %>%
      mutate(term = sub("^(math|sci)_", "", term),
             subject = !!subject, version = !!version)
  }
}

## -----------------------------------------------------------------------------
## Part 3 - Save Results
## -----------------------------------------------------------------------------

bind_rows(results) %>%
  select(subject, version, model, term, n, est, se, p) %>%
  write.csv(file.path(results_dir, "regression.csv"), row.names = FALSE)

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
