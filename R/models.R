################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < models.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/23/26 >
##
################################################################################

#Goal: This file contains the model definitions and fitting functions shared by
#the analysis scripts.

################################################################################

## ---------------------------
## libraries
## ---------------------------

library(lavaan)
library(dplyr)

## -----------------------------------------------------------------------------
## Part 1 - Define Groups and Covariates
## -----------------------------------------------------------------------------

GROUPS <- c("Asian", "Black", "Hispanic")

#Match rates and grades both differ by student race/ethnicity, so the models that
#pool students adjust for it (Asian students are the reference group).
race_covariates <- c("black", "hispanic")

student_covariates <- c("female", "non_english", "dual_language", "age",
                        "suburb", "town", "rural", "ses")
teacher_covariates <- c("tch_female", "tch_degree", "tch_certified", "tch_years")

## -----------------------------------------------------------------------------
## Part 2 - Define Measurement Models
## -----------------------------------------------------------------------------

#One entry per model: what is measured, and how the match reaches GPA.
measurement <- list(
  teacher_math = "teacher =~ math_expect + math_efficacy + math_respons",
  teacher_science = "teacher =~ sci_expect + sci_efficacy + sci_respons",
  #Utility and interest share wording about the course, so their errors correlate.
  student_math = "
    perceptions =~ math_identity + math_utility + math_selfeff + math_interest
    engagement  =~ belonging + school_engage + math_homework
    perceptions ~~ engagement
    math_utility ~~ math_interest",
  student_science = "
    perceptions =~ sci_identity + sci_utility + sci_selfeff + sci_interest
    engagement  =~ belonging + school_engage + sci_homework
    perceptions ~~ engagement
    sci_utility ~~ sci_interest"
)

#list the subject and survey weight used by each model
model_info <- tibble(
  model = names(measurement),
  subject = c("math", "sci", "math", "sci"),
  #Base year to 2013 longitudinal weights that also require a teacher response
  weight = c("W3W1MATHTCH", "W3W1SCITCH", "W3W1MATHTCH", "W3W1SCITCH")
)

## -----------------------------------------------------------------------------
## Part 3 - Build and Fit Models
## -----------------------------------------------------------------------------

#name the mediators in each model
mediators_of <- function(model) {
  if (startsWith(model, "teacher")) "teacher" else c("perceptions", "engagement")
}

#Full mediation model. Covariates are deliberately left unlabelled: in lavaan,
#reusing a label across equations constrains those coefficients to be equal.
#Set pooled = FALSE for models fit within each racial/ethnic group.
build_sem <- function(model, pooled = TRUE) {
  subject <- model_info$subject[model_info$model == model]
  gpa <- paste0(subject, "_gpa")
  match <- paste0(subject, "_match")
  covs <- paste(c(if (pooled) race_covariates, student_covariates,
                  paste0(subject, "_", teacher_covariates)),
                collapse = " + ")
  meds <- mediators_of(model)
  b <- paste0("b", seq_along(meds))
  a <- paste0("a", seq_along(meds))
  indirect <- paste0(a, "*", b)

  paste(c(
    measurement[[model]],
    sprintf("%s ~ direct*%s + %s + %s", gpa, match,
            paste0(b, "*", meds, collapse = " + "), covs),
    sprintf("%s ~ %s*%s + %s", meds, a, match, covs),
    sprintf("ind_%s := %s", meds, indirect),
    sprintf("total := direct + %s", paste(indirect, collapse = " + "))
  ), collapse = "\n")
}

#Stop if a label is used for more than one regression coefficient.
assert_no_shared_labels <- function(syntax) {
  pt <- lavaanify(syntax, auto = TRUE)
  labels <- pt$label[pt$op == "~" & pt$label != ""]
  if (anyDuplicated(labels)) {
    stop("Shared labels force equal coefficients: ",
         paste(unique(labels[duplicated(labels)]), collapse = ", "))
  }
  invisible(syntax)
}

#FIML handles missing indicators. Cases missing a covariate are dropped.
fit_sem <- function(model, data, weight = NULL, ...) {
  syntax <- assert_no_shared_labels(build_sem(model))
  if (!is.null(weight)) data <- data[data[[weight]] > 0, ]
  sem(syntax, data = data, missing = "fiml",
      estimator = if (is.null(weight)) "ML" else "MLR",
      sampling.weights = weight, ...)
}

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
