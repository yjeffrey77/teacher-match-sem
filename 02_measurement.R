################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < 02_measurement.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/23/26 >
##
################################################################################

#Goal: This file checks the measurement models before running the SEM models.
#1. Run a CFA for each measurement model.
#2. Test metric and scalar invariance across student racial/ethnic groups.

#Note: These models are unweighted because the teacher CFAs do not converge with
#the survey weights.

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

#load model definitions and fitting functions
source(file.path(function_dir, "models.R"))

#fit a CFA with FIML
fit_cfa <- function(model, ...) {
  cfa(measurement[[model]], data = analytic, missing = "fiml",
      estimator = "MLR", ...)
}

#pull the sample size and robust fit indices
fit_indices <- function(fit) {
  m <- fitMeasures(fit)
  tibble(n = lavInspect(fit, "ntotal"),
         cfi = m[["cfi.robust"]], rmsea = m[["rmsea.robust"]], srmr = m[["srmr"]])
}

## ---------------------------
## load & inspect data
## ---------------------------

#load analytic sample created in 01_prepare_data.R
analytic <- readRDS(file.path(data_file_dir, "analytic.rds"))

#check sample size by student race/ethnicity
analytic %>% count(race)

## -----------------------------------------------------------------------------
## Part 1 - Run CFA Models
## -----------------------------------------------------------------------------

#The teacher factor has three indicators, so its CFA is exactly identified and
#fits perfectly by construction. Read its loadings, not its fit.
cfas <- lapply(setNames(nm = model_info$model), fit_cfa)

#extract standardized loadings
loadings <- bind_rows(lapply(cfas, function(fit) {
  standardizedSolution(fit) %>%
    filter(op == "=~") %>%
    transmute(factor = lhs, indicator = rhs, loading = est.std, se)
}), .id = "model")

#extract standardized factor correlations and correlated errors
correlations <- bind_rows(lapply(cfas, function(fit) {
  standardizedSolution(fit) %>%
    filter(op == "~~", lhs != rhs) %>%
    transmute(lhs, rhs, correlation = est.std, se)
}), .id = "model")

#extract model fit
cfa_fit <- bind_rows(lapply(cfas, function(fit) {
  mutate(fit_indices(fit), df = fitMeasures(fit, "df")[[1]])
}), .id = "model")

## -----------------------------------------------------------------------------
## Part 2 - Test Measurement Invariance
## -----------------------------------------------------------------------------

#constraints added at each step
steps <- list(configural = "", metric = "loadings",
              scalar = c("loadings", "intercepts"))

#compare configural, metric, and scalar models
invariance <- bind_rows(lapply(setNames(nm = model_info$model), function(model) {
  fits <- lapply(steps, function(equal) {
    fit_cfa(model, group = "race", group.equal = equal)
  })
  test <- as.data.frame(lavTestLRT(fits$configural, fits$metric, fits$scalar))
  bind_rows(lapply(fits, fit_indices), .id = "step") %>%
    mutate(delta_cfi = cfi - lag(cfi),
           chisq_diff = test[["Chisq diff"]],
           df_diff = test[["Df diff"]],
           p = test[["Pr(>Chisq)"]])
}), .id = "model")

## -----------------------------------------------------------------------------
## Part 3 - Save Results
## -----------------------------------------------------------------------------

write.csv(loadings, file.path(results_dir, "cfa_loadings.csv"), row.names = FALSE)
write.csv(correlations, file.path(results_dir, "cfa_correlations.csv"), row.names = FALSE)
write.csv(cfa_fit, file.path(results_dir, "cfa_fit.csv"), row.names = FALSE)
write.csv(invariance, file.path(results_dir, "invariance.csv"), row.names = FALSE)

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
