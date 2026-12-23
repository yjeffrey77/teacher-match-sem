################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < 03_sem.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/23/26 >
##
################################################################################

#Goal: This file runs the four mediation SEM models, unweighted and weighted.

#Note: Weighted standard errors come from refitting each model with the 200 BRR
#replicate weights, because strata and PSUs are suppressed in the public file.
#This is the slow step (roughly 10 minutes or more). Replicates run in parallel.

################################################################################

## ---------------------------
## libraries
## ---------------------------

library(lavaan)
library(dplyr)
library(parallel)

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

#pull the labelled paths, with standardized estimates
defined_params <- function(fit) {
  bind_cols(parameterEstimates(fit), std = standardizedSolution(fit)$est.std) %>%
    filter(label != "") %>%
    select(param = label, est, se, std)
}

#refit a model with each replicate weight and return the estimates
replicate_estimates <- function(model, start) {
  weight <- model_info$weight[model_info$model == model]
  replicates <- sprintf("%s%03d", weight, seq_len(n_replicates))
  cluster <- makePSOCKcluster(max(1, detectCores() - 1))
  on.exit(stopCluster(cluster))
  clusterExport(cluster, c("analytic", "function_dir"))
  clusterEvalQ(cluster, source(file.path(function_dir, "models.R")))
  parLapplyLB(cluster, replicates, function(rep_weight, model, start) {
    refit <- function(...) suppressWarnings(
      fit_sem(model, analytic, rep_weight, se = "none", test = "none", ...))
    fit <- refit(start = start)
    if (!lavInspect(fit, "converged")) fit <- refit()
    if (!lavInspect(fit, "converged")) return(NULL)
    pt <- parTable(fit)
    setNames(pt$est[pt$label != ""], pt$label[pt$label != ""])
  }, model = model, start = start)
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

#number of replicate weights (lower this for a quick test)
n_replicates <- 200

#create lists to store results
estimates <- list()
fits <- list()

## -----------------------------------------------------------------------------
## Part 2 - Run and Save SEM Models
## -----------------------------------------------------------------------------

#The total effect of match equals the coefficient from regressing GPA on match
#and the covariates, so it does not depend on the mediators.

for (model in model_info$model) {
  message("Fitting ", model)
  weight <- model_info$weight[model_info$model == model]

  #fit unweighted and weighted models
  unweighted <- fit_sem(model, analytic)
  weighted <- fit_sem(model, analytic, weight)

  #replace the weighted standard errors with replicate standard errors
  full <- defined_params(weighted)
  reps <- do.call(rbind, replicate_estimates(model, parTable(weighted)))
  message("  replicates that converged: ", nrow(reps), " of ", n_replicates)
  brr_se <- sqrt(colMeans(sweep(reps, 2, full$est[match(colnames(reps), full$param)])^2))
  full$se <- brr_se[full$param]

  #store estimates
  estimates[[model]] <- bind_rows(
    unweighted = defined_params(unweighted), weighted = full, .id = "version") %>%
    mutate(p = if_else(version == "weighted",
                       2 * pt(-abs(est / se), df = nrow(reps) - 1),
                       2 * pnorm(-abs(est / se))),
           replicates = if_else(version == "weighted", nrow(reps), NA_integer_))

  #store model fit
  indices <- fitMeasures(weighted)
  plain <- fitMeasures(unweighted)
  fits[[model]] <- tibble(
    version = c("unweighted", "weighted"),
    n = c(nobs(unweighted), nobs(weighted)),
    cfi = c(plain[["cfi"]], indices[["cfi.robust"]]),
    rmsea = c(plain[["rmsea"]], indices[["rmsea.robust"]]),
    srmr = c(plain[["srmr"]], indices[["srmr"]]))

  #save results after each model
  write.csv(bind_rows(estimates, .id = "model"),
            file.path(results_dir, "sem_estimates.csv"), row.names = FALSE)
  write.csv(bind_rows(fits, .id = "model"),
            file.path(results_dir, "sem_fit.csv"), row.names = FALSE)
}

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
