# Fits the four mediation models, unweighted and weighted.
#
# Weighted standard errors come from refitting each model with the 200 BRR
# replicate weights, because strata and PSUs are suppressed in the public file.
# This is the slow step (roughly 10 minutes or more). Replicates run in parallel,
# and results are saved after each model.

source("R/models.R")
analytic <- readRDS("data/analytic.rds")
n_replicates <- 200

defined_params <- function(fit) {
  bind_cols(parameterEstimates(fit), std = standardizedSolution(fit)$est.std) |>
    filter(label != "") |>
    select(param = label, est, se, std)
}

# The total effect of match on GPA equals the coefficient from regressing GPA on
# match and the covariates, so it does not depend on the mediators.
replicate_estimates <- function(model, start) {
  weight <- model_info$weight[model_info$model == model]
  replicates <- sprintf("%s%03d", weight, seq_len(n_replicates))
  cluster <- parallel::makePSOCKcluster(max(1, parallel::detectCores() - 1))
  on.exit(parallel::stopCluster(cluster))
  parallel::clusterExport(cluster, "analytic")
  parallel::clusterEvalQ(cluster, source("R/models.R"))
  parallel::parLapplyLB(cluster, replicates, function(rep_weight, model, start) {
    refit <- function(...) suppressWarnings(
      fit_sem(model, analytic, rep_weight, se = "none", test = "none", ...))
    fit <- refit(start = start)
    if (!lavInspect(fit, "converged")) fit <- refit()
    if (!lavInspect(fit, "converged")) return(NULL)
    pt <- parTable(fit)
    setNames(pt$est[pt$label != ""], pt$label[pt$label != ""])
  }, model = model, start = start)
}

estimates <- list()
fits <- list()

for (model in model_info$model) {
  message("Fitting ", model)
  weight <- model_info$weight[model_info$model == model]
  unweighted <- fit_sem(model, analytic)
  weighted <- fit_sem(model, analytic, weight)

  full <- defined_params(weighted)
  reps <- do.call(rbind, replicate_estimates(model, parTable(weighted)))
  message("  replicates that converged: ", nrow(reps), " of ", n_replicates)
  brr_se <- sqrt(colMeans(sweep(reps, 2, full$est[match(colnames(reps), full$param)])^2))
  full$se <- brr_se[full$param]

  estimates[[model]] <- bind_rows(
    unweighted = defined_params(unweighted), weighted = full, .id = "version") |>
    mutate(p = if_else(version == "weighted",
                       2 * pt(-abs(est / se), df = nrow(reps) - 1),
                       2 * pnorm(-abs(est / se))),
           replicates = if_else(version == "weighted", nrow(reps), NA))

  indices <- fitMeasures(weighted)
  plain <- fitMeasures(unweighted)
  fits[[model]] <- tibble(
    version = c("unweighted", "weighted"),
    n = c(nobs(unweighted), nobs(weighted)),
    cfi = c(plain[["cfi"]], indices[["cfi.robust"]]),
    rmsea = c(plain[["rmsea"]], indices[["rmsea.robust"]]),
    srmr = c(plain[["srmr"]], indices[["srmr"]]))

  write.csv(bind_rows(estimates, .id = "model"), "results/sem_estimates.csv", row.names = FALSE)
  write.csv(bind_rows(fits, .id = "model"), "results/sem_fit.csv", row.names = FALSE)
}
