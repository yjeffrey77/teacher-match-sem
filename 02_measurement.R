# Measurement checks before the structural models:
#   1. CFA of each measurement model
#   2. metric and scalar invariance across student racial/ethnic groups
#
# Unweighted: the teacher CFAs do not converge with the survey weights.

source("R/models.R")
analytic <- readRDS("data/analytic.rds")

fit_cfa <- function(model, ...) {
  cfa(measurement[[model]], data = analytic, missing = "fiml",
      estimator = "MLR", ...)
}

fit_indices <- function(fit) {
  m <- fitMeasures(fit)
  tibble(n = lavInspect(fit, "ntotal"),
         cfi = m[["cfi.robust"]], rmsea = m[["rmsea.robust"]], srmr = m[["srmr"]])
}

# ---- CFA ---------------------------------------------------------------------
# The teacher factor has three indicators, so its CFA is exactly identified and
# fits perfectly by construction. Read its loadings, not its fit.

cfas <- lapply(setNames(nm = model_info$model), fit_cfa)

loadings <- bind_rows(lapply(cfas, function(fit) {
  standardizedSolution(fit) |>
    filter(op == "=~") |>
    transmute(factor = lhs, indicator = rhs, loading = est.std, se)
}), .id = "model")

cfa_fit <- bind_rows(lapply(cfas, function(fit) {
  mutate(fit_indices(fit), df = fitMeasures(fit, "df")[[1]])
}), .id = "model")

# ---- Invariance --------------------------------------------------------------

steps <- list(configural = character(), metric = "loadings",
              scalar = c("loadings", "intercepts"))

invariance <- bind_rows(lapply(setNames(nm = model_info$model), function(model) {
  fits <- lapply(steps, function(equal) {
    fit_cfa(model, group = "race", group.equal = equal)
  })
  test <- as.data.frame(lavTestLRT(fits$configural, fits$metric, fits$scalar))
  bind_rows(lapply(fits, fit_indices), .id = "step") |>
    mutate(delta_cfi = cfi - lag(cfi),
           chisq_diff = test[["Chisq diff"]],
           df_diff = test[["Df diff"]],
           p = test[["Pr(>Chisq)"]])
}), .id = "model")

write.csv(loadings, "results/cfa_loadings.csv", row.names = FALSE)
write.csv(cfa_fit, "results/cfa_fit.csv", row.names = FALSE)
write.csv(invariance, "results/invariance.csv", row.names = FALSE)
