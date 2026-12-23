# Tests whether the match and mediator paths differ across student racial/ethnic
# groups. Loadings are held equal (metric invariance). Each Wald test asks
# whether a path, or all of them together, can also be treated as equal.
#
# Unweighted, and matched students are few (29 to 155 per group and subject), so
# treat these results as exploratory.

source("R/models.R")
analytic <- mutate(readRDS("data/analytic.rds"), race = factor(race, GROUPS))

moderation <- bind_rows(lapply(setNames(nm = model_info$model), function(model) {
  k <- length(mediators_of(model))
  labels <- c("direct", paste0("a", 1:k), paste0("b", 1:k))
  # Drop the := lines, and give each group its own labels for the tested paths
  syntax <- gsub("[^\n]*:=[^\n]*", "", build_sem(model))
  free <- syntax
  for (l in labels) {
    free <- gsub(paste0("\\b", l, "\\*"),
                 paste0("c(", paste0(l, "_", GROUPS, collapse = ", "), ")*"), free)
  }
  fit <- sem(free, data = analytic, missing = "fiml", estimator = "MLR",
             group = "race", group.equal = "loadings")
  wald <- function(paths) {
    lavTestWald(fit, paste(unlist(lapply(paths, function(l) {
      paste0(l, "_", GROUPS[1], " == ", l, "_", GROUPS[-1])
    })), collapse = "\n"))
  }
  bind_rows(lapply(c(list(all = labels), setNames(as.list(labels), labels)),
                   function(paths) {
    test <- wald(paths)
    tibble(chisq = test$stat, df = test$df, p = test$p.value)
  }), .id = "paths")
}), .id = "model")

write.csv(moderation, "results/moderation.csv", row.names = FALSE)
