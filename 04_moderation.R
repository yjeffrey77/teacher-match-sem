################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < 04_moderation.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/23/26 >
##
################################################################################

#Goal: This file tests whether the match and mediator paths differ across student
#racial/ethnic groups. Loadings are held equal (metric invariance). Each Wald test
#asks whether a path, or all of them together, can also be treated as equal.

#Note: These models are unweighted, and there are few matched students (29 to 155
#per group and subject), so treat these results as exploratory.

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

## ---------------------------
## load & inspect data
## ---------------------------

#load analytic sample created in 01_prepare_data.R
analytic <- readRDS(file.path(data_file_dir, "analytic.rds"))

#check sample size by student race/ethnicity
analytic %>% count(race)

#set the group order
analytic <- analytic %>% mutate(race = factor(race, GROUPS))

## -----------------------------------------------------------------------------
## Part 1 - Run Multigroup Models and Wald Tests
## -----------------------------------------------------------------------------

moderation <- bind_rows(lapply(setNames(nm = model_info$model), function(model) {
  k <- length(mediators_of(model))
  labels <- c("direct", paste0("a", 1:k), paste0("b", 1:k))

  #Drop the := lines, and give each group its own labels for the tested paths
  syntax <- gsub("[^\n]*:=[^\n]*", "", build_sem(model, pooled = FALSE))
  free <- syntax
  for (l in labels) {
    free <- gsub(paste0("\\b", l, "\\*"),
                 paste0("c(", paste0(l, "_", GROUPS, collapse = ", "), ")*"), free)
  }

  #fit the multigroup model with equal loadings
  fit <- sem(free, data = analytic, missing = "fiml", estimator = "MLR",
             group = "race", group.equal = "loadings")

  #test whether paths are equal across groups
  wald <- function(paths) {
    lavTestWald(fit, paste(unlist(lapply(paths, function(l) {
      paste0(l, "_", GROUPS[1], " == ", l, "_", GROUPS[-1])
    })), collapse = "\n"))
  }

  #test all paths together, then one at a time
  bind_rows(lapply(c(list(all = labels), setNames(as.list(labels), labels)),
                   function(paths) {
    test <- wald(paths)
    tibble(chisq = test$stat, df = test$df, p = test$p.value)
  }), .id = "paths")
}), .id = "model")

## -----------------------------------------------------------------------------
## Part 2 - Save Results
## -----------------------------------------------------------------------------

write.csv(moderation, file.path(results_dir, "moderation.csv"), row.names = FALSE)

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
