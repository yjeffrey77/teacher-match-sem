################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < report_helpers.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/30/26 >
##
################################################################################

#Goal: This file loads the saved results and defines the labels, number formats,
#and charts shared by the article (index.qmd) and the summary (summary.qmd).

################################################################################

## ---------------------------
## libraries
## ---------------------------

library(dplyr)
library(ggplot2)
library(knitr)

## -----------------------------------------------------------------------------
## Part 1 - Load Results
## -----------------------------------------------------------------------------

read_results <- function(name) {
  read.csv(file.path("results", paste0(name, ".csv")))
}

sem <- read_results("sem_estimates")
fit <- read_results("sem_fit")
loadings <- read_results("cfa_loadings")
correlations <- read_results("cfa_correlations")
cfa_fit <- read_results("cfa_fit")
invariance <- read_results("invariance")
moderation <- read_results("moderation")
regression <- read_results("regression")

## -----------------------------------------------------------------------------
## Part 2 - Labels and Number Formats
## -----------------------------------------------------------------------------

model_names <- c(teacher_math = "Teacher factors, math",
                 teacher_science = "Teacher factors, science",
                 student_math = "Student factors, math",
                 student_science = "Student factors, science")
name_model <- function(x) factor(model_names[x], model_names)

subject_names <- c(math = "Math", sci = "Science")
name_subject <- function(x) factor(subject_names[x], subject_names)

version_names <- c(weighted = "Survey-weighted", unweighted = "Unweighted")
name_version <- function(x) factor(version_names[x], version_names)

fmt_p <- function(p) ifelse(p < .001, "<.001", sub("^0", "", sprintf("%.3f", p)))
fmt_num <- function(x, digits = 2) {
  #adding zero turns a rounded "-0.00" into "0.00"
  sprintf(paste0("%.", digits, "f"), round(x, digits) + 0)
}

#one row of the regression results
reg <- function(subject, model, version = "weighted", term = "match") {
  row <- regression[regression$subject == subject & regression$model == model &
                      regression$version == version & regression$term == term, ]
  stopifnot(nrow(row) == 1)
  row
}

#one row of the SEM results
path <- function(model, param, version = "weighted") {
  row <- sem[sem$model == model & sem$param == param & sem$version == version, ]
  stopifnot(nrow(row) == 1)
  row
}

#write an estimate for the text, such as "b = -0.18, SE = 0.09, p = .041"
stat <- function(row) {
  p <- fmt_p(row$p)
  sprintf("*b* = %s, SE = %s, *p* %s", fmt_num(row$est), fmt_num(row$se),
          ifelse(startsWith(p, "<"), sub("<", "< ", p), paste("=", p)))
}

## -----------------------------------------------------------------------------
## Part 3 - Charts
## -----------------------------------------------------------------------------

version_colors <- c("Survey-weighted" = "#1F5FA8", "Unweighted" = "#7B8794")
version_shapes <- c("Survey-weighted" = 16, "Unweighted" = 15)

theme_report <- function() {
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
          legend.position = "top", legend.justification = "left",
          strip.text = element_text(face = "bold", hjust = 0),
          panel.spacing = unit(1.5, "lines"))
}

#point estimates with 95% confidence intervals, one panel for each subject
plot_estimates <- function(data) {
  data %>%
    mutate(subject = name_subject(subject), version = name_version(version)) %>%
    ggplot(aes(est, label, colour = version, shape = version)) +
    geom_vline(xintercept = 0, colour = "grey55") +
    geom_pointrange(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se),
                    position = position_dodge(width = 0.5)) +
    facet_wrap(~subject) +
    scale_colour_manual(values = version_colors) +
    scale_shape_manual(values = version_shapes) +
    labs(x = "GPA difference, same-race teacher vs. other teachers (95% CI)",
         y = NULL, colour = NULL, shape = NULL) +
    theme_report()
}

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
