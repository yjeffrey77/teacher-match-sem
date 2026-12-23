# Downloads the public-use HSLS:09 student file and builds the analytic sample:
# monoracial Asian, Black and Hispanic 9th graders whose math and science
# teachers both reported a single race, with transcript GPAs by 2013.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

url <- "https://nces.ed.gov/EDAT/Data/Zip/HSLS_2016_v1_0_R_Datasets.zip"
zip_path <- "data/hsls.zip"
raw_path <- "data/hsls_16_student_v1_0.rdata"

if (!file.exists(raw_path)) {
  options(timeout = 3600)
  if (!file.exists(zip_path)) download.file(url, zip_path, mode = "wb")
  unzip(zip_path, files = basename(raw_path), exdir = "data")
}
raw_env <- new.env()
load(raw_path, envir = raw_env)
raw <- raw_env[[ls(raw_env)[1]]]

# ---- Recoding helpers --------------------------------------------------------

# NCES reserve codes. Scale scores can be negative, so match the codes exactly.
num <- function(x) if_else(x %in% c(-9, -8, -7), NA, as.numeric(x))
gpa <- function(x) if_else(x < 0, NA, as.numeric(x))

missing_levels <- c("Missing", "Unit non-response", "Item legitimate skip/NA")
txt <- function(x) if_else(x %in% missing_levels, NA, as.character(x))

is_level <- function(x, level) as.numeric(txt(x) == level)

race <- function(x) {
  case_match(as.character(x),
    "Asian, non-Hispanic" ~ "Asian",
    "Black/African-American, non-Hispanic" ~ "Black",
    c("Hispanic, no race specified", "Hispanic, race specified") ~ "Hispanic",
    "White, non-Hispanic" ~ "White",
    "More than one race, non-Hispanic" ~ "Multiracial",
    c("Other, non-Hispanic", "Amer. Indian/Alaska Native, non-Hispanic",
      "Native Hawaiian/Pacific Islander, non-Hispanic") ~ "Other")
}

homework <- function(x) {
  match(as.character(x), c("Less than 1 hour", "1 to 2 hours", "2 to 3 hours",
                           "3 to 4 hours", "4 to 5 hours", "5 or more hours")) - 1
}

# Bachelor's = 0, master's or specialist = 1, doctorate or professional = 2
degree <- function(x) {
  case_match(as.character(x),
    "Bachelor's degree" ~ 0,
    c("Master's degree", "Educational Specialist diploma") ~ 1,
    "Ph.D./M.D./law degree/other prof degree" ~ 2)
}

certified <- function(x) as.numeric(txt(x) != "Holds none of these certs in this state")

# Age on September 1, 2009. NCES blanks the month ("00") for some birth dates;
# those use the middle of the year.
age_2009 <- function(x) {
  year <- as.numeric(substr(x, 1, 4))
  month <- as.numeric(substr(x, 5, 6))
  month <- if_else(month == 0, 6.5, month)
  if_else(year < 1900, NA, (2009 - year) + (9 - month) / 12)
}

# ---- Build variables ---------------------------------------------------------

weights <- raw |>
  select(STU_ID, matches("^W3W1(MATHTCH|SCITCH)[0-9]*$"))

students <- raw |>
  transmute(
    STU_ID,
    race = race(X1RACE),
    math_tch_race = race(X1TMRACE),
    sci_tch_race = race(X1TSRACE),
    math_match = as.numeric(race == math_tch_race),
    sci_match = as.numeric(race == sci_tch_race),
    math_gpa = gpa(X3TGPAMAT),
    sci_gpa = gpa(X3TGPASCI),
    stem_gpa = gpa(X3TGPASTEM),
    # Teacher scales: expectations, self-efficacy, collective responsibility
    math_expect = num(X1TMEXP), math_efficacy = num(X1TMEFF), math_respons = num(X1TMRESP),
    sci_expect = num(X1TSEXP), sci_efficacy = num(X1TSEFF), sci_respons = num(X1TSRESP),
    # Student scales
    math_identity = num(X1MTHID), math_utility = num(X1MTHUTI),
    math_selfeff = num(X1MTHEFF), math_interest = num(X1MTHINT),
    sci_identity = num(X1SCIID), sci_utility = num(X1SCIUTI),
    sci_selfeff = num(X1SCIEFF), sci_interest = num(X1SCIINT),
    belonging = num(X1SCHOOLBEL), school_engage = num(X1SCHOOLENG),
    math_homework = homework(S1HRMHOMEWK), sci_homework = homework(S1HRSHOMEWK),
    # Student and school covariates
    female = is_level(X1SEX, "Female"),
    non_english = is_level(X1DUALLANG, "First language is a non-English language only"),
    dual_language = is_level(X1DUALLANG, "First language is English and non-English equally"),
    age = age_2009(X1STDOB),
    suburb = is_level(X1LOCALE, "Suburb"),
    town = is_level(X1LOCALE, "Town"),
    rural = is_level(X1LOCALE, "Rural"),
    ses = num(X1SES),
    # Teacher covariates
    math_tch_female = is_level(M1SEX, "Female"), sci_tch_female = is_level(N1SEX, "Female"),
    math_tch_degree = degree(M1HIDEG), sci_tch_degree = degree(N1HIDEG),
    math_tch_certified = certified(M1CERTTYPE), sci_tch_certified = certified(N1CERTTYPE),
    math_tch_years = num(M1TCHYR912), sci_tch_years = num(N1TCHYR912)
  )

analytic <- students |>
  filter(race %in% c("Asian", "Black", "Hispanic"),
         !is.na(math_tch_race), math_tch_race != "Multiracial",
         !is.na(sci_tch_race), sci_tch_race != "Multiracial") |>
  drop_na(math_gpa, sci_gpa, stem_gpa) |>
  left_join(weights, by = "STU_ID")

saveRDS(analytic, "data/analytic.rds")
message("Analytic sample: ", nrow(analytic), " students")
