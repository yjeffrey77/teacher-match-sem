################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < 01_prepare_data.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/23/26 >
##
################################################################################

#Goal: This file reads the public-use HSLS:09 data with the EdSurvey package and
#creates the analytic sample: monoracial Asian, Black, and Hispanic 9th graders whose math
#and science teachers both reported a single race, with transcript GPAs by 2013.

################################################################################

## ---------------------------
## libraries
## ---------------------------

library(EdSurvey)
library(dplyr)

## ---------------------------
## directory paths
## ---------------------------

#see current directory (open teacher-match-sem.Rproj first, so that
#all paths start from the project folder)
getwd()

#create file directories
data_file_dir <- file.path(".", "data")

#folder with the EdSurvey HSLS:09 files (change this if yours is elsewhere)
hsls_dir <- "C:/HSLS/2009"

## ---------------------------
## helper functions
## ---------------------------

#EdSurvey labels are in capital letters and missing numbers are already NA.
#Any NCES reserve codes that remain are set to NA here. Scale scores can be
#negative, so match the codes exactly.
num <- function(x) if_else(x %in% c(-9, -8, -7), NA_real_, as.numeric(x))
gpa <- function(x) if_else(x < 0, NA_real_, as.numeric(x))

missing_levels <- c("MISSING", "UNIT NON-RESPONSE", "ITEM LEGITIMATE SKIP/NA")
txt <- function(x) if_else(x %in% missing_levels, NA_character_, as.character(x))

is_level <- function(x, level) as.numeric(txt(x) == level)

race <- function(x) {
  x <- as.character(x)
  case_when(
    x == "ASIAN, NON-HISPANIC" ~ "Asian",
    x == "BLACK/AFRICAN-AMERICAN, NON-HISPANIC" ~ "Black",
    x %in% c("HISPANIC, NO RACE SPECIFIED", "HISPANIC, RACE SPECIFIED") ~ "Hispanic",
    x == "WHITE, NON-HISPANIC" ~ "White",
    x == "MORE THAN ONE RACE, NON-HISPANIC" ~ "Multiracial",
    x %in% c("OTHER, NON-HISPANIC", "AMER. INDIAN/ALASKA NATIVE, NON-HISPANIC",
             "NATIVE HAWAIIAN/PACIFIC ISLANDER, NON-HISPANIC") ~ "Other")
}

homework <- function(x) {
  match(as.character(x), c("LESS THAN 1 HOUR", "1 TO 2 HOURS", "2 TO 3 HOURS",
                           "3 TO 4 HOURS", "4 TO 5 HOURS", "5 OR MORE HOURS")) - 1
}

#Bachelor's = 0, master's or specialist = 1, doctorate or professional = 2
degree <- function(x) {
  x <- as.character(x)
  case_when(
    x == "BACHELOR'S DEGREE" ~ 0,
    x %in% c("MASTER'S DEGREE", "EDUCATIONAL SPECIALIST DIPLOMA") ~ 1,
    x == "PH.D./M.D./LAW DEGREE/OTHER PROF DEGREE" ~ 2)
}

certified <- function(x) as.numeric(txt(x) != "HOLDS NONE OF THESE CERTS IN THIS STATE")

#Age on September 1, 2009. NCES blanks the month ("00") for some birth dates;
#those use the middle of the year.
age_2009 <- function(x) {
  year <- as.numeric(substr(x, 1, 4))
  month <- as.numeric(substr(x, 5, 6))
  month <- if_else(month == 0, 6.5, month)
  if_else(year < 1900, NA_real_, (2009 - year) + (9 - month) / 12)
}

## -----------------------------------------------------------------------------
## Part 1 - Read in the HSLS:09 Data
## -----------------------------------------------------------------------------

#download the public-use files if they are not on this computer
if (!dir.exists(hsls_dir)) {
  downloadHSLS(root = dirname(dirname(hsls_dir)), years = 2009)
}

#connect to the data
hsls09 <- readHSLS(hsls_dir)

#variables needed for the analysis
variables <- c(
  #ID variable
  "stu_id",
  #race/ethnicity: student, math teacher, science teacher
  "x1race", "x1tmrace", "x1tsrace",
  #GPA
  "x3tgpamat", "x3tgpasci", "x3tgpastem",
  #teacher scales
  "x1tmexp", "x1tmeff", "x1tmresp", "x1tsexp", "x1tseff", "x1tsresp",
  #student scales
  "x1mthid", "x1mthuti", "x1mtheff", "x1mthint", "x1sciid", "x1sciuti",
  "x1scieff", "x1sciint", "x1schoolbel", "x1schooleng", "s1hrmhomewk",
  "s1hrshomewk",
  #student and school covariates
  "x1sex", "x1duallang", "x1stdob", "x1locale", "x1ses",
  #teacher covariates
  "m1sex", "n1sex", "m1hideg", "n1hideg", "m1certtype", "n1certtype",
  "m1tchyr912", "n1tchyr912",
  #weights: EdSurvey also returns the 200 replicates for each one
  "w3w1mathtch", "w3w1scitch"
)

#extract the variables without dropping students who have missing values
#(EdSurvey 4 renamed omittedLevels to dropOmittedLevels but still accepts it)
raw <- getData(data = hsls09, varnames = variables,
               omittedLevels = FALSE, addAttributes = FALSE)
raw <- as.data.frame(raw)
names(raw) <- tolower(names(raw))

#stop if the replicate weights did not come through
stopifnot(sum(grepl("^w3w1mathtch[0-9]{3}$", names(raw))) == 200,
          sum(grepl("^w3w1scitch[0-9]{3}$", names(raw))) == 200)

## -----------------------------------------------------------------------------
## Part 2 - Clean Variables
## -----------------------------------------------------------------------------

#select the longitudinal teacher weights and their 200 replicate weights
weights <- raw %>%
  select(stu_id, matches("^w3w1(mathtch|scitch)[0-9]*$")) %>%
  rename_with(toupper)

#recode the study variables
students <- raw %>%
  transmute(
    STU_ID = stu_id,
    race = race(x1race),
    math_tch_race = race(x1tmrace),
    sci_tch_race = race(x1tsrace),
    math_match = as.numeric(race == math_tch_race),
    sci_match = as.numeric(race == sci_tch_race),
    math_gpa = gpa(x3tgpamat),
    sci_gpa = gpa(x3tgpasci),
    stem_gpa = gpa(x3tgpastem),
    #Teacher scales: expectations, self-efficacy, collective responsibility
    math_expect = num(x1tmexp), math_efficacy = num(x1tmeff), math_respons = num(x1tmresp),
    sci_expect = num(x1tsexp), sci_efficacy = num(x1tseff), sci_respons = num(x1tsresp),
    #Student scales
    math_identity = num(x1mthid), math_utility = num(x1mthuti),
    math_selfeff = num(x1mtheff), math_interest = num(x1mthint),
    sci_identity = num(x1sciid), sci_utility = num(x1sciuti),
    sci_selfeff = num(x1scieff), sci_interest = num(x1sciint),
    belonging = num(x1schoolbel), school_engage = num(x1schooleng),
    math_homework = homework(s1hrmhomewk), sci_homework = homework(s1hrshomewk),
    #Student race/ethnicity indicators (Asian students are the reference group)
    black = as.numeric(race == "Black"),
    hispanic = as.numeric(race == "Hispanic"),
    #Student and school covariates
    female = is_level(x1sex, "FEMALE"),
    non_english = is_level(x1duallang, "FIRST LANGUAGE IS A NON-ENGLISH LANGUAGE ONLY"),
    dual_language = is_level(x1duallang, "FIRST LANGUAGE IS ENGLISH AND NON-ENGLISH EQUALLY"),
    age = age_2009(x1stdob),
    suburb = is_level(x1locale, "SUBURB"),
    town = is_level(x1locale, "TOWN"),
    rural = is_level(x1locale, "RURAL"),
    ses = num(x1ses),
    #Teacher covariates
    math_tch_female = is_level(m1sex, "FEMALE"), sci_tch_female = is_level(n1sex, "FEMALE"),
    math_tch_degree = degree(m1hideg), sci_tch_degree = degree(n1hideg),
    math_tch_certified = certified(m1certtype), sci_tch_certified = certified(n1certtype),
    math_tch_years = num(m1tchyr912), sci_tch_years = num(n1tchyr912)
  )

## -----------------------------------------------------------------------------
## Part 3 - Create Analytic Sample
## -----------------------------------------------------------------------------

#keep Asian, Black, and Hispanic students, remove multiracial teachers, and
#remove students without valid transcript GPAs
analytic <- students %>%
  filter(race %in% c("Asian", "Black", "Hispanic"),
         !is.na(math_tch_race), math_tch_race != "Multiracial",
         !is.na(sci_tch_race), sci_tch_race != "Multiracial",
         !is.na(math_gpa), !is.na(sci_gpa), !is.na(stem_gpa)) %>%
  left_join(weights, by = "STU_ID")

#check sample size
message("Analytic sample: ", nrow(analytic), " students")

## -----------------------------------------------------------------------------
## Part 4 - Save Analytic Sample
## -----------------------------------------------------------------------------

saveRDS(analytic, file.path(data_file_dir, "analytic.rds"))

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------
