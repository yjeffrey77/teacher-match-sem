# Data

Nothing in this folder is committed. `01_prepare_data.R` reads the **public-use**
HSLS:09 student file with the EdSurvey package (downloading it first if needed)
and writes the analytic sample here.

Source: National Center for Education Statistics, *High School Longitudinal
Study of 2009 (HSLS:09)*, https://nces.ed.gov/surveys/hsls09/

School IDs, strata and PSUs are suppressed in the public file, so standard
errors come from the 200 balanced repeated replication (BRR) weights NCES
provides. NCES data may be used for statistical purposes only; do not try to
identify any student, teacher or school.
