# Purpose: Run the manuscript calculations in dependency order.
# Inputs: Authorised study inputs listed in config/config.yml.
# Outputs: Aggregate CSV files in results/.
# Manuscript: Main table and figures; supplementary tables and figure coordinates.
cfg <- yaml::read_yaml("config/config.yml")
if(getRversion()!="4.6.1") warning("The study used R 4.6.1; results may differ with this R version.")
if(is.null(cfg$seed))cfg$seed<-20260909L
stopifnot(cfg$n_boot >= 2L, cfg$n_boot == as.integer(cfg$n_boot),
          is.finite(cfg$seed), cfg$seed==as.integer(cfg$seed), cfg$workers >= 1L)
for (key in c("private_work_dir","lunar_calendar","kin_schedule","spouse_schedule","population"))
  if (!nzchar(cfg[[key]]) || !file.exists(cfg[[key]])) stop("Missing input: ",key)
dir.create("results/figure_data",showWarnings=FALSE,recursive=TRUE)
source("R/projection_functions.R")
source("scripts/00_followup.R")
cfg$lunar_calendar<-normalizePath(cfg$lunar_calendar,winslash="/",mustWork=TRUE)
source("scripts/00_history.R")
followup_data<-read_followup()
source("scripts/01_prepare_samples.R")
source("scripts/education_inputs.R")
source("scripts/02_projections.R")
source("scripts/03_prevalence_trends.R")
source("scripts/04_survey_comparisons.R")
source("scripts/05_reported_help.R")
source("scripts/06_appendix.R")

