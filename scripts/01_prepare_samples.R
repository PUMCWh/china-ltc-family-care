# Purpose: Apply eligibility, fix the community frame, and align demographic inputs.
# Inputs: Authorised harmonised survey files, population, kin counts and spouse schedules.
# Outputs: In-memory samples; no respondent-level data are written.
# Manuscript: Table; Figures 1-4; Appendix Tables S1, S8-S15, S22 and S30-S32.
cfg$waves <- c(2013L,2015L,2018L,2020L)
cfg$gate_tolerance <- 1e-8
ages <- c("65-69","70-74","75-79","80-84","85-89","90-94","95+")
age_mid <- seq(67,97,5)
years <- 2020:2050
scenarios <- c("kin-proportional","survey-estimated","maintained")
labels <- c("neither","spouse_only","child_only","both")
keys <- data.frame(sex=rep(c("Female","Male"),each=7),age_group=rep(ages,2))
pred14 <- data.frame(age10=(rep(age_mid,2)-75)/10, female=as.integer(keys$sex=="Female"))
schedule <- function(path) {
  z <- read.csv(path)
  z <- z[order(z$year,z$cell),]
  stopifnot(identical(z$year,rep(years,each=14)),identical(z$cell,rep(1:14,31)),
    all(z$sex == rep(keys$sex,31)),all(z$age_group == rep(keys$age_group,31)))
  z
}
kin <- schedule(cfg$kin_schedule)
ks <- matrix(kin$sons,14); kd <- matrix(kin$daughters,14)
rs <- ks/ks[,1]; rd <- kd/kd[,1]; ratio <- (ks+kd)/(ks+kd)[,1]
smat <- matrix(schedule(cfg$spouse_schedule)$spouse_availability,14)
pop <- read.csv(cfg$population)
grid <- expand.grid(age=65:100,sex=c("Female","Male"))
pk <- paste(grid$sex,grid$age)
get_pop <- function(y){
  x <- subset(pop,year==y)
  stopifnot(!anyDuplicated(x[c("sex","age")]))
  x$value[match(pk,paste(x$sex,x$age))]
}
h_pop <- list(pop=vapply(years,get_pop,numeric(72)),group=as.integer(factor(
  paste(grid$sex,y_band(grid$age)),levels=paste(keys$sex,keys$age_group))),
  design=smooth_X(grid$age,as.integer(grid$sex=="Female")))
stopifnot(all(is.finite(h_pop$pop)),all(h_pop$pop>0))
cols <- c("id_person","wave_year","demo_age","demo_sex_canonical","id_integrity_flag",
 "analysis_weight","analysis_psu","fam_n_sons_alive","fam_n_daughters_alive","fam_n_children_alive",
 "fam_spouse_alive","demo_urban","care_from_child_family","care_from_spouse","strict_after",survey_record_adl)
panel <- as.data.frame(arrow::read_parquet(cfg$historical_panel,col_select=cols))
state <- h_build(panel)
h_frame <- state$frame; d <- state$d; i20 <- state$i20; fitsets <- state$fitsets
rm(panel,state)
histmodel <- d[fitsets$strict$ix,]
zc <- c("ID","age","female","source_year","w","cid","eligible65","eligible50","strict","observed","w6",
 "U","L","severity_raw","partner","urban","age10","nchildren","nsons","ndaughters")
follow <- followup_data[zc]
wf <- subset(follow,eligible65 & !is.na(strict))
cw <- helper_sample_cases(follow)
pf <- y_w6_model(follow,"U")
select_care <- function(a,code) data.frame(age10=a$age10,female=a$female,w=a$w,cid=a$cid,
 child=a[[code]]%/%2L,spouse=a[[code]]%%2L,partner=a$partner)
hist <- subset(d,!is.na(strict))
hist$age <- hist$demo_age
base <- list(main_2020=baseline_projection_input(subset(hist,wave_year==2020),d[i20,],subset(histmodel,wave_year==2020),
  2020,"main_2020",smat),followup=baseline_projection_input(wf,select_care(cw,"U"),pf,2021,"followup",smat))
stopifnot(length(h_frame)==449L,length(i20)==852L,nrow(base[[1]]$prev)==7718L,
 nrow(wf)==7869L,nrow(cw)==652L,all(wf$cid %in% seq_along(h_frame)))

