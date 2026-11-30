# Purpose: Build the historical analysis sample from released survey waves.
# Inputs: Authorised wave directories and the regular-month lunar calendar.
# Outputs: A private historical sample; no respondent records are written to results.
# Manuscript: Study population, outcome definitions and Appendix Tables S1-S7.
rebuild_history <- function() {
  start<-normalizePath(getwd(),winslash="/")
  work<-normalizePath(cfg$private_work_dir,winslash="/",mustWork=TRUE)
  dirs<-vapply(cfg$demographics[as.character(c(2011,2013,2015,2018,2020))],
    function(x)normalizePath(dirname(x),winslash="/",mustWork=TRUE),character(1))
  protected<-tolower(c(start,dirs))
  if(any(startsWith(paste0(tolower(work),"/"),paste0(protected,"/"))))
    stop("Private work directory must be outside the input archives and the code directory.")
  run<-tempfile("ltc_history_",tmpdir=work)
  stopifnot(dir.create(run))
  for(y in names(dirs)){
    to<-file.path(run,paste0("CHARLS",y,"_Dataset"))
    stopifnot(dir.create(to))
    files<-list.files(dirs[[y]],full.names=TRUE)
    stopifnot(length(files)>0,all(file.copy(files,to,recursive=TRUE,copy.date=TRUE)))
  }
  setwd(run);on.exit(setwd(start))
  steps<-c("survey_rosters","invariant_attributes","child_counts","residence","care_sources","helper_roles","finalise_history")
  e<-new.env(parent=environment())
  e$CHARLS_ROOT<-getwd()
  e$OUTPUT_REPORTS<-"output/reports"
  dir.create(e$OUTPUT_REPORTS,recursive=TRUE)
  for(s in steps){
    message("Preparing survey records: ",s)
    sys.source(file.path(start,"scripts","history",paste0(s,".R")),envir=e)
  }
  normalizePath("historical_sample.parquet",winslash="/",mustWork=TRUE)
}
cfg$historical_panel<-rebuild_history()

