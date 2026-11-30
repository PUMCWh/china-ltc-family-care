# Purpose: Export totals and ratios reported in the text but not printed as standalone table cells.
# Inputs: Aggregate tables from the current run and the public population schedule.
# Output: results/narrative_values.csv.
# Manuscript: Research in context, Introduction, Discussion; notes to Tables S6, S23, S27.
local({
  z<-read.csv("results/supplement.csv",stringsAsFactors=FALSE)
  take<-function(panel,row,col,component="value"){
    i<-which(z$panel==panel & z$row==row & z$column==col & z$component==component)
    stopifnot(length(i)==1L);z$estimate[i]
  }
  national<-function(file,what,year,sc="survey-estimated",tag="main_2020"){
    v<-read.csv(paste0("results/",file,".csv"),colClasses="character",na.strings=NULL)
    i<-which(v$year==as.character(year) & v$baseline==tag & v$scenario==sc & v$measure==what & v$age_group=="65+" & v$sex=="All")
    stopifnot(length(i)==1L);as.numeric(v$estimate[i])
  }
  cells<-list();add<-function(measure,unit,value,scenario="",year=NA_integer_){
    cells[[length(cells)+1L]]<<-data.frame(measure,scenario,year,unit,estimate=value)
  }
  pop<-read.csv(cfg$population)
  for(y in c(2020L,2050L))add("population_65plus","million",sum(pop$value[pop$year==y])/1e6,year=y)
  rec<-readLines("data/literature/pubmed_records.txt",warn=FALSE);rec<-rec[nzchar(rec)]
  stopifnot(length(rec)>0L,!anyDuplicated(rec),all(grepl("^https://pubmed[.]ncbi[.]nlm[.]nih[.]gov/[0-9]+/$",rec)))
  add("literature_search_records","publications",length(unique(rec)),year=2026)
  add("increase_in_care_need","ratio",national("annual","N_need",2050)/national("annual","N_need",2020),year=2050)
  # China Civil Affairs Statistical Yearbook 2024, A-2-2 continuation:
  # column E is people in units of 10,000; E7 is the total, E8 and E12 its components.
  facilities<-c(all_facilities=253,institutions=223.5,community_facilities=29.5)
  stopifnot(facilities[1]==sum(facilities[-1]))
  for(k in names(facilities))add("people_cared_for_in_facilities","million",unname(facilities[k])/100,k,2023L)
  for(sc in c("survey-estimated","maintained")){
    add("increase_without_family","ratio",national("annual","U_family",2050,sc)/national("annual","U_family",2020,sc),sc,2050)
  }
  critical<-national("threshold","breakeven_k1",2050)
  edu<-national("education","r_edu",2050,"")
  add("critical_decline_relative_to_education","ratio",critical/edu,"survey-estimated",2050)
  scs<-c("survey-estimated","maintained","kin-proportional")
  tab<-c("education_projection","historical_trend_projection","trend_projection")
  d<-sapply(scs,function(sc)vapply(tab,function(f)abs(national(f,"family_coverage",2050,sc)-national("annual","family_coverage",2050,sc)),numeric(1)))
  add("max_change_in_coverage_across_prevalence_scenarios","percentage points",max(d),year=2050)
  add("child_model_complete_cases","respondent-waves",take("S6.1",0,2,"model_sample")+take("S6.1",0,3,"model_sample"))
  add("dependent_spouses_linked","respondents",take("S23.1",2,2)+take("S23.1",3,2),year=2020)
  add("followup_no_surviving_child","respondents",take("S27.1",2,2)-sum(vapply(3:5,function(i)take("S27.1",i,2),numeric(1))))
  a<-do.call(rbind,cells);stopifnot(!anyDuplicated(a[c("measure","scenario","year")]),all(is.finite(a$estimate)))
  a$estimate<-sprintf("%.17g",a$estimate);utils::write.csv(a,"results/narrative_values.csv",row.names=FALSE,na="")
})

