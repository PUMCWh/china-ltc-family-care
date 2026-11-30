# Purpose: Obtain the released population projections by educational attainment.
# Inputs: The public China medium-scenario population from the Wittgenstein Centre.
# Outputs: An aggregate CSV at the single path supplied on the command line.
# Manuscript: Education composition analysis and Appendix Tables S36-S37.
args<-commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==1L,!file.exists(args[1]))
get_scenario<-function(sc){
z<-as.data.frame(wcde::get_wcde(indicator="pop",country_name="China",scenario=sc,
  version="wcde-v3",server="iiasa",pop_age="all",pop_sex="both",pop_edu="six"))
edu<-c("No Education","Incomplete Primary","Primary","Lower Secondary","Upper Secondary","Post Secondary")
z$age<-as.character(z$age);z$education<-as.character(z$education);z$sex<-as.character(z$sex)
z$age_start<-suppressWarnings(as.integer(sub("^([0-9]+).*","\\1",z$age)))
z<-z[which(z$age_start>=65 & z$sex %in% c("Male","Female") & z$education %in% edu &
  z$year %in% seq(2020,2050,5)),]
stopifnot(!anyDuplicated(z[c("year","age","sex","education")]),setequal(unique(z$education),edu),
  nrow(z)==length(unique(z$age))*2*6*7,all(is.finite(z$pop)&z$pop>=0))
z$scenario<-sc;z$population_thousands<-z$pop
z$edu<-c("E1","E2","E2","E3","E4","E4")[match(z$education,edu)]
z[c("scenario","year","sex","age","age_start","edu","population_thousands")]
}
write.csv(do.call(rbind,lapply(1:3,get_scenario)),args[1],row.names=FALSE)

