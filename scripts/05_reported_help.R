# Purpose: Characterise helping spouses and assistance outside the family.
# Inputs: The baseline survey health module, linked household panel and joint PSU draws.
# Outputs: Aggregate helper characteristics and figure coordinates.
# Manuscript: Figure 3 and Appendix Table S40.
P<-as.data.frame(arrow::read_parquet(cfg$historical_panel,col_select=tidyselect::all_of(c(
  "id_person","id_household","wave_year","demo_age","strict_after"))))
P<-P[P$wave_year==2020,]
q<-d[i20,];hh<-P$id_household[match(q$id_person,P$id_person)]
members<-split(P$id_person,P$id_household)
link<-vapply(seq_len(nrow(q)),function(i){
  if(!q$partner[i] %in% 1)return(NA_character_)
  a<-setdiff(members[[hh[i]]],q$id_person[i])
  if(length(a)==1L)a else NA_character_
},character(1))
j<-match(link,P$id_person)
stopifnot(sum(q$partner %in% 1)==541L,sum(!is.na(j))==538L)
health_file<-file.path(dirname(cfg$demographics[["2020"]]),"Health_Status_and_Functioning.dta")
raw<-health_wave_health(health_file,FALSE)
k<-match(q$id_person,raw$ID)
stopifnot(!anyNA(k),all(raw$U[k]==2*q$child+q$spouse))
stat<-function(g,v,w,cid,tag,metric){
  i<-which(g & is.finite(v))
  W<-w[i]*draws[cid[i],,drop=FALSE]
  x<-colSums(W*v[i])/colSums(W)
  data.frame(wave=tag,measure=metric,n=length(i),n_psu=length(unique(cid[i])),estimate=x[1],
    lower=quantile(x[-1],.025,names=FALSE),upper=quantile(x[-1],.975,names=FALSE))
}
rows<-list()
compute<-function(g,v,tag,metric)stat(g,v,q$w,q$cid,tag,metric)
for(v in c("spouse_mean_age","spouse_75plus","spouse_dependent")){
  z<-switch(v,spouse_mean_age=P$demo_age[j],spouse_75plus=100*(P$demo_age[j]>=75),
    spouse_dependent=100*P$strict_after[j])
  rows<-c(rows,list(compute(q$spouse==1,z,"2020",v)))
}
rows<-c(rows,list(compute(raw$U[k]==0,100*!raw$H11[k],"2020","no_help_11"),
  stat(followup_data$U==0 & followup_data$eligible65 & followup_data$strict &
    followup_data$observed,100*!followup_data$H11,followup_data$w,followup_data$cid,"2021-23","no_help_11")))
write.csv(do.call(rbind,rows),"results/helpers.csv",row.names=FALSE)
ss<-subset(out,age_group=="65+" & measure=="annual_relative_change")
ed<-subset(read.csv("results/education.csv"),baseline=="main_2020" & measure %in% c("r_edu","r_extreme"))
tt<-subset(read.csv("results/trend.csv"),age_group=="65+" & year==2018)
v<-rbind(data.frame(series=paste(ss$survey,ss$definition,ss$window),ss[c("estimate","lower","upper")]),
  data.frame(series=ed$measure,ed[c("estimate","lower","upper")]),
  data.frame(series="CHARLS six 2013-2018",tt[c("estimate","lower","upper")]))
write.csv(v,"results/figure_data/figure3A.csv",row.names=FALSE)
g<-read.csv("results/rate_grid.csv",colClasses=c(age_group="character"))
g<-subset(g,baseline=="main_2020" & scenario %in% c("survey-estimated","maintained") &
  as.numeric(age_group)<=1 & measure=="U_family")
names(g)[names(g)=="age_group"]<-"annual_change_pct"
write.csv(g,"results/figure_data/figure3B.csv",row.names=FALSE)
a<-subset(kin,year %in% c(2020,2035,2050) & sex=="Female")
sp<-subset(schedule(cfg$spouse_schedule),year %in% c(2020,2050))
v<-rbind(data.frame(a[c("year","sex","age_group")],measure="surviving_children",value=a$sons+a$daughters),
  data.frame(sp[c("year","sex","age_group")],measure="living_spouse_pct",value=100*sp$spouse_availability))
write.csv(v,"results/figure_data/appendix_figureS4.csv",row.names=FALSE)
edges<-data.frame(from=c("Population","ADL dependence","Care in facilities","Reported family care",
  "Available relatives","Care need","Need for care at home","Care need","Projected family care","People without family care"),
  to=c("Care need","Care need","Need for care at home","Projected family care","Projected family care",
  "Need for care at home","Projected family care","People needing ADL help","People without family care","Supplementary care"))
write.csv(edges,"results/figure_data/appendix_figureS1.csv",row.names=FALSE)

