# Purpose: Reconstruct the two-sex kin projection for surviving children.
# Inputs: WPP fertility and period life tables; female focal schedule for both sexes.
# Outputs: Grouped demographic schedule and the configured single-age kin file.
# Manuscript: Appendix Table S8 and Figure S4.
kin_inputs<-function(cfg,groups=TRUE){
px<-wpp_survival(cfg)
as_matrix<-function(a,y,v,default=NA_real_) {
  M<-matrix(default,101,101,dimnames=list(0:100,1950:2050))
  M[cbind(a+1L,y-1949L)]<-v;stopifnot(!anyNA(M));M
}
mort<-lapply(split(px,px$sex),function(z)as_matrix(z$age,z$year,z$px))
ft<-do.call(rbind,lapply(c("Estimates","Medium variant"),function(t)
  wpp_wide(cfg$wpp_fertility,t,1950:2050,15:49,.001)))
ft<-ft[!duplicated(ft[c("year","age")]),];stopifnot(nrow(ft)==3535L)
ff<-as_matrix(ft$age,ft$year,ft$value,0)
fm<-rbind(matrix(0,5,101),ff[1:96,])*1.05
dimnames(fm)<-dimnames(ff);fm<-sweep(fm,2,colSums(fm)/colSums(ff),"/")
z<-DemoKin::kin2sex(pf=mort$Female,pm=mort$Male,ff=ff,fm=fm,time_invariant=FALSE,
  sex_focal="f",birth_female=1/(1+1.15),output_period=2020:2050,output_kin="d")$kin_summary
q<-subset(z,kin=="d" & age_focal>=65 & age_focal<=100)
ac<-aggregate(count_living~year+age_focal+sex_kin,q,sum)
write.csv(ac,cfg$kin_single_age,row.names=FALSE)
age<-c("65-69","70-74","75-79","80-84","85-89","90-94","95+")
ac$group<-pmin((ac$age_focal-65)%/%5+1,7)
tab<-aggregate(count_living~year+group+sex_kin,ac,mean)
g<-expand.grid(cell=1:14,year=2020:2050)
ix<-(g$cell-1)%%7+1; get<-function(s)with(subset(tab,sex_kin==s),count_living[match(paste(g$year,ix),paste(year,group))])
out<-data.frame(year=g$year,age_group=age[ix],sex=ifelse(g$cell<=7,"Female","Male"),cell=g$cell,sons=get("m"),daughters=get("f"))
ch<-out$sons+out$daughters;out$equal_kin_ratio<-ch/ch[g$cell]
stopifnot(nrow(out)==434L,all(is.finite(ch)));if(groups)write.csv(out,cfg$kin_schedule,row.names=FALSE)
  invisible(ac)
}

