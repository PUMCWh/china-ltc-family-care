# Purpose: Anchor the spouse profile to the census and project it on the survival scale.
# Inputs: Released historical survey modules, census marital status, WPP survival and population.
# Outputs: The configured age-sex spouse schedule.
# Manuscript: Appendix Table S9 and Figure S4.
source("R/demographic_inputs.R")
source("R/projection_functions.R")
source("scripts/00_followup.R")
cfg<-yaml::read_yaml("config/config.yml")
cfg$lunar_calendar<-normalizePath(cfg$lunar_calendar,winslash="/",mustWork=TRUE)
if(!exists("rebuilt_history",inherits=FALSE)){
  source("scripts/00_history.R")
  rebuilt_history<-cfg$historical_panel
}
v<-as.data.frame(arrow::read_parquet(rebuilt_history,col_select=tidyselect::all_of(c("wave_year","demo_age","fam_spouse_alive","analysis_weight","demo_sex_canonical","id_integrity_flag","analysis_psu"))))
v<-subset(v,wave_year==2020 & demo_age>=65 & fam_spouse_alive %in% 0:1 & h_panel_ok(v))
a<-c("65-69","70-74","75-79","80-84","85-89","90-94","95+");sexes<-c("Female","Male")
cells<-function(age,s)pmin((age-65)%/%5+1,7)+7L*(s=="Male")
w<-v$analysis_weight;cell<-cells(v$demo_age,ifelse(v$demo_sex_canonical=="female","Female","Male"))
p<-drop(rowsum(w*v$fam_spouse_alive,cell)/rowsum(w,cell))
cens<-readxl::read_excel(cfg$census_marital,col_names=FALSE,.name_repair="minimal")
i<-grep("65\u5c81\u53ca\u4ee5\u4e0a",as.character(cens[[1]]))[1]
get<-function(j)as.numeric(unlist(cens[i,j],use.names=FALSE))
cap<-1-get(c(7,6))/get(c(4,3))
pop<-subset(read.csv(cfg$population),year==2020)
den<-drop(rowsum(pop$value,cells(pop$age,pop$sex)))
px<-wpp_survival(cfg,2020:2050)
res<-list()
for(g in 1:2){
  j<-1:7+7*(g-1); c<-cap[g];p0<-qlogis(pmax(1e-6,pmin(c-1e-6,p[j])))
  anchored<-function(z)pmin(c,plogis(p0+z))
  dz<-uniroot(function(z)weighted.mean(cummin(anchored(z)),den[j])-c(.6109,.8038)[g],c(-40,40),tol=1e-13)$root
  H<-vapply(2020:2050,function(y)vapply(seq(67,97,5),function(a){
    v<-subset(px,year==y & sex==sexes[3-g]);ages<-60:max(60,min(100,a+c(3,-3)[g])-1)
    -sum(log(pmax(v$px[match(ages,v$age)],1e-12)))},numeric(1)),numeric(7))
  phi<-H/H[,1];phi[phi>1]<-1
  mat<-apply(c*(anchored(dz)/c)^phi,2,cummin)
  res[[g]]<-data.frame(year=rep(2020:2050,each=7),age_group=a,sex=sexes[g],cell=j,spouse_availability=as.vector(mat))
}
out<-do.call(rbind,res);write.csv(out[order(out$year,out$cell),],cfg$spouse_schedule,row.names=FALSE)

