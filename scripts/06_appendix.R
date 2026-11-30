# Purpose: Compute supplementary estimates and figure coordinates.
# Inputs: Reconstructed samples, demographic workbooks and survey-specific releases.
# Outputs: results/supplement.csv and results/figure_data/appendix_figureS8.csv.
# Manuscript: Tables S1-S41; Figure S8.
for(file in c("demographic_inputs","kin_inputs","appendix_inputs","sensitivity_inputs","appendix_setup",
  "appendix_models","appendix_extra","appendix_descriptive","other_surveys"))source(paste0("R/",file,".R"))
write_numeric<-function(z,path){
  for(i in which(vapply(z,is.double,logical(1))))z[[i]]<-ifelse(is.finite(z[[i]]),sprintf("%.17g",z[[i]]),"")
  write.csv(z,path,row.names=FALSE,na="")
}
cfg$kin_single_age<-tempfile("kin_ages_",tmpdir=cfg$private_work_dir,fileext=".csv")
kin_inputs(cfg,FALSE)
aux<-prepare_appendix()
pmat<-rowsum(h_pop$pop,h_pop$group)
descriptive<-appendix_descriptive(aux)
external<-external_estimates()
aux$P<-NULL;aux$hist<-NULL
appendix_estimate<-function(b){
  m<-multiplicity(b);w<-histmodel$w*m[histmodel$cid]
  co<-lapply(design_hist,fit_model,y=histmodel$child,w=w)
  a<-new_accumulator(b==0L)
  appendix_draw(b,m,co,fit_model(design_pooled,pooled_model$child,pooled_model$w*m[pooled_model$cid]),
    fit_model(design_follow,pf$child,pf$w*m[pf$cid]),a$put)
  a$get()
}
supplementary<-function(){
 p<-appendix_estimate(0L)
 stopifnot(!anyDuplicated(names(p)),all(is.finite(p)))
 cl<-parallel::makePSOCKcluster(min(cfg$workers,cfg$n_boot),rscript_args="--vanilla");on.exit(parallel::stopCluster(cl))
 parallel::clusterCall(cl,function(x){.libPaths(x);NULL},.libPaths())
 objs<-ls(.GlobalEnv);func<-objs[vapply(mget(objs,.GlobalEnv),is.function,logical(1))]
 vars<-c("aux","d","cfg","scenarios","years","age_mid","ages","keys","pred14","labels","forms","fits","h_pop","h_frame","grid",
  "smat","ks","kd","rs","rd","ratio","i20","fitsets","histmodel","design_hist","pooled_model","pf","design_pooled","design_follow",
  "base","survey_record_adl","pmat","trend_X","trend_data","table_numbers","subkeys","edu_array")
 parallel::clusterExport(cl,unique(c(func,intersect(vars,objs))),envir=.GlobalEnv)
 values<-parallel::parLapplyLB(cl,seq_len(cfg$n_boot),appendix_estimate)
 v<-do.call(cbind,values);stopifnot(nrow(v)==length(p));ci<-t(apply(v,1,interval))
 cell_estimates(p,ci[,1],ci[,2])
}
md<-supplementary()
comparisons<-subset(read.csv("results/survey_comparisons.csv"),measure=="standardized")
q<-new_accumulator()
for(i in 1:3){
  s<-c("CHARLS","CLASS","CLHLS")[i];t<-subset(comparisons,survey==s & grepl("five",definition))
  q$put(47,4:5,i,c(sum(t$n),sum(t$cases)))
}
z<-rbind(md,descriptive,external,cell_estimates(q$get()))
stopifnot(!anyDuplicated(z[c("panel","row","column","component")]))
write_numeric(z,"results/supplement.csv")
s8<-function(){
  ix<-c(2,4:8,12:16,19:24,26:29,31:35,40:41,43:45)
  nm<-c("Main analysis","2013-20 care","2013-20 prevalence","2018 care","Follow-up prevalence","Follow-up care",
    "2013 ADL odds adjustment","2013 ADL ratio adjustment","2020 ADL upper","2020 ADL lower","Exclude dependent helping spouses",
    "Annual change -0.5%","Annual change -1%","2013-18 trend","2013-20 trend","Five-wave trend","Observed five-year prevalence",
    "Fixed spouse availability","Census-rescaled spouse change","Unlinked child care","National association","Raw child counts",
    "Regression age 50+","Five-wave regression","Follow-up regression","Harmonized child counts","No facilities",
    "Double facility share","Constant mortality","Population lower bound","Population upper bound")
  stopifnot(length(ix)==length(nm))
  get<-function(i){
    v<-subset(z,panel=="S16.1" & row==i+1 & column==3 & component=="value")
    if(nrow(v)==1)return(v[c("estimate","lower","upper")])
    tag<-c("2"="annual","19"="rate_grid","20"="rate_grid","22"="historical_trend_projection","23"="trend_projection")[[as.character(i)]]
    a<-subset(read.csv(paste0("results/",tag,".csv")),year==2050 & baseline=="main_2020" & scenario=="survey-estimated" & measure=="U_family")
    if(tag=="rate_grid")a<-a[as.character(a$age_group)==as.character(if(i==19)-.5 else -1),]
    stopifnot(nrow(a)==1);a[c("estimate","lower","upper")]
  }
  cbind(data.frame(position=seq_along(ix),sensitivity=nm,year=2050,scenario="survey-estimated",measure="U_family",unit="million"),
    do.call(rbind,lapply(ix,get)))
}
write_numeric(s8(),"results/figure_data/appendix_figureS8.csv")
source("scripts/07_narrative_values.R")

