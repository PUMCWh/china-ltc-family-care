# Purpose: Build projected population variants and the census backcast multiplier.
# Inputs: UN WPP single-age populations, prediction bounds, census and historical respondents.
# Outputs: End-year populations and rescaled spouse schedule used in sensitivity analyses.
# Manuscript: Appendix Tables S9 and S16 and Figure S8.
sensitivity_inputs<-function(P){
  pp<-h_pop$pop[,31];grp<-pmin((grid$age-65)%/%5,7)+1+8*(grid$sex=="Male")
  vb<-list()
  for(tag in c("Lower 95","Upper 95")){
    tt<-unlist(lapply(c("Female","Male"),function(s){
      q<-wpp_rows(cfg$wpp_bounds[[s]],tag);hd<-names(q$header)[match(c(paste0(seq(65,95,5),"-",seq(69,99,5)),"100+"),q$header)]
      stopifnot(!anyNA(hd));as.numeric(q$records[q$records[,"K"]=="2050",hd])*1000
    }))
    vb[[tag]]<-pp*(tt/drop(rowsum(pp,grp)))[grp]
  }
  vb$constant<-unlist(lapply(c("Female","Male"),function(s)
    wpp_wide(cfg$wpp_population[[s]],"Constant-mortality",2050,65:100,1000)$value))
  v<-P[which(h_panel_ok(P)&P$wave_year==2011 & P$demo_age>=65 & P$fam_spouse_alive %in% 0:1),]
  g<-pmin((v$demo_age-65)%/%5,6)+1+7*(v$demo_sex_canonical=="male")
  raw<-as.numeric(tapply(v$analysis_weight*v$fam_spouse_alive,factor(g,levels=1:14),sum)/tapply(v$analysis_weight,factor(g,levels=1:14),sum))
  for(j in which(!is.finite(raw))){good<-which(is.finite(raw)&keys$sex==keys$sex[j]);raw[j]<-raw[good[which.min(abs(good-j))]]}
  px<-wpp_survival(cfg,c(2010,2020))
  n20<-drop(rowsum(h_pop$pop[,1],h_pop$group))
  n10<-drop(rowsum(unlist(lapply(c("Female","Male"),function(s)wpp_wide(cfg$wpp_population[[s]],"Estimates",2010,65:100,1000)$value)),h_pop$group))
  phi<-vapply(1:14,function(i){
    a<-60:(rep(age_mid,2)[i]+ifelse(i<=7,3,-3)-1);sex<-if(i<=7)"Male"else"Female"
    H<-vapply(c(2010,2020),function(y){z<-px[px$sex==sex&px$year==y,];-sum(log(z$px[match(a,z$age)]))},numeric(1))
    min(1,H[2]/H[1])
  },numeric(1))
  cns<-readxl::read_excel(cfg$census_marital,col_names=FALSE,.name_repair="minimal")
  k<-grep("65\u5c81\u53ca\u4ee5\u4e0a",as.character(cns[[1]]))[1]
  n<-function(j)as.numeric(unlist(cns[k,j],use.names=FALSE));cap20<-1-n(c(7,6))/n(c(4,3))
  sched<-smat;lambda<-numeric(2)
  for(s in 1:2){
    j<-1:7+(s-1)*7;cap<-c(.9958,.9689)[s];target<-c(.5235,.7495)[s];tar20<-c(.6109,.8038)[s]
    eta<-qlogis(pmax(1e-6,pmin(raw[j],cap-1e-6)))
    anchored<-function(z)pmin(cap,plogis(eta+z))
    z<-uniroot(function(z)weighted.mean(anchored(z),n10[j])-target,c(-20,20),tol=1e-12)$root
    start<-anchored(z);b<-weighted.mean(start,n20[j]);pred<-weighted.mean(cummin(cap*(start/cap)^phi[j]),n20[j])
    lambda[s]<-(tar20-b)/(pred-b)
    x<-smat[j,1]+lambda[s]*(smat[j,]-smat[j,1]);x[x>cap20[s]]<-cap20[s]
    sched[j,]<-apply(x,2,cummin)
  }
  list(pop=vb,schedule=sched,lambda=lambda)
}

