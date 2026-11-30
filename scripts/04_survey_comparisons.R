# Purpose: Compare prevalence trends within each survey using a common five-item definition.
# Inputs: Authorised original CLASS and CLHLS cross-sections and the two CHARLS analysis samples.
# Outputs: Age-specific prevalence, annual changes and within-survey differences.
# Manuscript: Figure 3A and Appendix Tables S33-S35.
source("R/survey_functions.R")
cc_b <- cfg$n_boot; cc_seed <- cfg$seed
wpop <- data.frame(age=grid$age,female=as.integer(grid$sex=="Female"),p=h_pop$pop[,1]/sum(h_pop$pop[,1]))
read_wave <- function(survey,y,path) {
  if(!file.exists(path))stop("Survey file not found: ",survey," ",y)
  num <- function(x)as.numeric(x)
  if(survey=="CLASS"){
    age <- switch(as.character(y),"2014"="age","2016"="a2_1_open","2018"="a2__1__open","A2_1_open")
    sex <- if(y==2014)"a01" else if(y<=2018)"a1" else "A1"
    items <- if(y==2014)sprintf("b04%02d",c(3,4,5,10,9))else paste0(if(y<=2018)"b4_"else"B4_",c(3,4,5,10,9))
    vars<-c(age,sex,items)
  }else{
    age<-if(y==2021)"age"else"trueage";sex<-if(y==2021)"sex"else"a1"
    yr<-if(y==2021)"year"else"yearin"; wt<-paste0("w_",y)
    items<-paste0("e",c(1,2,3,4,6));vars<-c(age,sex,yr,wt,"a51","prov",items)
  }
  a<-if(tolower(tools::file_ext(path))=="dta")haven::read_dta(path,col_select=tidyselect::all_of(vars))else
    haven::read_sav(path,col_select=tidyselect::all_of(vars),user_na=TRUE)
  vals<-as.matrix(data.frame(lapply(a[items],num))); vals[!(vals %in% 1:3)]<-NA
  v<-as.numeric(rowSums(vals>=2,na.rm=TRUE)>0);v[rowSums(!is.na(vals))==0]<-NA
  ag<-num(a[[age]]); sx<-num(a[[sex]])
  ag<-if(survey=="CLASS" && y!=2014)y-ag else ag
  if(survey=="CLASS"){w<-rep(1,nrow(a));scope<-rep(TRUE,nrow(a));yy<-rep(y,nrow(a))}else{
    yy<-num(a[[yr]]);yy[is.na(yy)]<-as.numeric(names(which.max(table(yy))))
    w<-num(a[[wt]]);scope<-num(a$prov) %in% c(11:15,21:23,31:37,41:46,50:51,61) &
      !(num(a$a51) %in% 3)
  }
  z<-data.frame(age=ag,female=match(sx,1:2)-1L,year=as.integer(y),actual_year=yy,w=w,y=v)
  z[which(scope & ag>=65 & ag<=125 & is.finite(w) & w>0 & !is.na(v)),]
}
survey_summary <- function(z,m,survey) {
  if(is.null(z))return(NULL)
  ci<-t(apply(m[,-1,drop=FALSE],1,function(x)if(all(is.finite(x)))quantile(x,c(.025,.975),names=FALSE)else c(NA,NA)))
  data.frame(survey,definition=z$scenario,window=z$prevalence_anchor,year=z$year,age_group=z$age_group,measure=z$measure,n=z$n_unweighted,
    cases=z$n_event,estimate=m[,1],lower=ci[,1],upper=ci[,2])
}
external_results<-list()
for(s in c("CLASS","CLHLS")){
  paths<-cfg[[tolower(s)]]
  stopifnot(length(paths)==5,!anyDuplicated(names(paths)))
  q<-lapply(names(paths),function(yy)survey_window_prepare(read_wave(s,as.integer(yy),paths[[yy]])))
  names(q)<-names(paths)
  for(full in c(TRUE,FALSE)){
    obj<-survey_age_ext(q,s,full,wpop)
    external_results<-c(external_results,list(survey_summary(obj$t,obj$td,s),survey_summary(obj$p,obj$pd,s)))
  }
}
histq<-data.frame(age=hist$age,female=hist$female,wave=hist$wave_year,source_year=hist$wave_year,
  strict=hist$strict,w=hist$w,cid=hist$cid)
wq<-data.frame(age=wf$age,female=wf$female,wave=2021L,source_year=wf$source_year,strict=wf$strict,w=wf$w,cid=wf$cid)
five<-function(q,mat,cut){
  ok<-rowSums(!is.na(mat))>0
  q$strict<-rowSums(mat>=cut,na.rm=TRUE)>0
  q[ok,]
}
witems<-sprintf("db%03d",seq(1,9,2))
wraw<-followup_data[c("eligible65","strict",witems)]
wk<-which(wraw$eligible65 & !is.na(wraw$strict))
stopifnot(length(wk)==nrow(wq))
for(def in c("five","six")){
  q<-if(def=="six")rbind(histq,wq)else rbind(five(histq,hist[survey_record_adl[1:5]],2),five(wq,wraw[wk,witems],3))
  for(full in c(TRUE,FALSE)){
    obj<-survey_age_char(q,def,full,wpop,draws)
    external_results<-c(external_results,list(survey_summary(obj$t,obj$td,"CHARLS"),survey_summary(obj$p,obj$pd,"CHARLS")))
  }
}
out<-do.call(rbind,external_results)
write.csv(out,"results/survey_comparisons.csv",row.names=FALSE,na="")

