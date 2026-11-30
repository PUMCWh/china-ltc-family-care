# Purpose: Construct analytic subsets and shared keys for the supplementary estimates.
# Inputs: Rebuilt surveys, harmonized child counts and release workbooks.
# Outputs: In-memory model designs and paired resampling indices.
# Manuscript: Appendix Tables S1-S41.
table_numbers<-c(1,2,3,3,4,4,5,5,5,6,7,8,8,9,10,11,12,13,14,15,16,17,18,18,19,20,21,21,22,22,23,24,24,25,25,26,26,27,27,28,28,28,29,30,30,31,32,33,34,35,36,37,38,38,39,39,40,40,40,41,41)
subkeys<-paste0("S",table_numbers,".",ave(seq_along(table_numbers),table_numbers,FUN=seq_along))
new_accumulator<-function(named=TRUE){
  parts<-list()
  list(put=function(t,i,j,v,k="value"){
    if(!length(v))return()
    v<-as.numeric(v)
    if(named)names(v)<-rep_len(paste(subkeys[t+1],i+1,j+1,k,sep="|"),length(v))
    parts[[length(parts)+1L]]<<-v
  },get=function()unlist(parts,use.names=named))
}
interval<-function(v){if(all(is.finite(v)))as.numeric(quantile(v,c(.025,.975)))else rep(NA_real_,2)}
cell_estimates<-function(point,lo=NA_real_,hi=NA_real_){
  z<-do.call(rbind,strsplit(names(point),"|",fixed=TRUE))
  data.frame(panel=z[,1],row=as.integer(z[,2]),column=as.integer(z[,3]),component=z[,4],
    estimate=unname(point),lower=as.numeric(lo),upper=as.numeric(hi))
}
joint_vector<-function(code,w) vapply(0:3,function(i)weighted.mean(code==i,w),numeric(1))
model_children<-function(a,formula,interaction=FALSE){
  a<-a[which(a$nchildren>=1 & complete.cases(a[c("female","age","urban","partner","severity","child","spouse")])),]
  a$age10<-(a$age-75)/10;a$young<-as.integer(a$age<65);a$wave<-factor(a$year);a$last<-as.integer(a$year==max(a$year))
  a$cg<-factor(pmin(a$nchildren,3),1:3)
  a$union<-as.integer(a$child|a$spouse)
  make<-function(g,yr=NULL){a$cg[]<-as.character(g);if(!is.null(yr)){a$wave[]<-as.character(yr);a$last[]<-as.integer(yr==max(a$year))};model.matrix(formula,a)}
  list(a=a,X=model.matrix(formula,a),cs=if(interaction)lapply(sort(unique(a$year)),function(y)lapply(c(1,3),make,yr=y))else lapply(1:3,make))
}
adjust_children<-function(obj,m,g,inter=FALSE){
  a<-obj$a;w<-a$w*m[a$cid];b<-fit_model(obj$X,a[[g]],w)
  if(inter){
    v<-vapply(obj$cs,function(cs)100*wm(plogis(cs[[1]]%*%b)-plogis(cs[[2]]%*%b),w),numeric(1))
    h<-seq_len(length(v)-1);old<-weighted.mean(v[h],as.numeric(tapply(w,a$wave,sum))[h]);return(c(old,tail(v,1),tail(v,1)-old))
  }
  pp<-lapply(obj$cs,function(X)100*as.numeric(plogis(X%*%b)))
  val<-function(i)vapply(pp,function(z)weighted.mean(z[i],w[i]),numeric(1))
  if("young" %in% all.vars(attr(obj$X,"terms")) || "young" %in% colnames(obj$X))
    return(list(low=val(which(a$young==1)),high=val(which(a$young==0))))
  val(seq_along(w))
}
health_file<-function(y)file.path(dirname(cfg$demographics[[as.character(y)]]),"Health_Status_and_Functioning.dta")
auxiliary_inputs<-function(){
  P<-as.data.frame(arrow::read_parquet(cfg$historical_panel));ix<-which(h_panel_ok(P)&P$wave_year %in% cfg$waves&P$demo_age>=50&P$strict_after&complete.cases(P[c("care_from_child_family","care_from_spouse")]))
  p<-P[ix,];h<-data.frame(ID=p$id_person,year=p$wave_year,age=p$demo_age,w=p$analysis_weight,cid=match(p$analysis_psu,h_frame),female=as.integer(p$demo_sex_canonical=="female"),partner=ifelse(p$fam_spouse_alive %in% 0:1,p$fam_spouse_alive,NA),urban=p$demo_urban,severity=rowSums(p[survey_record_adl]>=2,na.rm=TRUE),child=p$care_from_child_family,spouse=p$care_from_spouse,nchildren=p$fam_n_children_alive,nsons=p$fam_n_sons_alive,ndaughters=p$fam_n_daughters_alive)
  stopifnot(!anyNA(h$cid))
  cases<-followup_data[which(followup_data$eligible65 & followup_data$strict & followup_data$observed),]
  w6<-function(rule)data.frame(ID=cases$ID,year=2021,age=cases$age,w=cases$w,cid=cases$cid,female=cases$female,partner=cases$partner,urban=cases$urban,severity=cases$severity_raw,child=cases[[rule]]%/%2L,spouse=cases[[rule]]%%2L,nchildren=cases$nchildren,nsons=cases$nsons,ndaughters=cases$ndaughters)
  short<-~cg+age10+I(age10^2)+female+partner+urban+severity
  cross<-~cg+wave+I(last*(cg=="2"))+I(last*(cg=="3"))+age10+I(age10^2)+female+partner+urban+severity
  childmods<-list()
  for(k in c("all","baseline")){
    a<-if(k=="all")h else subset(h,year==2020)
    f<-update(short,~.+young+cg:young);ff<-short
    if(k=="all"){f<-update(f,~.+wave);ff<-update(ff,~.+wave)}
    childmods[[paste0(k,"_age")]]<-model_children(a,f);childmods[[k]]<-model_children(a,ff)
  }
  older<-subset(h,age>=65);hh<-subset(P,wave_year==2020L);hhpre<-base[[1]]$prev
  c6<-w6("U");oldcount<-hh$fam_n_children_alive[match(c6$ID,hh$id_person)]
  keep<-list(all=rep(TRUE,nrow(c6)),stable=is.na(oldcount)|oldcount==c6$nchildren,prior=c6$ID %in% hhpre$id_person,
    early=cases$source_year==2021L,late=cases$source_year>2021L)
  for(k in names(keep))childmods[[paste0("follow_",k)]]<-model_children(c6[which(keep[[k]]),],short)
  childmods$follow_lower<-model_children(w6("L"),short)
  childmods$base65<-model_children(subset(older,year==2020),short)
  childmods$interU<-model_children(rbind(older,w6("U")),cross,TRUE)
  childmods$interL<-model_children(rbind(older,w6("L")),cross,TRUE)
  five<-rowSums(p[survey_record_adl[1:5]]>=2,na.rm=TRUE);old5<-h[which(h$age>=65&five>0),];old5$severity<-five[which(h$age>=65&five>0)]
  five6<-rowSums(cases[sprintf("db%03d",seq(1,9,2))]>=3,na.rm=TRUE)
  c5<-c6[five6>0,];c5$severity<-five6[five6>0]
  childmods$interFive<-model_children(rbind(old5,c5),cross,TRUE)
  k<-match(c6$ID,cases$ID)
  q<-base[[1]]$care;rv<-health_wave_health(health_file(2020),FALSE);r<-rv[match(q$id_person,rv$ID),];stopifnot(!anyNA(r$ID))
  g<-split(hh$id_person,hh$id_household)
  partner<-vapply(seq_len(nrow(q)),function(i){if(!q$partner[i] %in% 1)return(NA_character_);v<-setdiff(g[[hh$id_household[match(q$id_person[i],hh$id_person)]]],q$id_person[i]);if(length(v)==1)v else NA_character_},character(1))
  j<-match(partner,hh$id_person)
  rel<-c("son","dau");hz<-survey_record_read(cfg$harmonized_children,c("ID",unlist(lapply(2:4,function(x)paste0("h",x,rel)))))
  hzq<-histmodel
  for(y in 1:3){ii<-which(hzq$wave_year==cfg$waves[y]);k<-match(hzq$id_person[ii],hz$ID)
    for(v in 1:2){z<-as.numeric(hz[[paste0("h",y+1,rel[v])]][k]);good<-!is.na(z);hzq[[c("nsons","ndaughters")[v]]][ii[good]]<-z[good]}}
  hm<-h[which(complete.cases(h[c("age","female","urban","partner","severity","nsons","ndaughters")]) & h$nsons>=0 & h$ndaughters>=0),];hm$age10<-(hm$age-75)/10
  county<-sort(unique(substr(h_frame,1,6)));stopifnot(length(county)==150L)
  iadl<-c("iadl_housework","iadl_cooking","iadl_shopping","iadl_phone","iadl_medication","iadl_money")
  path<-file.path(dirname(cfg$historical_panel),"data/processed/charls_panel_long_sources.parquet")
  pp<-as.data.frame(arrow::read_parquet(path,col_select=tidyselect::all_of(c("id_person","wave_year","id_county",iadl))))
  ii<-which(d$wave_year==2013 & rowSums(d[survey_record_adl[1:5]]>=2,na.rm=TRUE)>0)
  flags<-paste0("db",c("010","011","012","013","014","016","017","018","035","020","019"),"_w2")
  f<-health_file(2013);names0<-names(haven::read_dta(f,n_max=0));hhf<-grep("^db022_w2_(1|5|9)_[0-9]+_s[0-9]+$",names0,value=TRUE)
  rr<-survey_record_read(f,c("ID",hhf,flags));rr<-rr[match(d$id_person[ii],rr$ID),]
  lab<-vapply(rr[hhf],function(v)trimws(sub(".*\\?","",attr(v,"label"))),character(1))
  chans<-ifelse(tolower(lab)=="spouse",1L,ifelse(grepl("FLChildName|Grandson|Granddaughter",lab,ignore.case=TRUE),2L,0L))
  jj<-match(key_check_key(d$id_person[ii],2013),key_check_key(pp$id_person,pp$wave_year))
  dif<-cbind(d[ii,survey_record_adl[1:5]],pp[jj,iadl]);route<-rep(TRUE,length(ii));adl<-integer(length(ii))
  for(l in 1:3){
    vars<-hhf[startsWith(hhf,paste0("db022_w2_",c(1,5,9)[l],"_"))];ik<-list(1:5,6:10,11)[[l]]
    mat<-as.matrix(dif[ik]);hs<-as.matrix(rr[flags[ik]])
    event<-rowSums(!is.na(rr[vars]))>0;yes<-rowSums(hs==1,na.rm=TRUE)>0
    known<-apply(mat==0 | (mat>0 & matrix(hs %in% 1:2,nrow(hs))),1,function(z)all(z %in% TRUE))
    route<-route&known&(yes==event)
    if(l==1)adl<-(rowSums(!is.na(rr[intersect(vars,hhf[chans==1])]))>0)+2*(rowSums(!is.na(rr[intersect(vars,hhf[chans==2])]))>0)
  }
  stopifnot(length(ii)==596L,sum(route)==462L)
  list(P=P,hist=h,childmods=childmods,w6=cases,health=r,partner_age=hh$demo_age[j],partner_adl=hh$strict_after[j],
    history50=hm,hz=hzq,county=match(substr(d$cluster,1,6),county),five_i=ii,adl=adl,route=route,kcounty=pp$id_county[jj])
}

