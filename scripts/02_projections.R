# Purpose: Estimate care need and family care for each demographic scenario.
# Inputs: Survey samples and frozen demographic schedules.
# Outputs: National projections, age-sex distributions, thresholds and planning contrasts.
# Manuscript: Table; Figures 1, 3, 4; Appendix Tables S10-S15, S29-S32 and S38-S39.
write.csv <- function(x,file,...){
  if(is.data.frame(x))for(j in which(vapply(x,is.double,logical(1)))){
    a<-x[[j]];x[[j]]<-ifelse(is.na(a),NA_character_,sprintf("%.17g",a))
  }
  utils::write.csv(x,file=file,...)
}
multiplicity <- function(b) {
  if (!b) return(rep(1L,449L))
  set.seed(cfg$seed+b)
  tabulate(sample.int(449L,449L,replace=TRUE),449L)
}
design_hist <- lapply(forms,model.matrix,data=histmodel)
pooled_model <- rbind(histmodel[c("age10","female","partner","urban","severity","nsons","ndaughters","cid","w","child")],
 pf[c("age10","female","partner","urban","severity","nsons","ndaughters","cid","w","child")])
design_pooled <- model.matrix(forms$log_count,pooled_model)
design_follow <- model.matrix(forms$log_count,pf)
trend_data <- rbind(data.frame(age=hist$age,female=hist$female,w=hist$w,cid=hist$cid,y=hist$strict,yr=hist$wave_year),
  data.frame(age=wf$age,female=wf$female,w=wf$w,cid=wf$cid,y=wf$strict,yr=wf$source_year))
trend_X <- cbind(smooth_X(trend_data$age,trend_data$female),trend_data$yr-2020)
child_meta <- child_profile_fig_prep()
trend <- function(i,m,end,old=NULL) {
  v<-trend_data[i,]; cf<-fit_model(trend_X[i,,drop=FALSE],v$y,v$w*m[v$cid])
  g<-if(is.null(old))rep(TRUE,72)else (grid$age>=80)==old
  P<-function(y) weighted.mean(plogis(cbind(h_pop$design[g,,drop=FALSE],y-2020L)%*%cf),h_pop$pop[g,1])
  (P(end)/P(2013))^(1/(end-2013))-1
}
calc <- function(b,meta=FALSE){
  m<-multiplicity(b); w<-histmodel$w*m[histmodel$cid]
  co<-lapply(design_hist,fit_model,y=histmodel$child,w=w)
  override_f<-fit_model(design_follow,pf$child,pf$w*m[pf$cid])
  override_p<-fit_model(design_pooled,pooled_model$child,pooled_model$w*m[pooled_model$cid])
  acc<-list()
  add<-function(section,baseline,sc,yr,measure,value,group="65+",sex="All"){
    acc[[length(acc)+1L]]<<-if(meta)data.frame(section,baseline,scenario=sc,year=yr,measure,age_group=group,sex,
      estimate=unname(as.numeric(value)))else as.numeric(value)
  }
  allix<-seq_len(nrow(trend_data)); rr<-trend(allix,m,2023)
  for(model_name in names(co)){
    bb<-co[[model_name]]
    add("child_model","historical",model_name,2020,names(bb),bb)
    if(model_name!="no_count")for(variable in c("nsons","ndaughters")){
      jj<-which(histmodel$wave_year==2020 & histmodel[[variable]]>=1)
      h<-histmodel[jj,];h[[variable]]<-h[[variable]]-1
      eff<-plogis(model.matrix(forms[[model_name]],h)%*%bb)-plogis(design_hist[[model_name]][jj,,drop=FALSE]%*%bb)
      add("child_ame","historical",model_name,2020,paste0("remove_one_",variable),100*weighted.mean(eff,w[jj]))
    }
  }
  for(tt in c("pooled_refit","followup_refit")){
    bb<-if(tt=="pooled_refit")override_p else override_f
    add("child_model",tt,"log_count",2021,names(bb),bb)
  }
  j<-child_meta$i; ww<-d$w*m[d$cid]
  for(n in c("child","union")){
    y<-if(n=="child")d$child[j]else as.numeric(d$child[j]|d$spouse[j])
    cf<-fit_model(child_meta$X,y,ww[j])
    val<-vapply(child_meta$Xnew,function(X)100*weighted.mean(plogis(X%*%cf),ww[j]),numeric(1))
    add("adjusted_care","main_2020",c("1","2","3plus"),2020,n,val)
  }
  for(h in c("with_partner","without_partner"))for(g in c("1","2","3plus")){
    i<-i20[which(d$partner[i20]==as.integer(h=="with_partner") & child_meta$cg[i20]==g)]
    val<-vapply(0:3,function(k)100*weighted.mean(2*d$child[i]+d$spouse[i]==k,ww[i]),numeric(1))
    add("care_sources",h,g,2020,labels,val)
  }
  for(y in cfg$waves){
    i<-complete(y);vs<-list(child=d$child[i],spouse=d$spouse[i],union=d$child[i]|d$spouse[i])
    add("care_by_wave","observed","",y,names(vs),100*vapply(vs,weighted.mean,numeric(1),w=ww[i]))
  }
  for(rule in c("U","L")){
    v<-cw[[rule]];vs<-list(child=v%/%2L,spouse=v%%2L,union=v>0)
    add("care_by_wave",rule,"",2021,names(vs),100*vapply(vs,weighted.mean,numeric(1),w=cw$w*m[cw$cid]))
  }
  r20<-trend(which(trend_data$yr<=2020),m,2020)
  for(y in c(2018,2020,2023)){
    ix<-which(trend_data$yr<=y)
    for(g in c("65+","65-79","80+")){
      old<-if(g=="65+")NULL else g=="80+"
      if(y==2018 && !is.null(old))next
      idx<-if(is.null(old))ix else ix[(trend_data$age[ix]>=80)==old]
      add("trend","charls","",y,"annual_relative_change",100*if(y==2023 && is.null(old))rr else trend(idx,m,y,old),g)
    }
  }
  for(tag in c("main_2020","followup","pooled_2013_2020","updated_response","followup_response")){
    scs<-if(tag %in% c("updated_response","followup_response"))"survey-estimated" else scenarios
    z<-base[[if(tag=="followup")"followup" else "main_2020"]]
    if(tag=="pooled_2013_2020"){
      ww<-d$w*m[d$cid]
      N<-smooth_need(ww,d$strict,h_prevalence_ix("2013-2020"),h_pop)
      model<-h_setup(ww,N,response_ctx(ww,co),"2013-2020")
    }else{
      k<-baseline_projection_fit(z,m,co,switch(tag,updated_response=override_p,followup_response=override_f,NULL))
    }
    if(tag %in% c("main_2020","followup")){
      eq<-edu_design[[tag]]; bb<-fit_model(eq$X,eq$q$strict,eq$q$w*m[eq$q$cid])
      eprev<-matrix(educ_predict(matrix(bb,ncol=1),"gradient"),72,4)
      emult<-educ_mult(edu_array,eprev,z$yr)
      bv<-fit_model(z$X,z$prev$strict,z$prev$w*m[z$prev$cid])
      esingle<-as.numeric(plogis(h_pop$design%*%bv))*emult
      ne<-rowsum(z$pop*esingle,h_pop$group)
      pp<-drop(crossprod(h_pop$pop[,1],esingle))
      dy<-diff(range(z$yr))
      extreme<-sum(h_pop$pop[,1]*eprev[,4])/sum(h_pop$pop[,1]*rowSums(eprev*edu_array[,,match(z$yr[1],years)]))
      add("education",tag,"",2050,c("OR_E4","r_edu","r_extreme"),
          c(exp(tail(bb,1)),100*((tail(pp,1)/pp[1])^(1/dy)-1),100*(extreme^(1/dy)-1)))
    }
    if(tag %in% c("main_2020","followup","pooled_2013_2020")){
      v<-if(tag=="pooled_2013_2020")hist else z$prev
      wa<-v$w*m[v$cid]; baseline_year<-z$yr[1]
      a<-v$age;if(is.null(a))a<-v$demo_age
      b<-fit_model(smooth_X(a,v$female),v$strict,wa)
      pred<-100*as.numeric(plogis(h_pop$design%*%b))
      add("age_prevalence",tag,"smoothed_single_age",baseline_year,"prevalence",pred,as.character(grid$age),as.character(grid$sex))
      groups<-match(paste(ifelse(v$female==1,"Female","Male"),y_band(a)),paste(keys$sex,keys$age_group))
      obs<-vapply(1:14,function(i)weighted.mean(100*v$strict[groups==i],wa[groups==i]),numeric(1))
      hp<-h_pop$pop[,match(baseline_year,years)]
      fitted<-as.numeric(rowsum(pred*hp,h_pop$group)/rowsum(hp,h_pop$group))
      add("age_prevalence",tag,"observed",baseline_year,"prevalence",obs,keys$age_group,keys$sex)
      add("age_prevalence",tag,"smoothed_cell",baseline_year,"prevalence",fitted,keys$age_group,keys$sex)
      add("age_prevalence",tag,"sample",baseline_year,"respondents",tabulate(groups,14),keys$age_group,keys$sex)
    }
    for(sc in scs){
      pooled<-tag=="pooled_2013_2020"
      o<-if(pooled)linked_out(model,"E",sc,"linked")else coverage_mix_mix(k$N,k$cp[[sc]],k$cu[[sc]],k$pi,k$q,k$r)
      yr<-z$yr; end<-length(yr); a<-annual(o)
      for(n in c("N_need","N_need_comm","F_family","U_family","family_coverage"))
        add("annual",tag,sc,yr,n,a[,n]*if(n=="family_coverage")100 else 1e-6)
      if(tag %in% c("main_2020","followup")){
        for(v in c("education_projection","historical_trend_projection")){
          nt<-if(v=="education_projection")ne else sweep(o$N_need,2,(1+r20)^(yr-yr[1]),"*")
          nc0<-need_comm(nt)
          for(n in c("N_need","U_family","family_coverage")){
            vals<-switch(n,N_need=colSums(nt)/1e6,U_family=colSums(nc0*(1-o$Cov_fam))/1e6,
              family_coverage=100*colSums(nc0*o$Cov_fam)/colSums(nc0))
            add(v,tag,sc,yr,n,vals)
          }
        }
        nt<-sweep(o$N_need,2,(1+rr)^(yr-yr[1]),"*");nc<-need_comm(nt)
        for(n in c("N_need","U_family","family_coverage")){
          val<-switch(n,N_need=colSums(nt)/1e6,U_family=colSums(nc*(1-o$Cov_fam))/1e6,
            family_coverage=100*colSums(nc*o$Cov_fam)/colSums(nc))
          add("trend_projection",tag,sc,yr,n,val)
        }
      }
      u<-a[,"U_family"];nc<-a[,"N_need_comm"]
      add("planning",tag,sc,2050,c("restore_rate","restore_number"),
        pmax(0,c(u[end]-nc[end]*u[1]/nc[1],u[end]-u[1]))/1e6)
      sh<-if(pooled)link_dec(model,"E",sc,"linked")else baseline_projection_shap(k,sc)[end,]
      add("decomposition",tag,sc,2050,names(sh),sh/1e6)
      for(n in c("N_need","U_family")){
        A<-o[[n]]; old<-keys$age_group %in% tail(ages,4)
        add("composition",tag,sc,yr[c(1,end)],paste0(n,"_pct_80plus"),100*colSums(A[old,c(1,end)])/colSums(A[,c(1,end)]))
      }
      add("composition",tag,sc,2050,"women_pct",100*sum(o$U_family[keys$sex=="Female",end])/u[end])
      for(low in c(65,85)){
        j<-which(keys$sex=="Female" & rep(seq(65,95,5),2)>=low)
        add("composition",tag,sc,2050,paste0("women_",low,c("_share","_outside")),
          100*c(sum(o$U_family[j,end])/u[end],sum(o$U_family[j,end])/sum(o$N_need_comm[j,end])))
      }
      add("age_sex",tag,sc,2050,"U_family",o$U_family[,end]/1e6,keys$age_group,keys$sex)
      add("age_sex",tag,sc,2050,"outside_family_pct",100*(1-o$Cov_fam[,end]),keys$age_group,keys$sex)
      if(!pooled){
        single<-plogis(h_pop$design%*%fit_model(z$X,z$prev$strict,z$prev$w*m[z$prev$cid]))
        if(tag %in% c("main_2020","followup","followup_response")){
          rates<-seq(-6,2,by=.25)
          for(rp in rates){
            an<-rowsum(z$pop[,end]*pmin(1,as.numeric(single)*(1+rp/100)^(2050-yr[1])),h_pop$group)
            nu<-sum(an*(1-o$Cov_fam[,end]))*max(0,1-2530000/sum(an))/1e6
            add("rate_grid",tag,sc,2050,c("N_need","U_family"),c(sum(an)/1e6,nu),as.character(rp))
          }
        }
        for(tgt in 1:2){
          f<-function(r){
            an<-rowsum(z$pop[,end]*pmin(1,as.numeric(single)*(1+r)^(2050-yr[1])),h_pop$group)
            sum(an*(1-o$Cov_fam[,end]))*max(0,1-2530000/sum(an))/1e6-tgt*u[1]/1e6
          }
          root<-if(f(-.15)<=0 && f(.05)>=0)uniroot(f,c(-.15,.05),tol=1e-12)$root else NA_real_
          add("threshold",tag,sc,2050,paste0("breakeven_k",tgt),100*root)
        }
      }
    }
  }
  if(meta)do.call(rbind,acc)else unlist(acc,use.names=FALSE)
}
run_projections <- function(){
  o<-calc(0,TRUE)
  cl<-parallel::makePSOCKcluster(min(cfg$workers,cfg$n_boot),rscript_args="--vanilla")
  on.exit(parallel::stopCluster(cl))
  parallel::clusterCall(cl,function(x) { .libPaths(x); NULL },.libPaths())
  parallel::clusterExport(cl,ls(.GlobalEnv,all.names=FALSE),envir=.GlobalEnv)
  z<-parallel::parLapplyLB(cl,seq_len(cfg$n_boot),calc)
  mat<-do.call(cbind,z)
  stopifnot(nrow(mat)==nrow(o))
  ci<-t(apply(mat,1,function(x)if(all(is.finite(x)))quantile(x,c(.025,.975),names=FALSE)else c(NA,NA)))
  o$lower<-ci[,1];o$upper<-ci[,2]
  for(k in unique(o$section))write.csv(subset(o,section==k),file.path("results",paste0(k,".csv")),row.names=FALSE,na="")
  write.csv(subset(o,section=="adjusted_care"),"results/figure_data/figure2A.csv",row.names=FALSE)
  write.csv(subset(o,section=="care_sources"),"results/figure_data/figure2B.csv",row.names=FALSE)
  write.csv(subset(o,section=="care_by_wave"),"results/figure_data/appendix_figureS3.csv",row.names=FALSE)
  write.csv(subset(o,section=="age_prevalence"),"results/figure_data/appendix_figureS2.csv",row.names=FALSE)
  for(item in list(c("figure1","main_2020","annual","trend_projection"),c("figure4","main_2020","planning"),
    c("appendix_figureS5","pooled_2013_2020","annual"),c("appendix_figureS6","pooled_2013_2020","age_sex"),
    c("appendix_figureS7","pooled_2013_2020","planning"),c("appendix_figureS9","followup","annual","trend_projection"),
    c("appendix_figureS10","main_2020","age_sex")))
    write.csv(o[o$baseline==item[2]&o$section %in% item[-(1:2)],],file.path("results/figure_data",paste0(item[1],".csv")),row.names=FALSE,na="")
}
run_projections()

