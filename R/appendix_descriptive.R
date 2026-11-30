# Purpose: Rebuild denominators, weighted cell summaries and temporal prediction tests.
# Inputs: Reconstructed survey records, county clusters and public demographic schedules.
# Outputs: Table-cell estimates, secondary components and direct percentile intervals.
# Manuscript: Appendix Tables S1-S2, S6, S8-S9, S19-S20, S26-S27, S33 and S40.
appendix_descriptive<-function(aux){
  M<-vapply(0:cfg$n_boot,multiplicity,integer(449));A<-new_accumulator();L<-new_accumulator();H<-new_accumulator()
  put<-function(t,i,j,x,k="value",sparse=FALSE){
    A$put(t,i,j,x[1],k)
    ci<-if(length(x)==1)c(NA,NA)else if(sparse)quantile(x[-1],c(.025,.975),na.rm=TRUE)else interval(x[-1])
    L$put(t,i,j,ci[1],k);H$put(t,i,j,ci[2],k)
  }
  share<-function(x,w,ix,cid){
    ix<-ix[is.finite(x[ix])];if(!length(ix))return(rep(NA_real_,ncol(M)))
    W<-w[ix]*M[cid[ix],,drop=FALSE];colSums(W*x[ix])/colSums(W)
  }
  q<-aux$P;s<-followup_data
  counts<-function(row,col,i,ps){put(0,row,col,length(i),"n");put(0,row,col,length(unique(na.omit(ps[i]))),"psu")}
  for(y in seq_along(cfg$waves)){
    yr<-cfg$waves[y];ix<-which(q$wave_year==yr&q$demo_age>=65)
    counts(1,y,ix,q$analysis_psu)
    ix<-ix[q$id_integrity_flag[ix] %in% c(0,1)&q$demo_sex_canonical[ix] %in% c("male","female")]
    counts(2,y,ix,q$analysis_psu)
    ix<-which(d$wave_year==yr);counts(3,y,ix,d$cluster)
    counts(4,y,ix[!is.na(d$strict[ix])],d$cluster);counts(5,y,complete(yr),d$cluster)
    counts(6,y,intersect(ix,fitsets$strict$ix),d$cluster)
  }
  counts(4,5,which(!is.na(d$strict)),d$cluster);counts(5,5,complete(),d$cluster);counts(6,5,fitsets$strict$ix,d$cluster)
  ix<-which(s$crosssection %in% 1 & !s$died %in% 1 & survey_record_positive(s$w)&s$age>=65)
  counts(1,6,ix,s$psu);ix<-ix[!is.na(s$female[ix]) & s$panel_flag2[ix] %in% FALSE]
  counts(2,6,ix,s$psu);counts(3,6,which(s$eligible65),s$psu)
  for(i in 1:3){a<-list(wf,cw,pf)[[i]];counts(i+3,6,seq_len(nrow(a)),a$cid)}
  proxy<-rep(FALSE,nrow(d))
  for(y in cfg$waves){f<-if(y==2020)"db045"else"db032";q0<-survey_record_read(health_file(y),c("ID",f));j<-which(d$wave_year==y);proxy[j]<-q0[[f]][match(d$id_person[j],q0$ID)] %in% 4}
  for(k in 1:6){
    fresh<-k>=5;care<-k%%2==0
    a<-if(fresh){v<-if(care)aux$w6 else wf;v$child<-v$U%/%2L;v$spouse<-v$U%%2L;v$severity<-v$severity_raw;v}else{
      j<-if(care)complete()else which(!is.na(d$strict));if(k<=2)j<-j[d$wave_year[j]==2020]
      v<-d[j,];v$age<-v$demo_age;v$proxy<-proxy[j];v}
    n<-nrow(a);w<-a$w;mu<-wm(a$age,w);put(1,2,k,n)
    put(1,4,k,mu,"mean");put(1,4,k,sqrt(wm((a$age-mu)^2,w)),"sd")
    cat<-function(i,b){b<-b %in% TRUE;put(1,i,k,sum(b),"n");put(1,i,k,100*wm(b,w),"pct")}
    ag<-pmin((a$age-65)%/%5,4)
    for(i in 0:4)cat(i+5,ag==i)
    cat(10,a$female==1);cat(11,a$urban==1);cat(12,a$partner==1)
    for(i in 0:3)cat(14+i,pmin(3,a$nchildren)==i)
    cat(18,is.na(a$nchildren));if(!fresh)cat(19,a$proxy)
    if(care){for(i in 1:3)cat(20+i,pmin(3,a$severity)==i);cat(25,a$child==1);cat(26,a$spouse==1);cat(27,a$child|a$spouse)}
  }
  src<-read.csv(cfg$kin_single_age);src<-aggregate(count_living~age_focal,subset(src,year==2020),sum)
  i0<-which(d$wave_year==2020 & d$female==1 & d$demo_age<=100 & is.finite(d$nchildren))
  for(j in 1:8){i<-if(j==1)i0 else i0[d$age_group[i0]==ages[j-1]]
    a<-share(d$nchildren,d$w,i,d$cid);b<-wm(src$count_living[match(d$demo_age[i],src$age_focal)],d$w[i])
    put(12,j,1,length(i));put(12,j,2,a,sparse=TRUE);put(12,j,3,b);put(12,j,4,b-a[1])
  }
  for(j in 1:14){i<-which(d$wave_year==2020 & d$cell==j & !is.na(d$partner));row<-j+1+(j>7)
    put(13,row,1,length(i));put(13,row,2,100*wm(d$partner[i],d$w[i]))
    for(k in 1:3)put(13,row,k+2,100*smat[j,c(1,16,31)[k]])
  }
  for(i in 1:7)for(j in 1:7){
    y<-c(1,1,1,16,31,16,31)[j];val<-if(j==1)ks[i,y]else if(j==2)kd[i,y]else if(j<6)(ks+kd)[i,y]else ratio[i,y]
    put(11,i+1,j,val)
  }
  for(row in 1:4){
    a<-if(row==1)base[[1]]$prev else d[i20,]
    v<-switch(row,a$strict,a$child,a$spouse,a$child|a$spouse);p<-list()
    for(j in 1:2){i<-which(a$urban==2-j);p[[j]]<-100*share(v,a$w,i,a$cid);put(25,row,j,p[[j]]);put(25,row,j,length(i),"n")}
    put(25,row,3,p[[1]]-p[[2]])
  }
  std<-cc_cell(grid$age,as.integer(grid$sex=="Female"));ww<-drop(rowsum(h_pop$pop[,1],std));ww<-ww/sum(ww)
  for(j in 1:4){
    a<-if(j==4)wf else wf[wf$source_year==2020+j,];cell<-cc_cell(a$age,a$female)
    for(k in 1:2){v<-if(k==1)a else a[which(a$strict),];put(35,j,k,nrow(v),"n");put(35,j,k,length(unique(v$cid)),"psu")}
    v<-vapply(1:10,function(k)share(a$strict,a$w,which(cell==k),a$cid),numeric(ncol(M)))
    put(35,j,3,100*drop(v%*%ww))
  }
  test<-subset(histmodel,wave_year==2020);train<-subset(histmodel,wave_year<2020)
  MM<-vapply(0:300,multiplicity,integer(449))
  for(z in 1:2){
    t<-if(z==1)test else pf;a<-if(z==1)train else histmodel
    score<-vapply(forms,function(f){
      b<-fit_model(model.matrix(f,a),a$child,a$w)
      loss<-(plogis(model.matrix(f,t)%*%b)-t$child)^2;W<-t$w*MM[t$cid,,drop=FALSE];colSums(W*as.numeric(loss))/colSums(W)
    },numeric(301))
    best<-which.min(score[1,]);for(k in 1:3){
      tt<-c(9,38)[z];i<-c(14,1)[z];put(tt,i,k,score[,k])
      if(k!=best){dif<-score[,k]-score[,best];put(tt,i+1,k,dif[1]);put(tt,i+1,k,sd(dif[-1]),"se")}
    }
  }
  f<-attr(s,"modules");l<-partner_link(s,aux$w6,f,aux$P)
  for(k in 1:2){
    a<-list(d[i20,],aux$w6)[[k]]
    code<-if(k==1)2*a$child+a$spouse else a$U;h11<-if(k==1)aux$health$H11 else a$H11
    la<-if(k==1)aux$partner_age else l$age[match(seq_len(nrow(a)),l$row)]
    ld<-if(k==1)aux$partner_adl else l$strict[match(seq_len(nrow(a)),l$row)]
    for(z in 1:2){ix<-which(if(z==1)code %in% c(1,3)else code==1);j<-2*(k-1)+z;put(56,3,j,length(ix))
      for(v in 1:4)put(56,3+v,j,share(list(la,100*(la>=75),100*(la>=80),100*ld)[[v]],a$w,ix,a$cid))}
    ix<-which(code==0);yy<-if(k==1)rep(2020,nrow(a))else a$source_year;ids<-if(k==1)a$id_person else a$ID
    slots<-paste0("db024_s",1:11);mat<-matrix(NA_real_,nrow(a),11)
    for(y in unique(yy)){z<-survey_record_read(if(k==1)health_file(y)else f[[as.character(y)]][["Health_Status_and_Functioning"]],c("ID",slots))
      jj<-which(yy==y);mat[jj,]<-as.matrix(z[match(ids[jj],z$ID),slots])}
    gr<-ifelse(!h11,4,ifelse(rowSums(mat[,6:10]>0,na.rm=TRUE)>0,1,ifelse(rowSums(mat[,c(2,4,5)]>0,na.rm=TRUE)>0,2,ifelse(mat[,11] %in% 11,3,4))))
    for(z in 1:5){v<-if(z==5)!h11 else gr==z;put(57,z,k,sum(v[ix]));put(57,z,k+2,100*share(v,a$w,ix,a$cid))}
  }
  seqs<-list(seq_along(aux$five_i),which(aux$route));cnt<-lapply(seqs,function(i)sort(unique(aux$kcounty[i])))
  paths<-vapply(1:2,function(i)tempfile(tmpdir=cfg$private_work_dir,fileext=".csv"),character(1))
  exe<-cfg$python;if(is.null(exe)||!nzchar(exe))exe<-"python"
  status<-system2(exe,c(shQuote("scripts/county_weights.py"),cfg$seed+6L,cfg$n_boot,shQuote(paths[1]),length(cnt[[1]]),shQuote(paths[2]),length(cnt[[2]])))
  stopifnot(status==0)
  for(k in 1:2){ix<-seqs[[k]];j<-aux$five_i[ix];ct<-as.matrix(read.csv(paths[k],header=FALSE))
    W<-d$w[j]*cbind(1,t(ct)[match(aux$kcounty[ix],cnt[[k]]),,drop=FALSE])
    a<-aux$adl[ix];u<-2*d$child[j]+d$spouse[j]
    for(z in 1:3){v<-function(x)list(x%%2L,x%/%2L,x>0)[[z]];avg<-function(x)100*colSums(W*v(x))/colSums(W)
      p<-avg(a);q<-avg(u);row<-z+1+4*(k-1);put(24,row,1,p[1]);put(24,row,2,q[1]);put(24,row,3,q-p)}
  }
  for(i in 1:3){
    end<-c(2018,2020,2023)[i];v<-which(trend_data$yr<=end);x<-trend_data[v,];st<-cluster_fit_stats(x,x$y,trend_X[v,,drop=FALSE])
    val<-vapply(seq_len(ncol(M)),function(j)exp(tail(cluster_fit_fit(st,M[,j]),1)),numeric(1));put(29,i,2,val)
  }
  for(i in 1:3){p<-subset(edu_population,year==c(2020,2035,2050)[i] & scenario==2)
    v<-tapply(p$population_thousands,p$edu,sum);for(j in 1:4)put(50,7+i,j,(100*v/sum(v))[j])}
  put(42,3,1,nrow(histmodel))
  for(i in 1:2)put(13,-1,i,aux$alt$lambda[i],"rescaling")
  put(22,-1,1,sum(aux$severe[which(d$wave_year==2020)],na.rm=TRUE),"severe_cases")
  put(22,-1,2,sum(aux$severe & complete.cases(d[c("child","spouse")]),na.rm=TRUE),"severe_cases")
  put(50,-1,1,nrow(edu_design[[1]]$q),"known_education")
  put(33,-1,1,nrow(aux$history50),"age50_observations")
  put(24,-1,1,length(aux$five_i),"all_tasks");put(24,-1,2,sum(aux$route),"complete_tasks")
  for(i in 1:5)put(9,-1,i,c(nrow(train),nrow(test),sum(test$ndaughters>=1),sum(test$nsons>=1),length(unique(histmodel$cid)))[i],"model_sample")
  cell_estimates(A$get(),L$get(),H$get())
}

