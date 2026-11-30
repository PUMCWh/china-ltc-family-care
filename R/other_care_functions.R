# Purpose: Link helping spouses and estimate care gradients within each external survey.
# Inputs: Original survey files and the harmonized analysis samples.
# Outputs: Within-survey, wave-specific and pooled standardized estimates.
# Manuscript: Appendix Tables S40 and S41.
partner_link<-function(s,a,f,panel){
  t<-lapply(2021:2023,function(y){
    z<-f[[as.character(y)]]
    dm<-survey_record_read(z[["Demographics"]],c("ID","householdID","ba004","ba004_1","ba004_2","ba004_3",
      "ba005","ba006_1","ba006_2","ba006_3","ba007","zrbirthyear"))
    health<-health_wave_health(z[["Health_Status_and_Functioning"]],TRUE)
    p<-s[s$source_year==y&(s$demog_present|s$health_present),c("ID","hh","age","strict")]
    names(p)[2]<-"householdID"
    u<-unique(rbind(dm[c("ID","householdID")],health[c("ID","householdID")],p[c("ID","householdID")]))
    stopifnot(!anyDuplicated(u$ID))
    h<-split(u$ID,u$householdID)
    j<-which(a$partner %in% 1L&a$source_year==y)
    cand<-lapply(j,function(i)setdiff(h[[a$hh[i]]],a$ID[i]))
    n<-lengths(cand)
    other<-vapply(cand,function(q)if(length(q)==1L)q else NA_character_,character(1))
    k<-match(other,p$ID)
    old<-!is.na(k);found<-!is.na(other);raw<-found&!old
    dep<-p$strict[k];age<-p$age[k]
    if(any(raw)){
      r<-which(raw)
      dep[r]<-health$strict_raw[match(other[r],health$ID)]
      dates<-survey_record_read(f[["2023"]][["Sample_Infor"]],c("ID","res_wave","iyear","imonth"))
      d<-dates[match(other[r],dates$ID),]
      same<-which(d$res_wave==y&d$iyear==y&d$imonth %in% 1:12)
      if(length(same)){
        rr<-r[same]
        jj<-match(other[rr],panel$id_person)
        hh<-dm[match(other[rr],dm$ID),]
        birth<-followup_roster_birth(cbind(hh,iyear=d$iyear[same]),is.na(jj))
        age[rr]<-h_completed_age(d$iyear[same],d$imonth[same],
          ifelse(is.na(jj),birth$y,panel$demo_birth_year_canonical[jj]),
          ifelse(is.na(jj),birth$m,panel$demo_birth_month[jj]))
      }
    }
    data.frame(row=j,linked=found,age=age,strict=dep,multiple=n>1,raw_only=raw)
  })
  do.call(rbind,t)
}
care_formula<-function(pooled,unpartnered){
  as.formula(paste("~ cg + age10 + I(age10^2) + female + urban + severity",
    if(!unpartnered)"+ partner",if(pooled)'+ wave + I(last*(cg=="2")) + I(last*(cg=="3plus"))'))
}
care_prep<-function(a,pooled){
  ys<-sort(unique(a$year))
  a$wave<-factor(a$year,levels=ys)
  a$last<-as.integer(a$year==tail(ys,1))
  a$cg<-factor(a$child_group,levels=1:3,labels=c("1","2","3plus"))
  a$age10<-(a$age-75)/10
  f<-care_formula(pooled,a$version[1]=="unpartnered")
  X<-model.matrix(f,a)
  key<-function(x)do.call(paste,c(x,sep="|"))
  keys<-key(a[c("cg","age","female","urban","severity","partner","wave")])
  used<-!duplicated(keys)
  j<-match(keys,keys[used])
  cv<-key(a[c("age","female","urban","severity","partner")])
  keep<-!duplicated(cv)
  k<-match(cv,cv[keep])
  cov<-a[keep,]
  D<-lapply(ys,function(y)do.call(rbind,lapply(levels(a$cg),function(g){
    cov$cg[]<-g;cov$wave[]<-as.character(y);cov$last<-as.integer(y==tail(ys,1))
    model.matrix(f,cov)
  })))
  bywave<-split(seq_len(nrow(a)),a$year)
  nn<-table(a$cg)
  n<-nrow(a);s<-paste(a$survey[1],a$version[1],sep="|")
  if(pooled){
    sc<-unlist(lapply(1:2,function(i)c(paste0("nonlast_",i,"_minus_3plus"),
      paste0("last_",i,"_minus_3plus"),paste0("last_minus_nonlast_gap_",i))),use.names=FALSE)
    meta<-cc_row("care",s,rep(sc,2),NA_integer_,rep(c("child","union"),each=6),"pp",n)
    min_n<-rep(rep(pmin(nn[1:2],nn[3]),each=3),2)
  }else{
    meta<-rbind(cc_row("care",s,rep(levels(a$cg),2),ys,rep(c("child","union"),each=3),"%",rep(as.numeric(nn),2)),
      cc_row("care",s,"1_minus_3plus",ys,c("child","union"),"pp",sum(nn[c(1,3)])))
    min_n<-c(as.numeric(nn),as.numeric(nn),rep(min(nn[c(1,3)]),2))
  }
  list(X=X[used,,drop=FALSE],D=D,j=j,k=k,nc=sum(keep),g=bywave,a=a,
    pooled=pooled,meta=meta,min_n=min_n)
}
care_values<-function(o){
  a<-o$a
  rank<-ncol(o$X)
  events<-cbind(1,a$child,a$union)
  fail<-matrix("",2L,cc_b+1L)
  evaluate<-function(b){
    set.seed(cc_seed+b)
    w<-a$weight
    if(b>0L)for(i in o$g)w[i]<-w[i]*tabulate(sample.int(length(i),length(i),replace=TRUE),length(i))
    u<-rowsum(events*w,o$j)
    v<-as.numeric(rowsum(w,o$k))
    wt<-vapply(o$g,function(i)sum(w[i]),numeric(1))
    n<-u[,1]
    if(sum(n>0)<rank || qr(o$X[n>0,,drop=FALSE])$rank<rank){
      fail[,b+1L]<<-"rank_deficient"
      return(rep(NA_real_,nrow(o$meta)))
    }
    val<-lapply(2:3,function(i){
      fit<-cc_fit(o$X,u[,i]/n,n)
      if(any(!is.finite(fit)))fail[i-1L,b+1L]<<-"logit_fit_undefined"
      p<-vapply(o$D,function(d){
        f<-matrix(plogis(d%*%fit),o$nc,3)
        100*as.numeric(crossprod(v,f))/sum(v)
      },numeric(3))
      if(!o$pooled)return(c(p[,1],p[1,1]-p[3,1]))
      last<-ncol(p);hist<-seq_len(last-1L)
      unlist(lapply(1:2,function(g){
        d<-p[g,]-p[3,]
        avg<-sum(d[hist]*wt[hist])/sum(wt[hist])
        c(avg,d[last],d[last]-avg)
      }),use.names=FALSE)
    })
    if(o$pooled)unlist(val,use.names=FALSE)else c(val[[1]][1:3],val[[2]][1:3],val[[1]][4],val[[2]][4])
  }
  d<-vapply(0:cc_b,evaluate,numeric(nrow(o$meta)))
  j<-which(fail!="",arr.ind=TRUE)
  audit<-data.frame(variant=rep(o$meta$variant[1],nrow(j)),year=rep(o$meta$year[1],nrow(j)),
    outcome=c("child","union")[j[,1]],draw=j[,2]-1L,reason=fail[j])
  list(p=o$meta,d=d,min_n=o$min_n,pooled=o$pooled,audit=audit)
}
