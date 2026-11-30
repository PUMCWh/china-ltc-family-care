# Purpose: Standardize child-care and education contrasts, and project age-specific changes.
# Inputs: Raw-data analysis samples, fixed population schedules and common community draws.
# Outputs: Full-precision numeric estimates for appendix tables.
# Manuscript: Tables S7, S16, S22, S25-S29 and S36-S41.
appendix_children<-function(m,co,put){
  cm<-aux$childmods
  for(k in 1:2){
    y<-c("child","union")[k];p<-adjust_children(cm$base65,m,y)
    tmp<-adjust_children(cm$age55,m,y)$low;put(33,-1,k,tmp[1]-tmp[3],"age55_difference")
    put(10,5+k,2:3,p[-1]-p[1])
    for(a in 1:2){
      name<-c("all","baseline")[a];short<-cm[[name]];long<-cm[[paste0(name,"_age")]];A<-long$a
      pair<-adjust_children(long,m,y);all<-adjust_children(short,m,y)
      for(h in 1:3){
        v<-list(pair$low,pair$high,all)[[h]];flag<-list(A$age<65,A$age>=65,rep(TRUE,nrow(A)))[[h]]
        row<-h+1+(a-1)*4;put(32+k,row,1:5,c(sum(flag&A$cg=="1"),v,v[1]-v[3]))
      }
      v<-adjust_children(list(cm$follow_all,cm$follow_lower)[[a]],m,y)
      put(39,2+k+2*(a-1),1:3,v)
      v<-adjust_children(list(cm$interU,cm$interL)[[a]],m,y,TRUE)
      put(40,1+k+2*(a-1),1:3,v)
    }
    put(59,c(2,6)[k],1:3,-adjust_children(cm$interU,m,y,TRUE))
    for(h in 1:5){
      obj<-cm[[paste0("follow_",c("all","stable","prior","early","late")[h])]]
      a<-obj$a;p<-adjust_children(obj,m,y)
      if(k==1)put(41,h,1:2,c(nrow(a),sum(a$cg=="1")))
      put(41,h,2+k,p[1]-p[3])
    }
  }
  put(39,2,1:3,table(cm$follow_all$a$cg));put(10,2,1:3,table(cm$base65$a$cg))
  for(i in 1:2)put(10,c(9,15)[i],1:3,table(cm$base65$a$cg[cm$base65$a$partner==2-i]))
  pred<-plogis(design_follow%*%co$log_count);w<-pf$w*m[pf$cid];n<-pf$nsons+pf$ndaughters
  ix<-list(seq_along(n),which(n==1),which(n==2),which(n>=3))
  cal<-vapply(ix,function(i){a<-100*wm(pf$child[i],w[i]);b<-100*wm(pred[i],w[i]);c(length(i),a,b,a-b)},numeric(4))
  for(i in 1:4)put(37,i,1:4,cal[,i])
  put(37,5,1:4,c(sum(cal[1,c(2,4)]),cal[2:4,2]-cal[2:4,4]))
  q<-aux$w6;a<-base[[1]]$care;r<-aux$health;w<-c(a$w*m[a$cid],q$w*m[q$cid])
  A<-rbind(smooth_X(a$demo_age,a$female),smooth_X(q$age,q$female))
  g<-rep(0:1,c(nrow(a),nrow(q)));X<-cbind(A,g)
  for(k in 1:2){
    v<-q[[c("U","L")[k]]];cf<-fit_model(X,c(a$child|a$spouse,v>0),w)
    u<-100*vapply(0:1,function(x)wm(plogis(cbind(A[g==0,,drop=FALSE],x)%*%cf),w[g==0]),numeric(1))
    put(36,k+1,1:3,c(u,diff(u)))
    v<-c("M2a","M2b")[k];u<-100*c(wm(r[[v]]>0,w[g==0]),wm(q[[v]]>0,w[g==1]))
    put(36,k+4,1:3,c(u,diff(u)))
  }
}
age_paths<-function(m,co,follow_only,orig,prev6,put){
  sc<-c("survey-estimated","maintained","kin-proportional")
  mix<-function(k,s)coverage_mix_mix(k$N,k$cp[[s]],k$cu[[s]],k$pi,k$q,k$r)
  go<-function(end,old=NULL){
    ix<-which(trend_data$yr<=end)
    if(!is.null(old))ix<-ix[(trend_data$age[ix]>=80)==old]
    trend(ix,m,end,old)
  }
  r18<-go(2018)
  for(k in 1:2){
    z<-base[[k]];cov<-if(k==1)orig else lapply(sc,function(s)mix(prev6,s));o2<-mix(baseline_projection_fit(z,m,co,follow_only),sc[1])
    os<-c(cov,list(o2));last<-ncol(z$pop);yy<-z$yr[1]
    prob<-as.numeric(plogis(h_pop$design%*%fit_model(z$X,z$prev$strict,z$prev$w*m[z$prev$cid])))
    totals<-function(rr){
      n<-drop(rowsum(z$pop[,last]*pmin(1,prob*(1+rr[1+(grid$age>=80)])^(2050-yy)),h_pop$group))
      c(sum(n),vapply(os,function(o)sum(n*(1-o$Cov_fam[,last]))*max(0,1-2530000/sum(n)),numeric(1)))/1e6
    }
    if(k==1){
      a<-cov[[1]]$N_need[,last]*(1+r18)^30
      u<-vapply(cov,function(o)sum(a*(1-o$Cov_fam[,last]))*max(0,1-2530000/sum(a)),numeric(1))
      put(20,21,1:4,c(sum(a),u)/1e6);put(29,1,4,sum(a)/1e6)
    }
    for(j in 1:4){
      e<-if(j<=2)2020 else 2023
      rr<-if(j%%2)rep(go(e),2)else c(go(e,FALSE),go(e,TRUE))
      row<-j+2+5*(k-1)
      put(54,row,1,rr[1]*100,"young");put(54,row,1,rr[2]*100,"old")
      put(54,row,2:6,totals(rr))
    }
    for(j in 1:6){
      o<-os[[max(1,j-3)]];v<-if(j<3)o$N_need else o$U_family;v<-v[,if(j %in% c(1,3))1L else last]
      g<-rep(1:7,2)>=4
      put(55,1+j+(k-1)*7,1:3,c(sum(v[!g])/1e6,sum(v[g])/1e6,100*sum(v[g])/sum(v)))
    }
    if(k==2)for(t in 1:2){
      f<-function(r)totals(rep(r,2))[5]-t*sum(o2$U_family[,1])/1e6
      put(52,10,t,if(f(-.15)<=0 && f(.05)>=0)100*uniroot(f,c(-.15,.05),tol=1e-12)$root else NA_real_)
    }
    if(k==1)for(j in 1:4){
      o<-os[[max(1,j-1)]];ix<-if(j==1)1L else last;nc<-o$N_need_comm[,ix]
      both<-o$P_both[,ix];chi<-o$c_child[,ix]-both;sp<-o$c_spouse[,ix]-both
      put(58,1:4,j,drop(crossprod(nc,cbind(both,chi,sp,1-chi-sp-both)))/1e6)
    }
  }
}
appendix_education<-function(w,m,N,orig,put){
  q<-aux$eduP
  for(i in 1:5){
    v<-q[q$wave==c(cfg$waves,2021L)[i],];wt<-v$w*m[v$cid]
    put(50,i+1,1:4,100*vapply(1:4,function(k)wm(v$edu==k,wt),numeric(1)))
  }
  p<-h_pop$pop[,1];z<-base[[1]]
  smooth<-as.numeric(plogis(h_pop$design%*%fit_model(z$X,z$prev$strict,z$prev$w*m[z$prev$cid])))
  for(j in 3:9){
    model<-switch(as.character(j),"4"="interaction","5"="pooled","gradient")
    v<-if(j==5)q else q[q$wave==2020L,];if(j==8)v$edu<-v$eduB
    X<-educ_design(v,model)
    if(j==9)X<-X[,colnames(X)!="edu_E2",drop=FALSE]
    b<-fit_model(X,v$strict,v$w*m[v$cid]);if(j==9)b<-append(b,0,after=5)
    ep<-matrix(educ_predict(b,model),72,4)
    if(j==3){put(50,12,2:4,exp(tail(b,3)));put(50,13,1:4,100*drop(crossprod(p,ep))/sum(p))}
    ar<-aux$eduArrays[[if(j==6)1 else if(j==7)3 else 2]]
    mult<-educ_mult(ar,ep,years)[,31]
    need<-drop(rowsum(z$pop[,31]*smooth*mult,h_pop$group));nc<-need*max(0,1-2530000/sum(need))
    rate<-(sum(p*smooth*mult)/sum(p*smooth))^(1/30)-1
    put(51,j,1:5,c(100*rate,sum(need)/1e6,vapply(orig,function(o)sum(nc*(1-o$Cov_fam[,31]))/1e6,numeric(1))))
  }
}

