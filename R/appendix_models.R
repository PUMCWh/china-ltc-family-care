# Purpose: Estimate supplementary care models, severity models and paired sensitivity contrasts.
# Inputs: Reconstructed calibration samples, household links and resampling multiplicities.
# Outputs: Unrounded numeric estimates for each supplementary analysis.
# Manuscript: Appendix Tables S4-S7, S16-S32 and S36-S41; Figure S8.
appendix_draw<-function(b,m,co,updated,follow_only,put){
  w<-d$w*m[d$cid];ctx<-response_ctx(w,co);N<-smooth_need(w,d$strict,h_prevalence_ix("2020"),h_pop)
  pooledN<-smooth_need(w,d$strict,h_prevalence_ix("2013-2020"),h_pop)
  main<-h_setup(w,N,ctx);pooled<-h_setup(w,pooledN,ctx,"2013-2020")
  scs<-c("survey-estimated","maintained","kin-proportional")
  curves<-function(mod,av=smat,mode="linked")lapply(scs,function(s)linked_out(mod,"E",s,mode,av))
  mix<-function(k)lapply(scs,function(s)coverage_mix_mix(k$N,k$cp[[s]],k$cu[[s]],k$pi,k$q,k$r))
  need<-function(o)sum(o$N_need[,ncol(o$N_need)])/1e6
  sans<-function(o)sum(o$U_family[,ncol(o$U_family)])/1e6
  sens<-function(row,os,col=2:4){
    put(20,row,1,need(os[[1]]));put(20,row,col,vapply(os,sans,numeric(1)))
  }
  alt<-function(row,mod,av=smat,mode="linked")sens(row,curves(mod,av,mode))
  orig<-curves(main);end<-31
  alt(4,h_setup(w,N,ctx,"2013-2020"));alt(5,h_setup(w,pooledN,ctx));alt(6,h_setup(w,N,ctx,"2018"))
  wh<-baseline_care_care(base$followup$care,m);ww<-base$followup$prev
  prev6<-baseline_projection_fit(base$followup,m,co)
  N6<-rowsum(h_pop$pop*as.numeric(plogis(h_pop$design%*%fit_model(base$followup$X,ww$strict,ww$w*m[ww$cid]))),h_pop$group)
  alt(7,h_setup(w,N6,ctx));alt(8,response_link(N,rake(wh$raw,need_comm(N)[,1],wh$target),ctx))
  low<-baseline_projection_fit(aux$low,m,co);ols<-mix(low);sens(10,ols)
  interval_proj<-function(t,rows,os,yr=1L){
    for(j in 1:4){o<-os[[max(j-1,1)]];ix<-if(j==1)1L else ncol(o$N_need);A<-annual(o)
      put(t,rows,j,c(A[ix,"U_family"]/1e6,100*A[ix,"family_coverage"]))}
  }
  for(j in 1:4){o<-ols[[max(j-1,1)]];ix<-if(j==1)1 else ncol(o$N_need);A<-annual(o)
    put(43,8:12,j,c(A[ix,c("N_need","N_need_comm","F_family","U_family")]/1e6,100*A[ix,"family_coverage"]))}
  for(t in 6:8){
    v<-switch(as.character(t),"6"=base[[1]]$care,"7"=d[complete(),],"8"=base[[2]]$care)
    wt<-v$w*m[v$cid];code<-v$spouse+2*v$child
    E<-switch(as.character(t),"6"=main$raked,"7"=pooled$raked,"8"=rake(wh$raw,need_comm(prev6$N)[,1],wh$target))
    ec<-matrix(NA_real_,14,3)
    for(k in 1:14){i<-which(v$cell==k);rr<-k+2+(k>7)
      meas<-c("child","spouse","union");obs<-vapply(list(v$child,v$spouse,code>0),function(a)wm(a[i],wt[i]),numeric(1))
      put(t,rr,c(2,4,6),100*obs);put(t,rr,c(3,5,7),100*marg(E)[k,meas]);put(t,rr,1,length(i))
      put(c(16,17,46)[t-5],rr,1,length(i))
      ec[k,]<-(obs-marg(E)[k,meas])^2
    }
    nr<-need_comm(list(N,pooledN,prev6$N)[[t-5]])[,1];put(t,-1,1:3,100*sqrt(colSums(ec*nr)/sum(nr)),"rmse")
  }
  for(i in 1:4){
    v<-list(d[i20,],d[complete(),],aux$w6,aux$w6)[[i]];g<-if(i<3)2*v$child+v$spouse else v[[c("U","L")[i-2]]]
    put(5,i+1,1:4,100*joint_vector(g,v$w*m[v$cid]))
    if(i==2){p<-joint_vector(g,v$w*m[v$cid]);put(4,6,1:4,c(nrow(v),100*c(sum(p[3:4]),sum(p[c(2,4)]),1-p[1])))}
  }
  j<-aux$five_i;adl<-joint_vector(aux$adl,w[j]);merged<-joint_vector(2*d$child[j]+d$spouse[j],w[j])
  target<-main$target;p<-target*c(1,(adl[-1]/adl[1])/(merged[-1]/merged[1]));p<-p/sum(p)
  q<-target[-1]*adl[-1]/merged[-1];q<-c(1-sum(q),q)
  for(k in 1:5)put(26,2:5,k,100*list(adl,merged,target,p,q)[[k]])
  for(k in 1:2){tar<-list(p,q)[[k]];z<-response_link(N,rake(main$raw,need_comm(N)[,1],tar),ctx);os<-curves(z)
    sens(11+k,os);interval_proj(27,c(2,3)+3*(k-1),os)}
  recode<-function(keep,sp_only=FALSE){
    old<-d;on.exit(assign("d",old,.GlobalEnv))
    ch<-old;ch$spouse[i20[!keep]]<-0L;if(!sp_only)ch$child[i20[!keep]]<-0L
    assign("d",ch,.GlobalEnv)
    ctx<-response_ctx(w,co)
    if(!sp_only)ctx$cond<-response_cond(ctx$resp,fit_model(design_hist$no_count,ch$child[fitsets$strict$ix],w[fitsets$strict$ix]))
    h_setup(w,N,ctx)
  }
  for(k in 1:3){z<-if(k==1)main else recode(aux$health[[c("M2a","M2b")[k-1]]]>0 | aux$health$U==0)
    put(31,1:5,k,100*c(z$target,1-z$target[1]))
    if(k>1){os<-curves(z);sens(12+k,os);interval_proj(32,c(2,3)+3*(k-2),os)}}
  alt(16,recode(!(aux$partner_adl %in% TRUE & d$spouse[i20]==1),TRUE))
  jj<-which(!is.na(aux$partner_adl));put(30,-1,1,100*wm(aux$partner_adl[jj],w[i20[jj]]),"dependent_spouse")
  put(30,-1,2,100*wm(d$child[i20]==1 | (d$spouse[i20]==1 & !aux$partner_adl %in% TRUE),w[i20]),"revised_union")
  put(31,-1,1,100*wm(aux$health$A1,w[i20]),"adl_help")
  for(k in 1:2){
    i<-i20[which(aux$partner_adl==as.logical(2-k) & d$partner[i20]==1)]
    put(30,k,1,length(i));put(30,k,2:4,100*vapply(list(d$spouse,d$child,d$child|d$spouse),function(v)wm(v[i],w[i]),numeric(1)))
  }
  gmod<-function(){
    oldi<-i20;oldf<-fitsets;on.exit({assign("i20",oldi,.GlobalEnv);assign("fitsets",oldf,.GlobalEnv)})
    gone<-aux$continence;ix<-setdiff(fitsets$strict$ix,gone)
    assign("i20",setdiff(i20,gone),.GlobalEnv);assign("fitsets",list(strict=list(ix=ix)),.GlobalEnv)
    newco<-lapply(forms,function(f)fit_model(model.matrix(f,d[ix,]),d$child[ix],w[ix]))
    cx<-response_ctx(w,newco);cx$pi<-ctx$pi;h_setup(w,N,cx)
  }
  alt(17,gmod())
  ncell<-vapply(1:14,function(k){i<-which(d$cell==k&d$wave_year==2020&!is.na(d$strict));wm(d$strict[i],w[i])},numeric(1))
  alt(24,h_setup(w,pmat*ncell,ctx));alt(26,main,matrix(smat[,1],14,31));alt(27,main,aux$alt$schedule);alt(28,main,mode="unlinked")
  z<-main;z$par$E$x$r<-unname(target[1]*target[4]/(target[2]*target[3]));alt(29,z)
  one<-function(row,z,sc=scs[1],col=2L)sens(row,list(linked_out(z,"E",sc,"linked")),col)
  one(31,h_setup(w,N,response_ctx(w,co,"raw_count")))
  for(nm in c("history50","hz","pooled","follow")){
    a<-switch(nm,history50=aux$history50,hz=aux$hz,pooled=pooled_model,follow=pf)
    b1<-switch(nm,pooled=updated,follow=follow_only,fit_model(aux$logx[[nm]],a$child,a$w*m[a$cid]))
    if(nm=="history50")put(33,-1,1:2,tail(b1,2),"log_children")
    f<-co;f$log_count<-b1;one(switch(nm,history50=32L,hz=35L,pooled=33L,follow=34L),h_setup(w,N,response_ctx(w,f)))
    if(nm!="history50"){
      j<-switch(nm,hz=2L,pooled=3L,follow=4L);put(42,3,j,nrow(a));put(42,4:5,j,tail(b1,2))
      base_obs<-if(nm=="follow")pf else histmodel[histmodel$wave_year==2020,]
      for(v in c("nsons","ndaughters")){dd<-base_obs[base_obs[[v]]>=1,];X<-model.matrix(forms$log_count,dd);dd[[v]]<-dd[[v]]-1
        put(42,if(v=="nsons")8 else 7,j,100*wm(plogis(model.matrix(forms$log_count,dd)%*%b1)-plogis(X%*%b1),dd$w*m[dd$cid]))}
      obj<-baseline_projection_fit(base[[1]],m,co,b1);o<-mix(obj)[[1]];aa<-annual(o)
      put(42,10:14,j,c(sans(o),sans(o)-sans(orig[[1]]),aa[31,"family_coverage"]*100,
        max(0,sans(o)-sum(o$N_need_comm[,31])*sum(o$U_family[,1])/sum(o$N_need_comm[,1])/1e6),max(0,sans(o)-aa[1,"U_family"]/1e6)))
      if(nm %in% c("pooled","follow")){
        v<-annual(mix(baseline_projection_fit(base[[2]],m,co,b1))[[1]]);put(42,16:17,j,c(v[30,"U_family"]/1e6,100*v[30,"family_coverage"]))
      }
    }
  }
  for(k in 1:3){z<-main;for(v in c("cp","cu")){a<-z$par$E[[v]][[1]][,1]
    z$par$E[[v]][[1]]<-switch(k,1-(1-a)^ratio,pmin(a*(kd/kd[,1]),1),pmin(a*(ks/ks[,1]),1))}
    one(35+k,z,scs[3],4L)}
  for(k in 1:2){
    os<-lapply(orig,function(o){Nc<-if(k==1)o$N_need else sweep(o$N_need,2,1-(2530000/sum(o$N_need[,1]))*(1+(years-2020)/30),"*")
      o$U_family<-Nc*(1-o$Cov_fam);o})
    sens(39+k,os)
  }
  pred<-as.numeric(plogis(h_pop$design%*%fit_model(base[[1]]$X,base[[1]]$prev$strict,base[[1]]$prev$w*m[base[[1]]$prev$cid])))
  for(k in seq_along(aux$alt$pop)){
    nm<-names(aux$alt$pop)[k];z<-main;z$N[,31]<-drop(rowsum(aux$alt$pop[[k]]*pred,h_pop$group))
    alt(switch(nm,constant=43L,"Lower 95"=44L,"Upper 95"=45L),z,if(nm=="constant")matrix(smat[,1],14,31)else smat)
  }
  county_m<-if(!b)rep(1L,150)else{set.seed(cfg$seed+6L+b);tabulate(sample.int(150,150,replace=TRUE),150)}
  ww<-d$w*county_m[aux$county];cx<-response_ctx(ww,lapply(design_hist,fit_model,y=histmodel$child,w=ww[fitsets$strict$ix]))
  for(i in 1:2){cal<-c("2020","2013-2020")[i];nn<-smooth_need(ww,d$strict,h_prevalence_ix(cal),h_pop)
    zz<-h_setup(ww,nn,cx,cal);put(21,c(2:4)+4*(i-1),3,vapply(curves(zz),sans,numeric(1)))}
  wide<-aux$severe;j<-which(d$wave_year==2020 & !is.na(wide));ns<-smooth_need(w,wide,j,h_pop);gr<-list(1:2,3:4,5:7,8:9,10:11,12:14,1:14)
  for(i in seq_along(gr)){g<-gr[[i]];q<-c(2:4,6:9)[i];val<-colSums(ns[g,c(1,31),drop=FALSE]);put(22,q,1:4,c(sum(d$cell[j]%in%g),100*val[1]/sum(pmat[g,1]),val/1e6))}
  ix<-which(wide & complete.cases(d[c("child","spouse")]));nc<-sweep(ns,2,1-2530000/colSums(N),"*")
  z<-response_link(ns,rake(fit_E(ix,w)$prob,nc[,1],joint_probs(intersect(i20,ix),w)),ctx)
  for(j in 1:4){o<-linked_out(z,"E",scs[max(1,j-1)],"linked");i<-if(j==1)1 else 31
    covered<-sum(nc[,i]*o$Cov_fam[,i]);total<-sum(nc[,i]);put(23,1:5,j,c(sum(ns[,i])/1e6,total/1e6,covered/1e6,(total-covered)/1e6,100*covered/total))}
  appendix_children(m,co,put)
  appendix_education(w,m,N,orig,put)
  age_paths(m,co,follow_only,orig,prev6,put)
}

