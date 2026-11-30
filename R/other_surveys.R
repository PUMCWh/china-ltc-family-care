# Purpose: Reconstruct external surveys' child-care outcomes and living-child groups.
# Inputs: CLASS and CLHLS original releases, kept separate.
# Outputs: Aggregate estimates and intervals; record order retained for resampling.
# Manuscript: Appendix Tables S33 and S41.
source("R/other_care_functions.R")
external_care_data<-function(s,y,path){
  read<-function(cols=NULL){
    f<-if(tolower(tools::file_ext(path))=="dta")haven::read_dta else haven::read_sav
    arg<-list(file=path);if(is.null(cols))arg$n_max<-0L
    if(identical(f,haven::read_sav))arg$user_na<-TRUE
    if(is.null(cols))return(names(do.call(f,arg)))
    if(identical(f,haven::read_sav))q<-f(path,col_select=tidyselect::all_of(cols),user_na=TRUE) else q<-f(path,col_select=tidyselect::all_of(cols))
    as.data.frame(lapply(q,as.numeric))
  }
  clean<-function(x)ifelse(x>=0 & x==trunc(x) & !x %in% c(88,99,888,999,9999),x,NA_real_)
  a<-read_wave(s,y,path);j<-as.integer(rownames(a))
  if(s=="CLASS"){
    vars<-switch(as.character(y),
      "2014"=c("b05","b0502","b050301a","b050302a","b050303a","f0401a","f0401b","a03","urban"),
      "2016"=c("b5","b5_2",paste0("b5_3_1",letters[1:3]),"f4_1_1_open","f4_1_2_open","a3","q5b"),
      "2018"=c("b5","b5_2",paste0("b5_3__",1:3),"f4_1__1__open","f4_1__2__open","a5","q5b"),
      c("B5","B5_2",paste0("B5_3_",1:3),"F4_1_1_open","F4_1_2_open","A5","Q5b"))
    items<-if(y==2014)sprintf("b04%02d",c(3,4,5,10,9))else paste0(if(y<=2018)"b4_"else"B4_",c(3,4,5,10,9))
    r<-read(c(vars,items))[j,c(vars,items)];slots<-as.matrix(r[3:5]);valid<-matrix(slots %in% 1:12,nrow(r))
    named<-r[[1]] %in% 1 & r[[2]] %in% 1 & valid[,1]
    ok<-named | (r[[1]] %in% 1 & r[[2]] %in% 2 & rowSums(valid)==0)
    ch<-named & rowSums(matrix(slots %in% 2:6,nrow(r)))>0;sp<-named & rowSums(slots==1,na.rm=TRUE)>0
    n<-clean(r[[6]])+clean(r[[7]]);partner<-ifelse(r[[8]] %in% 1:4,r[[8]]==1,NA)
    urban<-if(y==2014)ifelse(r[[9]] %in% 1:2,r[[9]]==1,NA)else ifelse(r[[9]] %in% 1:7,r[[9]]<7,NA)
  }else{
    vars<-read();sf<-if(y==2018)"3" else "2";gf<-if(y==2018)"2"else"1"
    sl<-sort(grep(paste0("^f103[a-z]",sf,"$"),vars,value=TRUE));gs<-sub(paste0(sf,"$"),gf,sl)
    ls<-if(y==2011)c("f1030","f1031")else if(y==2021)"f103"else c(sl,gs,if(y==2008)"f103")
    items<-paste0("e",c(1,2,3,4,6));src<-if(y==2021)"e61"else"e610"
    r<-read(unique(c(src,"f41","residenc",ls,items)))[j,]
    v<-r[[src]];ok<-v %in% 1:12;ch<-v %in% 2:7;sp<-v %in% 1
    partner<-ifelse(r$f41 %in% 1:5,r$f41<=2,NA);urban<-ifelse(r$residenc %in% 1:3,r$residenc<=2,NA)
    if(y==2011)n<-clean(r$f1030)+clean(r$f1031)else if(y==2021)n<-clean(r$f103)else{
      x<-as.matrix(r[sl]);sex<-as.matrix(r[gs]);active<-(is.finite(x)&x!= -1)|(is.finite(sex)&sex!= -1)
      len<-rowSums(active);prefix<-rowSums(active!=(col(x)<=len))==0
      known<-rowSums(active & !matrix(x %in% 1:2,nrow(x)))==0
      good<-if(y==2008)prefix&known&len==clean(r$f103) else prefix&known&len>0&len<ncol(x)
      n<-ifelse(good,rowSums(x==1,na.rm=TRUE),NA)
    }
  }
  v<-as.matrix(r[items]);severity<-rowSums(matrix(v %in% 2:3,nrow(v)))
  ix<-which(a$y>0 & ok & n>=1 & !is.na(partner)&!is.na(urban)&!is.na(a$female))
  data.frame(survey=s,version="main",year=y,age=a$age[ix],female=a$female[ix],child_group=pmin(3,n[ix]),
    partner=as.integer(partner[ix]),urban=as.integer(urban[ix]),severity=severity[ix],weight=a$w[ix],
    child=as.integer(ch[ix]),union=as.integer((ch|sp)[ix]))
}
external_estimates<-function(){
  res<-list()
  for(s in c("CLASS","CLHLS")){
    raw<-cfg[[tolower(s)]]
    zz<-lapply(names(raw),function(y)external_care_data(s,as.integer(y),raw[[y]]))
    for(k in seq_len(length(zz)+1)){
      pooled<-k>length(zz);a<-if(pooled)do.call(rbind,zz)else zz[[k]];o<-care_prep(a,pooled);z<-care_values(o)
      ix<-if(pooled)c(1:3,7:9)else 1:3
      rows<-if(pooled)rep(if(s=="CLASS")c(3,7)else c(4,8),each=3)else rep((if(s=="CLASS")2 else 8)+k,3)
      jj<-if(pooled)rep(1:3,2)else 4:6
      ac<-new_accumulator();al<-new_accumulator();ah<-new_accumulator()
      for(i in seq_along(ix)){
        u<-z$d[ix[i],];if(pooled)u<- -u;stats<-interval(u[-1]);tt<-if(pooled)59 else 60
        ac$put(tt,rows[i],jj[i],u[1]);al$put(tt,rows[i],jj[i],stats[1]);ah$put(tt,rows[i],jj[i],stats[2])
        if(!pooled){ac$put(tt,rows[i],i,sum(a$child_group==i));al$put(tt,rows[i],i,NA);ah$put(tt,rows[i],i,NA)}
      }
      res[[length(res)+1L]]<-cell_estimates(ac$get(),al$get(),ah$get())
    }
  }
  do.call(rbind,res)
}

