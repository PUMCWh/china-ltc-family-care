# Purpose: Describe observed and age-sex standardised dependence.
# Inputs: The harmonised historical and follow-up samples and common PSU draws.
# Outputs: Survey-wave prevalence and sample counts.
# Manuscript: Appendix Tables S1, S22 and S26.
draws <- vapply(0:cfg$n_boot,multiplicity,integer(449))
std_cell <- function(age,female) pmin((age-65L)%/%5,4L)+1L+(1L-female)*5L
sp <- drop(rowsum(h_pop$pop[,1],std_cell(grid$age,as.integer(grid$sex=="Female"))))
res <- lapply(c(2013,2015,2018,2020,2021),function(y){
  q <- if(y==2021)wf else subset(hist,wave_year==y)
  w <- q$w*draws[q$cid,,drop=FALSE]
  cell <- std_cell(q$age,q$female)
  crude <- colSums(w*q$strict)/colSums(w)
  stand <- drop(crossprod(sp/sum(sp),rowsum(w*q$strict,cell)/rowsum(w,cell)))
  t <- rbind(crude,stand)*100
  data.frame(wave=if(y==2021)"2021-23" else as.character(y),measure=c("crude","standardised"),
    n=nrow(q),dependent=sum(q$strict),n_psu=length(unique(q$cid)),estimate=t[,1],
    lower=apply(t[,-1,drop=FALSE],1,quantile,.025),upper=apply(t[,-1,drop=FALSE],1,quantile,.975))
})
write.csv(do.call(rbind,res),"results/prevalence.csv",row.names=FALSE)

