# Purpose: Align questionnaire, education and demographic arrays before resampling.
# Inputs: Newly constructed analytic files and public schedules.
# Outputs: Shared in-memory inputs for supplementary calculations.
# Manuscript: Appendix Tables S1-S41.
prepare_appendix<-function(){
  z<-auxiliary_inputs()
  z$low<-baseline_projection_input(wf,select_care(cw,"L"),y_w6_model(follow,"L"),2021,"followup_lower",smat)
  z$alt<-sensitivity_inputs(z$P)
  z$logx<-lapply(z[c("history50","hz")],function(v)model.matrix(forms$log_count,v))
  z$childmods$age55<-model_children(subset(z$hist,age>=55),~cg*young+age10+I(age10^2)+female+partner+urban+severity+wave)
  sa<-as.matrix(d[c("adl_eating","adl_continence","adl_bathing")]);sb<-as.matrix(d[c("adl_dressing","adl_toileting","adl_bed_transfer")])
  sf<-function(a,b)a>=3 | a>=2 & b>=1 | a>=1 & b>=3
  aa<-rowSums(sa>=2,na.rm=TRUE);bb<-rowSums(sb>=2,na.rm=TRUE)
  lo<-sf(aa,bb);hi<-sf(aa+rowSums(is.na(sa)),bb+rowSums(is.na(sb)))
  z$severe<-ifelse(lo==hi,lo,NA);v<-d[survey_record_adl[1:5]]
  z$continence<-which(d$strict & rowSums(!is.na(v))>0 & rowSums(v>=2,na.rm=TRUE)==0)
  a<-rbind(data.frame(ID=hist$id_person,wave=hist$wave_year,age=hist$demo_age,hist[c("female","strict","cid","w")]),
    data.frame(ID=wf$ID,wave=2021L,wf[c("age","female","strict","cid","w")]))
  e<-edu_first[match(a$ID,edu_first$ID),];a$edu<-educ_group(e$code,e$year,e$lit,"ruleA");a$eduB<-educ_group(e$code,e$year,e$lit,"ruleB")
  z$eduP<-a[!is.na(a$edu),];z$eduArrays<-lapply(1:3,function(k)educ_wcde_array(edu_population[edu_population$scenario==k,]))
  z
}

