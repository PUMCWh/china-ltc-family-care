# Purpose: Link earliest recorded education and align educational composition scenarios.
# Inputs: Demographics modules, authorised survey samples and composition projections.
# Outputs: Age-sex-education arrays and design matrices in memory.
# Manuscript: Main table and Figure 3; Appendix Tables S36-S37.
source("R/survey_functions.R")
edu_rows<-list()
for(y in c(2011,2013,2015,2018,2020,2021,2022,2023)){
  nm<-switch(as.character(y),"2011"="bd001","2013"=c("bd001","bd001_w2_4"),
    "2015"="bd001_w2_4","2018"="bd001_w2_4","2020"="ba010","bc001")
  lt<-if(y %in% c(2015,2018))"bd001_w3_1"else if(y==2020)"ba010_1"else if(y>=2021)"bc002"else character()
  file<-cfg$demographics[[as.character(y)]]
  cols<-c("ID","householdID",nm,lt)
  if(tolower(tools::file_ext(file))=="zip"){
    entries<-unzip(file,list=TRUE)$Name; entries<-entries[basename(entries)=="Demographics.dta"]
    stopifnot(length(entries)==1L)
    safe_dir<-tempfile("demographics_",tmpdir=cfg$private_work_dir);dir.create(safe_dir)
    f<-unzip(file,files=entries,exdir=safe_dir,junkpaths=TRUE)
    q<-haven::read_dta(f,col_select=tidyselect::all_of(cols))
  }else q<-haven::read_dta(file,col_select=tidyselect::all_of(cols))
  if(y==2011)q$ID<-crosswave_w1_id(q$ID,q$householdID)
  stopifnot(!anyDuplicated(q$ID))
  code<-lapply(q[nm],function(g)ifelse(g %in% 1:11,as.integer(g),NA_integer_))
  stopifnot(all(rowSums(!is.na(as.data.frame(code)))<=1L))
  v<-Reduce(function(a,b)ifelse(is.na(a),b,a),code)
  j<-which(!is.na(v))
  if(y>=2021)j<-j[q$ID[j] %in% follow$ID[follow$source_year==y]]
  edu_rows[[length(edu_rows)+1L]]<-data.frame(ID=q$ID[j],year=y,code=v[j],lit=if(length(lt))as.numeric(q[[lt]][j])else NA_real_)
}
edu_first<-do.call(rbind,edu_rows)
edu_first<-edu_first[!duplicated(edu_first$ID),]
edu_design<-lapply(names(base),function(tag){
  z<-base[[tag]]$prev
  ids<-if(tag=="main_2020")z$id_person else z$ID
  rec<-edu_first[match(ids,edu_first$ID),]
  z$edu<-educ_group(rec$code,rec$year,rec$lit,"ruleA");z<-z[!is.na(z$edu),]
  list(X=educ_design(z,"gradient"),q=z)
})
names(edu_design)<-names(base)
edu_population<-read.csv(cfg$education_population)
edu_array<-educ_wcde_array(subset(edu_population,scenario==2))
rm(edu_rows,q)

