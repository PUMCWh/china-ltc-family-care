# Purpose: Read country-specific records from the released WPP workbooks.
# Inputs: United Nations Excel workbooks for population, fertility and survival.
# Outputs: Age-, sex- and year-specific demographic inputs in persons or probabilities.
# Manuscript: Population projections and Appendix Tables S8-S9.
zip_xml <- function(file, entry) {
  con <- unz(file, entry, open="rb"); on.exit(close(con))
  xml2::read_xml(readBin(con, "raw", n=utils::unzip(file,list=TRUE)$Length[match(entry,utils::unzip(file,list=TRUE)$Name)]))
}
workbook_info <- function(file) {
  doc <- zip_xml(file,"xl/workbook.xml")
  sh <- xml2::xml_find_all(doc,"//*[local-name()='sheet']")
  rel <- xml2::xml_find_all(zip_xml(file,"xl/_rels/workbook.xml.rels"),"//*[local-name()='Relationship']")
  rid <- vapply(sh,function(s) unname(xml2::xml_attrs(s)[["id"]]),character(1))
  path <- xml2::xml_attr(rel,"Target")[match(rid,xml2::xml_attr(rel,"Id"))]
  ss <- xml2::xml_text(xml2::xml_find_all(zip_xml(file,"xl/sharedStrings.xml"),"//*[local-name()='si']"))
  list(entries=setNames(ifelse(startsWith(path,"/"),substring(path,2),paste0("xl/",path)),xml2::xml_attr(sh,"name")),ss=ss)
}
wpp_rows <- function(file,sheet,info=workbook_info(file)) {
  con<-unz(file,info$entries[[sheet]],open="rb");on.exit(close(con))
  tail<-"";kept<-list();seen<-FALSE
  repeat {
    b<-readBin(con,"raw",1048576L)
    if(!length(b))break
    x<-paste0(tail,rawToChar(b))
    a<-strsplit(x,"</row>",fixed=TRUE,useBytes=TRUE)[[1]]
    if(endsWith(x,"</row>")){tail<-""}else{tail<-a[length(a)];a<-head(a,-1)}
    if(!length(a))next
    pick<-grepl('<c r="E[0-9]+"[^>]*><v>156</v>',a,perl=TRUE,useBytes=TRUE)
    header<-grepl('<row r="17"',a,fixed=TRUE,useBytes=TRUE)
    z<-a[pick|header]
    if(length(z))kept[[length(kept)+1L]]<-paste0(sub("^.*?<row ","<row ",z,perl=TRUE,useBytes=TRUE),"</row>")
    if((seen && !any(pick)) || (any(pick) && !tail(pick,1L)))break
    if(any(pick))seen<-TRUE
  }
  rows<-xml2::xml_children(xml2::read_xml(paste0('<rows xmlns:x14ac="http://schemas.microsoft.com/office/spreadsheetml/2009/9/ac">',paste(unlist(kept),collapse=""),"</rows>")))
  unpack<-function(row){
    c<-xml2::xml_children(row);v<-xml2::xml_text(c);is<-xml2::xml_attr(c,"t") %in% "s"
    v[is]<-info$ss[as.integer(v[is])+1L];setNames(v,sub("[0-9]+$","",xml2::xml_attr(c,"r")))
  }
  hdr<-unpack(rows[[1]]);stopifnot(hdr[["E"]]=="Location code",hdr[["K"]]=="Year",length(rows)>1)
  dat<-t(vapply(rows[-1],function(z)unpack(z)[names(hdr)],hdr))
  stopifnot(all(dat[,"F"]=="CHN"),all(dat[,"E"]=="156"))
  list(header=hdr,records=dat)
}
wpp_wide <- function(file,sheet,years,ages,mult=1) {
  x<-wpp_rows(file,sheet);z<-x$records;z<-z[as.integer(z[,"K"]) %in% years,,drop=FALSE]
  ac<-names(x$header)[match(ages,as.integer(suppressWarnings(as.numeric(sub("\\+$","",x$header)))))]
  stopifnot(!anyNA(ac))
  data.frame(year=rep(as.integer(z[,"K"]),each=length(ac)),age=rep(ages,nrow(z)),value=as.numeric(t(z[,ac,drop=FALSE]))*mult)
}
wpp_survival <- function(cfg,years=1950:2050){
  jobs<-list()
  for(s in c("Female","Male"))for(f in cfg$wpp_survival[[s]]){
    info<-workbook_info(f);tabs<-grep("[0-9]{4}-[0-9]{4}",names(info$entries),value=TRUE)
    for(tab in tabs){
      rng<-as.integer(strsplit(sub("^.*?([0-9]{4}-[0-9]{4}).*$","\\1",tab),"-")[[1]])
      if(!any(years %in% seq(rng[1],rng[2])))next
      j<-wpp_rows(f,tab,info);m<-j$records
      ii<-as.integer(m[,"K"]) %in% years & as.integer(sub("\\+$","",m[,"L"]))<=100
      stopifnot(grepl("^Probability of surviving",j$header["P"]))
      jobs[[length(jobs)+1L]]<-data.frame(sex=s,year=as.integer(m[ii,"K"]),age=as.integer(sub("\\+$","",m[ii,"L"])),px=as.numeric(m[ii,"P"]))
    }
  }
  z<-do.call(rbind,jobs);stopifnot(nrow(z)==2*101*length(years),!anyDuplicated(z[1:3]));z
}

