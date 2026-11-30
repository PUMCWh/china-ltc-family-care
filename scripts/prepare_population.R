# Purpose: Extract single-year population counts at ages 65 to 100+.
# Inputs: WPP 2024 male and female population workbooks in config/config.yml.
# Outputs: data/public/population.csv; the 100+ cell is kept intact.
# Manuscript: Population projections, Table and Appendix Tables S10-S13.
source("R/demographic_inputs.R")
cfg<-yaml::read_yaml("config/config.yml")
lst<-list()
for(s in c("Male","Female"))for(tab in c("Estimates","Medium variant")){
  z<-wpp_wide(cfg$wpp_population[[s]],tab,2020:2050,65:100,1000)
  lst[[length(lst)+1L]]<-data.frame(sex=s,z)
}
z<-do.call(rbind,lst)
stopifnot(nrow(z)==2232L,!anyDuplicated(z[1:3]),all(is.finite(z$value)))
z$value<-sprintf("%.17g",z$value)
write.csv(z,cfg$population,row.names=FALSE)

