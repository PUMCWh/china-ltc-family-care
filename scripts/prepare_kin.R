# Purpose: Reconstruct the two-sex kin projection for surviving children.
# Inputs: WPP fertility and period life tables; female focal schedule for both sexes.
# Outputs: Grouped demographic schedule and the configured single-age kin file.
# Manuscript: Appendix Table S8 and Figure S4.
source("R/demographic_inputs.R")
cfg<-yaml::read_yaml("config/config.yml")
source("R/kin_inputs.R")
kin_inputs(cfg)

