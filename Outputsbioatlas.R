library(ggplot2)
library(dplyr)
library(labelled)
library(gtsummary)
library(viridis)
library(tidyverse)
library(janitor)
library(knitr)
library(kableExtra)
library(scales)
library(whoville)
library(wbstats)
library(getTBinR)
library(geomtextpath)
library(forcats)
library(gt)
library(flextable)
library(bstfun)


#run script
source("RscriptBIOATLAS.R")


save(
  summarytable,
  rolebar,
  genderbar,
  countrybar,
  regionbar,
  incomebar,
  tbbar,
  infectionplot,
  diseaseplot,
  treatmentplot,
  posttreatmentplot,
  stackedplot,
  table_ratings_agree,
  agree_percentages_by_subgroup,
  disagreement_df,
  overallcom_df,
  infectionpriority,
  diseasepriority,
  treatmentpriority,
  posttreatmentpriority,
  overallcomimp_df,
  prioritisationcriteria,
  disagreementpri_df,
  table_ratings,
  priority_table,
  overallcompri_df,
  new_table,
  
  file="Results/Bioatlas_2025.rda"
)

