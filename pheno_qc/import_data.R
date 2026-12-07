library(AnVIL)
library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(ggplot2)
library(purrr)
source("utils/helpers.R")

# Get inventory
avworkspace_namespace("primed-cc")
avworkspace_name("PRIMED_inventory")
df.invt <- avtable("phenotype_inventory")

# Get list of domains
list.domains <- df.invt %>% pull(domain) %>% unique()
# Get all stacked tables
# Note: this step takes ~8 minutes to complete
for (domain_str in list.domains){
  print(domain_str)
  download_domain(domain_str=domain_str)
}

download_subject_table(df.invt)

df.subject <- stack_subject_table()

# bucket_path.html <- file.path(
#   avstorage(
#     namespace="primed-analysis", 
#     name="PRIMED_ANALYSIS_pheno-release-prep"
#     ),
#   "pheno_qc",
#   "20261130_qc_checks.html"
#   )
# 
# avcopy("qc_checks.html", bucket_path.html)
# 

