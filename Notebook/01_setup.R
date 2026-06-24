## =====================================
# Project Setup
# =====================================

rm(list = ls())

options(stringsAsFactors = FALSE)

library(tidyverse)

theme_set(theme_bw())

# Documentation folders
data_doc_path <- "Data_Documentation"
output_path   <- "Outputs"
doc_path      <- "Documentation"

# Dashboard
dashboard_path <- "Dashboard"

# Execution folders
data_path      <- "data"
artifacts_path <- "artifacts"
figures_path   <- "figures"
