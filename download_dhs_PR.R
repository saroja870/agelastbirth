### PROJECT: Kinship and fertility

### DOWNLOADING DHS PR DATA FROM WEBSITE

rm(list=ls())
library(rdhs); library(dplyr); library(purrr); library(readr); library(stringr)

## login
set_rdhs_config(email="sarojaadhikari2@gmail.com",
                project="Global population projections",
                cache_path="Data", config_path="rdhs.json",
                global=FALSE, timeout=240)

out_dir <- "Data/dhs_pr_files"
dir.create(out_dir, recursive=TRUE, showWarnings=FALSE)


## =========================
## 1) DOWNLOAD PR DATASETS (DHS only)
## =========================

meta_pr <- dhs_datasets(fileFormat="spss", fileType="PR") %>%
  transmute(FileName, SurveyType, CountryName, SurveyYear) %>%
  filter(SurveyType=="DHS")

walk(meta_pr$FileName, ~get_datasets(.x, output_dir_root=out_dir, download_option="rds"))


## =========================
## 2) CHECK DOWNLOADED FILES
## =========================

pr_files <- list.files(out_dir, pattern="\\.rds$", recursive=TRUE, full.names=TRUE)

length(pr_files)

sort(unique(substr(basename(pr_files), 1, 2)))
