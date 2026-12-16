suppressPackageStartupMessages(library(ready4))
source("R/functions.R")

paths_ls     <- make_eag_pipeline_paths_ls(path_to_input_1L_chr, path_to_output_1L_chr)
ingested_ls  <- readRDS(paths_ls[["rds_01_ingest_1L"]])
cohort_ce_ls <- readRDS(paths_ls[["rds_02_cohorts_1L"]])

pooled_analysis_ls <- make_pooled_ce_analysis_ls(
  ingested_ls           = ingested_ls,
  cohort_ce_ls          = cohort_ce_ls,
  export_outputs_1L_lgl = TRUE
)
write_rds_bundle(pooled_analysis_ls, paths_ls[["rds_03_pooled_1L"]])