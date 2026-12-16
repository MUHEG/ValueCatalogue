suppressPackageStartupMessages(library(ready4))
source("R/functions.R")

paths_ls           <- make_eag_pipeline_paths_ls(path_to_input_1L_chr, path_to_output_1L_chr)
ingested_ls        <- readRDS(paths_ls[["rds_01_ingest_1L"]])
pooled_analysis_ls <- readRDS(paths_ls[["rds_03_pooled_1L"]])

menu_bundle_ls <- make_eag_menu_bundle_ls(
  ingested_ls              = ingested_ls,
  pooled_analysis_ls       = pooled_analysis_ls,
  exclude_med_neuro_1L_lgl = TRUE
)
write_rds_bundle(menu_bundle_ls, paths_ls[["rds_04_menu_1L"]])

render_eag_intervention_menu(
  paths_ls       = paths_ls,
  menu_bundle_ls = menu_bundle_ls,
  formats_chr    = c("pdf", "docx", "html")
)