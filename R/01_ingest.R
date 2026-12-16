suppressPackageStartupMessages(library(ready4))
source("R/functions.R")

paths_ls    <- make_eag_pipeline_paths_ls(path_to_input_1L_chr, path_to_output_1L_chr)
ingested_ls <- ingest_eag_inputs_ls(paths_ls, verbose_1L_lgl = TRUE)
write_rds_bundle(ingested_ls, paths_ls[["rds_01_ingest_1L"]])