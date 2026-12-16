run_eag_value_catalogue_pipeline <- function(path_to_input_1L_chr,
                                             path_to_output_1L_chr,
                                             stages_chr = c("ingest", "cohorts", "compare", "menu")) {
  if ("ingest"  %in% stages_chr) source("R/01_ingest.R",                local = new.env(parent = globalenv()))
  if ("cohorts" %in% stages_chr) source("R/02_run_cohorts.R",           local = new.env(parent = globalenv()))
  if ("compare" %in% stages_chr) source("R/03_harmonize_and_compare.R", local = new.env(parent = globalenv()))
  if ("menu"    %in% stages_chr) source("R/04_build_eag_menu.R",        local = new.env(parent = globalenv()))
  invisible(make_eag_pipeline_paths_ls(path_to_input_1L_chr, path_to_output_1L_chr))
}