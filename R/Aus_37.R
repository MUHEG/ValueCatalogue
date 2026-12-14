# ==============================================================================
# UNIFIED CONFIG-DRIVEN VALUE CATALOGUE PIPELINE (ready4fun CONVENTIONS)
# ==============================================================================

suppressPackageStartupMessages({
library(ready4)
})
cfg_37_ls <- make_vc_pipeline_config_ls(
  batch_id_1L_chr           = "37_aus_baseline",
  input_dir_1L_chr          = path_to_input_1L_chr,
  output_dir_1L_chr         = paste0(path_to_output_1L_chr,"/Aus_37"),
  file_names_chr            = c(summary = "DE QA_AUS Studies_Matt_171126 (1).xlsx", extended = "DE_extended_TEMP_realigned.rds"),
  sheet_names_chr           = c(summary = "DE_AUS", extended = NA_character_),
  macro_cache_path_1L_chr   = file.path(path_to_input_1L_chr, "Processing", "macro_index_2024_snapshot.rds"),
  qa_overrides_tb           =  read.csv(paste0(path_to_output_1L_chr,"/Aus_37","/qa_overrides_37papers.csv")) %>% tibble::as_tibble(),
  exclude_interventions_chr = "Neuromodulation" # Active / Passive
)
raw_37_ls <- get_raw_ce_inputs_ls(cfg_37_ls)
pipe_37_ls <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_37_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = make_he_pipeline_config_ls(
    extraction_scope_chr    = "full",
    macro_cache_path_chr    = cfg_37_ls$macro_cache_path_1L_chr,
    stage1_ontology_ls      = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
    ce_source_overrides_tb  = NULL,
    qa_overrides_tb         = cfg_37_ls$qa_overrides_tb,
    study_meta_overrides_tb = NULL
  ),
  stop_after_stage_chr = "stage5_export",
  html_out_path_chr    = file.path(cfg_37_ls$output_dir_1L_chr, "qa_visual_compare.html"),
  open_browser_lgl     = FALSE
)
clean_37_tb <- pipe_37_ls %>%
  make_joined_catalogue_tb() %>%
  add_study_classifications(class_meta_tb = aus_classifications_tb) %>%
  update_to_clean_filtered_catalogue_tb(pipe_res_ls = pipe_37_ls, config_ls = cfg_37_ls) %>%
  make_ce_ready_input_tb()
classified_37_tb <- add_ce_classifications(
  data_tb           = clean_37_tb,
  t_low_aud_1L_dbl  = cfg_37_ls$t_low_aud_1L_dbl,
  t_high_aud_1L_dbl = cfg_37_ls$t_high_aud_1L_dbl,
  wtp_aud_1L_dbl    = cfg_37_ls$wtp_aud_1L_dbl,
  prob_cut_1L_dbl   = cfg_37_ls$prob_cut_1L_dbl
)
# pf_summaries_ls <- make_all_pf_summaries_ls(classified_37_tb)
# pf_sum_out <- write_pf_summaries_outputs(
#   classified_tb = classified_37_tb,
#   config_ls     = cfg_37_ls
# )
# cat("Interactive PF summary HTML saved to:", pf_sum_out$html_path, "\n")
summary_37_tb <- make_ce_summary_tb(classified_37_tb)
html_out_path <- write_vc_pipeline_outputs(
  classified_tb = classified_37_tb,
  summary_tb    = summary_37_tb,
  config_ls     = cfg_37_ls
)
cat("Exported HTML report to:", html_out_path, "\n")
