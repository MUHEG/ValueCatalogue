suppressPackageStartupMessages({
  library(ready4)
})

# ------------------------------------------------------------------------------
# 3. Configure & Run International Batch (471 rows, 2024 AUD)
# ------------------------------------------------------------------------------
cfg_intl_ls <- make_vc_pipeline_config_ls(
  batch_id_1L_chr           = "intl_471_2024aud",
  input_dir_1L_chr          = path_to_input_1L_chr,
  output_dir_1L_chr         = file.path(path_to_output_1L_chr, "Intl_471"),
  file_names_chr            = c(summary = "intl_summary_in_memory", extended = "intl_extended_in_memory"),
  sheet_names_chr           = c(summary = NA_character_, extended = NA_character_),
  macro_cache_path_1L_chr   = file.path(path_to_input_1L_chr, "Processing", "macro_index_2024_snapshot.rds"),
  qa_overrides_tb           = NULL,
  exclude_interventions_chr = character(0),
  exclude_qa_pattern_1L_chr = "IMPLAUSIBLE"
)
cfg_intl_ls[["allow_ce_only_lgl"]] <- TRUE

raw_intl_ls <- update_intl_raw_ls(intl_summary_tb, intl_extended_tb)

pipe_intl_ls <- make_he_pipeline_results_ls(
  raw_data_ls        = raw_intl_ls,
  assemble_master_fn = make_stage1_master_ls,
  config_ls          = make_he_pipeline_config_ls(
    extraction_scope_chr      = "ce_only",
    adjust_unconverted_ce_lgl = FALSE,
    macro_cache_path_chr      = cfg_intl_ls[["macro_cache_path_1L_chr"]],
    stage1_ontology_ls        = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
    passthrough_meta_cols_ls  = list(
      summary  = c(
        "Quality", "Cost_Components",
        "CE_Code_Raw", "CE_Effective_Raw", "EAG_PF_Fallback_Chr",
        "Raw_Extended_Results_Text", ".summary_row_id"
      ),
      extended = character(0)
    )
  ),
  stop_after_stage_chr = "stage5_export",
  html_out_path_chr    = NULL,
  open_browser_lgl     = FALSE
)

# ------------------------------------------------------------------------------
# 4. Join PF Classifications Early, Filter & Apply Canonical Reviewer CE Code
# ------------------------------------------------------------------------------
clean_intl_tb <- pipe_intl_ls %>%
  make_joined_catalogue_tb() %>%
  add_study_classifications(class_meta_tb = int_classifications_tb) %>%
  dplyr::mutate(
    Class_PF_Category = dplyr::if_else(
      is.na(.data[["Class_PF_Category"]]) &
        !is.na(.data[["EAG_PF_Fallback_Chr"]]) &
        !.data[["EAG_PF_Fallback_Chr"]] %in% c("", "Unsure", "Uncategorised"),
      .data[["EAG_PF_Fallback_Chr"]],
      .data[["Class_PF_Category"]]
    )
  ) %>%
  update_to_clean_filtered_catalogue_tb(pipe_res_ls = pipe_intl_ls, config_ls = cfg_intl_ls) %>%
  make_ce_ready_input_tb() %>%
  dplyr::mutate(Is_International = TRUE)

classified_intl_tb <- add_ce_classifications(
  data_tb           = clean_intl_tb,
  t_low_aud_1L_dbl  = cfg_intl_ls[["t_low_aud_1L_dbl"]],
  t_high_aud_1L_dbl = cfg_intl_ls[["t_high_aud_1L_dbl"]],
  wtp_aud_1L_dbl    = cfg_intl_ls[["wtp_aud_1L_dbl"]],
  prob_cut_1L_dbl   = cfg_intl_ls[["prob_cut_1L_dbl"]]
) %>%
  dplyr::group_by(.data[["Paper_id"]], .data[[".summary_row_id"]]) %>%
  dplyr::mutate(.arm_item_idx = dplyr::row_number()) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    CE_Classification_Algo       = .data[["CE_Classification"]],
    CE_Needs_Escalation_Algo_lgl = .data[["CE_Needs_Escalation_lgl"]],
    CE_Code_Reviewer             = dplyr::coalesce(
      transform_reviewer_ce(.data[["CE_Code_Raw"]], .data[[".arm_item_idx"]]),
      transform_reviewer_ce(.data[["CE_Effective_Raw"]], .data[[".arm_item_idx"]])
    ),
    CE_Classification            = dplyr::coalesce(.data[["CE_Code_Reviewer"]], .data[["CE_Classification_Algo"]]),
    CE_Needs_Escalation_lgl      = .data[["CE_Classification"]] == "Uncertain",
    CE_Algo_Matches_Reviewer_lgl = .data[["CE_Classification"]] == .data[["CE_Classification_Algo"]]
  )

summary_intl_tb <- make_ce_summary_tb(classified_intl_tb)
html_intl_path  <- write_vc_pipeline_outputs(
  classified_tb = classified_intl_tb,
  summary_tb    = summary_intl_tb,
  config_ls     = cfg_intl_ls
)

cat(
  "International pipeline complete:", nrow(classified_intl_tb), "rows across",
  dplyr::n_distinct(classified_intl_tb[["Paper_id"]]), "unique studies.\n",
  "Outputs saved in:", cfg_intl_ls[["output_dir_1L_chr"]], "\n"
)