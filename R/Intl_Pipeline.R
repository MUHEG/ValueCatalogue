suppressPackageStartupMessages({
  library(ready4)
})

# ------------------------------------------------------------------------------
# 1. Helper: Map reviewer CE Code (single or numbered "(1) CE\r\n(2) Not CE")
# ------------------------------------------------------------------------------
transform_single_reviewer_ce_chr <- function(lbl_1L_chr) {
  x <- stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(as.character(lbl_1L_chr), "")))
  dplyr::case_when(
    !nzchar(x)                                                               ~ NA_character_,
    stringr::str_detect(x, "marginal")                                       ~ "Marginally CE",
    stringr::str_detect(x, "\\b(not\\s*ce|not\\s*cost[- ]?effective|no)\\b") ~ "Not CE",
    stringr::str_detect(x, "\\buncertain\\b")                                ~ "Uncertain",
    stringr::str_detect(x, "\\b(ce|cost[- ]?effective|yes)\\b")              ~ "CE",
    TRUE                                                                     ~ NA_character_
  )
}

map_reviewer_ce_vec_chr <- function(ce_code_raw_chr, item_nbr_int = NA_integer_) {
  purrr::map2_chr(ce_code_raw_chr, item_nbr_int, function(raw_1L, idx_1L) {
    txt <- dplyr::coalesce(as.character(raw_1L), "")
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(txt, "[\\r\\n]+")))
    lines_chr <- lines_chr[nzchar(lines_chr)]
    if (length(lines_chr) == 0L) return(NA_character_)
    
    if (any(stringr::str_detect(lines_chr, "^\\(\\d+\\)"))) {
      nums_int <- suppressWarnings(as.integer(stringr::str_match(lines_chr, "^\\((\\d+)\\)")[, 2L]))
      vals_chr <- vapply(
        stringr::str_remove(lines_chr, "^\\(\\d+\\)\\s*"),
        transform_single_reviewer_ce_chr,
        character(1L)
      )
      if (!is.na(idx_1L) && idx_1L %in% nums_int) {
        hit <- vals_chr[match(idx_1L, nums_int)]
        if (!is.na(hit)) return(hit)
      }
      uniq_vals <- unique(stats::na.omit(vals_chr))
      if (length(uniq_vals) == 1L) return(uniq_vals[1L])
      return("Uncertain")
    }
    
    transform_single_reviewer_ce_chr(paste(lines_chr, collapse = " "))
  })
}

# ------------------------------------------------------------------------------
# 2. Adapter: Prepare summary spine + paper metadata + raw extended audit text
# ------------------------------------------------------------------------------
update_intl_raw_ls <- function(intl_summary_tb, intl_extended_tb) {
  ext_collapsed_tb <- intl_extended_tb %>%
    dplyr::mutate(
      Paper_id = stringr::str_squish(as.character(.data[["paper_id"]])),
      Results  = stringr::str_trim(as.character(.data[["Results"]]))
    ) %>%
    dplyr::group_by(.data[["Paper_id"]]) %>%
    dplyr::summarise(
      Raw_Extended_Results_Text = {
        v <- unique(stats::na.omit(.data[["Results"]]))
        v <- v[nzchar(v)]
        if (length(v) == 0L) NA_character_ else paste(v, collapse = "\n")
      },
      .groups = "drop"
    )
  
  sum_prep_tb <- intl_summary_tb %>%
    dplyr::mutate(
      .summary_row_id          = dplyr::row_number(),
      Paper_id                 = stringr::str_squish(as.character(.data[["paper_id"]])),
      # Paper-level metadata cols expected by make_reporting_master_tb() when extended = NULL
      Author_Year              = stringr::str_squish(as.character(.data[["Lead author (Year)"]])),
      Evaluation_Method        = as.character(.data[["Evaluation method"]]),
      `Evaluation methods`     = as.character(.data[["Evaluation method"]]),
      Study_Design             = as.character(.data[["Study design"]]),
      Population_Extract       = as.character(.data[["Target population"]]),
      Diagnosis                = NA_character_,
      Setting_Category         = as.character(.data[["Delivery Setting"]]),
      Intervention_Category    = NA_character_,
      Intervention_Subcategory = NA_character_,
      # Row-level passthrough audit & reviewer classification metadata
      Cost_Components          = as.character(.data[["Costs"]]),
      CE_Code_Raw              = stringr::str_trim(as.character(.data[["CE Code"]])),
      CE_Effective_Raw         = stringr::str_trim(as.character(.data[["Cost-effective"]])),
      EAG_PF_Fallback_Chr      = stringr::str_squish(as.character(.data[["EAG Planning Framework category"]]))
    ) %>%
    dplyr::left_join(ext_collapsed_tb, by = "Paper_id")
  
  list(summary = sum_prep_tb, extended = NULL)
}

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
      map_reviewer_ce_vec_chr(.data[["CE_Code_Raw"]], .data[[".arm_item_idx"]]),
      map_reviewer_ce_vec_chr(.data[["CE_Effective_Raw"]], .data[[".arm_item_idx"]])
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