# ==============================================================================
# 1. Normalizer for Intervention Description Codes
# ==============================================================================

make_grouped_ce_summary_tb <- function(data_tb, grp_cols_chr) {
  work_tb <- data_tb %>%
    dplyr::mutate(
      PF_Category = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_PF_Category", "character")), ""),
        "Unspecified"
      ),
      Sub_Category = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_SPT_Code", "character")), ""),
        "None / NA"
      ),
      Intervention_Description_Code = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Intervention_Description_Code", "character")), ""),
        "Unspecified"
      ),
      .ce_class = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "CE_Classification", "character")), ""),
        "Uncertain"
      ),
      .cost_lo = get_vec_typed(., "Cost_CI_Lower", "numeric"),
      .cost_hi = get_vec_typed(., "Cost_CI_Upper", "numeric"),
      .out_lo  = get_vec_typed(., "Outcome_CI_Lower", "numeric"),
      .out_hi  = get_vec_typed(., "Outcome_CI_Upper", "numeric"),
      .cost_saving_lgl = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) & (.data$.cost_lo < 0) & (.data$.cost_hi < 0),
      .cost_inc_lgl    = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) & (.data$.cost_lo > 0) & (.data$.cost_hi > 0),
      .cost_unc_lgl    = !.data$.cost_saving_lgl & !.data$.cost_inc_lgl,
      .out_pos_lgl     = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) & (.data$.out_lo > 0) & (.data$.out_hi > 0),
      .out_neg_lgl     = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) & (.data$.out_lo < 0) & (.data$.out_hi < 0),
      .out_unc_lgl     = !.data$.out_pos_lgl & !.data$.out_neg_lgl,
      .ce_unc_lgl      = stringr::str_detect(.data$.ce_class, stringr::regex("uncertain", ignore_case = TRUE)),
      .ce_yes_lgl      = !.data$.ce_unc_lgl & (stringr::str_detect(.data$.ce_class, "^CE(\\s|$|\\()") | (.data$.ce_class == "Marginally CE")),
      .ce_no_lgl       = !.data$.ce_unc_lgl & !.data$.ce_yes_lgl & stringr::str_detect(.data$.ce_class, "^Not CE")
    )
  
  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols_chr))) %>%
    dplyr::summarise(
      Comparisons                    = dplyr::n(),
      Papers                         = dplyr::n_distinct(stats::na.omit(get_vec_typed(dplyr::cur_data_all(), "Paper_id", "character"))),
      `Cost saving`                  = sum(.data$.cost_saving_lgl, na.rm = TRUE),
      `Cost increasing`              = sum(.data$.cost_inc_lgl, na.rm = TRUE),
      `Uncertain cost impacts`       = sum(.data$.cost_unc_lgl, na.rm = TRUE),
      `Positive outcomes`            = sum(.data$.out_pos_lgl, na.rm = TRUE),
      `Negating outcomes`            = sum(.data$.out_neg_lgl, na.rm = TRUE),
      `Uncertain outcomes`           = sum(.data$.out_unc_lgl, na.rm = TRUE),
      `Cost-effective`               = sum(.data$.ce_yes_lgl, na.rm = TRUE),
      `Not cost-effective`           = sum(.data$.ce_no_lgl, na.rm = TRUE),
      `Uncertain cost-effectiveness` = sum(.data$.ce_unc_lgl, na.rm = TRUE),
      .groups                        = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(.data$Papers), dplyr::across(dplyr::all_of(grp_cols_chr)))
}
transform_to_normalized_inter_desc_code <- function(code_vec) {
  x <- stringr::str_squish(as.character(code_vec))
  x <- dplyr::if_else(is.na(x) | x %in% c("", "NA", "TBD", "Unspecified"), NA_character_, x)
  key <- stringr::str_to_lower(x)
  
  dplyr::case_when(
    is.na(key)                                     ~ NA_character_,
    key == "collaborative care"                    ~ "Collaborative care",
    key == "support services"                      ~ "Support services",
    key == "screening and assessment"              ~ "Screening and assessment",
    key == "complementary/lifestyle therapy"       ~ "Complementary/Lifestyle therapy",
    key == "training for health professionals"     ~ "Training for health professionals",
    key == "cognitive training"                    ~ "Cognitive training",
    key == "stepped care"                          ~ "Stepped care",
    key == "service model"                         ~ "Service model",
    key == "multicomponent"                        ~ "Multicomponent",
    key == "psychotherapy"                         ~ "Psychotherapy",
    key == "psychoeducation"                       ~ "Psychoeducation",
    key == "parenting"                             ~ "Parenting",
    key == "rehabilitation"                        ~ "Rehabilitation",
    key == "neuromodulation"                       ~ "Neuromodulation",
    TRUE                                           ~ x
  )
}

# ==============================================================================
# 2. Attach Intervention_Description_Code to International & Inspect Australia
# ==============================================================================
# 2a. International: join via .summary_row_id from intl_summary_tb
intl_code_lookup_tb <- intl_summary_tb %>%
  dplyr::mutate(
    .summary_row_id               = dplyr::row_number(),
    .paper_id_chk                 = stringr::str_squish(as.character(.data[["paper_id"]])),
    Intervention_Description_Code = transform_to_normalized_inter_desc_code(
      .data[["Intervention description code"]]
    )
  ) %>%
  dplyr::select(".summary_row_id", ".paper_id_chk", "Intervention_Description_Code")

classified_intl_hq_coded_tb <- classified_intl_hq_tb %>%
  dplyr::select(-dplyr::any_of(c("Intervention_Description_Code", ".paper_id_chk"))) %>%
  dplyr::left_join(intl_code_lookup_tb, by = ".summary_row_id")

# Verify row-id alignment and check if any Neuromodulation-coded rows slipped through
stopifnot(all(
  classified_intl_hq_coded_tb[["Paper_id"]] == classified_intl_hq_coded_tb[[".paper_id_chk"]],
  na.rm = TRUE
))
classified_intl_hq_coded_tb <- dplyr::select(classified_intl_hq_coded_tb, -".paper_id_chk")

residual_neuromod_tb <- classified_intl_hq_coded_tb %>%
  dplyr::filter(dplyr::coalesce(.data[["Intervention_Description_Code"]], "") == "Neuromodulation")

cat("=== Residual Intl HQ rows coded 'Neuromodulation':", nrow(residual_neuromod_tb), "===\n")
if (nrow(residual_neuromod_tb) > 0L) {
  residual_neuromod_tb %>%
    dplyr::select("Paper_id", "Author_Year", "Class_PF_Category", "Final_Intervention") %>%
    print(n = 20)
  classified_intl_hq_coded_tb <- classified_intl_hq_coded_tb %>%
    dplyr::filter(dplyr::coalesce(.data[["Intervention_Description_Code"]], "") != "Neuromodulation")
}

# 2b. Australia: check classified_37_hq_tb, int_classifications_tb, raw_37_ls, pipe_37_ls
cat("\n=== Searching Aus_37 objects for Intervention Description Code columns ===\n")
aus_candidate_objs <- list(
  classified_37_hq_tb    = if (exists("classified_37_hq_tb")) classified_37_hq_tb else NULL,
  int_classifications_tb = if (exists("int_classifications_tb")) int_classifications_tb else NULL,
  raw_37_summary         = if (exists("raw_37_ls") && is.list(raw_37_ls)) raw_37_ls$summary else NULL,
  raw_37_extended        = if (exists("raw_37_ls") && is.list(raw_37_ls)) raw_37_ls$extended else NULL,
  pipe_37_master         = if (exists("pipe_37_ls") && is.list(pipe_37_ls)) pipe_37_ls$stage1_ls$master_tb else NULL
)

for (obj_nm in names(aus_candidate_objs)) {
  df_obj <- aus_candidate_objs[[obj_nm]]
  if (is.data.frame(df_obj)) {
    hits <- grep("inter.*(desc|code|cat|type)", names(df_obj), ignore.case = TRUE, value = TRUE)
    if (length(hits) > 0L) {
      cat(" -", obj_nm, "->", paste(hits, collapse = ", "), "\n")
    }
  }
}

# Auto-attach if present on classified_37_hq_tb or int_classifications_tb; otherwise default to NA
aus_direct_col <- grep("^Intervention[_ ]description[_ ]code$", names(classified_37_hq_tb), ignore.case = TRUE, value = TRUE)[1L]
cls_direct_col <- if (exists("int_classifications_tb") && is.data.frame(int_classifications_tb)) {
  grep("^Intervention[_ ]description[_ ]code$", names(int_classifications_tb), ignore.case = TRUE, value = TRUE)[1L]
} else {
  NA_character_
}

if (!is.na(aus_direct_col)) {
  classified_37_hq_coded_tb <- classified_37_hq_tb %>%
    dplyr::mutate(
      Intervention_Description_Code = transform_to_normalized_inter_desc_code(.data[[aus_direct_col]])
    )
} else if (!is.na(cls_direct_col)) {
  cls_id_col <- intersect(c("Paper_id", "paper_id"), names(int_classifications_tb))[1L]
  aus_cls_lookup_tb <- int_classifications_tb %>%
    dplyr::transmute(
      Paper_id = stringr::str_squish(as.character(.data[[cls_id_col]])),
      Intervention_Description_Code = transform_to_normalized_inter_desc_code(.data[[cls_direct_col]])
    ) %>%
    dplyr::filter(!is.na(.data[["Intervention_Description_Code"]])) %>%
    dplyr::distinct(.data[["Paper_id"]], .keep_all = TRUE)
  
  classified_37_hq_coded_tb <- classified_37_hq_tb %>%
    dplyr::select(-dplyr::any_of("Intervention_Description_Code")) %>%
    dplyr::left_join(aus_cls_lookup_tb, by = "Paper_id")
} else {
  classified_37_hq_coded_tb <- classified_37_hq_tb %>%
    dplyr::mutate(Intervention_Description_Code = NA_character_)
}

cat("\n=== Aus_37 HQ Intervention_Description_Code coverage ===\n")
classified_37_hq_coded_tb %>%
  dplyr::count(.data[["Intervention_Description_Code"]], sort = TRUE) %>%
  print()

# If Aus_37 has no Intervention_Description_Code column populated, list the 21 HQ studies for quick inspection
if (all(is.na(classified_37_hq_coded_tb[["Intervention_Description_Code"]]))) {
  cat("\nNote: Aus_37 HQ rows do not yet have an Intervention_Description_Code column:\n")
  classified_37_hq_coded_tb %>%
    dplyr::distinct(.data[["Paper_id"]], .data[["Author_Year"]], .data[["Class_PF_Category"]], .data[["Class_SPT_Code"]], .data[["Final_Intervention"]]) %>%
    print(n = 35)
}

classified_pooled_hq_coded_tb <- dplyr::bind_rows(
  classified_37_hq_coded_tb,
  classified_intl_hq_coded_tb
)


# ==============================================================================
# 4. Generate & Export Stratified Comparisons:
#    (A) By Intervention_Description_Code alone
#    (B) By PF_Category x Intervention_Description_Code (Exact PF)
#    (C) By PF_Domain_Token x Intervention_Description_Code (Unpacked PF)
# ==============================================================================
# 4a. By Intervention_Description_Code alone
hq_div_inter_code_tb <- make_hq_divergence_pf_tb(
  aus_tb       = make_grouped_ce_summary_tb(classified_37_hq_coded_tb, "Intervention_Description_Code"),
  intl_tb      = make_grouped_ce_summary_tb(classified_intl_hq_coded_tb, "Intervention_Description_Code"),
  pool_tb      = make_grouped_ce_summary_tb(classified_pooled_hq_coded_tb, "Intervention_Description_Code"),
  key_cols_chr = c("Intervention_Description_Code")
)

# 4b. By Exact PF_Category x Intervention_Description_Code
hq_div_pf_x_inter_tb <- make_hq_divergence_pf_tb(
  aus_tb       = make_grouped_ce_summary_tb(classified_37_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
  intl_tb      = make_grouped_ce_summary_tb(classified_intl_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
  pool_tb      = make_grouped_ce_summary_tb(classified_pooled_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
  key_cols_chr = c("PF_Category", "Intervention_Description_Code")
)

# 4c. By Token-Expanded PF Domain x Intervention_Description_Code
hq_div_tok_x_inter_tb <- make_hq_divergence_pf_tb(
  aus_tb       = make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(classified_37_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
  intl_tb      = make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(classified_intl_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
  pool_tb      = make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(classified_pooled_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
  key_cols_chr = c("PF_Category", "Intervention_Description_Code")
)

cat("\n=== HQ Summary by Intervention Description Code ===\n")
hq_div_inter_code_tb %>%
  dplyr::select(
    "Intervention_Description_Code", "Divergence_Status",
    "Pooled_Papers", "Pooled_Comparisons", "Pooled_Pct_CE",
    "Aus_Papers", "Aus_Comparisons", "Aus_Pct_CE",
    "Intl_Papers", "Intl_Comparisons", "Intl_Pct_CE", "Intl_Pct_Not_CE", "Intl_Pct_Uncertain", "Intl_Pct_CE_Concl"
  ) %>%
  print(n = 30, width = Inf)

cat("\n=== Top 30 HQ Combinations: PF Category x Intervention Description Code ===\n")
hq_div_pf_x_inter_tb %>%
  dplyr::arrange(dplyr::desc(.data[["Pooled_Papers"]]), dplyr::desc(.data[["Pooled_Comparisons"]])) %>%
  dplyr::select(
    "PF_Category", "Intervention_Description_Code", "Divergence_Status",
    "Pooled_Papers", "Pooled_Comparisons", "Pooled_Pct_CE",
    "Aus_Papers", "Aus_Comparisons", "Aus_Pct_CE",
    "Intl_Papers", "Intl_Comparisons", "Intl_Pct_CE", "Intl_Pct_Not_CE", "Intl_Pct_Uncertain", "Intl_Pct_CE_Concl"
  ) %>%
  print(n = 30, width = Inf)

# Export CSVs
out_dir_1L <- cfg_pooled_hq_ls[["output_dir_1L_chr"]]
readr::write_csv(hq_div_inter_code_tb,  file.path(out_dir_1L, "pooled_aus_intl_hq_by_intervention_code.csv"))
readr::write_csv(hq_div_pf_x_inter_tb,  file.path(out_dir_1L, "pooled_aus_intl_hq_by_pf_cat_x_intervention_code.csv"))
readr::write_csv(hq_div_tok_x_inter_tb, file.path(out_dir_1L, "pooled_aus_intl_hq_by_pf_domain_x_intervention_code.csv"))

cat(
  "\nExported HQ Intervention Code tables to:", out_dir_1L, "\n",
  " - pooled_aus_intl_hq_by_intervention_code.csv\n",
  " - pooled_aus_intl_hq_by_pf_cat_x_intervention_code.csv\n",
  " - pooled_aus_intl_hq_by_pf_domain_x_intervention_code.csv\n"
)