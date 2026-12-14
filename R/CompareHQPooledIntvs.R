# ==============================================================================
# 1. Normalizer for Intervention Description Codes
# ==============================================================================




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