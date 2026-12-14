
# ==============================================================================
# 2. Token-Level Canonical PF & SPT Normalizer
#    - Splits missing pipe delimiters (e.g. "Consultation LiaisonStructured...")
#    - Normalizes casing, punctuation (& vs and), and singular/plural variants
#    - Deduplicates and sorts multi-category tokens so "A | B" == "B | A"
# ==============================================================================


# ==============================================================================
# 1. Inspect All 47 Current Class_PF_Category Strings in classified_pooled_tb
# ==============================================================================
pf_raw_audit_tb <- classified_pooled_tb %>%
  dplyr::mutate(
    Class_PF_Category_Raw = dplyr::coalesce(.data[["Class_PF_Category"]], "<NA>")
  ) %>%
  dplyr::count(.data[["Cohort"]], .data[["Class_PF_Category_Raw"]], name = "n") %>%
  tidyr::pivot_wider(
    names_from  = "Cohort",
    values_from = "n",
    values_fill = 0L
  ) %>%
  dplyr::mutate(Total = .data[["Australia"]] + .data[["International"]]) %>%
  dplyr::arrange(dplyr::desc(.data[["Total"]]), .data[["Class_PF_Category_Raw"]])

cat("=== Current Unique Class_PF_Category Strings:", nrow(pf_raw_audit_tb), "===\n")
print(pf_raw_audit_tb, n = 60)

# ==============================================================================
# 3. Apply Normalization & Audit Before vs. After Category Mapping
# ==============================================================================
classified_37_harm_tb   <- transform_to_harmonize_pf_taxonomy(classified_37_harm_tb)
classified_intl_filt_tb <- transform_to_harmonize_pf_taxonomy(classified_intl_filt_tb)
classified_pooled_tb    <- dplyr::bind_rows(classified_37_harm_tb, classified_intl_filt_tb)

mapping_audit_tb <- tibble::tibble(
  Raw_Label = dplyr::coalesce(pf_raw_audit_tb[["Class_PF_Category_Raw"]], "<NA>")
) %>%
  dplyr::mutate(
    Class_PF_Category = dplyr::na_if(.data[["Raw_Label"]], "<NA>"),
    Class_SPT_Code    = NA_character_
  ) %>%
  transform_to_harmonize_pf_taxonomy() %>%
  dplyr::transmute(
    Raw_Label,
    Canonical_Label = dplyr::coalesce(.data[["Class_PF_Category"]], "Unspecified"),
    Changed         = .data[["Raw_Label"]] != .data[["Canonical_Label"]]
  )

cat("\n=== Collapsed / Normalized PF Labels (Changed Rows) ===\n")
mapping_audit_tb %>%
  dplyr::filter(.data[["Changed"]]) %>%
  print(n = 50)

# ==============================================================================
# 4. Re-Export Cleaned Pooled Summaries & HTML Report
# ==============================================================================
summary_pooled_tb <- make_ce_summary_tb(classified_pooled_tb)
pf_pooled_ls      <- make_all_pf_summaries_ls(classified_pooled_tb)
html_pooled_path  <- write_vc_pipeline_outputs(
  classified_tb = classified_pooled_tb,
  summary_tb    = summary_pooled_tb,
  config_ls     = cfg_pooled_ls
)

cat("\n=== Cleaned Pooled PF Category Summary (Australia + International) ===\n")
print(pf_pooled_ls$by_pf_cat, n = 50)

# ==============================================================================
# 5. Build & Export Side-by-Side Australia vs. International Comparison Table
# ==============================================================================
pf_aus_ls  <- make_all_pf_summaries_ls(classified_37_harm_tb)
pf_intl_ls <- make_all_pf_summaries_ls(classified_intl_filt_tb)

sbs_by_pf_cat_tb <- make_side_by_side_pf_tb(
  aus_tb       = pf_aus_ls$by_pf_cat,
  intl_tb      = pf_intl_ls$by_pf_cat,
  pool_tb      = pf_pooled_ls$by_pf_cat,
  key_cols_chr = c("PF_Category")
)

sbs_by_pf_subcat_tb <- make_side_by_side_pf_tb(
  aus_tb       = pf_aus_ls$by_pf_subcat,
  intl_tb      = pf_intl_ls$by_pf_subcat,
  pool_tb      = pf_pooled_ls$by_pf_subcat,
  key_cols_chr = c("PF_Category", "Sub_Category")
)

sbs_cat_csv_1L <- file.path(
  cfg_pooled_ls[["output_dir_1L_chr"]],
  paste0(cfg_pooled_ls[["batch_id_1L_chr"]], "_side_by_side_by_pf_cat.csv")
)
sbs_subcat_csv_1L <- file.path(
  cfg_pooled_ls[["output_dir_1L_chr"]],
  paste0(cfg_pooled_ls[["batch_id_1L_chr"]], "_side_by_side_by_pf_subcat.csv")
)

readr::write_csv(sbs_by_pf_cat_tb, sbs_cat_csv_1L)
readr::write_csv(sbs_by_pf_subcat_tb, sbs_subcat_csv_1L)

cat("\n=== Side-by-Side Comparison: Australia vs. International by PF Category ===\n")
print(sbs_by_pf_cat_tb, n = 50)

cat(
  "\nSaved side-by-side CSVs:\n",
  " - By PF Category:", sbs_cat_csv_1L, "\n",
  " - By PF Cat & Sub-Cat:", sbs_subcat_csv_1L, "\n"
)