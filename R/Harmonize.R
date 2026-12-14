# ==============================================================================
# 3. Build Filtered International & Pooled (Australia + International) Datasets
# ==============================================================================
classified_intl_filt_tb <- update_to_filter_intl(classified_intl_tb) %>%
  dplyr::mutate(Cohort = "International")

classified_37_harm_tb <- classified_37_tb %>%
  transform_to_harmonize_pf_taxonomy() %>%
  dplyr::filter(
    !stringr::str_detect(
      dplyr::coalesce(.data[["Class_PF_Category"]], ""),
      stringr::regex("^Medications and procedures \\(out of scope\\)$", ignore_case = TRUE)
    ),
    !stringr::str_detect(
      dplyr::coalesce(.data[["Final_Intervention"]], ""),
      stringr::regex("neuromodulation|\\bect\\b|electroconvulsive|\\brtms\\b|transcranial", ignore_case = TRUE)
    )
  ) %>%
  dplyr::mutate(Cohort = "Australia")

classified_pooled_tb <- dplyr::bind_rows(
  classified_37_harm_tb,
  classified_intl_filt_tb
)

# ==============================================================================
# 4. Print Retention & Category Diagnostics
# ==============================================================================
diag_counts_tb <- tibble::tibble(
  Dataset = c(
    "Australia (Aus_37 harmonized)",
    "International (pre-tweak: 1,097 rows)",
    "International (post-tweak filtered)",
    "Pooled (Australia + International)"
  ),
  Rows = c(
    nrow(classified_37_harm_tb),
    nrow(classified_intl_tb),
    nrow(classified_intl_filt_tb),
    nrow(classified_pooled_tb)
  ),
  Unique_Papers = c(
    dplyr::n_distinct(classified_37_harm_tb[["Paper_id"]]),
    dplyr::n_distinct(classified_intl_tb[["Paper_id"]]),
    dplyr::n_distinct(classified_intl_filt_tb[["Paper_id"]]),
    dplyr::n_distinct(classified_pooled_tb[["Paper_id"]])
  )
)
print(diag_counts_tb)

cat("\n--- Filtered International: Perspective x Outcome_Measure ---\n")
classified_intl_filt_tb %>%
  dplyr::count(.data[["Perspective"]], .data[["Outcome_Measure"]], sort = TRUE) %>%
  print()

# ==============================================================================
# 5. Export Updated International & New Pooled AUS + INTL Reports
# ==============================================================================
# 5a. Re-export filtered International batch
summary_intl_filt_tb <- make_ce_summary_tb(classified_intl_filt_tb)
html_intl_filt_path  <- write_vc_pipeline_outputs(
  classified_tb = classified_intl_filt_tb,
  summary_tb    = summary_intl_filt_tb,
  config_ls     = cfg_intl_ls
)

# 5b. Configure & export Pooled Australia + International batch
cfg_pooled_ls <- make_vc_pipeline_config_ls(
  batch_id_1L_chr           = "pooled_aus_intl_2024aud",
  input_dir_1L_chr          = path_to_input_1L_chr,
  output_dir_1L_chr         = file.path(path_to_output_1L_chr, "Pooled_Aus_Intl"),
  file_names_chr            = c(summary = "pooled_in_memory", extended = "pooled_in_memory"),
  sheet_names_chr           = c(summary = NA_character_, extended = NA_character_),
  macro_cache_path_1L_chr   = file.path(path_to_input_1L_chr, "Processing", "macro_index_2024_snapshot.rds")
)

summary_pooled_tb  <- make_ce_summary_tb(classified_pooled_tb)
pf_pooled_ls       <- make_all_pf_summaries_ls(classified_pooled_tb)
html_pooled_path   <- write_vc_pipeline_outputs(
  classified_tb = classified_pooled_tb,
  summary_tb    = summary_pooled_tb,
  config_ls     = cfg_pooled_ls
)

cat("\n--- Pooled PF Category Summary (Australia + International) ---\n")
print(pf_pooled_ls$by_pf_cat, n = 40)

cat(
  "\nPooled exports complete:\n",
  " - Catalogue HTML:", html_pooled_path, "\n",
  " - PF Summary HTML:", attr(html_pooled_path, "pf_summaries_html_path"), "\n",
  " - Output folder:", cfg_pooled_ls[["output_dir_1L_chr"]], "\n"
)