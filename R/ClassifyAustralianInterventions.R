transform_aus_inter_descriptions <- function(final_inter_chr, pf_cat_chr, spt_code_chr) {
  txt_low <- stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(final_inter_chr, "")))
  pf_low  <- stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(pf_cat_chr, "")))
  spt_low <- stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(spt_code_chr, "")))
  
  raw_code <- dplyr::case_when(
    stringr::str_detect(txt_low, "^stepped care\\b")                             ~ "Stepped care",
    stringr::str_detect(txt_low, "^multicomponent\\b")                           ~ "Multicomponent",
    stringr::str_detect(txt_low, "^support services?\\b")                        ~ "Support services",
    stringr::str_detect(txt_low, "^lifestyle therapy\\b|dietary")                ~ "Complementary/Lifestyle therapy",
    stringr::str_detect(txt_low, "parenting")                                    ~ "Parenting",
    stringr::str_detect(txt_low, "\\bpsychoeducation\\b")                        ~ "Psychoeducation",
    stringr::str_detect(txt_low, "^psychotherapy\\b|\\bcbt\\b|family therapy|trauma-focused|\\baft\\b|\\bfbt\\b") ~ "Psychotherapy",
    stringr::str_detect(txt_low, "^hype\\b")                                     ~ "Service model",
    !is.na(spt_code_chr) & nzchar(stringr::str_squish(spt_code_chr))             ~ "Psychotherapy",
    stringr::str_detect(pf_low, "lifestyle")                                     ~ "Complementary/Lifestyle therapy",
    TRUE                                                                         ~ NA_character_
  )
  
  transform_to_normalized_inter_desc_code(raw_code)
}

# ==============================================================================
# 1. Inspect Raw Aus_37 Intervention Description Fields & Map Canonical Codes
# ==============================================================================
aus_hq_ids_chr <- unique(classified_37_hq_tb[["Paper_id"]])

if (exists("raw_37_ls") && is.list(raw_37_ls) && is.data.frame(raw_37_ls$summary)) {
  id_col_1L <- intersect(c("Paper_id", "paper_id"), names(raw_37_ls$summary))[1L]
  desc_col_1L <- grep("^Intervention description$", names(raw_37_ls$summary), ignore.case = TRUE, value = TRUE)[1L]
  if (!is.na(id_col_1L) && !is.na(desc_col_1L)) {
    cat("=== Raw Aus_37 Summary 'Intervention description' (HQ papers) ===\n")
    raw_37_ls$summary %>%
      dplyr::filter(stringr::str_squish(as.character(.data[[id_col_1L]])) %in% aus_hq_ids_chr) %>%
      dplyr::select(dplyr::all_of(c(id_col_1L, desc_col_1L))) %>%
      print(n = 35)
  }
}



classified_37_hq_coded_tb <- classified_37_hq_tb %>%
  dplyr::mutate(
    Intervention_Description_Code = transform_aus_inter_descriptions(
      final_inter_chr = .data[["Final_Intervention"]],
      pf_cat_chr      = .data[["Class_PF_Category"]],
      spt_code_chr    = .data[["Class_SPT_Code"]]
    )
  )

cat("\n=== Audit: Assigned Intervention_Description_Code for All 21 Aus_37 HQ Studies ===\n")
classified_37_hq_coded_tb %>%
  dplyr::distinct(
    .data[["Paper_id"]],
    .data[["Author_Year"]],
    .data[["Class_PF_Category"]],
    .data[["Intervention_Description_Code"]],
    .data[["Final_Intervention"]]
  ) %>%
  dplyr::arrange(.data[["Intervention_Description_Code"]], .data[["Paper_id"]]) %>%
  print(n = 40, width = Inf)

cat("\n=== Aus_37 HQ Counts by Intervention_Description_Code ===\n")
classified_37_hq_coded_tb %>%
  dplyr::group_by(.data[["Intervention_Description_Code"]]) %>%
  dplyr::summarise(
    Aus_Papers      = dplyr::n_distinct(.data[["Paper_id"]]),
    Aus_Comparisons = dplyr::n(),
    .groups         = "drop"
  ) %>%
  dplyr::arrange(dplyr::desc(.data[["Aus_Comparisons"]])) %>%
  print()

# Rebuild pooled HQ dataset with coded Australian studies
classified_pooled_hq_coded_tb <- dplyr::bind_rows(
  classified_37_hq_coded_tb,
  classified_intl_hq_coded_tb
)

# ==============================================================================
# 2. Re-Run High-Quality Divergence Tables with Both Cohorts Coded
# ==============================================================================
# 2a. By Intervention_Description_Code alone
hq_div_inter_code_tb <- make_hq_divergence_pf_tb(
  aus_tb       = make_grouped_ce_summary_tb(classified_37_hq_coded_tb, "Intervention_Description_Code"),
  intl_tb      = make_grouped_ce_summary_tb(classified_intl_hq_coded_tb, "Intervention_Description_Code"),
  pool_tb      = make_grouped_ce_summary_tb(classified_pooled_hq_coded_tb, "Intervention_Description_Code"),
  key_cols_chr = c("Intervention_Description_Code")
)

# 2b. By Exact PF_Category x Intervention_Description_Code
hq_div_pf_x_inter_tb <- make_hq_divergence_pf_tb(
  aus_tb       = make_grouped_ce_summary_tb(classified_37_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
  intl_tb      = make_grouped_ce_summary_tb(classified_intl_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
  pool_tb      = make_grouped_ce_summary_tb(classified_pooled_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
  key_cols_chr = c("PF_Category", "Intervention_Description_Code")
)

# 2c. By Token-Expanded PF Domain x Intervention_Description_Code
hq_div_tok_x_inter_tb <- make_hq_divergence_pf_tb(
  aus_tb       = make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(classified_37_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
  intl_tb      = make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(classified_intl_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
  pool_tb      = make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(classified_pooled_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
  key_cols_chr = c("PF_Category", "Intervention_Description_Code")
)

# ==============================================================================
# 3. Print Shared Australia vs. International Divergence Tables
# ==============================================================================
cat("\n=== SHARED HQ DIVERGENCE: By Intervention Description Code ===\n")
hq_div_inter_code_tb %>%
  dplyr::filter(.data[["Aus_Comparisons"]] > 0L & .data[["Intl_Comparisons"]] > 0L) %>%
  dplyr::select(
    "Intervention_Description_Code", "Divergence_Status",
    "Aus_Papers", "Aus_Comparisons", "Aus_Pct_CE", "Aus_Pct_Not_CE", "Aus_Pct_Uncertain", "Aus_Pct_CE_Concl",
    "Intl_Papers", "Intl_Comparisons", "Intl_Pct_CE", "Intl_Pct_Not_CE", "Intl_Pct_Uncertain", "Intl_Pct_CE_Concl",
    "Diff_Pct_CE", "Diff_Pct_CE_Concl", "Fisher_P_3Way", "Fisher_P_Concl"
  ) %>%
  print(n = 30, width = Inf)

cat("\n=== SHARED HQ DIVERGENCE: Exact PF Category x Intervention Description Code ===\n")
hq_div_pf_x_inter_tb %>%
  dplyr::filter(.data[["Aus_Comparisons"]] > 0L & .data[["Intl_Comparisons"]] > 0L) %>%
  dplyr::select(
    "PF_Category", "Intervention_Description_Code", "Divergence_Status",
    "Aus_Papers", "Aus_Comparisons", "Aus_Pct_CE", "Aus_Pct_Not_CE", "Aus_Pct_Uncertain", "Aus_Pct_CE_Concl",
    "Intl_Papers", "Intl_Comparisons", "Intl_Pct_CE", "Intl_Pct_Not_CE", "Intl_Pct_Uncertain", "Intl_Pct_CE_Concl",
    "Diff_Pct_CE", "Diff_Pct_CE_Concl", "Fisher_P_3Way", "Fisher_P_Concl"
  ) %>%
  print(n = 40, width = Inf)

cat("\n=== SHARED HQ DIVERGENCE: Domain-Expanded PF x Intervention Description Code ===\n")
hq_div_tok_x_inter_tb %>%
  dplyr::filter(.data[["Aus_Comparisons"]] > 0L & .data[["Intl_Comparisons"]] > 0L) %>%
  dplyr::select(
    "PF_Category", "Intervention_Description_Code", "Divergence_Status",
    "Aus_Papers", "Aus_Comparisons", "Aus_Pct_CE", "Aus_Pct_Not_CE", "Aus_Pct_Uncertain", "Aus_Pct_CE_Concl",
    "Intl_Papers", "Intl_Comparisons", "Intl_Pct_CE", "Intl_Pct_Not_CE", "Intl_Pct_Uncertain", "Intl_Pct_CE_Concl",
    "Diff_Pct_CE", "Diff_Pct_CE_Concl", "Fisher_P_3Way", "Fisher_P_Concl"
  ) %>%
  print(n = 40, width = Inf)

# ==============================================================================
# 4. Export Updated CSVs & Interactive HTML Report
# ==============================================================================
out_dir_1L <- cfg_pooled_hq_ls[["output_dir_1L_chr"]]
readr::write_csv(hq_div_inter_code_tb,  file.path(out_dir_1L, "pooled_aus_intl_hq_by_intervention_code.csv"))
readr::write_csv(hq_div_pf_x_inter_tb,  file.path(out_dir_1L, "pooled_aus_intl_hq_by_pf_cat_x_intervention_code.csv"))
readr::write_csv(hq_div_tok_x_inter_tb, file.path(out_dir_1L, "pooled_aus_intl_hq_by_pf_domain_x_intervention_code.csv"))

# ==============================================================================
# 1. Render Standalone Interactive HTML Report (No '$' inside writeLines)
# ==============================================================================
html_inter_path_1L <- file.path(out_dir_1L, "pooled_aus_intl_hq_pf_x_intervention_code_divergence.html")
rmd_tmp_1L <- tempfile(fileext = ".Rmd")
rds_tmp_1L <- tempfile(fileext = ".rds")

saveRDS(
  list(
    by_inter_code     = hq_div_inter_code_tb,
    by_pf_x_inter     = hq_div_pf_x_inter_tb,
    by_pf_tok_x_inter = hq_div_tok_x_inter_tb
  ),
  rds_tmp_1L
)

writeLines(c(
  "---",
  "title: 'High-Quality Pooled Comparisons: PF Category x Intervention Description Code'",
  "output:",
  "  html_document:",
  "    self_contained: true",
  "---",
  "```{r setup, include=FALSE}",
  "knitr::opts_chunk[['set']](echo = FALSE, message = FALSE, warning = FALSE)",
  sprintf("res_ls <- readRDS('%s')", gsub("\\\\", "/", rds_tmp_1L)),
  "make_dt <- function(tb) {",
  "  DT::datatable(tb, filter = 'top', extensions = 'Buttons', rownames = FALSE,",
  "    options = list(pageLength = 25, scrollX = TRUE, dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel', 'colvis')))",
  "}",
  "```",
  "## 1. Exact PF Category x Intervention Description Code (Australia vs. International)",
  "```{r}",
  "make_dt(res_ls[['by_pf_x_inter']])",
  "```",
  "## 2. Domain-Expanded PF x Intervention Description Code (Unpacks Multi-Category Arms)",
  "```{r}",
  "make_dt(res_ls[['by_pf_tok_x_inter']])",
  "```",
  "## 3. By Intervention Description Code Only",
  "```{r}",
  "make_dt(res_ls[['by_inter_code']])",
  "```"
), rmd_tmp_1L)

rmarkdown::render(rmd_tmp_1L, output_file = html_inter_path_1L, quiet = TRUE)
cat("Saved HTML report:", html_inter_path_1L, "\n")

# ==============================================================================
# 2. Study-Level Drilldown for Divergent Categories
# ==============================================================================
cat("\n=== STUDY DRILLDOWN: Service Model & Clinical Community Treatment Teams (Aus vs. Intl HQ) ===\n")
classified_pooled_hq_coded_tb %>%
  dplyr::filter(
    .data[["Intervention_Description_Code"]] == "Service model" |
      stringr::str_detect(dplyr::coalesce(.data[["Class_PF_Category"]], ""), "Clinical Community Treatment Teams")
  ) %>%
  dplyr::select(
    "Cohort", "Paper_id", "Author_Year", "Class_PF_Category",
    "Intervention_Description_Code", "Perspective", "CE_Classification",
    "Cost_Effectiveness_Value", "Final_Intervention"
  ) %>%
  dplyr::arrange(.data[["Cohort"]], .data[["Paper_id"]]) %>%
  print(n = 60, width = Inf)

# 1. Print Stepped Care, Multicomponent & Psychoeducation study drilldown
cat("=== STUDY DRILLDOWN: Stepped Care, Multicomponent & Psychoeducation (Aus vs. Intl HQ) ===\n")
classified_pooled_hq_coded_tb %>%
  dplyr::filter(
    .data[["Intervention_Description_Code"]] %in% c("Stepped care", "Multicomponent", "Psychoeducation") &
      (.data[["Cohort"]] == "Australia" |
         stringr::str_detect(
           dplyr::coalesce(.data[["Class_PF_Category"]], ""),
           "Structured Psychological Therapies|Clinical Community Treatment Teams|Family and Carer Support"
         ))
  ) %>%
  dplyr::select(
    "Cohort", "Paper_id", "Author_Year", "Class_PF_Category",
    "Intervention_Description_Code", "Perspective", "CE_Classification",
    "Cost_Effectiveness_Value", "Final_Intervention"
  ) %>%
  dplyr::arrange(.data[["Cohort"]], .data[["Intervention_Description_Code"]], .data[["Paper_id"]]) %>%
  print(n = 80, width = Inf)

# 2. Paper-level (majority-verdict per Paper_id) robustness check on HQ cohorts
paper_level_hq_tb <- classified_pooled_hq_coded_tb %>%
  dplyr::mutate(Class_PF_Category = dplyr::coalesce(.data[["Class_PF_Category"]], "Unspecified")) %>%
  tidyr::separate_rows("Class_PF_Category", sep = "\\s*\\|\\s*") %>%
  dplyr::group_by(.data[["Cohort"]], .data[["Class_PF_Category"]], .data[["Paper_id"]]) %>%
  dplyr::summarise(
    Any_CE     = any(.data[["CE_Classification"]] %in% c("CE", "Marginally CE")),
    Any_Not_CE = any(.data[["CE_Classification"]] == "Not CE"),
    Paper_Verdict = dplyr::case_when(
      .data[["Any_CE"]] & !.data[["Any_Not_CE"]] ~ "CE",
      .data[["Any_Not_CE"]] & !.data[["Any_CE"]] ~ "Not CE",
      .data[["Any_CE"]] & .data[["Any_Not_CE"]]  ~ "Mixed",
      TRUE                                       ~ "Uncertain"
    ),
    .groups = "drop"
  ) %>%
  dplyr::group_by(.data[["Cohort"]], .data[["Class_PF_Category"]]) %>%
  dplyr::summarise(
    Papers        = dplyr::n(),
    Papers_CE     = sum(.data[["Paper_Verdict"]] == "CE"),
    Papers_Not_CE = sum(.data[["Paper_Verdict"]] == "Not CE"),
    Papers_Unc    = sum(.data[["Paper_Verdict"]] %in% c("Uncertain", "Mixed")),
    Pct_Papers_CE = round(100 * .data[["Papers_CE"]] / .data[["Papers"]], 1),
    .groups       = "drop"
  )

cat("\n=== Paper-Level CE Rates Across Shared HQ PF Domains ===\n")
paper_level_hq_tb %>%
  tidyr::pivot_wider(
    names_from  = "Cohort",
    values_from = c("Papers", "Papers_CE", "Papers_Not_CE", "Papers_Unc", "Pct_Papers_CE"),
    values_fill = 0
  ) %>%
  dplyr::filter(.data[["Papers_Australia"]] > 0L & .data[["Papers_International"]] > 0L) %>%
  dplyr::arrange(dplyr::desc(.data[["Papers_International"]])) %>%
  print(n = 20, width = Inf)

###################
# Paper-level (majority-verdict per Paper_id) robustness check on HQ cohorts
paper_level_hq_tb <- classified_pooled_hq_coded_tb %>%
  dplyr::mutate(Class_PF_Category = dplyr::coalesce(.data[["Class_PF_Category"]], "Unspecified")) %>%
  tidyr::separate_rows("Class_PF_Category", sep = "\\s*\\|\\s*") %>%
  dplyr::group_by(.data[["Cohort"]], .data[["Class_PF_Category"]], .data[["Paper_id"]]) %>%
  dplyr::summarise(
    Any_CE     = any(.data[["CE_Classification"]] %in% c("CE", "Marginally CE")),
    Any_Not_CE = any(.data[["CE_Classification"]] == "Not CE"),
    Paper_Verdict = dplyr::case_when(
      .data[["Any_CE"]] & !.data[["Any_Not_CE"]] ~ "CE",
      .data[["Any_Not_CE"]] & !.data[["Any_CE"]] ~ "Not CE",
      .data[["Any_CE"]] & .data[["Any_Not_CE"]]  ~ "Mixed",
      TRUE                                       ~ "Uncertain"
    ),
    .groups = "drop"
  ) %>%
  dplyr::group_by(.data[["Cohort"]], .data[["Class_PF_Category"]]) %>%
  dplyr::summarise(
    Papers        = dplyr::n(),
    Papers_CE     = sum(.data[["Paper_Verdict"]] == "CE"),
    Papers_Not_CE = sum(.data[["Paper_Verdict"]] == "Not CE"),
    Papers_Unc    = sum(.data[["Paper_Verdict"]] %in% c("Uncertain", "Mixed")),
    Pct_Papers_CE = round(100 * .data[["Papers_CE"]] / .data[["Papers"]], 1),
    .groups       = "drop"
  )

cat("=== Paper-Level CE Rates Across Shared HQ PF Domains ===\n")
paper_level_hq_tb %>%
  tidyr::pivot_wider(
    names_from  = "Cohort",
    values_from = c("Papers", "Papers_CE", "Papers_Not_CE", "Papers_Unc", "Pct_Papers_CE"),
    values_fill = 0
  ) %>%
  dplyr::filter(.data[["Papers_Australia"]] > 0L & .data[["Papers_International"]] > 0L) %>%
  dplyr::arrange(dplyr::desc(.data[["Papers_International"]])) %>%
  print(n = 20, width = Inf)