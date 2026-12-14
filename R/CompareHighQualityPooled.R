# ==============================================================================
# 2. Filter Both Cohorts to High-Quality ("H") Studies Only
# ==============================================================================
classified_37_hq_tb <- classified_37_harm_tb %>%
  dplyr::filter(get_high_quality_lgl(.data[["Quality"]]))

classified_intl_hq_tb <- classified_intl_filt_tb %>%
  dplyr::filter(get_high_quality_lgl(.data[["Quality"]]))

classified_pooled_hq_tb <- dplyr::bind_rows(
  classified_37_hq_tb,
  classified_intl_hq_tb
)

hq_retention_tb <- tibble::tibble(
  Cohort = c("Australia", "International", "Pooled (High Quality)"),
  All_Quality_Papers = c(
    dplyr::n_distinct(classified_37_harm_tb[["Paper_id"]]),
    dplyr::n_distinct(classified_intl_filt_tb[["Paper_id"]]),
    dplyr::n_distinct(classified_pooled_tb[["Paper_id"]])
  ),
  All_Quality_Comparisons = c(
    nrow(classified_37_harm_tb),
    nrow(classified_intl_filt_tb),
    nrow(classified_pooled_tb)
  ),
  HQ_Papers = c(
    dplyr::n_distinct(classified_37_hq_tb[["Paper_id"]]),
    dplyr::n_distinct(classified_intl_hq_tb[["Paper_id"]]),
    dplyr::n_distinct(classified_pooled_hq_tb[["Paper_id"]])
  ),
  HQ_Comparisons = c(
    nrow(classified_37_hq_tb),
    nrow(classified_intl_hq_tb),
    nrow(classified_pooled_hq_tb)
  )
)
cat("=== High-Quality ('H') Retention Summary ===\n")
print(hq_retention_tb)

# ==============================================================================
# 3. Guarded Divergence Analyzer (Australia vs. International, HQ Only)
# ==============================================================================
make_hq_divergence_pf_tb <- function(aus_tb, intl_tb, pool_tb, key_cols_chr) {
  prep_cohort_tb <- function(tb, prefix_1L) {
    tb %>%
      dplyr::transmute(
        dplyr::across(dplyr::all_of(key_cols_chr)),
        !!paste0(prefix_1L, "_Papers")        := .data[["Papers"]],
        !!paste0(prefix_1L, "_Comparisons")   := .data[["Comparisons"]],
        !!paste0(prefix_1L, "_CE")            := .data[["Cost-effective"]],
        !!paste0(prefix_1L, "_Not_CE")        := .data[["Not cost-effective"]],
        !!paste0(prefix_1L, "_Uncertain")     := .data[["Uncertain cost-effectiveness"]],
        !!paste0(prefix_1L, "_Pct_CE")        := round(100 * .data[["Cost-effective"]] / pmax(.data[["Comparisons"]], 1L), 1),
        !!paste0(prefix_1L, "_Pct_Not_CE")    := round(100 * .data[["Not cost-effective"]] / pmax(.data[["Comparisons"]], 1L), 1),
        !!paste0(prefix_1L, "_Pct_Uncertain") := round(100 * .data[["Uncertain cost-effectiveness"]] / pmax(.data[["Comparisons"]], 1L), 1),
        !!paste0(prefix_1L, "_Conclusive_N")  := .data[["Cost-effective"]] + .data[["Not cost-effective"]],
        !!paste0(prefix_1L, "_Pct_CE_Concl")  := dplyr::if_else(
          (.data[["Cost-effective"]] + .data[["Not cost-effective"]]) > 0L,
          round(100 * .data[["Cost-effective"]] / (.data[["Cost-effective"]] + .data[["Not cost-effective"]]), 1),
          NA_real_
        )
      )
  }
  
  pool_sbs_tb <- prep_cohort_tb(pool_tb, "Pooled")
  aus_sbs_tb  <- prep_cohort_tb(aus_tb, "Aus")
  intl_sbs_tb <- prep_cohort_tb(intl_tb, "Intl")
  
  count_cols_chr <- grep("_(Papers|Comparisons|CE|Not_CE|Uncertain|Conclusive_N)$",
                         c(names(pool_sbs_tb), names(aus_sbs_tb), names(intl_sbs_tb)),
                         value = TRUE)
  
  pool_sbs_tb %>%
    dplyr::left_join(aus_sbs_tb, by = key_cols_chr) %>%
    dplyr::left_join(intl_sbs_tb, by = key_cols_chr) %>%
    dplyr::mutate(
      dplyr::across(dplyr::all_of(unique(count_cols_chr)), ~ tidyr::replace_na(.x, 0L)),
      Diff_Pct_CE        = round(.data[["Aus_Pct_CE"]] - .data[["Intl_Pct_CE"]], 1),
      Diff_Pct_Not_CE    = round(.data[["Aus_Pct_Not_CE"]] - .data[["Intl_Pct_Not_CE"]], 1),
      Diff_Pct_Uncertain = round(.data[["Aus_Pct_Uncertain"]] - .data[["Intl_Pct_Uncertain"]], 1),
      Diff_Pct_CE_Concl  = round(.data[["Aus_Pct_CE_Concl"]] - .data[["Intl_Pct_CE_Concl"]], 1),
      Aus_Dominant_Pattern = dplyr::case_when(
        .data[["Aus_Comparisons"]] == 0L ~ "No Aus Data",
        .data[["Aus_CE"]] > .data[["Aus_Not_CE"]] & .data[["Aus_CE"]] >= .data[["Aus_Uncertain"]] ~ "Predominantly CE",
        .data[["Aus_Not_CE"]] > .data[["Aus_CE"]] & .data[["Aus_Not_CE"]] >= .data[["Aus_Uncertain"]] ~ "Predominantly Not CE",
        .data[["Aus_Uncertain"]] > (.data[["Aus_CE"]] + .data[["Aus_Not_CE"]]) ~ "Predominantly Uncertain",
        TRUE ~ "Mixed / Split"
      ),
      Intl_Dominant_Pattern = dplyr::case_when(
        .data[["Intl_Comparisons"]] == 0L ~ "No Intl Data",
        .data[["Intl_CE"]] > .data[["Intl_Not_CE"]] & .data[["Intl_CE"]] >= .data[["Intl_Uncertain"]] ~ "Predominantly CE",
        .data[["Intl_Not_CE"]] > .data[["Intl_CE"]] & .data[["Intl_Not_CE"]] >= .data[["Intl_Uncertain"]] ~ "Predominantly Not CE",
        .data[["Intl_Uncertain"]] > (.data[["Intl_CE"]] + .data[["Intl_Not_CE"]]) ~ "Predominantly Uncertain",
        TRUE ~ "Mixed / Split"
      )
    ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Fisher_P_3Way = if (isTRUE(.data[["Aus_Comparisons"]] > 0L && .data[["Intl_Comparisons"]] > 0L)) {
        mat3 <- matrix(
          c(.data[["Aus_CE"]], .data[["Aus_Not_CE"]], .data[["Aus_Uncertain"]],
            .data[["Intl_CE"]], .data[["Intl_Not_CE"]], .data[["Intl_Uncertain"]]),
          nrow = 2L, byrow = TRUE
        )
        tryCatch(round(stats::fisher.test(mat3)$p.value, 4), error = function(e) NA_real_)
      } else {
        NA_real_
      },
      Fisher_P_Concl = if (isTRUE(.data[["Aus_Conclusive_N"]] > 0L && .data[["Intl_Conclusive_N"]] > 0L)) {
        mat2 <- matrix(
          c(.data[["Aus_CE"]], .data[["Aus_Not_CE"]],
            .data[["Intl_CE"]], .data[["Intl_Not_CE"]]),
          nrow = 2L, byrow = TRUE
        )
        tryCatch(round(stats::fisher.test(mat2)$p.value, 4), error = function(e) NA_real_)
      } else {
        NA_real_
      }
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      Divergence_Status = dplyr::case_when(
        .data[["Aus_Comparisons"]] == 0L ~ "International Only",
        .data[["Intl_Comparisons"]] == 0L ~ "Australia Only",
        (.data[["Aus_Dominant_Pattern"]] == "Predominantly Not CE" & .data[["Intl_Dominant_Pattern"]] == "Predominantly CE") |
          (.data[["Aus_Dominant_Pattern"]] == "Predominantly CE" & .data[["Intl_Dominant_Pattern"]] == "Predominantly Not CE") ~
          "MAJOR: Opposite CE Verdict",
        !is.na(.data[["Diff_Pct_CE_Concl"]]) & abs(.data[["Diff_Pct_CE_Concl"]]) >= 30 ~
          "NOTABLE: >=30pp Conclusive CE Gap",
        abs(.data[["Diff_Pct_CE"]]) >= 25 ~
          "NOTABLE: >=25pp Overall CE Gap",
        abs(.data[["Diff_Pct_Uncertain"]]) >= 30 ~
          "NOTABLE: Uncertainty Rate Gap",
        TRUE ~ "Broadly Aligned"
      )
    ) %>%
    dplyr::arrange(
      dplyr::desc(.data[["Aus_Comparisons"]] > 0L & .data[["Intl_Comparisons"]] > 0L),
      dplyr::desc(abs(dplyr::coalesce(.data[["Diff_Pct_CE"]], 0))),
      dplyr::desc(.data[["Pooled_Papers"]])
    )
}

# ==============================================================================
# 4. Run Exact-Category & Token-Expanded High-Quality Comparisons
# ==============================================================================
pf_aus_hq_ls    <- make_all_pf_summaries_ls(classified_37_hq_tb)
pf_intl_hq_ls   <- make_all_pf_summaries_ls(classified_intl_hq_tb)
pf_pooled_hq_ls <- make_all_pf_summaries_ls(classified_pooled_hq_tb)

hq_div_cat_tb <- make_hq_divergence_pf_tb(
  aus_tb       = pf_aus_hq_ls$by_pf_cat,
  intl_tb      = pf_intl_hq_ls$by_pf_cat,
  pool_tb      = pf_pooled_hq_ls$by_pf_cat,
  key_cols_chr = c("PF_Category")
)

hq_div_subcat_tb <- make_hq_divergence_pf_tb(
  aus_tb       = pf_aus_hq_ls$by_pf_subcat,
  intl_tb      = pf_intl_hq_ls$by_pf_subcat,
  pool_tb      = pf_pooled_hq_ls$by_pf_subcat,
  key_cols_chr = c("PF_Category", "Sub_Category")
)

pf_aus_tok_hq_ls    <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(classified_37_hq_tb))
pf_intl_tok_hq_ls   <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(classified_intl_hq_tb))
pf_pooled_tok_hq_ls <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(classified_pooled_hq_tb))

hq_div_token_tb <- make_hq_divergence_pf_tb(
  aus_tb       = pf_aus_tok_hq_ls$by_pf_cat,
  intl_tb      = pf_intl_tok_hq_ls$by_pf_cat,
  pool_tb      = pf_pooled_tok_hq_ls$by_pf_cat,
  key_cols_chr = c("PF_Category")
)

# ==============================================================================
# 5. Print Divergence Tables & Export High-Quality Reports
# ==============================================================================
cat("\n=== HIGH-QUALITY ('H') DIVERGENCE: Shared PF Categories (Exact Match) ===\n")
hq_div_cat_tb %>%
  dplyr::filter(.data[["Aus_Comparisons"]] > 0L & .data[["Intl_Comparisons"]] > 0L) %>%
  dplyr::select(
    "PF_Category", "Divergence_Status",
    "Aus_Papers", "Aus_Comparisons", "Aus_Pct_CE", "Aus_Pct_Not_CE", "Aus_Pct_Uncertain", "Aus_Pct_CE_Concl",
    "Intl_Papers", "Intl_Comparisons", "Intl_Pct_CE", "Intl_Pct_Not_CE", "Intl_Pct_Uncertain", "Intl_Pct_CE_Concl",
    "Diff_Pct_CE", "Diff_Pct_CE_Concl", "Fisher_P_3Way", "Fisher_P_Concl"
  ) %>%
  print(n = 30, width = Inf)

cat("\n=== HIGH-QUALITY ('H') DIVERGENCE: Token-Expanded PF Domains (Unpacks Multi-Category Arms) ===\n")
hq_div_token_tb %>%
  dplyr::filter(.data[["Aus_Comparisons"]] > 0L & .data[["Intl_Comparisons"]] > 0L) %>%
  dplyr::select(
    "PF_Category", "Divergence_Status",
    "Aus_Papers", "Aus_Comparisons", "Aus_Pct_CE", "Aus_Pct_Not_CE", "Aus_Pct_Uncertain", "Aus_Pct_CE_Concl",
    "Intl_Papers", "Intl_Comparisons", "Intl_Pct_CE", "Intl_Pct_Not_CE", "Intl_Pct_Uncertain", "Intl_Pct_CE_Concl",
    "Diff_Pct_CE", "Diff_Pct_CE_Concl", "Fisher_P_3Way", "Fisher_P_Concl"
  ) %>%
  print(n = 30, width = Inf)

cfg_pooled_hq_ls <- cfg_pooled_ls
cfg_pooled_hq_ls[["batch_id_1L_chr"]] <- "pooled_aus_intl_hq_2024aud"

summary_pooled_hq_tb <- make_ce_summary_tb(classified_pooled_hq_tb)
html_pooled_hq_path  <- write_vc_pipeline_outputs(
  classified_tb = classified_pooled_hq_tb,
  summary_tb    = summary_pooled_hq_tb,
  config_ls     = cfg_pooled_hq_ls
)

out_dir_1L <- cfg_pooled_hq_ls[["output_dir_1L_chr"]]
readr::write_csv(hq_div_cat_tb,    file.path(out_dir_1L, "pooled_aus_intl_hq_divergence_by_pf_cat.csv"))
readr::write_csv(hq_div_subcat_tb, file.path(out_dir_1L, "pooled_aus_intl_hq_divergence_by_pf_subcat.csv"))
readr::write_csv(hq_div_token_tb,  file.path(out_dir_1L, "pooled_aus_intl_hq_divergence_by_pf_domain_tokens.csv"))

cat(
  "\nHigh-quality exports saved in:", out_dir_1L, "\n",
  " - HQ Catalogue HTML:", html_pooled_hq_path, "\n",
  " - HQ PF Summary HTML:", attr(html_pooled_hq_path, "pf_summaries_html_path"), "\n"
)