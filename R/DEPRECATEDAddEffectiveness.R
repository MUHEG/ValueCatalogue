# ==============================================================================
# 1. Normalization & Variation-Detection Helpers (ready4fun Style)
# ==============================================================================
get_first_col_chr <- function(tb, candidates_chr, default_1L = NA_character_) {
  hits <- intersect(candidates_chr, names(tb))
  if (length(hits) > 0L) hits[1L] else default_1L
}

make_formatted_n_pct <- function(n_int, denom_int) {
  dplyr::if_else(
    denom_int == 0L,
    "—",
    sprintf("%d (%d%%)", n_int, as.integer(round(100 * n_int / denom_int)))
  )
}

make_summary_of_extra_col <- function(vec, sep_1L = "; ") {
  vals <- unique(stats::na.omit(stringr::str_squish(as.character(vec))))
  vals <- vals[nzchar(vals) & !vals %in% c("NA", "—", "-")]
  if (length(vals) == 0L) "—" else paste(vals, collapse = sep_1L)
}

transform_to_strip_trailing_plus <- function(x) {
  dplyr::if_else(
    stringr::str_ends(x, stringr::fixed("+")),
    stringr::str_sub(x, 1L, -2L),
    x
  )
}

transform_to_clean_pipe_tokens_chr <- function(vec) {
  vapply(as.character(vec), function(val) {
    if (is.na(val)) return(NA_character_)
    s <- stringr::str_squish(val)
    if (!nzchar(s) || stringr::str_to_upper(s) %in% c("NA", "NONE", "NONE / NA", "TBD", "—", "-")) {
      return(NA_character_)
    }
    toks <- unlist(stringr::str_split(s, "\\s*\\|\\s*"))
    toks <- stringr::str_squish(toks)
    toks <- toks[!is.na(toks) & nzchar(toks) & !stringr::str_to_upper(toks) %in% c("NA", "NONE", "NONE / NA", "TBD", "—", "-")]
    if (length(toks) == 0L) return(NA_character_)
    paste(unique(toks), collapse = " | ")
  }, character(1L), USE.NAMES = FALSE)
}

transform_to_norm_pf_cat_chr <- function(vec, menu_pf_cats_chr = character()) {
  s <- stringr::str_squish(as.character(vec))
  s_low <- stringr::str_to_lower(s)
  
  has_full_spt_1L <- any(stringr::str_to_lower(menu_pf_cats_chr) == "structured psychological therapies")
  
  dplyr::case_when(
    is.na(s) | !nzchar(s) | s_low %in% c("na", "other", "other multi", "other muti", "unspecified", "general / unspecified", "none", "none / na") ~ "Other",
    s_low == "support and rehabilitation services (individual)" ~ "Support and Rehabilitation Services",
    s_low == "spt" & has_full_spt_1L ~ "Structured Psychological Therapies",
    TRUE ~ s
  )
}

transform_to_norm_intv_type_chr <- function(vec) {
  vapply(as.character(vec), function(val) {
    if (is.na(val)) return("General / Unspecified")
    s <- stringr::str_squish(val)
    if (!nzchar(s) || stringr::str_to_lower(s) %in% c("na", "none", "none / na", "tbd", "unspecified", "general / unspecified", "general / none", "—", "-")) {
      return("General / Unspecified")
    }
    if (stringr::str_detect(s, stringr::regex("(^|\\|\\s*)(mixed|miced)\\s*:", ignore_case = TRUE)) ||
        stringr::str_to_lower(s) == "mixed") {
      return("Mixed")
    }
    
    toks <- unlist(stringr::str_split(s, "\\s*[|,]\\s*"))
    toks <- stringr::str_squish(toks)
    toks <- toks[!is.na(toks) & nzchar(toks) & !stringr::str_to_lower(toks) %in% c("na", "none", "none / na", "tbd", "unspecified", "general / unspecified", "general / none", "—", "-")]
    if (length(toks) == 0L) return("General / Unspecified")
    
    expanded_toks <- unlist(lapply(toks, function(tk) {
      parts <- unlist(stringr::str_split(tk, "\\s+"))
      if (length(parts) > 1L) {
        base_parts <- stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(parts), "[-_]+", " "))
        if (length(unique(base_parts)) == 1L) {
          return(parts)
        }
      }
      tk
    }))
    
    base_keys <- stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(expanded_toks), "[-_]+", " "))
    has_plus  <- stringr::str_ends(expanded_toks, stringr::fixed("+"))
    
    unique_bases <- unique(base_keys)
    collapsed_toks <- vapply(unique_bases, function(bk) {
      idx <- which(base_keys == bk)
      if (any(has_plus[idx])) {
        expanded_toks[idx[has_plus[idx]][1L]]
      } else {
        expanded_toks[idx[1L]]
      }
    }, character(1L), USE.NAMES = FALSE)
    
    if (length(collapsed_toks) > 1L) {
      collapsed_toks <- collapsed_toks[order(stringr::str_to_lower(collapsed_toks))]
    }
    paste(collapsed_toks, collapse = " | ")
  }, character(1L), USE.NAMES = FALSE)
}

transform_to_clean_code_str <- function(vec, fallback_1L, domain_1L = "other") {
  x <- transform_to_clean_pipe_tokens_chr(vec)
  x <- dplyr::if_else(is.na(x) | x %in% c("", "NA", "TBD", "None / NA"), fallback_1L, x)
  
  if (identical(domain_1L, "disorder")) {
    x <- x %>%
      stringr::str_replace_all(stringr::regex("\\bbi[pl]{2}oar(\\s+disorder)?\\b", ignore_case = TRUE), "BIPOLAR") %>%
      stringr::str_replace_all(stringr::regex("\\bmiced:\\s*", ignore_case = TRUE), "Mixed: ") %>%
      stringr::str_replace(stringr::regex("^mixed:\\s*", ignore_case = TRUE), "Mixed: ")
  } else if (identical(domain_1L, "severity")) {
    x <- x %>%
      stringr::str_replace_all(stringr::regex("\\bsypmtoms\\b", ignore_case = TRUE), "SYMPTOMS") %>%
      stringr::str_replace_all(stringr::regex("\\bmiced:\\s*", ignore_case = TRUE), "Mixed: ") %>%
      stringr::str_replace(stringr::regex("^mixed:\\s*", ignore_case = TRUE), "Mixed: ")
  } else if (identical(domain_1L, "spt")) {
    x <- x %>%
      stringr::str_replace_all(stringr::regex("\\bmindfulness\\b", ignore_case = TRUE), "Mindfulness") %>%
      stringr::str_replace_all(stringr::regex("\\bother\\b", ignore_case = TRUE), "OTHER") %>%
      stringr::str_replace_all(stringr::regex("\\bmiced:\\s*", ignore_case = TRUE), "Mixed: ") %>%
      stringr::str_replace(stringr::regex("^mixed:\\s*", ignore_case = TRUE), "Mixed: ") %>%
      transform_to_norm_intv_type_chr()
  }
  
  x
}

detect_varying_features_1L <- function(df_sub, feature_cols_chr) {
  y_vec <- df_sub[[".eff_bucket"]]
  if (dplyr::n_distinct(y_vec) <= 1L) return("—")
  
  varying_labels_chr <- character(0L)
  
  for (feat_label_1L in names(feature_cols_chr)) {
    col_1L <- feature_cols_chr[[feat_label_1L]]
    if (is.na(col_1L) || !col_1L %in% names(df_sub)) next
    
    f_vec <- stringr::str_squish(as.character(df_sub[[col_1L]]))
    f_vec <- dplyr::if_else(is.na(f_vec) | !nzchar(f_vec), "Unspecified", f_vec)
    
    levels_chr <- unique(f_vec)
    if (length(levels_chr) <= 1L) next
    
    # Exact (Yes, No, Total) counts per level of this feature
    counts_mat <- vapply(levels_chr, function(lvl_1L) {
      idx <- which(f_vec == lvl_1L)
      c(
        yes_n = sum(y_vec[idx] == "Yes"),
        no_n  = sum(y_vec[idx] == "No"),
        tot_n = length(idx)
      )
    }, integer(3L))
    
    # Compare each level's outcome ratio against level 1 via exact integer cross-multiplication
    ref_yes <- counts_mat["yes_n", 1L]
    ref_no  <- counts_mat["no_n",  1L]
    ref_tot <- counts_mat["tot_n", 1L]
    
    has_diff_lgl <- FALSE
    for (k in seq.int(2L, ncol(counts_mat))) {
      cur_yes <- counts_mat["yes_n", k]
      cur_no  <- counts_mat["no_n",  k]
      cur_tot <- counts_mat["tot_n", k]
      if ((ref_yes * cur_tot != cur_yes * ref_tot) ||
          (ref_no  * cur_tot != cur_no  * ref_tot)) {
        has_diff_lgl <- TRUE
        break
      }
    }
    
    if (isTRUE(has_diff_lgl)) {
      varying_labels_chr <- c(varying_labels_chr, feat_label_1L)
    }
  }
  
  if (length(varying_labels_chr) == 0L) {
    "Other / unspecified feature"
  } else {
    paste(varying_labels_chr, collapse = "; ")
  }
}

# ==============================================================================
# 2. Compute Distribution, Overall Outcome & Variation Feature Columns
# ==============================================================================
make_effectiveness_dist_tb <- function(eff_tb,
                                       menu_pf_cats_chr = character(),
                                       expand_pf_tokens_1L_lgl = TRUE) {
  feature_cols_chr <- c(
    "Delivery modality"      = get_first_col_chr(eff_tb, c("Format A - delivery modality", "Format_A_delivery_modality", "Delivery modality")),
    "Delivery arrangement"   = get_first_col_chr(eff_tb, c("Format B - delivery arrangement", "Format_B_delivery_arrangement", "Delivery arrangement")),
    "Intervention deliverer" = get_first_col_chr(eff_tb, c("Intervention deliverer", "Intervention_deliverer", "Deliverer")),
    "Population (other)"     = get_first_col_chr(eff_tb, c("Population other code", "Population_other_code", "Population other"))
  )
  valid_feature_cols_chr <- feature_cols_chr[!is.na(feature_cols_chr)]
  
  work_tb <- eff_tb %>%
    dplyr::mutate(
      .row_id           = dplyr::row_number(),
      PF_Category       = transform_to_clean_code_str(.data[["PF category"]], "Other"),
      Intervention_Type = transform_to_clean_code_str(.data[["SPT code"]], "General / Unspecified", domain_1L = "spt"),
      Disorder          = transform_to_clean_code_str(.data[["Disorder code"]], "Unspecified", domain_1L = "disorder"),
      Severity          = transform_to_clean_code_str(.data[["Severity code"]], "Unspecified", domain_1L = "severity"),
      Population        = transform_to_clean_code_str(.data[["Population age code"]], "Unspecified"),
      .eff_raw          = stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(as.character(.data[["Effective"]]), "uncertain"))),
      .eff_bucket       = dplyr::case_when(
        stringr::str_detect(.data[[".eff_raw"]], "^yes\\b|^effective\\b|positive") ~ "Yes",
        stringr::str_detect(.data[[".eff_raw"]], "^no\\b|not effective|ineffective|negative") ~ "No",
        TRUE ~ "Uncertain"
      ),
      .desc_val         = if ("Intervention description" %in% names(eff_tb)) {
        stringr::str_squish(as.character(.data[["Intervention description"]]))
      } else {
        NA_character_
      },
      .source_val       = if ("Source of evidence" %in% names(eff_tb)) {
        stringr::str_squish(as.character(.data[["Source of evidence"]]))
      } else {
        NA_character_
      }
    )
  
  if (isTRUE(expand_pf_tokens_1L_lgl)) {
    work_tb <- work_tb %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], menu_pf_cats_chr = menu_pf_cats_chr)
      ) %>%
      dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)
  } else {
    work_tb <- work_tb %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], menu_pf_cats_chr = menu_pf_cats_chr)
      )
  }
  
  grp_vars_chr <- c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")
  pick_cols_chr <- c(".eff_bucket", unname(valid_feature_cols_chr))
  
  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Eff_Total          = dplyr::n(),
      Eff_Yes_N          = sum(.data[[".eff_bucket"]] == "Yes"),
      Eff_No_N           = sum(.data[[".eff_bucket"]] == "No"),
      Eff_Unc_N          = sum(.data[[".eff_bucket"]] == "Uncertain"),
      Eff_Yes_Pct        = round(100 * .data[["Eff_Yes_N"]] / .data[["Eff_Total"]], 1L),
      Eff_No_Pct         = round(100 * .data[["Eff_No_N"]]  / .data[["Eff_Total"]], 1L),
      Eff_Unc_Pct        = round(100 * .data[["Eff_Unc_N"]] / .data[["Eff_Total"]], 1L),
      Eff_Yes_Str        = make_formatted_n_pct(.data[["Eff_Yes_N"]], .data[["Eff_Total"]]),
      Eff_No_Str         = make_formatted_n_pct(.data[["Eff_No_N"]],  .data[["Eff_Total"]]),
      Eff_Unc_Str        = make_formatted_n_pct(.data[["Eff_Unc_N"]], .data[["Eff_Total"]]),
      Effective_Overall  = dplyr::case_when(
        .data[["Eff_Yes_N"]] == .data[["Eff_Total"]] ~ "Yes",
        .data[["Eff_No_N"]]  == .data[["Eff_Total"]] ~ "No",
        .data[["Eff_Unc_N"]] == .data[["Eff_Total"]] ~ "Uncertain",
        TRUE                                         ~ "Varies by feature"
      ),
      Variation_Features = detect_varying_features_1L(
        dplyr::pick(dplyr::all_of(pick_cols_chr)),
        valid_feature_cols_chr
      ),
      Evidence_Sources   = make_summary_of_extra_col(.data[[".source_val"]]),
      Eff_Interventions  = make_summary_of_extra_col(.data[[".desc_val"]], sep_1L = " || "),
      .groups            = "drop"
    ) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Disorder"]],
      .data[["Population"]],
      .data[["Severity"]]
    )
}

# ==============================================================================
# 3. Run & Inspect Overall and Feature-Variation Summaries
# ==============================================================================
existing_menu_pf_chr <- if (exists("eag_menu_tb")) unique(eag_menu_tb[["PF_Category"]]) else character()

effectiveness_dist_tb <- make_effectiveness_dist_tb(
  eff_tb                  = effectiveness_tb,
  menu_pf_cats_chr        = existing_menu_pf_chr,
  expand_pf_tokens_1L_lgl = TRUE
)

cat("=== Breakdown of 'Effective_Overall' Across Unique Strata ===\n")
print(table(effectiveness_dist_tb[["Effective_Overall"]], useNA = "ifany"))

cat("\n=== Breakdown of 'Variation_Features' Where Outcome Varies ===\n")
print(
  effectiveness_dist_tb %>%
    dplyr::filter(.data[["Effective_Overall"]] == "Varies by feature") %>%
    dplyr::count(.data[["Variation_Features"]], sort = TRUE)
)

print(
  effectiveness_dist_tb %>%
    dplyr::select(
      "PF_Category", "Intervention_Type", "Disorder", "Population", "Severity",
      "Eff_Total", "Eff_Yes_Str", "Eff_No_Str", "Eff_Unc_Str",
      "Effective_Overall", "Variation_Features"
    ),
  n = Inf
)


########################################################################################


# ==============================================================================
# 1. Check PF Category Alignment Between eag_menu_tb and effectiveness_tb
# ==============================================================================
if (exists("eag_menu_tb")) {
  cat("=== PF Categories in eag_menu_tb ===\n")
  print(sort(unique(eag_menu_tb[["PF_Category"]])))
  
  cat("\n=== PF Categories in effectiveness_dist_tb NOT in eag_menu_tb ===\n")
  print(setdiff(sort(unique(effectiveness_dist_tb[["PF_Category"]])), unique(eag_menu_tb[["PF_Category"]])))
}

# ==============================================================================
# 2. Inspect the 5 'Varies by feature' Strata in Detail
# ==============================================================================
varies_keys_tb <- effectiveness_dist_tb %>%
  dplyr::filter(.data[["Effective_Overall"]] == "Varies by feature") %>%
  dplyr::select(
    "PF_Category", "Intervention_Type", "Disorder", "Population", "Severity",
    "Eff_Total", "Eff_Yes_Str", "Eff_No_Str", "Eff_Unc_Str", "Variation_Features"
  )

cat("\n=== Summary of the 5 'Varies by feature' Strata ===\n")
print(varies_keys_tb, n = Inf)

# Pull the underlying raw rows from effectiveness_tb for those 5 strata
eff_norm_rows_tb <- effectiveness_tb %>%
  dplyr::mutate(
    .row_id           = dplyr::row_number(),
    PF_Category       = transform_to_clean_code_str(.data[["PF category"]], "Other"),
    Intervention_Type = transform_to_clean_code_str(.data[["SPT code"]], "General / Unspecified", domain_1L = "spt"),
    Disorder          = transform_to_clean_code_str(.data[["Disorder code"]], "Unspecified", domain_1L = "disorder"),
    Severity          = transform_to_clean_code_str(.data[["Severity code"]], "Unspecified", domain_1L = "severity"),
    Population        = transform_to_clean_code_str(.data[["Population age code"]], "Unspecified")
  ) %>%
  tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
  dplyr::mutate(
    PF_Category = transform_to_norm_pf_cat_chr(
      .data[["PF_Category"]],
      menu_pf_cats_chr = if (exists("eag_menu_tb")) unique(eag_menu_tb[["PF_Category"]]) else character()
    )
  ) %>%
  dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)

cat("\n=== Underlying Rows for 'Varies by feature' Strata ===\n")
eff_norm_rows_tb %>%
  dplyr::semi_join(
    varies_keys_tb,
    by = c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")
  ) %>%
  dplyr::select(
    "PF_Category", "Intervention_Type", "Disorder", "Population", "Severity",
    "Effective", "Format A - delivery modality", "Format B - delivery arrangement",
    "Intervention deliverer", "Population other code", "Intervention description"
  ) %>%
  print(n = Inf)

# ==============================================================================
# 3. Preview Join Coverage Against eag_menu_tb (With Harmonized PF & Casing)
# ==============================================================================
if (exists("eag_menu_tb")) {
  menu_pf_chr <- unique(eag_menu_tb[["PF_Category"]])
  
  harmonize_pf_1L <- function(x) {
    s <- stringr::str_squish(as.character(x))
    s_low <- stringr::str_to_lower(s)
    dplyr::case_when(
      s_low == "spt" & "Structured Psychological Therapies" %in% menu_pf_chr ~ "Structured Psychological Therapies",
      s_low == "clinical community treatment team" & "Clinical Community Treatment Teams" %in% menu_pf_chr ~ "Clinical Community Treatment Teams",
      s_low == "consultation liaison" & "Care Coordination and Liaison Consultation" %in% menu_pf_chr ~ "Care Coordination and Liaison Consultation",
      TRUE ~ s
    )
  }
  
  eff_harm_tb <- effectiveness_dist_tb %>%
    dplyr::mutate(
      PF_Category = harmonize_pf_1L(.data[["PF_Category"]]),
      Population  = stringr::str_to_upper(.data[["Population"]])
    )
  
  menu_harm_tb <- eag_menu_tb %>%
    dplyr::mutate(
      PF_Category = harmonize_pf_1L(.data[["PF_Category"]]),
      Population  = stringr::str_to_upper(.data[["Population"]])
    )
  
  strict_hits <- menu_harm_tb %>%
    dplyr::semi_join(eff_harm_tb, by = c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")) %>%
    nrow()
  
  unspec_sev_eff_tb <- eff_harm_tb %>%
    dplyr::filter(.data[["Severity"]] == "Unspecified") %>%
    dplyr::select(-"Severity")
  
  fallback_hits <- menu_harm_tb %>%
    dplyr::anti_join(eff_harm_tb, by = c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")) %>%
    dplyr::semi_join(unspec_sev_eff_tb, by = c("PF_Category", "Intervention_Type", "Disorder", "Population")) %>%
    nrow()
  
  cat(sprintf(
    "\n=== Join Preview Against eag_menu_tb (%d total strata) ===\nStrict 5-key matches: %d strata\nAdditional matches via Severity = 'Unspecified' fallback: %d strata\nTotal matched menu strata: %d / %d\n",
    nrow(menu_harm_tb), strict_hits, fallback_hits, strict_hits + fallback_hits, nrow(menu_harm_tb)
  ))
}

#####################################################################
# ==============================================================================
# 1. Compare Distinct Values Across All 5 Join Keys
# ==============================================================================
compare_key_values <- function(col_1L, menu_df, eff_df) {
  m_vals <- sort(unique(stringr::str_squish(as.character(menu_df[[col_1L]]))))
  e_vals <- sort(unique(stringr::str_squish(as.character(eff_df[[col_1L]]))))
  
  cat(sprintf("\n==================== %s ====================\n", col_1L))
  cat("In eag_menu_tb:\n")
  print(m_vals)
  cat("In effectiveness_dist_tb:\n")
  print(e_vals)
  cat("In effectiveness_dist_tb but NOT in eag_menu_tb:\n")
  print(setdiff(e_vals, m_vals))
}

for (k_col in c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")) {
  compare_key_values(k_col, eag_menu_tb, effectiveness_dist_tb)
}

# ==============================================================================
# 2. Inspect the 9 Strata That Matched & Trace Key-by-Key Drop-Off
# ==============================================================================
cat("\n=== The 9 Matched Strata ===\n")
menu_harm_tb %>%
  dplyr::inner_join(
    eff_harm_tb %>%
      dplyr::select(
        "PF_Category", "Intervention_Type", "Disorder", "Population", "Severity",
        "Eff_Total", "Eff_Yes_Str", "Eff_No_Str", "Eff_Unc_Str", "Effective_Overall"
      ),
    by = c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")
  ) %>%
  dplyr::select(
    "PF_Category", "Intervention_Type", "Intervention", "Disorder", "Population", "Severity",
    "Effective_Overall"
  ) %>%
  print(n = Inf)

cat("\n=== Progressive Match Counts on eag_menu_tb (n = ", nrow(menu_harm_tb), ") ===\n", sep = "")
key_subsets_ls <- list(
  "1. PF_Category only"                                       = c("PF_Category"),
  "2. PF_Category + Intervention_Type"                        = c("PF_Category", "Intervention_Type"),
  "3. PF_Category + Intervention_Type + Disorder"             = c("PF_Category", "Intervention_Type", "Disorder"),
  "4. PF_Category + Intervention_Type + Disorder + Pop"       = c("PF_Category", "Intervention_Type", "Disorder", "Population"),
  "5. All 5 keys (incl. Severity)"                            = c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")
)

for (step_lbl in names(key_subsets_ls)) {
  keys_chr <- key_subsets_ls[[step_lbl]]
  n_hits <- menu_harm_tb %>%
    dplyr::semi_join(eff_harm_tb, by = keys_chr) %>%
    nrow()
  cat(sprintf("  %-52s -> %3d / %d strata\n", step_lbl, n_hits, nrow(menu_harm_tb)))
}
