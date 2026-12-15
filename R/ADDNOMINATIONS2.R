# ==============================================================================
# 1. Updated PF Category Splitter & Normalizer
# ==============================================================================
transform_to_split_pf_categories_chr <- function(vec) {
  x <- as.character(vec)
  
  # Protect single PF categories containing "/" (including parentheticals like "(Step Up / Step Down)")
  prot_other_1L <- "Other Structured__SLASH__Lifestyle Interventions"
  prot_step_1L  <- "Sub-Acute Services (Step Up__SLASH__Step Down)"
  
  x <- stringr::str_replace_all(
    x,
    stringr::regex("Other\\s+Structured\\s*/\\s*Lifestyle\\s+Interventions", ignore_case = TRUE),
    prot_other_1L
  )
  x <- stringr::str_replace_all(
    x,
    stringr::regex("Sub-Acute\\s+Services\\s*\\(\\s*Step\\s+Up\\s*/\\s*Step\\s+Down\\s*\\)", ignore_case = TRUE),
    prot_step_1L
  )
  # Protect any remaining parenthetical expressions that contain "/"
  x <- stringr::str_replace_all(x, "\\(([^()]+)\\)", function(m) {
    stringr::str_replace_all(m, "/", "__SLASH__")
  })
  
  # Split multi-category slash-delimited lists (e.g., "Primary Care / SPT") into pipe tokens
  x <- stringr::str_replace_all(x, "\\s*/\\s*", " | ")
  
  # Restore protected slashes
  x <- stringr::str_replace_all(x, stringr::fixed("__SLASH__"), "/")
  x <- stringr::str_replace_all(x, stringr::fixed(prot_other_1L), "Other Structured / Lifestyle Interventions")
  x <- stringr::str_replace_all(x, stringr::fixed(prot_step_1L),  "Sub-Acute Services (Step Up / Step Down)")
  x
}
# ==============================================================================
# 1. Updated Planning Framework Category Normalizer
# ==============================================================================
transform_to_norm_pf_cat_chr <- function(vec, target_pf_cats_chr = character()) {
  target_clean_chr <- unique(stringr::str_squish(as.character(target_pf_cats_chr)))
  target_clean_chr <- target_clean_chr[!is.na(target_clean_chr) & nzchar(target_clean_chr)]
  target_low_chr   <- stringr::str_to_lower(target_clean_chr)
  target_sing_chr  <- stringr::str_remove(target_low_chr, "s$")
  
  vapply(as.character(vec), function(val) {
    s <- stringr::str_squish(val)
    s_low <- stringr::str_to_lower(s)
    
    if (is.na(s) || !nzchar(s) ||
        s_low %in% c("na", "ns", "unsure", "unknown", "uncertain", "not sure",
                     "other", "other multi", "other muti",
                     "unspecified", "general / unspecified", "none", "none / na")) {
      return("Other")
    }
    
    if (s_low %in% c("other structured/lifestyle interventions",
                     "other structured / lifestyle interventions")) {
      return("Other Structured / Lifestyle Interventions")
    }
    if (s_low %in% c("support and rehabilitation",
                     "support and rehabilitation services",
                     "support and rehabilitation services (individual)")) {
      return("Support and Rehabilitation Services")
    }
    if (s_low %in% c("care coordination and liaison",
                     "care coordination and liaison services",
                     "care coordination and liason services",
                     "care coordination and liaison consultation")) {
      return("Care Coordination and Liaison Services")
    }
    if (stringr::str_starts(s_low, "non-acute extended treatment")) {
      return("Non-Acute Extended Treatment and Rehabilitation Services")
    }
    if (s_low %in% c("sub-acute services (step up and step down)",
                     "sub-acute services (step up / step down)",
                     "sub-acute services (step up/step down)",
                     "sub-acute services (step up",
                     "step down)")) {
      return("Sub-Acute Services (Step Up / Step Down)")
    }
    if (s_low == "family and carer support (group-based)") {
      return("Family and Carer Support")
    }
    if (s_low == "structured psychoeducation") {
      return("Structured Psychoeducation for help-seeking")
    }
    
    if (length(target_clean_chr) > 0L) {
      exact_idx <- match(s_low, target_low_chr)
      if (!is.na(exact_idx)) return(target_clean_chr[exact_idx])
      
      sing_idx <- match(stringr::str_remove(s_low, "s$"), target_sing_chr)
      if (!is.na(sing_idx)) return(target_clean_chr[sing_idx])
      
      if (s_low == "spt") {
        spt_hits <- which(stringr::str_detect(target_low_chr, "^(structured\\s+)?psychological\\s+therap"))
        if (length(spt_hits) > 0L) return(target_clean_chr[spt_hits[1L]])
      }
      
      if (s_low %in% c("consultation liaison", "consultation-liaison")) {
        cl_hits <- which(target_low_chr == "consultation liaison")
        if (length(cl_hits) > 0L) return(target_clean_chr[cl_hits[1L]])
      }
    }
    
    s
  }, character(1L), USE.NAMES = FALSE)
}

transform_to_harmonized_ce_menu_tb <- function(ce_tb) {
  grp_vars_chr <- c("PF_Category", "Intervention_Type", "Intervention", "Disorder", "Severity", "Population")
  
  out_tb <- ce_tb %>%
    dplyr::mutate(PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]])) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Aus_Papers             = max(.data[["Aus_Papers"]]),
      Aus_Total              = sum(.data[["Aus_Total"]]),
      Aus_CE_N               = sum(.data[["Aus_CE_N"]]),
      Aus_Not_CE_N           = sum(.data[["Aus_Not_CE_N"]]),
      Aus_Unc_N              = sum(.data[["Aus_Unc_N"]]),
      Intl_Papers            = max(.data[["Intl_Papers"]]),
      Intl_Total             = sum(.data[["Intl_Total"]]),
      Intl_CE_N              = sum(.data[["Intl_CE_N"]]),
      Intl_Not_CE_N          = sum(.data[["Intl_Not_CE_N"]]),
      Intl_Unc_N             = sum(.data[["Intl_Unc_N"]]),
      Nominated              = make_summary_of_extra_col(.data[["Nominated"]]),
      Specific_Interventions = make_summary_of_extra_col(.data[["Specific_Interventions"]], sep_1L = " || "),
      .groups                = "drop"
    ) %>%
    dplyr::mutate(
      Aus_Already_Assessed = .data[["Aus_Total"]] >= 1L,
      Aus_CE_Str           = make_formatted_n_pct(.data[["Aus_CE_N"]],     .data[["Aus_Total"]]),
      Aus_Not_CE_Str       = make_formatted_n_pct(.data[["Aus_Not_CE_N"]], .data[["Aus_Total"]]),
      Aus_Unc_Str          = make_formatted_n_pct(.data[["Aus_Unc_N"]],    .data[["Aus_Total"]]),
      Intl_CE_Str          = make_formatted_n_pct(.data[["Intl_CE_N"]],    .data[["Intl_Total"]]),
      Intl_Not_CE_Str      = make_formatted_n_pct(.data[["Intl_Not_CE_N"]],.data[["Intl_Total"]]),
      Intl_Unc_Str         = make_formatted_n_pct(.data[["Intl_Unc_N"]],   .data[["Intl_Total"]])
    ) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )
  
  attr(out_tb, "unique_aus_total")  <- attr(ce_tb, "unique_aus_total")
  attr(out_tb, "unique_intl_total") <- attr(ce_tb, "unique_intl_total")
  attr(out_tb, "expanded_pf_cats")  <- attr(ce_tb, "expanded_pf_cats")
  out_tb
}

# ==============================================================================
# 2. Updated Nominations Aggregation (Omits 'Resources: ...' in Footnotes)
# ==============================================================================
make_nominations_dist_tb <- function(nom_tb,
                                     target_pf_cats_chr = character(),
                                     expand_pf_tokens_1L_lgl = TRUE,
                                     exclude_med_neuro_1L_lgl = TRUE) {
  clean_field_chr <- function(df, candidates_chr) {
    col_1L <- get_first_col_chr(df, candidates_chr)
    if (is.na(col_1L)) return(rep(NA_character_, nrow(df)))
    val <- stringr::str_replace_all(as.character(df[[col_1L]]), "[\\r\\n\\t]+", " ") %>%
      stringr::str_squish()
    dplyr::if_else(
      is.na(val) | !nzchar(val) | stringr::str_to_upper(val) %in% c("NA", "NS", "NONE", "—", "-"),
      NA_character_,
      val
    )
  }
  
  work_tb <- nom_tb %>%
    dplyr::mutate(
      .row_id           = dplyr::row_number(),
      PF_Category_Raw   = transform_to_split_pf_categories_chr(.data[["PF category"]]),
      PF_Category       = transform_to_clean_code_str(.data[["PF_Category_Raw"]], "Other"),
      Intervention_Type = transform_to_clean_code_str(.data[["SPT code"]], "General / Unspecified", domain_1L = "spt"),
      Disorder          = transform_to_clean_code_str(.data[["Disorder code"]], "Unspecified", domain_1L = "disorder"),
      Severity          = transform_to_clean_code_str(.data[["Severity code"]], "Unspecified", domain_1L = "severity"),
      Population        = transform_to_clean_code_str(.data[["Population age code"]], "Unspecified"),
      Population        = dplyr::if_else(
        stringr::str_to_lower(.data[["Population"]]) == "unspecified",
        "Unspecified",
        stringr::str_to_upper(.data[["Population"]])
      ),
      .nom_name         = clean_field_chr(., c("Intervention Name", "Intervention_Name", "Intervention"))
    )
  
  if (isTRUE(exclude_med_neuro_1L_lgl)) {
    med_neuro_lgl <- stringr::str_detect(
      stringr::str_to_lower(work_tb[["PF_Category"]]),
      "medication|pharmacotherap|neuromodulation"
    ) | stringr::str_to_upper(work_tb[["Intervention_Type"]]) %in% c("DBS", "TMS", "RTMS", "ECT", "TDCS")
    
    work_tb <- work_tb[!med_neuro_lgl, , drop = FALSE]
  }
  
  work_tb <- work_tb %>%
    dplyr::mutate(
      .nom_desc_full = sprintf("[Nominated] %s", dplyr::coalesce(.data[[".nom_name"]], "Nominated service/support"))
    )
  
  if (isTRUE(expand_pf_tokens_1L_lgl)) {
    work_tb <- work_tb %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      ) %>%
      dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)
  } else {
    work_tb <- work_tb %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      )
  }
  
  grp_vars_chr <- c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")
  
  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Nom_Total         = dplyr::n(),
      Nom_Interventions = make_summary_of_extra_col(.data[[".nom_desc_full"]], sep_1L = " || "),
      .groups           = "drop"
    )
}

# ==============================================================================
# 3. Re-Run Integration, Update Guide Text in Rmd & Render PDF, Word, HTML
# ==============================================================================
ce_clean_menu_tb    <- transform_to_harmonized_ce_menu_tb(ce_only_menu_tb)
ce_plus_eff_menu_tb <- add_effectiveness_to_menu_tb(ce_clean_menu_tb, eff_source_obj)
eag_menu_tb         <- add_nominations_to_menu_tb(ce_plus_eff_menu_tb, nominations_tb, exclude_med_neuro_1L_lgl = TRUE)

cat("\n=== Deduplicated Planning Framework Categories ===\n")
print(sort(unique(eag_menu_tb[["PF_Category"]])))

saveRDS(eag_menu_tb, menu_rds_1L)

rmd_text_1L <- paste(readLines(rmd_path_1L, warn = FALSE), collapse = "\n")

# Update Guide text: use "Planning Framework Category" & remove row/cell-format sentence
rmd_text_1L <- rmd_text_1L %>%
  stringr::str_replace(
    stringr::fixed(
      "organised by **Chapter (PF Category) > Subsection (Intervention Type) > Category > Disorder > Severity > Population (Age Group)** (`r nrow(menu_tb)` chapter-stratum rows across `r dplyr::n_distinct(menu_tb[['PF_Category']])` Planning Framework categories). Cost-effectiveness cells report `n (%)` within each cohort and row; strata represented only in the effectiveness evidence base display `—` for cost-effectiveness results."
    ),
    stringr::fixed(
      "organised by **Chapter (Planning Framework Category) > Subsection (Intervention Type) > Category > Disorder > Severity > Population (Age Group)**."
    )
  ) %>%
  stringr::str_replace_all(stringr::fixed("applicable PF Category chapter"), "applicable Planning Framework Category chapter") %>%
  stringr::str_replace_all(stringr::fixed("each PF Category chapter"),       "each Planning Framework Category chapter")

writeLines(strsplit(rmd_text_1L, "\n", fixed = TRUE)[[1L]], rmd_path_1L)

# write_rendered_interventions_menu("pdf_document",  "pdf",  rmd_path_1L, out_dir_1L, report_date_1L, font_1L)
write_rendered_interventions_menu("word_document", "docx", rmd_path_1L, out_dir_1L, report_date_1L, font_1L)
write_rendered_interventions_menu("html_document", "html", rmd_path_1L, out_dir_1L, report_date_1L, font_1L)