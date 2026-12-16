# Functions go here prior to export to libraries
add_ce_classifications <- function(
    data_tb,
    t_low_aud_1L_dbl  = 64000,
    t_high_aud_1L_dbl = 96000,
    wtp_aud_1L_dbl    = 96000,
    prob_cut_1L_dbl   = 0.60
) {
  stopifnot(is.data.frame(data_tb))
  
  prob_raw_dbl <- get_vec_typed(data_tb, "CE_Probability", "numeric")
  prob_ce_dbl  <- dplyr::if_else(!is.na(prob_raw_dbl) & prob_raw_dbl > 1, prob_raw_dbl / 100, prob_raw_dbl)
  cost_p_dbl   <- get_vec_typed(data_tb, "Cost_P_Value", "numeric")
  cost_lo_dbl  <- get_vec_typed(data_tb, "Cost_CI_Lower", "numeric")
  cost_hi_dbl  <- get_vec_typed(data_tb, "Cost_CI_Upper", "numeric")
  out_p_dbl    <- get_vec_typed(data_tb, "Outcome_P_Value", "numeric")
  out_lo_dbl   <- get_vec_typed(data_tb, "Outcome_CI_Lower", "numeric")
  out_hi_dbl   <- get_vec_typed(data_tb, "Outcome_CI_Upper", "numeric")
  out_meas_chr <- stringr::str_to_upper(stringr::str_trim(
    dplyr::coalesce(get_vec_typed(data_tb, "Outcome_Measure", "character"), "")
  ))
  
  work_tb <- data_tb %>%
    dplyr::mutate(
      .stat_chr          = stringr::str_to_upper(stringr::str_trim(
        dplyr::coalesce(get_vec_typed(., "Statistic_Type", "character"), "")
      )),
      .ce_status_chr     = stringr::str_to_lower(stringr::str_trim(
        dplyr::coalesce(get_vec_typed(., "Cost_Effectiveness_Status", "character"), "")
      )),
      .ce_val_dbl        = get_vec_typed(., "Cost_Effectiveness_Value", "numeric"),
      .ce_lo_dbl         = get_vec_typed(., "CE_CI_Lower", "numeric"),
      .ce_hi_dbl         = get_vec_typed(., "CE_CI_Upper", "numeric"),
      .study_wtp_aud_dbl = get_vec_typed(., "Study_WTP_AUD", "numeric"),
      .conv_wtp_aud_dbl  = get_vec_typed(., "Converted_WTP_AUD", "numeric"),
      .prob_ce_dbl       = prob_ce_dbl,
      .has_prob_lgl      = !is.na(.data$.prob_ce_dbl),
      .has_ce_ci_lgl     = !is.na(.data$.ce_lo_dbl) & !is.na(.data$.ce_hi_dbl),
      .inc_cost_dbl      = get_vec_typed(., "Incremental_Cost", "numeric"),
      .inc_out_dbl       = get_vec_typed(., "Incremental_Outcome", "numeric"),
      .is_intl_lgl       = get_vec_typed(., "Is_International", "logical"),
      .sw_quad_lgl       = get_vec_typed(., "SW_Quadrant", "logical"),
      .use_sec_b_lgl     = get_vec_typed(., "Use_Section_B_Manual", "logical"),
      .nat_out_lgl       = !.data$.stat_chr %in% c("ICER", "INMB", "NMB", "ROI") &
        !out_meas_chr %in% c("QALY", "QALYS", "DALY", "DALYS"),
      .use_sec_c_lgl     = get_vec_typed(., "Use_Section_C_Natural", "logical") | .data$.nat_out_lgl,
      .cost_dir_chr      = dplyr::case_when(
        (!is.na(cost_p_dbl) & cost_p_dbl < 0.05) | get_ci_excludes_zero(cost_lo_dbl, cost_hi_dbl) ~ dplyr::case_when(
          !is.na(.data$.inc_cost_dbl) & .data$.inc_cost_dbl < 0 ~ "lower",
          !is.na(.data$.inc_cost_dbl) & .data$.inc_cost_dbl > 0 ~ "higher",
          !is.na(cost_hi_dbl) & cost_hi_dbl < 0 ~ "lower",
          !is.na(cost_lo_dbl) & cost_lo_dbl > 0 ~ "higher",
          TRUE ~ "ns"
        ),
        TRUE ~ "ns"
      ),
      .qaly_dir_chr      = dplyr::case_when(
        (!is.na(out_p_dbl) & out_p_dbl < 0.05) | get_ci_excludes_zero(out_lo_dbl, out_hi_dbl) ~ dplyr::case_when(
          !is.na(.data$.inc_out_dbl) & .data$.inc_out_dbl > 0 ~ "higher",
          !is.na(.data$.inc_out_dbl) & .data$.inc_out_dbl < 0 ~ "lower",
          !is.na(out_lo_dbl) & out_lo_dbl > 0 ~ "higher",
          !is.na(out_hi_dbl) & out_hi_dbl < 0 ~ "lower",
          TRUE ~ "ns"
        ),
        TRUE ~ "ns"
      )
    )
  
  sec_a_chr <- make_sec_a_ce_chr(work_tb, t_low_aud_1L_dbl, t_high_aud_1L_dbl, prob_cut_1L_dbl)
  sec_b_chr <- make_sec_b_ce_chr(work_tb)
  sec_c_chr <- make_sec_c_ce_chr(work_tb)
  
  base_class_chr <- dplyr::case_when(
    work_tb$.use_sec_b_lgl ~ sec_b_chr,
    work_tb$.use_sec_c_lgl ~ sec_c_chr,
    TRUE                   ~ sec_a_chr
  )
  
  final_class_chr <- make_sec_d_ce_chr(
    work_tb           = work_tb,
    base_class_chr    = base_class_chr,
    t_low_aud_1L_dbl  = t_low_aud_1L_dbl,
    t_high_aud_1L_dbl = t_high_aud_1L_dbl,
    wtp_aud_1L_dbl    = wtp_aud_1L_dbl,
    prob_cut_1L_dbl   = prob_cut_1L_dbl
  )
  
  data_tb %>%
    dplyr::mutate(
      data_tb,
      CE_Classification       = final_class_chr,
      CE_Needs_Escalation_lgl = stringr::str_detect(
        dplyr::coalesce(final_class_chr, ""),
        "judgement call|check with|Uncertain|Check calculated ICER"
      )
    )
}
add_effectiveness_to_menu_tb <- function(ce_menu_tb, eff_tb) {
  if (is.null(eff_tb) || !is.data.frame(eff_tb) || nrow(eff_tb) == 0L) {
    return(
      ce_menu_tb %>%
        dplyr::mutate(
          Eff_Total          = 0L,
          Effective_Overall  = "—",
          Variation_Features = "—",
          Evidence_Sources   = "—",
          In_CE_Dataset      = TRUE
        )
    )
  }
  
  ce_pf_cats_chr <- unique(ce_menu_tb[["PF_Category"]])
  eff_dist_tb <- make_effectiveness_dist_tb(
    eff_tb                  = eff_tb,
    target_pf_cats_chr      = ce_pf_cats_chr,
    expand_pf_tokens_1L_lgl = isTRUE(attr(ce_menu_tb, "expanded_pf_cats"))
  )
  
  cat("\n=== PF Category Harmonization Check ===\n")
  cat("CE Menu PF Categories:\n")
  print(sort(ce_pf_cats_chr))
  cat("Effectiveness PF Categories:\n")
  print(sort(unique(eff_dist_tb[["PF_Category"]])))
  unmatched_pf_chr <- setdiff(sort(unique(eff_dist_tb[["PF_Category"]])), ce_pf_cats_chr)
  if (length(unmatched_pf_chr) > 0L) {
    cat("Effectiveness PF Categories not in CE Menu (will appear as new chapters):\n")
    print(unmatched_pf_chr)
  }
  
  make_norm_join_cols <- function(df) {
    df %>%
      dplyr::mutate(
        .j_pf    = stringr::str_to_lower(stringr::str_squish(.data[["PF_Category"]])),
        .j_itype = stringr::str_to_lower(stringr::str_squish(.data[["Intervention_Type"]])),
        .j_dis   = stringr::str_to_lower(stringr::str_squish(.data[["Disorder"]])),
        .j_pop   = stringr::str_to_lower(stringr::str_squish(.data[["Population"]])),
        .j_sev   = stringr::str_to_lower(stringr::str_squish(.data[["Severity"]]))
      )
  }
  
  join_keys_chr <- c(".j_pf", ".j_itype", ".j_dis", ".j_pop", ".j_sev")
  
  ce_keyed_tb  <- make_norm_join_cols(ce_menu_tb)
  eff_keyed_tb <- make_norm_join_cols(eff_dist_tb) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(join_keys_chr)), .keep_all = TRUE)
  
  eff_payload_tb <- eff_keyed_tb %>%
    dplyr::select(
      dplyr::all_of(join_keys_chr),
      "Eff_Total", "Effective_Overall", "Variation_Features",
      "Evidence_Sources", "Eff_Interventions"
    )
  
  # 1. Attach effectiveness outcomes to matching CE menu strata
  ce_joined_tb <- ce_keyed_tb %>%
    dplyr::left_join(eff_payload_tb, by = join_keys_chr) %>%
    dplyr::mutate(
      Eff_Total          = dplyr::coalesce(.data[["Eff_Total"]], 0L),
      Effective_Overall  = dplyr::coalesce(.data[["Effective_Overall"]], "—"),
      Variation_Features = dplyr::coalesce(.data[["Variation_Features"]], "—"),
      Evidence_Sources   = dplyr::coalesce(.data[["Evidence_Sources"]], "—"),
      Specific_Interventions = dplyr::if_else(
        !is.na(.data[["Specific_Interventions"]]) & .data[["Specific_Interventions"]] != "—",
        .data[["Specific_Interventions"]],
        dplyr::coalesce(.data[["Eff_Interventions"]], "—")
      ),
      In_CE_Dataset      = TRUE
    ) %>%
    dplyr::select(-dplyr::all_of(c(join_keys_chr, "Eff_Interventions")))
  
  # 2. Append effectiveness-only strata (not in CE dataset) with missing ("—") CE results
  eff_only_tb <- eff_keyed_tb %>%
    dplyr::anti_join(ce_keyed_tb, by = join_keys_chr) %>%
    dplyr::transmute(
      PF_Category            = .data[["PF_Category"]],
      Intervention_Type      = .data[["Intervention_Type"]],
      Intervention           = "Unspecified",
      Disorder               = .data[["Disorder"]],
      Severity               = .data[["Severity"]],
      Population             = .data[["Population"]],
      Aus_Papers             = 0L,
      Aus_Total              = 0L,
      Aus_CE_N               = 0L,
      Aus_Not_CE_N           = 0L,
      Aus_Unc_N              = 0L,
      Intl_Papers            = 0L,
      Intl_Total             = 0L,
      Intl_CE_N              = 0L,
      Intl_Not_CE_N          = 0L,
      Intl_Unc_N             = 0L,
      Nominated              = "—",
      Specific_Interventions = dplyr::coalesce(.data[["Eff_Interventions"]], "—"),
      Aus_Already_Assessed   = FALSE,
      Aus_CE_Str             = "—",
      Aus_Not_CE_Str         = "—",
      Aus_Unc_Str            = "—",
      Intl_CE_Str            = "—",
      Intl_Not_CE_Str        = "—",
      Intl_Unc_Str           = "—",
      Eff_Total              = .data[["Eff_Total"]],
      Effective_Overall      = .data[["Effective_Overall"]],
      Variation_Features     = .data[["Variation_Features"]],
      Evidence_Sources       = .data[["Evidence_Sources"]],
      In_CE_Dataset          = FALSE
    )
  
  combined_tb <- dplyr::bind_rows(ce_joined_tb, eff_only_tb) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )
  
  attr(combined_tb, "unique_aus_total")  <- attr(ce_menu_tb, "unique_aus_total")
  attr(combined_tb, "unique_intl_total") <- attr(ce_menu_tb, "unique_intl_total")
  attr(combined_tb, "expanded_pf_cats")  <- attr(ce_menu_tb, "expanded_pf_cats")
  attr(combined_tb, "unique_eff_total")  <- nrow(eff_tb)
  
  cat(sprintf(
    "\n=== Integrated Menu Summary ===\nCE strata matched to effectiveness: %d / %d\nEffectiveness-only strata added (with missing CE results): %d\nTotal integrated menu rows: %d\n",
    sum(ce_joined_tb[["Eff_Total"]] > 0L), nrow(ce_joined_tb),
    nrow(eff_only_tb),
    nrow(combined_tb)
  ))
  
  combined_tb
}
add_intervention_descriptions_tb <- function(hq_tb, aus_ic_tb = NULL, intl_ic_tb = NULL) {
  clean_desc_chr <- function(x) {
    x %>%
      as.character() %>%
      stringr::str_replace_all("[\\r\\n\\t]+", " ") %>%
      stringr::str_squish()
  }
  
  norm_col_names_chr <- function(nms) {
    nms %>%
      stringr::str_to_lower() %>%
      stringr::str_replace_all("[^a-z0-9]+", "_") %>%
      stringr::str_replace_all("^_|_$", "")
  }
  
  split_numbered_subarms_chr <- function(txt_1L) {
    if (is.na(txt_1L) || !nzchar(txt_1L)) return(character(0L))
    if (!stringr::str_detect(txt_1L, "^\\s*\\(?\\d{1,2}[\\.)]\\s+")) {
      return(stringr::str_squish(txt_1L))
    }
    parts <- unlist(stringr::str_split(
      txt_1L,
      "\\s*\\|\\s*(?=\\(?\\d{1,2}[\\.)]\\s+)|(?<=[\\.;])\\s+(?=\\(?\\d{1,2}[\\.)]\\s+)"
    ))
    parts <- stringr::str_squish(parts)
    parts[nzchar(parts)]
  }
  
  strip_arm_num_chr <- function(x) {
    x %>%
      stringr::str_to_lower() %>%
      stringr::str_remove("^\\s*\\(?\\d{1,2}\\)\\s*") %>%
      stringr::str_remove("^\\s*\\d{1,2}\\.\\s+") %>%
      stringr::str_squish()
  }
  
  get_arm_num_chr <- function(x) {
    s <- stringr::str_squish(as.character(x))
    m1 <- stringr::str_match(s, "^\\(?(\\d{1,2})[\\.)]\\s*")[, 2L]
    m2 <- stringr::str_match(
      stringr::str_to_lower(s),
      "\\b(?:arm|group|int(?:ervention)?|comp(?:arison)?|option|strategy)\\s*#?\\s*(\\d{1,2})\\b"
    )[, 2L]
    dplyr::coalesce(m1, m2)
  }
  
  get_acronyms_ls <- function(chr_vec) {
    lapply(as.character(chr_vec), function(s) {
      if (is.na(s) || !nzchar(s)) return(character(0L))
      m <- stringr::str_match_all(s, "\\(([A-Za-z][A-Za-z0-9\\-]{1,10})\\)")[[1L]]
      ac <- if (nrow(m) > 0L) stringr::str_to_lower(m[, 2L]) else character(0L)
      unique(setdiff(ac, c("e.g", "i.e", "etc", "tau", "cau", "tr", "cyp", "ns")))
    })
  }
  
  get_word_tokens_ls <- function(chr_vec) {
    stopwords_chr <- c(
      "the", "and", "for", "with", "plus", "tau", "cau", "care", "usual",
      "treatment", "therapy", "group", "session", "sessions", "weeks", "week",
      "month", "months", "year", "years", "added", "based", "program", "programme"
    )
    lapply(stringr::str_to_lower(chr_vec), function(s) {
      if (is.na(s) || !nzchar(s)) return(character(0L))
      w <- unlist(stringr::str_split(s, "[^a-z0-9]+"))
      unique(w[nchar(w) >= 2L & !w %in% stopwords_chr & !stringr::str_detect(w, "^\\d+$")])
    })
  }
  
  collapse_text_cols_chr <- function(df, cols_chr) {
    if (length(cols_chr) == 0L) return(rep("", nrow(df)))
    apply(df[, cols_chr, drop = FALSE], 1L, function(r) {
      vals <- stringr::str_squish(as.character(r))
      vals <- vals[!is.na(vals) & nzchar(vals) & !vals %in% c("NA", "—", "-")]
      if (length(vals) == 0L) "" else paste(unique(vals), collapse = " | ")
    })
  }
  
  desc_norm_candidates_chr <- c(
    "intervention_description", "intervention_desc", "description", "specific_intervention"
  )
  
  hq_norm_nms  <- norm_col_names_chr(names(hq_tb))
  existing_idx <- match(desc_norm_candidates_chr, hq_norm_nms)
  existing_idx <- existing_idx[!is.na(existing_idx)]
  
  if (length(existing_idx) > 0L) {
    existing_col_1L <- names(hq_tb)[existing_idx[1L]]
    cleaned_vec <- clean_desc_chr(hq_tb[[existing_col_1L]])
    non_empty_n <- sum(!is.na(cleaned_vec) & nzchar(cleaned_vec) & !cleaned_vec %in% c("NA", "—", "-"))
    if (non_empty_n > 0L) {
      hq_tb[["Intervention_Description_Clean"]] <- dplyr::if_else(
        is.na(cleaned_vec) | !nzchar(cleaned_vec) | cleaned_vec %in% c("NA", "—", "-"),
        NA_character_,
        transform_to_clean_single_desc(cleaned_vec)
      )
      cat(sprintf("Using existing description column '%s' (%d/%d rows populated).\n", existing_col_1L, non_empty_n, nrow(hq_tb)))
      return(hq_tb)
    }
  }
  
  detect_arm_cols_chr <- function(nms, norm_nms, exclude_actual_chr = character()) {
    keep <- stringr::str_detect(norm_nms, "interv|arm|strateg|treat|option|program|model|label|name|title|desc|note|comment") &
      !stringr::str_detect(norm_nms, "code|type|cat|class|compar|control|paper|study|ref|author|journal|year|icer|cost|qaly|daly|effect|nomin|ce_|quality|cohort") &
      !(nms %in% exclude_actual_chr)
    nms[keep]
  }
  
  class_norm_candidates_chr <- c(
    "cohort", "intervention_description_code", "class_pf_category", "pf_category",
    "class_spt_code", "sub_category", "class_disorder_code", "disorder",
    "class_severity_code", "severity", "class_pop_age_code", "population_age_code",
    "effective", "nominated", "ce_classification", "quality"
  )
  
  hq_name_map  <- stats::setNames(names(hq_tb), hq_norm_nms)
  paper_key_1L <- intersect(c("paper_id", "study_id", "ref_id", "citation", "author_year", "id"), hq_norm_nms)[1L]
  
  prepare_single_ic_tb <- function(ic_df, source_cohort_1L) {
    if (is.null(ic_df) || !is.data.frame(ic_df) || nrow(ic_df) == 0L) return(NULL)
    ic_norm <- norm_col_names_chr(names(ic_df))
    d_idx   <- match(desc_norm_candidates_chr, ic_norm)
    d_idx   <- d_idx[!is.na(d_idx)]
    p_idx   <- match(c("paper_id", "study_id", "ref_id", "citation", "author_year", "id"), ic_norm)
    p_idx   <- p_idx[!is.na(p_idx)]
    if (length(d_idx) == 0L || length(p_idx) == 0L) return(NULL)
    
    d_col_1L   <- names(ic_df)[d_idx[1L]]
    p_col_1L   <- names(ic_df)[p_idx[1L]]
    arm_cols   <- detect_arm_cols_chr(names(ic_df), ic_norm, exclude_actual_chr = d_col_1L)
    role_col   <- names(ic_df)[stringr::str_detect(ic_norm, "^(role|arm_type|arm_role|group_type|intervention_or_comparator)$")][1L]
    qual_col   <- names(ic_df)[stringr::str_detect(ic_norm, "^quality$")][1L]
    ic_map     <- stats::setNames(names(ic_df), ic_norm)
    shared_cls <- intersect(class_norm_candidates_chr, intersect(hq_norm_nms, ic_norm))
    
    out <- tibble::tibble(
      .source_cohort = rep(source_cohort_1L, nrow(ic_df)),
      .paper_norm    = stringr::str_to_lower(stringr::str_squish(as.character(ic_df[[p_col_1L]]))),
      .desc_val      = clean_desc_chr(ic_df[[d_col_1L]]),
      .arm_text      = collapse_text_cols_chr(ic_df, arm_cols),
      .role_val      = if (!is.na(role_col)) stringr::str_to_lower(stringr::str_squish(as.character(ic_df[[role_col]]))) else rep(NA_character_, nrow(ic_df)),
      .qual_val      = if (!is.na(qual_col)) stringr::str_to_upper(stringr::str_squish(as.character(ic_df[[qual_col]]))) else rep(NA_character_, nrow(ic_df))
    )
    for (cn in class_norm_candidates_chr) {
      out[[cn]] <- if (cn %in% shared_cls) as.character(ic_df[[ic_map[[cn]]]]) else rep(NA_character_, nrow(ic_df))
    }
    
    out %>%
      dplyr::filter(
        !is.na(.data[[".paper_norm"]]), nzchar(.data[[".paper_norm"]]),
        !is.na(.data[[".desc_val"]]), nzchar(.data[[".desc_val"]]),
        !.data[[".desc_val"]] %in% c("NA", "—", "-")
      ) %>%
      dplyr::mutate(.sub_arms = lapply(.data[[".desc_val"]], split_numbered_subarms_chr)) %>%
      tidyr::unnest(".sub_arms") %>%
      dplyr::mutate(.desc_val = .data[[".sub_arms"]]) %>%
      dplyr::select(-".sub_arms")
  }
  
  ic_valid_tb <- dplyr::bind_rows(
    prepare_single_ic_tb(aus_ic_tb,  "Australia"),
    prepare_single_ic_tb(intl_ic_tb, "International")
  )
  
  if (is.null(ic_valid_tb) || nrow(ic_valid_tb) == 0L || is.na(paper_key_1L)) {
    fallback_col_1L <- get_first_col_chr(hq_tb, c("Final_Intervention", "Intervention"))
    hq_tb[["Intervention_Description_Clean"]] <- if (!is.na(fallback_col_1L)) {
      transform_to_clean_single_desc(clean_desc_chr(hq_tb[[fallback_col_1L]]))
    } else {
      NA_character_
    }
    return(hq_tb)
  }
  
  hq_arm_cols_chr  <- detect_arm_cols_chr(names(hq_tb), hq_norm_nms)
  hq_comp_cols_chr <- names(hq_tb)[
    stringr::str_detect(hq_norm_nms, "compar|control") &
      !stringr::str_detect(hq_norm_nms, "code|type|cat|class|id")
  ]
  hq_other_text_cols_chr <- setdiff(
    names(hq_tb)[!stringr::str_detect(hq_norm_nms, "paper|study|ref|author|journal|year|compar|control|cohort|quality|ce_")],
    hq_arm_cols_chr
  )
  shared_class_norm_chr <- intersect(class_norm_candidates_chr, hq_norm_nms)
  
  ic_arm_base_chr <- strip_arm_num_chr(ic_valid_tb[[".arm_text"]])
  ic_arm_num_chr  <- dplyr::coalesce(get_arm_num_chr(ic_valid_tb[[".arm_text"]]), get_arm_num_chr(ic_valid_tb[[".desc_val"]]))
  ic_acronyms_ls  <- get_acronyms_ls(paste(ic_valid_tb[[".arm_text"]], ic_valid_tb[[".desc_val"]]))
  ic_tokens_ls    <- get_word_tokens_ls(paste(ic_valid_tb[[".arm_text"]], ic_valid_tb[[".desc_val"]]))
  
  hq_paper_norm_chr <- stringr::str_to_lower(stringr::str_squish(as.character(hq_tb[[hq_name_map[[paper_key_1L]]]])))
  hq_cohort_chr     <- if ("Cohort" %in% names(hq_tb)) stringr::str_squish(as.character(hq_tb[["Cohort"]])) else rep(NA_character_, nrow(hq_tb))
  hq_arm_text_chr   <- collapse_text_cols_chr(hq_tb, hq_arm_cols_chr)
  hq_other_text_chr <- collapse_text_cols_chr(hq_tb, hq_other_text_cols_chr)
  hq_comp_text_chr  <- collapse_text_cols_chr(hq_tb, hq_comp_cols_chr)
  hq_arm_base_chr   <- strip_arm_num_chr(hq_arm_text_chr)
  hq_comp_base_chr  <- strip_arm_num_chr(hq_comp_text_chr)
  hq_arm_num_chr    <- get_arm_num_chr(paste(hq_arm_text_chr, hq_other_text_chr))
  hq_tokens_ls      <- get_word_tokens_ls(paste(hq_arm_text_chr, hq_other_text_chr))
  hq_comp_tokens_ls <- get_word_tokens_ls(hq_comp_text_chr)
  
  hq_group_key_chr <- paste(dplyr::coalesce(hq_cohort_chr, "All"), hq_paper_norm_chr, sep = " || ")
  hq_by_group_ls   <- split(seq_len(nrow(hq_tb)), hq_group_key_chr)
  ic_by_paper_ls   <- split(seq_len(nrow(ic_valid_tb)), ic_valid_tb[[".paper_norm"]])
  
  matched_desc_chr    <- rep(NA_character_, nrow(hq_tb))
  disambiguated_n_int <- 0L
  tied_papers_ls      <- list()
  
  for (g_key in names(hq_by_group_ls)) {
    hq_rows <- hq_by_group_ls[[g_key]]
    p_key   <- hq_paper_norm_chr[hq_rows[1L]]
    coh_1L  <- hq_cohort_chr[hq_rows[1L]]
    
    if (is.na(p_key) || !nzchar(p_key) || is.null(ic_by_paper_ls[[p_key]])) next
    
    cand_rows <- ic_by_paper_ls[[p_key]]
    if (!is.na(coh_1L) && nzchar(coh_1L)) {
      coh_cand <- cand_rows[ic_valid_tb[[".source_cohort"]][cand_rows] == coh_1L]
      if (length(coh_cand) > 0L) cand_rows <- coh_cand
    }
    
    cand_descs <- ic_valid_tb[[".desc_val"]][cand_rows]
    
    if (length(unique(cand_descs)) == 1L) {
      matched_desc_chr[hq_rows] <- cand_descs[1L]
      next
    }
    
    score_mat <- matrix(0, nrow = length(hq_rows), ncol = length(cand_rows))
    
    for (r in seq_along(hq_rows)) {
      i <- hq_rows[r]
      for (k in seq_along(cand_rows)) {
        j <- cand_rows[k]
        sc <- 0
        
        role_val <- ic_valid_tb[[".role_val"]][j]
        if (!is.na(role_val) && stringr::str_detect(role_val, "compar|control|tau|usual care")) {
          sc <- sc - 80
        }
        if (nzchar(hq_comp_base_chr[i]) && nchar(hq_comp_base_chr[i]) >= 3L) {
          ic_full_low <- stringr::str_to_lower(paste(ic_arm_base_chr[j], ic_valid_tb[[".desc_val"]][j]))
          if (stringr::str_detect(ic_full_low, stringr::fixed(hq_comp_base_chr[i])) &&
              (!nzchar(hq_arm_base_chr[i]) || !stringr::str_detect(hq_arm_base_chr[i], stringr::fixed(hq_comp_base_chr[i])))) {
            sc <- sc - 70
          }
        }
        if (length(hq_comp_tokens_ls[[i]]) > 0L && length(ic_acronyms_ls[[j]]) > 0L) {
          comp_ac_hits <- length(intersect(hq_comp_tokens_ls[[i]], ic_acronyms_ls[[j]]))
          if (comp_ac_hits > 0L) sc <- sc - (65 * comp_ac_hits)
        }
        
        q_val <- ic_valid_tb[[".qual_val"]][j]
        if (!is.na(q_val) && identical(q_val, "H")) sc <- sc + 20
        
        if (nzchar(hq_arm_base_chr[i]) && nzchar(ic_arm_base_chr[j])) {
          if (identical(hq_arm_base_chr[i], ic_arm_base_chr[j])) {
            sc <- sc + 100
          } else if (stringr::str_detect(ic_arm_base_chr[j], stringr::fixed(hq_arm_base_chr[i])) ||
                     stringr::str_detect(hq_arm_base_chr[i], stringr::fixed(ic_arm_base_chr[j]))) {
            sc <- sc + 55
          }
        }
        if (length(hq_tokens_ls[[i]]) > 0L && length(ic_acronyms_ls[[j]]) > 0L) {
          ac_hits <- length(intersect(hq_tokens_ls[[i]], ic_acronyms_ls[[j]]))
          if (ac_hits > 0L) sc <- sc + (65 * ac_hits)
        }
        
        if (!is.na(hq_arm_num_chr[i]) && !is.na(ic_arm_num_chr[j])) {
          if (identical(hq_arm_num_chr[i], ic_arm_num_chr[j])) {
            sc <- sc + 50
          } else {
            sc <- sc - 50
          }
        }
        
        for (cn in shared_class_norm_chr) {
          hv <- stringr::str_to_lower(stringr::str_squish(as.character(hq_tb[[hq_name_map[[cn]]]][i])))
          iv <- stringr::str_to_lower(stringr::str_squish(as.character(ic_valid_tb[[cn]][j])))
          if (!is.na(hv) && !is.na(iv) && nzchar(hv) && nzchar(iv) &&
              !hv %in% c("na", "unspecified", "none / na") && !iv %in% c("na", "unspecified", "none / na")) {
            if (identical(hv, iv)) {
              sc <- sc + 15
            } else {
              h_toks <- stringr::str_squish(unlist(stringr::str_split(hv, "\\s*[|,]\\s*")))
              i_toks <- stringr::str_squish(unlist(stringr::str_split(iv, "\\s*[|,]\\s*")))
              ov <- length(intersect(h_toks, i_toks))
              if (ov > 0L) {
                sc <- sc + (10 * ov)
              } else {
                sc <- sc - 8
              }
            }
          }
        }
        
        if (length(hq_tokens_ls[[i]]) > 0L && length(ic_tokens_ls[[j]]) > 0L) {
          w_ov <- length(intersect(hq_tokens_ls[[i]], ic_tokens_ls[[j]]))
          sc <- sc + (4 * w_ov)
        }
        
        score_mat[r, k] <- sc
      }
    }
    
    if (length(hq_rows) > 1L) {
      for (r in seq_along(hq_rows)) {
        for (k in seq_along(cand_rows)) {
          if (r == k) score_mat[r, k] <- score_mat[r, k] + 0.5
        }
      }
      
      assigned_r <- logical(length(hq_rows))
      used_k     <- logical(length(cand_rows))
      
      while (!all(assigned_r) && !all(used_k)) {
        avail_mat <- score_mat
        avail_mat[assigned_r, ] <- -Inf
        avail_mat[, used_k]     <- -Inf
        best_pos <- which(avail_mat == max(avail_mat), arr.ind = TRUE)[1L, ]
        r_best <- best_pos[1L]
        k_best <- best_pos[2L]
        matched_desc_chr[hq_rows[r_best]] <- cand_descs[k_best]
        assigned_r[r_best] <- TRUE
        used_k[k_best]     <- TRUE
        disambiguated_n_int <- disambiguated_n_int + 1L
      }
      
      for (r in which(!assigned_r)) {
        best_descs <- unique(cand_descs[score_mat[r, ] == max(score_mat[r, ])])
        matched_desc_chr[hq_rows[r]] <- paste(best_descs, collapse = " || ")
      }
    } else {
      best_descs <- unique(cand_descs[score_mat[1L, ] == max(score_mat[1L, ])])
      if (length(best_descs) < length(unique(cand_descs))) {
        disambiguated_n_int <- disambiguated_n_int + 1L
      }
      if (length(best_descs) > 1L) {
        tied_papers_ls[[length(tied_papers_ls) + 1L]] <- sprintf(
          "[%s] %s -> %s",
          dplyr::coalesce(coh_1L, "NA"),
          as.character(hq_tb[[hq_name_map[[paper_key_1L]]]][hq_rows[1L]]),
          paste(best_descs, collapse = " || ")
        )
      }
      matched_desc_chr[hq_rows[1L]] <- paste(best_descs, collapse = " || ")
    }
  }
  
  cat_prefix_cols_chr <- intersect(
    c("Intervention_Description_Code", "Final_Intervention", "Class_SPT_Code", "Sub_Category", "Class_PF_Category"),
    names(hq_tb)
  )
  
  matched_desc_chr <- vapply(seq_along(matched_desc_chr), function(idx) {
    val <- matched_desc_chr[idx]
    if (is.na(val)) return(NA_character_)
    row_prefixes <- if (length(cat_prefix_cols_chr) > 0L) {
      unlist(stringr::str_split(as.character(unlist(hq_tb[idx, cat_prefix_cols_chr, drop = TRUE])), "\\s*[|,]\\s*"))
    } else {
      character(0L)
    }
    parts <- unlist(stringr::str_split(val, stringr::fixed(" || ")))
    parts_clean <- transform_to_clean_single_desc(parts, extra_prefixes_chr = row_prefixes)
    paste(unique(parts_clean), collapse = " || ")
  }, character(1L))
  
  aus_matched_n  <- sum(!is.na(matched_desc_chr) & hq_cohort_chr == "Australia", na.rm = TRUE)
  intl_matched_n <- sum(!is.na(matched_desc_chr) & hq_cohort_chr == "International", na.rm = TRUE)
  
  cat(sprintf(
    "Joined CE descriptions: %d/%d Australian rows and %d/%d International rows matched (%d multi-arm rows disambiguated).\n",
    aus_matched_n,  sum(hq_cohort_chr == "Australia", na.rm = TRUE),
    intl_matched_n, sum(hq_cohort_chr == "International", na.rm = TRUE),
    disambiguated_n_int
  ))
  
  hq_tb[["Intervention_Description_Clean"]] <- matched_desc_chr
  hq_tb
}
add_nominations_to_menu_tb <- function(base_menu_tb, nom_tb, exclude_med_neuro_1L_lgl = TRUE) {
  if (is.null(nom_tb) || !is.data.frame(nom_tb) || nrow(nom_tb) == 0L) {
    return(base_menu_tb)
  }
  
  existing_pf_cats_chr <- unique(base_menu_tb[["PF_Category"]])
  nom_dist_tb <- make_nominations_dist_tb(
    nom_tb                   = nom_tb,
    target_pf_cats_chr       = existing_pf_cats_chr,
    expand_pf_tokens_1L_lgl  = isTRUE(attr(base_menu_tb, "expanded_pf_cats")),
    exclude_med_neuro_1L_lgl = exclude_med_neuro_1L_lgl
  )
  
  cat("\n=== Nominations PF Category Harmonization Check ===\n")
  print(sort(unique(nom_dist_tb[["PF_Category"]])))
  unmatched_nom_pf_chr <- setdiff(sort(unique(nom_dist_tb[["PF_Category"]])), existing_pf_cats_chr)
  if (length(unmatched_nom_pf_chr) > 0L) {
    cat("Nomination PF Categories not yet in menu (will appear as new chapters):\n")
    print(unmatched_nom_pf_chr)
  }
  
  make_norm_join_cols <- function(df) {
    df %>%
      dplyr::mutate(
        .j_pf    = stringr::str_to_lower(stringr::str_squish(.data[["PF_Category"]])),
        .j_itype = stringr::str_to_lower(stringr::str_squish(.data[["Intervention_Type"]])),
        .j_dis   = stringr::str_to_lower(stringr::str_squish(.data[["Disorder"]])),
        .j_pop   = stringr::str_to_lower(stringr::str_squish(.data[["Population"]])),
        .j_sev   = stringr::str_to_lower(stringr::str_squish(.data[["Severity"]]))
      )
  }
  
  join_keys_chr <- c(".j_pf", ".j_itype", ".j_dis", ".j_pop", ".j_sev")
  
  menu_keyed_tb <- make_norm_join_cols(base_menu_tb)
  nom_keyed_tb  <- make_norm_join_cols(nom_dist_tb) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(join_keys_chr)), .keep_all = TRUE)
  
  nom_payload_tb <- nom_keyed_tb %>%
    dplyr::select(dplyr::all_of(join_keys_chr), "Nom_Total", "Nom_Interventions")
  
  # 1. Merge matching nominations into existing CE / Effectiveness strata
  merged_existing_tb <- menu_keyed_tb %>%
    dplyr::left_join(nom_payload_tb, by = join_keys_chr) %>%
    dplyr::mutate(
      .nom_n             = dplyr::coalesce(.data[["Nom_Total"]], 0L),
      Nominated          = dplyr::case_when(
        .data[[".nom_n"]] == 1L ~ "Yes",
        .data[[".nom_n"]] > 1L  ~ sprintf("Yes (%d)", .data[[".nom_n"]]),
        TRUE                    ~ .data[["Nominated"]]
      ),
      Specific_Interventions = dplyr::case_when(
        .data[[".nom_n"]] > 0L & !is.na(.data[["Specific_Interventions"]]) & .data[["Specific_Interventions"]] != "—" ~
          paste(.data[["Specific_Interventions"]], .data[["Nom_Interventions"]], sep = " || "),
        .data[[".nom_n"]] > 0L ~ .data[["Nom_Interventions"]],
        TRUE                   ~ .data[["Specific_Interventions"]]
      )
    ) %>%
    dplyr::select(-dplyr::all_of(c(join_keys_chr, "Nom_Total", ".nom_n", "Nom_Interventions")))
  
  # 2. Append nomination-only strata with missing ("—") CE and Effectiveness results
  nom_only_tb <- nom_keyed_tb %>%
    dplyr::anti_join(menu_keyed_tb, by = join_keys_chr) %>%
    dplyr::transmute(
      PF_Category            = .data[["PF_Category"]],
      Intervention_Type      = .data[["Intervention_Type"]],
      Intervention           = "Unspecified",
      Disorder               = .data[["Disorder"]],
      Severity               = .data[["Severity"]],
      Population             = .data[["Population"]],
      Aus_Papers             = 0L,
      Aus_Total              = 0L,
      Aus_CE_N               = 0L,
      Aus_Not_CE_N           = 0L,
      Aus_Unc_N              = 0L,
      Intl_Papers            = 0L,
      Intl_Total             = 0L,
      Intl_CE_N              = 0L,
      Intl_Not_CE_N          = 0L,
      Intl_Unc_N             = 0L,
      Nominated              = dplyr::if_else(.data[["Nom_Total"]] == 1L, "Yes", sprintf("Yes (%d)", .data[["Nom_Total"]])),
      Specific_Interventions = dplyr::coalesce(.data[["Nom_Interventions"]], "—"),
      Aus_Already_Assessed   = FALSE,
      Aus_CE_Str             = "—",
      Aus_Not_CE_Str         = "—",
      Aus_Unc_Str            = "—",
      Intl_CE_Str            = "—",
      Intl_Not_CE_Str        = "—",
      Intl_Unc_Str           = "—",
      Eff_Total              = 0L,
      Effective_Overall      = "—",
      Variation_Features     = "—",
      Evidence_Sources       = "—",
      In_CE_Dataset          = FALSE
    )
  
  combined_tb <- dplyr::bind_rows(merged_existing_tb, nom_only_tb) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )
  
  matched_existing_n <- menu_keyed_tb %>%
    dplyr::semi_join(nom_keyed_tb, by = join_keys_chr) %>%
    nrow()
  
  attr(combined_tb, "unique_aus_total")  <- attr(base_menu_tb, "unique_aus_total")
  attr(combined_tb, "unique_intl_total") <- attr(base_menu_tb, "unique_intl_total")
  attr(combined_tb, "expanded_pf_cats")  <- attr(base_menu_tb, "expanded_pf_cats")
  attr(combined_tb, "unique_eff_total")  <- attr(base_menu_tb, "unique_eff_total")
  attr(combined_tb, "unique_nom_total")  <- nrow(nom_tb)
  
  cat(sprintf(
    "\n=== Integrated Menu + Nominations Summary ===\nExisting strata matched to nominations: %d\nNomination-only strata added (missing CE & effectiveness): %d\nTotal integrated menu rows: %d\n",
    matched_existing_n,
    nrow(nom_only_tb),
    nrow(combined_tb)
  ))
  
  combined_tb
}
add_prefix_text <- function(
    extracted_chr,
    prefix_chr
) {
  
  if (
    is.na(extracted_chr) ||
    extracted_chr == ""
  ) {
    
    return(
      extracted_chr
    )
    
  }
  
  if (
    is.na(prefix_chr)
  ) {
    
    return(
      extracted_chr
    )
    
  }
  
  if (
    
    stringr::str_starts(
      
      extracted_chr,
      
      stringr::fixed(
        prefix_chr
      )
      
    )
    
  ) {
    
    return(
      extracted_chr
    )
    
  }
  
  stringr::str_squish(
    
    paste(
      prefix_chr,
      extracted_chr
    )
    
  )
  
}
add_study_classifications <- function(data_tb, class_meta_tb) {
  stopifnot(is.data.frame(data_tb))
  if (is.null(class_meta_tb) || nrow(class_meta_tb) == 0L) {
    return(data_tb)
  }
  
  meta_clean_tb <- make_clean_class_meta_tb(class_meta_tb)
  
  base_tb <- data_tb %>%
    dplyr::mutate(
      Paper_id = stringr::str_trim(as.character(get_vec_typed(., "Paper_id", "character"))),
      .row_uid_int = dplyr::row_number(),
      .inter_clean = make_clean_inter_txt(get_vec_typed(., "Final_Intervention", "character"))
    )
  
  joined_tb <- dplyr::left_join(
    base_tb,
    meta_clean_tb,
    by = "Paper_id",
    suffix = c("", "_class"),
    relationship = "many-to-many"
  )
  
  inter_base_chr  <- get_vec_typed(joined_tb, ".inter_clean", "character")
  inter_class_chr <- get_vec_typed(joined_tb, ".inter_clean_class", "character")
  
  tok_x_ls <- get_inter_tokens(inter_base_chr)
  tok_y_ls <- get_inter_tokens(inter_class_chr)
  
  overlap_dbl <- purrr::map2_dbl(tok_x_ls, tok_y_ls, function(x_vec, y_vec) {
    if (length(x_vec) == 0L || length(y_vec) == 0L) return(0)
    length(intersect(x_vec, y_vec)) / min(length(x_vec), length(y_vec))
  })
  
  scored_tb <- joined_tb %>%
    dplyr::mutate(
      .inter_base_chk  = inter_base_chr,
      .inter_class_chk = inter_class_chr,
      .tok_overlap     = overlap_dbl,
      .match_score = dplyr::case_when(
        is.na(.data$Class_PF_Category) ~ 0,
        nzchar(.data$.inter_base_chk) & nzchar(.data$.inter_class_chk) &
          (stringr::str_detect(.data$.inter_class_chk, stringr::fixed(.data$.inter_base_chk)) |
             stringr::str_detect(.data$.inter_base_chk, stringr::fixed(.data$.inter_class_chk))) ~ 10 + .data$.tok_overlap,
        .data$.tok_overlap >= 0.5 ~ 5 + .data$.tok_overlap,
        TRUE ~ 1 + .data$.tok_overlap
      )
    ) %>%
    dplyr::group_by(.data$.row_uid_int) %>%
    dplyr::mutate(.best_score = max(.data$.match_score, na.rm = TRUE)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(.data$.match_score == .data$.best_score)
  
  meta_cols_chr <- intersect(
    c(
      "Class_PF_Category", "Class_SPT_Code", "Class_Format_A",
      "Class_Format_B", "Class_Deliverer", "Class_Comparator",
      "Class_Pop_Age_Code", "Class_Pop_Other_Code",
      "Class_Severity_Code", "Class_Disorder_Code",
      "Class_Population", "Class_Flag"
    ),
    names(scored_tb)
  )
  
  orig_cols_chr <- names(base_tb)[!names(base_tb) %in% c(".row_uid_int", ".inter_clean")]
  
  collapsed_tb <- scored_tb %>%
    dplyr::group_by(.data$.row_uid_int) %>%
    dplyr::summarise(
      dplyr::across(dplyr::all_of(orig_cols_chr), ~ dplyr::first(.x)),
      dplyr::across(
        dplyr::all_of(meta_cols_chr),
        ~ {
          vals_chr <- unique(stats::na.omit(as.character(.x)))
          vals_chr <- vals_chr[nzchar(vals_chr)]
          if (length(vals_chr) == 0L) NA_character_ else paste(vals_chr, collapse = " | ")
        }
      ),
      .groups = "drop"
    ) %>%
    dplyr::arrange(.data$.row_uid_int) %>%
    dplyr::select(-dplyr::any_of(".row_uid_int"))
  
  if ("Country" %in% names(collapsed_tb) && "Class_Country" %in% names(scored_tb)) {
    country_fill_chr <- scored_tb %>%
      dplyr::group_by(.data$.row_uid_int) %>%
      dplyr::summarise(.c = dplyr::first(stats::na.omit(as.character(.data$Class_Country))), .groups = "drop") %>%
      dplyr::arrange(.data$.row_uid_int) %>%
      dplyr::pull(.data$.c)
    if (length(country_fill_chr) == nrow(collapsed_tb)) {
      collapsed_tb$Country <- dplyr::coalesce(as.character(collapsed_tb$Country), country_fill_chr)
    }
  }
  
  collapsed_tb[, !duplicated(names(collapsed_tb)), drop = FALSE]
}
get_active_tokens_chr <- function(vec) {
  toks <- unlist(stringr::str_split(as.character(vec), "\\s*[|,]\\s*"))
  toks <- stringr::str_squish(toks)
  sort(unique(toks[nzchar(toks) & !toks %in% c("Unspecified", "General / None", "NA")]))
}
get_base_menu_codes_chr <- function(vec, cb_norm_set_chr = character()) {
  toks <- get_menu_tokens_chr(vec)
  
  expanded_toks <- unlist(lapply(toks, function(tk) {
    parts <- unlist(stringr::str_split(tk, "\\s+"))
    if (length(parts) > 1L) {
      parts_norm <- stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(parts), "[-_]+", " "))
      if (all(parts_norm %in% cb_norm_set_chr)) {
        return(parts)
      }
    }
    tk
  }))
  
  base_toks <- transform_to_strip_trailing_plus(expanded_toks)
  norm_key  <- stringr::str_to_upper(stringr::str_replace_all(base_toks, "[-_]+", " "))
  sort(base_toks[!duplicated(norm_key)])
}
get_canonical_currency_chr <- function(curr_code_chr) {
  stringr::str_remove(as.character(curr_code_chr), "_BARE_DOLLAR$")
}


get_ce_bounds_from_extended_tb <- function(
    extended_tb,
    summary_tb = NULL,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  empty_ce_tb <- tibble::tibble(
    Paper_id = character(),
    Ext_Source = character(),
    Metric_Type = character(),
    Cost_Subtype = character(),
    CE_Subtype = character(),
    Ext_Analysis_Type = character(),
    Ext_Perspective = character(),
    Ext_Time_Horizon = character(),
    Ext_Intervention = character(),
    Ext_Comparator = character(),
    Ext_Outcome_Measure = character(),
    Ext_Point_Estimate = numeric(),
    Ext_Point_Status = character(),
    Ext_CI_Lower = numeric(),
    Ext_CI_Upper = numeric(),
    Ext_CI_Lower_Status = character(),
    Ext_CI_Upper_Status = character(),
    Ext_Metric_Text = character()
  )
  
  mult_map <- ontology_ls$scale_multipliers
  curr_pat <- ontology_ls$currency_re_chr
  
  get_cleaned_header_chr <- function(x) {
    x %>%
      stringr::str_remove("^[-*•\\d.)\\s]+") %>%
      stringr::str_remove(":\\s*$") %>%
      stringr::str_squish()
  }
  
  get_horizon_chr <- function(x) {
    if (is.na(x) || !nzchar(x)) return(NA_character_)
    m <- stringr::str_match(
      x,
      "(?i)\\b(\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)\\b"
    )
    if (is.na(m[1L, 2L])) return(NA_character_)
    h <- stringr::str_squish(stringr::str_to_lower(m[1L, 2L]))
    h <- stringr::str_replace(h, "\\s+", "-")
    h <- stringr::str_replace(h, "(?:years|yrs|yr)$", "year")
    h <- stringr::str_replace(h, "(?:months|mos|mo)$", "month")
    h <- stringr::str_replace(h, "(?:weeks|wks|wk)$", "week")
    dplyr::case_when(
      h == "12-month" ~ "1-year",
      h == "24-month" ~ "2-year",
      h == "36-month" ~ "3-year",
      h == "60-month" ~ "5-year",
      TRUE ~ h
    )
  }
  
  get_ce_subtype_chr <- function(x) {
    xl <- stringr::str_to_lower(dplyr::coalesce(x, ""))
    dplyr::case_when(
      stringr::str_detect(xl, "\\b(?:i?nmb|i?nhb)\\b|net\\s+(?:monetary|health)\\s+benefit") ~ "INMB",
      stringr::str_detect(xl, "\\b(?:roi|bcr)\\b|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio") ~ "ROI",
      TRUE ~ "ICER"
    )
  }
  
  get_scaled_number_dbl <- function(tok, fallback_mult = 1) {
    if (is.na(tok) || !nzchar(stringr::str_squish(tok))) return(NA_real_)
    s <- stringr::str_squish(tok)
    s <- stringr::str_replace_all(s, "[\u2212\u2013\u2014]", "-")
    s <- stringr::str_remove_all(s, "(?i)/\\s*(?:QALYs?|DALYs?|LYGs?|person|patient|year|yr|case)\\b")
    s <- stringr::str_remove_all(s, "(?i)\\bper\\s+(?:QALYs?|DALYs?|LYGs?|person|patient|year|yr|case)\\b")
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?\\s*%\\s*(?:CI|UI|CrI)?\\b")
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?\\b")
    
    pat <- paste0(
      "(?i)([+-])?\\s*(?:", curr_pat, ")?\\s*([+-])?\\s*",
      "(\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.(\\d+))?\\s*",
      "(billion|bn|million|mn|thousand|k|m|b)?\\b"
    )
    m <- stringr::str_match(s, pat)
    if (is.na(m[1L, 4L])) return(NA_real_)
    
    sgn <- if (identical(m[1L, 2L], "-") || identical(m[1L, 3L], "-")) -1 else 1
    int_part <- stringr::str_remove_all(m[1L, 4L], ",")
    dec_part <- if (!is.na(m[1L, 5L]) && nzchar(m[1L, 5L])) paste0(".", m[1L, 5L]) else ""
    base_val <- suppressWarnings(as.numeric(paste0(int_part, dec_part)))
    if (is.na(base_val)) return(NA_real_)
    
    mult_tok <- stringr::str_to_lower(dplyr::coalesce(m[1L, 6L], ""))
    mult <- if (nzchar(mult_tok) && mult_tok %in% names(mult_map)) {
      unname(mult_map[[mult_tok]])
    } else {
      fallback_mult
    }
    sgn * base_val * mult
  }
  
  get_trailing_mult_dbl <- function(tok) {
    if (is.na(tok)) return(1)
    m <- stringr::str_match(tok, "(?i)\\d+(?:\\.\\d+)?\\s*(billion|bn|million|mn|thousand|k|m|b)\\b")
    mt <- stringr::str_to_lower(dplyr::coalesce(m[1L, 2L], ""))
    if (nzchar(mt) && mt %in% names(mult_map)) unname(mult_map[[mt]]) else 1
  }
  
  get_ce_bound_ls <- function(tok, fallback_mult = 1) {
    if (is.na(tok) || !nzchar(stringr::str_squish(tok))) {
      return(list(val = NA_real_, status = NA_character_))
    }
    tl <- stringr::str_to_lower(stringr::str_squish(tok))
    if (stringr::str_detect(tl, "\\bdominant\\b") && !stringr::str_detect(tl, "\\bdominated\\b")) {
      return(list(val = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(tl, "\\bdominated\\b")) {
      return(list(val = NA_real_, status = "Dominated"))
    }
    if (stringr::str_detect(tl, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      return(list(val = NA_real_, status = "Similar"))
    }
    v <- get_scaled_number_dbl(tok, fallback_mult = fallback_mult)
    if (!is.na(v)) return(list(val = v, status = "Numeric"))
    list(val = NA_real_, status = NA_character_)
  }
  
  get_ce_interval_ls <- function(txt) {
    empty_ci <- list(lo = NA_real_, hi = NA_real_, lo_st = NA_character_, hi_st = NA_character_)
    
    parens <- stringr::str_extract_all(txt, "\\([^()]+\\)")[[1L]]
    cand_inners <- stringr::str_remove_all(parens, "^\\(|\\)$")
    cand_inners <- cand_inners[stringr::str_detect(
      cand_inners,
      "(?i)\\b(?:CI|UI|CrI|dominant|dominated)\\b|\\d.*(?:\\bto\\b|\\band\\b|;|[\u2013\u2014-]).*\\d"
    )]
    
    ci_inner <- if (length(cand_inners) > 0L) {
      cand_inners[1L]
    } else {
      m2 <- stringr::str_match(txt, "(?i)(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+(.+)$")
      m2[1L, 2L]
    }
    if (is.na(ci_inner)) return(empty_ci)
    
    ci_inner <- stringr::str_remove(ci_inner, "(?i)^(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]*")
    ci_inner <- stringr::str_squish(ci_inner)
    
    parts <- unlist(stringr::str_split(ci_inner, "(?i)\\s+(?:to|and)\\s+|\\s*;\\s*"))
    if (length(parts) != 2L) {
      parts <- unlist(stringr::str_split(
        ci_inner,
        "(?<=\\d|[kKmMbBnN]|ominant|ominated)\\s*[\u2013\u2014-]\\s*(?=[+-]?(?:\\d|[A-Za-z$£€¥]))"
      ))
    }
    if (length(parts) != 2L) return(empty_ci)
    
    hi_mult <- get_trailing_mult_dbl(parts[2L])
    b1 <- get_ce_bound_ls(parts[1L], fallback_mult = hi_mult)
    b2 <- get_ce_bound_ls(parts[2L], fallback_mult = 1)
    if (is.na(b1$status) || is.na(b2$status)) return(empty_ci)
    
    if (b1$status == "Numeric" && b2$status == "Numeric") {
      return(list(
        lo = min(b1$val, b2$val),
        hi = max(b1$val, b2$val),
        lo_st = "Numeric",
        hi_st = "Numeric"
      ))
    }
    list(lo = b1$val, hi = b2$val, lo_st = b1$status, hi_st = b2$status)
  }
  
  validate_ce_segment_lgl <- function(seg) {
    sl <- stringr::str_to_lower(seg)
    stringr::str_detect(
      sl,
      "\\b(?:icer|icur|inmb|nmb|inhb|nhb|roi|bcr)\\b|incremental\\s+cost[-\\s]effectiveness|incremental\\s+cost[-\\s]utility|net\\s+(?:monetary|health)\\s+benefit|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio|\\bcost\\s*(?:/|per)\\s*(?:qaly|daly|lyg|life[-\\s]?year|case|responder|remission|avoided|averted)|/\\s*(?:qaly|daly|lyg)"
    )
  }
  
  get_ce_metric_chunks_chr <- function(txt) {
    unlist(stringr::str_split(
      txt,
      "(?i)\\s+(?=(?:ICER|ICUR|i?NMB|i?NHB|ROI|BCR|Incremental\\s+NMB|Incremental\\s+net\\s+(?:monetary|health)\\s+benefit|Return\\s+on\\s+investment)\\b)"
    ))
  }
  
  make_ce_segment_row_tb <- function(
    seg, raw_line, pid, src_label, cur_analysis, cur_persp, cur_horiz, cur_int, cur_comp, cur_meas = NA_character_
  ) {
    is_non_ce_cost_or_out <- !validate_ce_segment_lgl(seg) &&
      !stringr::str_detect(stringr::str_to_lower(seg), "\\b(?:dominant|dominated)\\b") &&
      stringr::str_detect(
        stringr::str_to_lower(seg),
        "\\b(?:incremental\\s+(?:annual\\s+|net\\s+|total\\s+)?costs?|cost\\s+savings?|incremental\\s+(?:outcomes?|qalys?|dalys?))\\b"
      )
    if (is_non_ce_cost_or_out) return(NULL)
    if (!validate_ce_segment_lgl(seg) && src_label != "Summary") return(NULL)
    
    ci_ls <- get_ce_interval_ls(seg)
    if (is.na(ci_ls$lo_st) || is.na(ci_ls$hi_st)) return(NULL)
    
    ce_sub   <- get_ce_subtype_chr(seg)
    seg_int  <- cur_int
    seg_comp <- cur_comp
    
    arm_m <- stringr::str_match(seg, "^(?:\\(\\d+\\)\\s*)?([^:]{2,75}):\\s*(.+)$")
    if (!is.na(arm_m[1L, 2L])) {
      cand_hdr <- get_cleaned_header_chr(arm_m[1L, 2L])
      if (!validate_ce_segment_lgl(cand_hdr) &&
          !stringr::str_detect(stringr::str_to_lower(cand_hdr), "\\b(?:perspective|horizon|dominant|dominated|nr|not\\s+reported)\\b")) {
        if (stringr::str_detect(cand_hdr, "(?i)\\b(?:vs\\.?|versus|compared\\s+to)\\b")) {
          vp <- stringr::str_split(cand_hdr, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\s+", n = 2L)[[1L]]
          seg_int  <- get_cleaned_header_chr(vp[1L])
          seg_comp <- get_cleaned_header_chr(vp[2L])
        } else {
          seg_int <- cand_hdr
        }
        seg <- arm_m[1L, 3L]
      }
    }
    
    pre_ci <- stringr::str_remove(
      seg,
      "\\((?:[^()]*?(?:CI|UI|CrI|dominant|dominated)|[^()]*?\\d\\s*(?:to|\\band\\b|;|[\u2013\u2014-])\\s*\\d)[^()]*\\).*$"
    )
    pre_ci <- stringr::str_remove(pre_ci, "(?i)\\b(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+.*$")
    pre_ci <- stringr::str_remove_all(pre_ci, "\\([^()]*\\)")
    pre_low <- stringr::str_to_lower(pre_ci)
    
    if (stringr::str_detect(pre_low, "\\bdominant\\b") && !stringr::str_detect(pre_low, "\\bdominated\\b")) {
      pt_val <- NA_real_
      pt_st  <- "Dominant"
    } else if (stringr::str_detect(pre_low, "\\bdominated\\b")) {
      pt_val <- NA_real_
      pt_st  <- "Dominated"
    } else if (stringr::str_detect(pre_low, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      pt_val <- NA_real_
      pt_st  <- "Similar"
    } else {
      pt_val <- get_scaled_number_dbl(pre_ci)
      pt_st  <- if (!is.na(pt_val)) "Numeric" else NA_character_
    }
    
    if (identical(pt_st, "Numeric") && identical(ci_ls$lo_st, "Numeric") && identical(ci_ls$hi_st, "Numeric")) {
      if (pt_val < (ci_ls$lo - 1e-6) || pt_val > (ci_ls$hi + 1e-6)) return(NULL)
    }
    
    tibble::tibble(
      Paper_id = pid,
      Ext_Source = src_label,
      Metric_Type = "Cost_Effectiveness",
      Cost_Subtype = NA_character_,
      CE_Subtype = ce_sub,
      Ext_Analysis_Type = cur_analysis,
      Ext_Perspective = dplyr::coalesce(get_ontology_perspective_chr(seg, ontology_ls), cur_persp),
      Ext_Time_Horizon = dplyr::coalesce(get_horizon_chr(seg), cur_horiz),
      Ext_Intervention = seg_int,
      Ext_Comparator = seg_comp,
      Ext_Outcome_Measure = dplyr::coalesce(get_ontology_outcome_chr(seg, ontology_ls), cur_meas),
      Ext_Point_Estimate = pt_val,
      Ext_Point_Status = pt_st,
      Ext_CI_Lower = ci_ls$lo,
      Ext_CI_Upper = ci_ls$hi,
      Ext_CI_Lower_Status = ci_ls$lo_st,
      Ext_CI_Upper_Status = ci_ls$hi_st,
      Ext_Metric_Text = raw_line
    )
  }
  
  get_paper_ce_lines_tb <- function(pid, raw_txt) {
    if (is.na(raw_txt) || !nzchar(stringr::str_squish(raw_txt))) return(empty_ce_tb)
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[nzchar(lines_chr)]
    
    cur_analysis <- "Base_Case"
    cur_persp    <- NA_character_
    cur_horiz    <- NA_character_
    cur_int      <- NA_character_
    cur_comp     <- NA_character_
    rows_ls <- list()
    
    for (ln in lines_chr) {
      ln_low <- stringr::str_to_lower(ln)
      
      if (stringr::str_detect(ln_low, "\\bsensitivity\\s+analys|\\bscenario\\s+analys|\\bsubgroup\\s+analys|\\bthreshold\\s+analys|\\bdsa\\b|\\bpsa\\b")) {
        cur_analysis <- "Sensitivity"
        next
      }
      if (stringr::str_detect(ln_low, "\\bbase[-\\s]?case\\b|\\bprimary\\s+analys")) {
        cur_analysis <- "Base_Case"
        next
      }
      
      has_num <- stringr::str_detect(ln, "\\d")
      
      if (!has_num && !is.na(get_ontology_perspective_chr(ln, ontology_ls)) &&
          stringr::str_detect(ln_low, "^(?:health[-\\s]?care(?:\\s+sector|\\s+system|\\s+payer|\\s+provider)?|health\\s+sector|societal|payer|third[-\\s]?party|government|public\\s+sector)(?:\\s+perspective)?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        cur_persp <- get_ontology_perspective_chr(ln, ontology_ls)
        next
      }
      
      if (!stringr::str_detect(ln_low, "\\b(?:cost|outcome|qaly|daly|lyg|icer|savings|ratio)\\b") &&
          !stringr::str_detect(ln, curr_pat) &&
          stringr::str_detect(ln_low, "^(?:(?:time\\s+horizon|follow[-\\s]?up)[:\\s]+)?(?:\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)(?:\\s+(?:time\\s+horizon|horizon|follow[-\\s]?up))?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        h_det <- get_horizon_chr(ln)
        if (!is.na(h_det)) cur_horiz <- h_det
        next
      }
      
      if (!stringr::str_detect(ln_low, "^(?:incremental|cost|outcome|icer|icur|inmb|nmb|roi|bcr)\\b") &&
          stringr::str_detect(ln, "(?i)\\b(?:vs\\.?|versus|compared\\s+to)\\b") &&
          !stringr::str_detect(ln, "(?i)\\b95%\\s*(?:CI|UI)\\b")) {
        vs_parts <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\s+", n = 2L)[[1L]]
        cur_int  <- get_cleaned_header_chr(vs_parts[1L])
        cur_comp <- get_cleaned_header_chr(vs_parts[2L])
        next
      }
      
      if (!has_num && !stringr::str_detect(ln_low, "\\b(?:dominant|dominated|nr|not\\s+reported|n/a|ns)\\b") &&
          nchar(ln) <= 90L && !validate_ce_segment_lgl(ln) &&
          !stringr::str_detect(ln_low, "\\b(?:cost|outcome|qaly|daly|savings)\\b")) {
        cur_int <- get_cleaned_header_chr(ln)
        next
      }
      
      for (chunk in get_ce_metric_chunks_chr(ln)) {
        r_tb <- make_ce_segment_row_tb(chunk, ln, pid, "Extended", cur_analysis, cur_persp, cur_horiz, cur_int, cur_comp)
        if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
      }
    }
    
    if (length(rows_ls) == 0L) empty_ce_tb else dplyr::bind_rows(rows_ls)
  }
  
  out_ls <- list()
  
  if (!is.null(extended_tb) && nrow(extended_tb) > 0L) {
    e_id <- intersect(c("Paper_id", "paper_id"), names(extended_tb))[1L]
    e_tx <- intersect(c("Results", "Result", "Text"), names(extended_tb))[1L]
    if (!is.na(e_id) && !is.na(e_tx)) {
      out_ls[[length(out_ls) + 1L]] <- purrr::map2_dfr(
        as.character(extended_tb[[e_id]]),
        as.character(extended_tb[[e_tx]]),
        get_paper_ce_lines_tb
      )
    }
  }
  
  if (!is.null(summary_tb) && nrow(summary_tb) > 0L) {
    s_id <- intersect(c("Paper_id", "paper_id"), names(summary_tb))[1L]
    s_tx_cols <- get_summary_ce_result_cols(summary_tb)
    if (!is.na(s_id) && length(s_tx_cols) > 0L) {
      sum_rows_ls <- lapply(seq_len(nrow(summary_tb)), function(i) {
        r <- summary_tb[i, ]
        pid <- as.character(r[[s_id]])
        vals <- stringr::str_squish(as.character(unlist(r[s_tx_cols])))
        vals <- vals[!is.na(vals) & nzchar(vals)]
        if (length(vals) == 0L) return(NULL)
        full_seg <- paste(unique(vals), collapse = " | ")
        p_val <- if ("Perspective" %in% names(r)) get_ontology_perspective_chr(as.character(r$Perspective), ontology_ls) else NA_character_
        h_val <- if ("Time_Horizon" %in% names(r)) get_horizon_chr(as.character(r$Time_Horizon)) else NA_character_
        m_val <- if ("Outcome_Measure" %in% names(r)) get_ontology_outcome_chr(as.character(r$Outcome_Measure), ontology_ls) else NA_character_
        i_col <- intersect(c("Final_Intervention", "Intervention"), names(r))[1L]
        c_col <- intersect(c("Final_Comparator", "Comparator"), names(r))[1L]
        i_val <- if (!is.na(i_col)) as.character(r[[i_col]]) else NA_character_
        c_val <- if (!is.na(c_col)) as.character(r[[c_col]]) else NA_character_
        
        chunks <- unlist(lapply(get_ce_metric_chunks_chr(full_seg), function(ch) {
          unlist(stringr::str_split(ch, "\\s+(?=\\(\\d+\\)\\s+[A-Za-z])"))
        }))
        dplyr::bind_rows(lapply(chunks, function(ch) {
          make_ce_segment_row_tb(ch, full_seg, pid, "Summary", "Base_Case", p_val, h_val, i_val, c_val, cur_meas = m_val)
        }))
      })
      out_ls[[length(out_ls) + 1L]] <- dplyr::bind_rows(sum_rows_ls)
    }
  }
  
  if (length(out_ls) == 0L) return(empty_ce_tb)
  dplyr::bind_rows(out_ls)
}
get_ce_results_from_extended_tb <- function(
    extended_tb,
    id_col_chr = "paper_id",
    results_col_chr = "Results"
) {
  id_sym  <- rlang::sym(id_col_chr)
  res_sym <- rlang::sym(results_col_chr)
  
  clean_label_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    x_chr %>%
      stringr::str_remove(":\\s*$") %>%
      stringr::str_remove("\\s*\\([^)]*\\)\\s*$") %>%
      stringr::str_squish()
  }
  
  normalize_comp_key_chr <- function(int_chr, comp_chr) {
    if (is.na(int_chr) || is.na(comp_chr) ||
        stringr::str_squish(int_chr) == "" || stringr::str_squish(comp_chr) == "") {
      return(NA_character_)
    }
    paste(
      stringr::str_squish(stringr::str_to_lower(int_chr)),
      "vs",
      stringr::str_squish(stringr::str_to_lower(comp_chr))
    )
  }
  
  normalize_horizon_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    low_chr <- stringr::str_to_lower(x_chr)
    
    m_months <- suppressWarnings(
      as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?months?\\b")[, 2])
    )
    m_years <- suppressWarnings(
      as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?years?\\b")[, 2])
    )
    
    dplyr::case_when(
      stringr::str_detect(low_chr, "\\blifetime\\b") ~ "Lifetime",
      !is.na(m_years) ~ paste0(m_years, "-year"),
      !is.na(m_months) & (m_months %% 12L == 0L) ~ paste0(m_months %/% 12L, "-year"),
      !is.na(m_months) ~ paste0(m_months, "-month"),
      TRUE ~ stringr::str_squish(x_chr)
    )
  }
  
  normalize_perspective_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    low_chr <- stringr::str_to_lower(x_chr)
    
    dplyr::case_when(
      stringr::str_detect(low_chr, "societal") ~ "Societal",
      stringr::str_detect(low_chr, "payer|third[- ]party|government|medicare|nhs") ~ "Payer",
      stringr::str_detect(low_chr, "health\\s*(sector|system|care)|clinical") ~ "Healthcare",
      TRUE ~ stringr::str_squish(x_chr)
    )
  }
  
  parse_ce_line_values <- function(line_chr) {
    lead_chr <- stringr::str_remove_all(line_chr, "\\([^)]*\\)")
    lead_chr <- stringr::str_remove(
      lead_chr,
      "(?i)\\b(wtp|probability cost-effective|ce plane|efficiency frontier)\\b.*$"
    )
    low_lead_chr <- stringr::str_to_lower(lead_chr)
    
    if (stringr::str_detect(low_lead_chr, "\\bdominant\\b|cost[- ]saving")) {
      return(list(value = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(low_lead_chr, "\\bdominated\\b")) {
      return(list(value = NA_real_, status = "Dominated"))
    }
    if (stringr::str_detect(low_lead_chr, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      return(list(value = NA_real_, status = "Similar"))
    }
    
    m_mat <- stringr::str_match(
      lead_chr,
      "(?i)(?:icer|cost[- ]effectiveness|ce)(?:\\s*[:=\\-–—]\\s*|\\s+)[^\\d+\\-−]*([+\\-−]?\\s*(?:(?:AU|US|NZ|CA|A)?\\$|£|€)?\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?\\b)"
    )
    m_chr <- if (!is.na(m_mat[1L, 2L])) m_mat[1L, 2L] else NA_character_
    if (is.na(m_chr)) {
      m_chr <- stringr::str_extract(
        lead_chr,
        "(?i)[+\\-−]?\\s*(?:(?:AU|US|NZ|CA|A)?\\$|£|€)\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?\\b"
      )
    }
    if (is.na(m_chr)) {
      return(list(value = NA_real_, status = "Other"))
    }
    
    scale_tok <- stringr::str_squish(stringr::str_extract(stringr::str_to_lower(m_chr), "(?:billion|million|b|m|k)\\s*$"))
    mult_dbl <- dplyr::case_when(
      scale_tok %in% c("billion", "b") ~ 1e9,
      scale_tok %in% c("million", "m") ~ 1e6,
      scale_tok == "k"                 ~ 1e3,
      TRUE                             ~ 1
    )
    
    clean_num_chr <- stringr::str_replace_all(
      m_chr,
      "(?i)[+\\-−]|(?:au|us|nz|ca|a)?\\$|£|€|,|\\s|(?:billion|million|b|m|k)\\s*$",
      ""
    )
    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))
    if (is.na(val_dbl)) {
      return(list(value = NA_real_, status = "Other"))
    }
    
    sign_dbl <- if (stringr::str_detect(m_chr, "^\\s*[\\-−]")) -1 else 1
    list(value = sign_dbl * val_dbl * mult_dbl, status = "Numeric")
  }
  
  extract_lines_with_context <- function(raw_txt) {
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[lines_chr != ""]
    
    cur_horizon_chr <- NA_character_
    cur_perspective_chr <- NA_character_
    cur_int_chr <- NA_character_
    cur_comp_chr <- NA_character_
    rows_ls <- list()
    
    for (ln in lines_chr) {
      low_ln <- stringr::str_to_lower(ln)
      
      has_horizon_hdr <- stringr::str_detect(
        low_ln,
        "\\b\\d+\\s*[- ]?(months?|years?)\\b.*\\b(follow[- ]?up|horizon|effect)\\b|^\\d+\\s*[- ]?(months?|years?)\\b|\\blifetime\\b"
      ) && !stringr::str_detect(low_ln, "\\bicer\\b|incremental\\s+(cost|qaly|daly)")
      
      has_persp_hdr <- stringr::str_detect(
        low_ln,
        "^(health\\s*(sector|system|care)|societal|payer|third[- ]party)\\b.*:?$"
      ) && stringr::str_length(ln) <= 80L
      
      if (has_horizon_hdr) {
        cur_horizon_chr <- normalize_horizon_chr(ln)
      }
      if (has_persp_hdr) {
        cur_perspective_chr <- normalize_perspective_chr(ln)
      }
      
      if (stringr::str_detect(low_ln, "\\s+(?:vs\\.?|versus)\\s+")) {
        vs_parts_chr <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus)\\s+", n = 2L)[[1L]]
        if (length(vs_parts_chr) == 2L) {
          cur_int_chr <- clean_label_chr(vs_parts_chr[1L])
          cur_comp_chr <- clean_label_chr(vs_parts_chr[2L])
        }
      }
      
      lead_no_paren_chr <- stringr::str_to_lower(stringr::str_remove_all(ln, "\\([^)]*\\)"))
      inline_horizon_chr <- normalize_horizon_chr(
        stringr::str_extract(lead_no_paren_chr, "\\b\\d+\\s*[- ]?(months?|years?)\\b|\\blifetime\\b")
      )
      inline_persp_chr <- normalize_perspective_chr(
        stringr::str_extract(lead_no_paren_chr, "\\b(health\\s*(sector|system|care)|societal|payer)\\b")
      )
      
      eff_horizon_chr <- dplyr::coalesce(inline_horizon_chr, cur_horizon_chr)
      eff_persp_chr <- dplyr::coalesce(inline_persp_chr, cur_perspective_chr)
      
      is_non_icer_summary_line <- stringr::str_detect(
        low_ln,
        "^(probability cost-effective|ce plane|wtp)\\b"
      )
      
      if (!is_non_icer_summary_line && stringr::str_detect(
        low_ln,
        "\\bicer\\b|\\bdominant\\b|\\bdominated\\b|cost[- ]effectiveness|cost[- ]saving"
      )) {
        parsed_ce_ls <- parse_ce_line_values(ln)
        ci_ls <- get_uncertainty_bounds_from_text(ln)
        
        rows_ls[[length(rows_ls) + 1L]] <- tibble::tibble(
          Ext_Perspective = eff_persp_chr,
          Ext_Time_Horizon = eff_horizon_chr,
          Ext_Intervention = cur_int_chr,
          Ext_Comparator = cur_comp_chr,
          Ext_Comp_Key = normalize_comp_key_chr(cur_int_chr, cur_comp_chr),
          Ext_CE_Value = parsed_ce_ls$value,
          Ext_CE_Status = parsed_ce_ls$status,
          Ext_CI_Lower = ci_ls$CI_Lower,
          Ext_CI_Upper = ci_ls$CI_Upper,
          Ext_CI_Lower_Status = ci_ls$CI_Lower_Status,
          Ext_CI_Upper_Status = ci_ls$CI_Upper_Status,
          Ext_CE_Text = ln
        )
      }
    }
    
    if (length(rows_ls) == 0L) {
      return(tibble::tibble(
        Ext_Perspective = character(),
        Ext_Time_Horizon = character(),
        Ext_Intervention = character(),
        Ext_Comparator = character(),
        Ext_Comp_Key = character(),
        Ext_CE_Value = numeric(),
        Ext_CE_Status = character(),
        Ext_CI_Lower = numeric(),
        Ext_CI_Upper = numeric(),
        Ext_CI_Lower_Status = character(),
        Ext_CI_Upper_Status = character(),
        Ext_CE_Text = character()
      ))
    }
    
    dplyr::bind_rows(rows_ls)
  }
  
  extended_tb %>%
    dplyr::transmute(
      Paper_id = as.character(!!id_sym),
      Raw_Results = as.character(!!res_sym)
    ) %>%
    dplyr::filter(!is.na(.data$Raw_Results) & stringr::str_squish(.data$Raw_Results) != "") %>%
    dplyr::mutate(Parsed_ls = purrr::map(.data$Raw_Results, extract_lines_with_context)) %>%
    dplyr::select(-"Raw_Results") %>%
    tidyr::unnest("Parsed_ls") %>%
    dplyr::group_by(
      .data$Paper_id,
      .persp_key = tidyr::replace_na(.data$Ext_Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Ext_Time_Horizon, "__NA__")
    ) %>%
    dplyr::mutate(
      Ext_Slice_Seq_Int = dplyr::row_number(),
      Ext_Slice_N_Int = dplyr::n()
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-".persp_key", -".horiz_key")
}

get_chr_or_na <- function(df, col) {
  if (col %in% names(df)) as.character(df[[col]]) else rep(NA_character_, nrow(df))
}

get_clean_outcome_text <- function(
    text_chr,
    outcome_terminator_patterns_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  cutoff_pos_int <-
    
    purrr::map_dbl(
      
      outcome_terminator_patterns_chr,
      
      function(pattern_chr) {
        
        loc_int <-
          
          stringr::str_locate(
            
            stringr::str_to_lower(
              text_chr
            ),
            
            stringr::fixed(
              stringr::str_to_lower(
                pattern_chr
              )
            )
            
          )[1]
        
        if (
          is.na(loc_int)
        ) {
          
          return(
            Inf
          )
          
        }
        
        loc_int
        
      }
      
    ) %>%
    
    min()
  
  if (
    is.finite(
      cutoff_pos_int
    )
  ) {
    
    text_chr <-
      
      substr(
        
        text_chr,
        
        1,
        
        cutoff_pos_int - 1
        
      )
    
  }
  
  text_chr %>%
    
    stringr::str_remove(
      "^\\s*:\\s*"
    ) %>%
    
    stringr::str_squish()
  
}
get_clean_cost_text <- function(
    text_chr,
    cost_terminator_patterns_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  cutoff_pos_int <-
    
    purrr::map_dbl(
      
      cost_terminator_patterns_chr,
      
      function(pattern_chr) {
        
        loc_int <-
          
          stringr::str_locate(
            
            stringr::str_to_lower(
              text_chr
            ),
            
            stringr::fixed(
              stringr::str_to_lower(
                pattern_chr
              )
            )
            
          )[1]
        
        if (
          is.na(loc_int)
        ) {
          
          return(
            Inf
          )
          
        }
        
        loc_int
        
      }
      
    ) %>%
    
    min()
  
  if (
    is.finite(
      cutoff_pos_int
    )
  ) {
    
    text_chr <-
      
      substr(
        
        text_chr,
        
        1,
        
        cutoff_pos_int - 1
        
      )
    
  }
  
  stringr::str_squish(
    text_chr
  )
  
}
get_clean_temporal_segment <- function(
    text_chr
) {
  
  out_chr <-
    
    text_chr %>%
    
    stringr::str_remove(
      ";\\s*$"
    ) %>%
    
    stringr::str_squish()
  
  out_chr[
    is.na(text_chr)
  ] <- NA_character_
  
  out_chr
  
}
get_col_or_na <- function(data_tb, col_name_1L_chr, type_1L_chr = c("character", "numeric", "logical")) {
  type_1L_chr <- match.arg(type_1L_chr)
  if (col_name_1L_chr %in% names(data_tb)) {
    col_val <- data_tb[[col_name_1L_chr]]
    if (type_1L_chr == "character") return(as.character(col_val))
    if (type_1L_chr == "numeric")   return(suppressWarnings(as.numeric(col_val)))
    if (type_1L_chr == "logical")   return(as.logical(col_val))
  }
  switch(
    type_1L_chr,
    character = rep(NA_character_, nrow(data_tb)),
    numeric   = rep(NA_real_, nrow(data_tb)),
    logical   = rep(FALSE, nrow(data_tb))
  )
}

get_ci_crosses_zero <- function(lower_dbl, upper_dbl) {
  !is.na(lower_dbl) & !is.na(upper_dbl) &
    ((lower_dbl < 0 & upper_dbl > 0) | (lower_dbl > 0 & upper_dbl < 0))
}

get_ci_excludes_zero <- function(lower_dbl, upper_dbl) {
  !is.na(lower_dbl) & !is.na(upper_dbl) &
    ((lower_dbl > 0 & upper_dbl > 0) | (lower_dbl < 0 & upper_dbl < 0))
}

get_comparison_components <- function(comparison_label_chr) {
  
  split_chr <-
    
    comparison_label_chr %>%
    
    stringr::str_split(
      "\\s+vs\\s+",
      n = 2
    ) %>%
    
    purrr::pluck(1)
  
  list(
    
    Comparison_Intervention_Label =
      split_chr[1] %||% NA_character_,
    
    Comparison_Comparator_Label =
      split_chr[2] %||% NA_character_
    
  )
  
}
get_confidence_interval <- function(
    text_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      list(
        
        lower =
          NA_character_,
        
        upper =
          NA_character_
        
      )
      
    )
    
  }
  
  ci_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      stringr::regex(
        
        "\\((95\\s*%?\\s*(CI|UI).*?)\\)",
        
        ignore_case = TRUE
        
      )
      
    )
  
  if (
    is.na(ci_chr)
  ) {
    
    return(
      
      list(
        
        lower =
          NA_character_,
        
        upper =
          NA_character_
        
      )
      
    )
    
  }
  
  ci_chr <-
    
    stringr::str_remove_all(
      ci_chr,
      "^\\(|\\)$"
    )
  
  ci_chr <-
    
    stringr::str_remove(
      
      ci_chr,
      
      stringr::regex(
        "^95\\s*%?\\s*(CI|UI)\\s*:?\\s*",
        ignore_case = TRUE
      )
      
    )
  
  bounds_chr <-
    
    stringr::str_split(
      
      ci_chr,
      
      stringr::regex(
        "\\s+to\\s+",
        ignore_case = TRUE
      )
      
    )[[1]]
  
  if (
    length(bounds_chr) != 2
  ) {
    
    return(
      
      list(
        
        lower =
          NA_character_,
        
        upper =
          NA_character_
        
      )
      
    )
    
  }
  
  list(
    
    lower =
      
      stringr::str_squish(
        bounds_chr[1]
      ),
    
    upper =
      
      stringr::str_squish(
        bounds_chr[2]
      )
    
  )
  
}
get_cost_blocks <- function(
    text_chr,
    cost_terminator_patterns_chr,
    cost_type_patterns_ls,
    keep_unmatched_rows_lgl = TRUE
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Cost_Type =
          NA_character_,
        
        Cost_Text =
          NA_character_
        
      )
      
    )
    
  }
  cost_type_patterns_ls <-
    
    update_to_normalized_list(
      cost_type_patterns_ls
    )
  matches_tb <- purrr::imap_dfr(
    
    cost_type_patterns_ls,
    
    function(
    patterns_chr,
    cost_type_chr
    ) {
      
      purrr::map_dfr(
        
        patterns_chr,
        
        function(pattern_chr) {
          
          locs_mtx <-
            
            stringr::str_locate_all(
              
              string =
                stringr::str_to_lower(
                  text_chr
                ),
              
              pattern =
                stringr::fixed(
                  stringr::str_to_lower(
                    pattern_chr
                  )
                )
              
            )[[1]]
          
          if (
            nrow(locs_mtx) == 0
          ) {
            
            return(
              tibble::tibble()
            )
            
          }
          
          tibble::tibble(
            
            Cost_Type =
              cost_type_chr,
            
            pattern_chr =
              pattern_chr,
            
            start_int =
              locs_mtx[,1],
            
            end_int =
              locs_mtx[,2]
            
          )
          
        }
        
      )
      
    }
    
  )
  
  if (
    nrow(matches_tb) == 0
  ) {
    
    if (
      keep_unmatched_rows_lgl
    ) {
      
      return(
        
        tibble::tibble(
          
          Cost_Type =
            NA_character_,
          
          Cost_Text =
            stringr::str_squish(
              text_chr
            )
          
        )
        
      )
      
    }
    
    return(
      tibble::tibble()
    )
    
  }
  
  matches_tb <-
    
    matches_tb %>%
    
    dplyr::mutate(
      
      match_width =
        end_int - start_int
      
    ) %>%
    
    dplyr::group_by(
      start_int
    ) %>%
    
    dplyr::slice_max(
      match_width,
      n = 1,
      with_ties = FALSE
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::arrange(
      start_int
    )
  
  out_ls <- vector(
    "list",
    nrow(matches_tb)
  )
  
  for (
    i in seq_len(
      nrow(matches_tb)
    )
  ) {
    
    start_pos <-
      
      matches_tb$end_int[i] + 1
    
    end_pos <-
      
      if (
        i < nrow(matches_tb)
      ) {
        
        matches_tb$start_int[
          i + 1
        ] - 1
        
      } else {
        
        nchar(
          text_chr
        )
        
      }
    
    out_ls[[i]] <-
      
      tibble::tibble(
        
        Cost_Type =
          
          matches_tb$
          Cost_Type[i],
        
        Cost_Text =
          
          get_clean_cost_text(
            
            substr(
              
              text_chr,
              
              start_pos,
              
              end_pos
              
            ),
            cost_terminator_patterns_chr =
              cost_terminator_patterns_chr
            
          )
        
      )
    
  }
  
  dplyr::bind_rows(
    out_ls
  )
  
}
get_cost_details <- function(
    cost_text_chr,
    cost_direction_patterns_ls,
    scale_multipliers_dbl
) {
  parsed_ls <- get_numeric_result(cost_text_chr)
  ci_ls     <- get_confidence_interval(cost_text_chr)
  ci_low_ls <- get_numeric_result(ci_ls$lower)
  ci_hi_ls  <- get_numeric_result(ci_ls$upper)
  
  val_dbl <- make_scaled_numeric_values(
    values_dbl = parsed_ls$value,
    scales_chr = parsed_ls$scale,
    scale_multipliers_dbl = scale_multipliers_dbl
  )
  
  cost_dir_chr <- get_cost_direction(
    cost_text_chr = cost_text_chr,
    cost_direction_patterns_ls = cost_direction_patterns_ls
  )
  
  val_signed_dbl <- dplyr::case_when(
    cost_dir_chr == "Negative" ~ -abs(val_dbl),
    cost_dir_chr == "Positive" ~  abs(val_dbl),
    TRUE ~ val_dbl
  )
  
  tibble::tibble(
    Cost_Status   = parsed_ls$status,
    Cost_Value    = val_signed_dbl,
    Cost_Scale    = parsed_ls$scale,
    Cost_CI_Lower = make_scaled_numeric_values(ci_low_ls$value, ci_low_ls$scale, scale_multipliers_dbl),
    Cost_CI_Upper = make_scaled_numeric_values(ci_hi_ls$value,  ci_hi_ls$scale,  scale_multipliers_dbl)
  )
}
get_cost_direction <- function(
    cost_text_chr,
    cost_direction_patterns_ls
) {
  if (is.na(cost_text_chr)) {
    return("Explicit_Sign")
  }
  
  text_lower_chr <- stringr::str_to_lower(cost_text_chr)
  
  for (direction_chr in names(cost_direction_patterns_ls)) {
    pattern_chr <- paste(
      cost_direction_patterns_ls[[direction_chr]],
      collapse = "|"
    )
    if (stringr::str_detect(text_lower_chr, pattern_chr)) {
      return(direction_chr)
    }
  }
  
  "Explicit_Sign"
}
get_cost_outcome_results_from_extended_tb <- function(
    extended_tb,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  empty_ext_tb <- tibble::tibble(
    Paper_id = character(),
    Metric_Type = character(),
    Cost_Subtype = character(),
    CE_Subtype = character(),
    Ext_Analysis_Type = character(),
    Ext_Perspective = character(),
    Ext_Time_Horizon = character(),
    Ext_Intervention = character(),
    Ext_Comparator = character(),
    Ext_Outcome_Measure = character(),
    Ext_Point_Estimate = numeric(),
    Ext_CI_Lower = numeric(),
    Ext_CI_Upper = numeric(),
    Ext_CI_Lower_Status = character(),
    Ext_CI_Upper_Status = character(),
    Ext_Metric_Text = character()
  )
  
  if (is.null(extended_tb) || nrow(extended_tb) == 0L) return(empty_ext_tb)
  
  id_col  <- intersect(c("Paper_id", "paper_id"), names(extended_tb))[1L]
  txt_col <- intersect(c("Results", "Result", "Text"), names(extended_tb))[1L]
  if (is.na(id_col) || is.na(txt_col)) return(empty_ext_tb)
  
  # Read ontology slots with defensive defaults for backwards compatibility
  mult_map <- ontology_ls$scale_multipliers
  if (is.null(mult_map)) {
    mult_map <- c(
      billion = 1e9, bn = 1e9, b = 1e9,
      million = 1e6, mn = 1e6, m = 1e6,
      thousand = 1e3, k = 1e3
    )
  }
  curr_pat  <- dplyr::coalesce(ontology_ls$currency_re_chr, "(?i)(?:AUD\\$|A\\$|AU\\$|US\\$|NZ\\$|CA\\$|S\\$|HK\\$|AUD|USD|GBP|EUR|CAD|NZD|\\$|£|€|¥)")
  scale_pat <- dplyr::coalesce(ontology_ls$scale_names_re_chr, "(?i)\\b(?:K10|PHQ[- ]?9|GAD[- ]?7|EQ[- ]?5D(?:[- ]?[35]L)?|SF[- ]?(?:6D|12|36)|GHQ[- ]?12)\\b")
  neg_pat   <- dplyr::coalesce(ontology_ls$cost_negation_re_chr, "(?i)\\b(?:cost\\s+savings?|net\\s+savings?|cost\\s+reduction|lower|less|cheaper)\\b")
  hc_pat    <- dplyr::coalesce(ontology_ls$headers_ls$hc_util_re_chr, "health\\s*care\\s*utili[sz]ation|healthcare\\s*utili[sz]ation|utili[sz]ation")
  
  get_cleaned_header_chr <- function(x) {
    x %>%
      stringr::str_remove("^[-*•\\d.)\\s]+") %>%
      stringr::str_remove(":\\s*$") %>%
      stringr::str_squish()
  }
  
  get_perspective_chr <- function(x) {
    if (is.na(x) || !nzchar(stringr::str_squish(x))) return(NA_character_)
    xl   <- stringr::str_to_lower(x)
    p_tb <- ontology_ls$perspectives_tb
    for (i in seq_len(nrow(p_tb))) {
      if (stringr::str_detect(xl, p_tb$pattern[i])) return(p_tb$label[i])
    }
    NA_character_
  }
  
  get_outcome_measure_chr <- function(x) {
    if (is.na(x) || !nzchar(stringr::str_squish(x))) return(NA_character_)
    xl   <- stringr::str_to_lower(x)
    o_tb <- ontology_ls$outcome_measures_tb
    for (i in seq_len(nrow(o_tb))) {
      if (stringr::str_detect(xl, o_tb$pattern[i])) return(o_tb$label[i])
    }
    NA_character_
  }
  
  get_horizon_chr <- function(x) {
    if (is.na(x) || !nzchar(x)) return(NA_character_)
    m <- stringr::str_match(
      x,
      "(?i)\\b(\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)\\b"
    )
    if (is.na(m[1L, 2L])) return(NA_character_)
    h <- stringr::str_squish(stringr::str_to_lower(m[1L, 2L]))
    h <- stringr::str_replace(h, "\\s+", "-")
    h <- stringr::str_replace(h, "(?:years|yrs|yr)$", "year")
    h <- stringr::str_replace(h, "(?:months|mos|mo)$", "month")
    h <- stringr::str_replace(h, "(?:weeks|wks|wk)$", "week")
    dplyr::case_when(
      h == "12-month" ~ "1-year",
      h == "24-month" ~ "2-year",
      h == "36-month" ~ "3-year",
      h == "60-month" ~ "5-year",
      TRUE ~ h
    )
  }
  
  get_scaled_number_dbl <- function(tok, fallback_mult = 1) {
    if (is.na(tok) || !nzchar(stringr::str_squish(tok))) return(NA_real_)
    s <- stringr::str_squish(tok)
    s <- stringr::str_replace_all(s, "[\u2212\u2013\u2014]", "-")
    s <- stringr::str_remove_all(s, scale_pat)
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?\\s*%\\s*(?:CI|UI|CrI)?\\b")
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?\\b")
    
    # Optional space for full words (18.2 million); attached-only for single-letter suffixes (46.0M)
    pat <- paste0(
      "(?i)([+-])?\\s*(?:", curr_pat, ")?\\s*([+-])?\\s*",
      "(\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.(\\d+))?",
      "(?:\\s*(billion|bn|million|mn|thousand)\\b|([kmb])\\b)?"
    )
    m <- stringr::str_match(s, pat)
    if (is.na(m[1L, 4L])) return(NA_real_)
    
    sgn <- if (identical(m[1L, 2L], "-") || identical(m[1L, 3L], "-")) -1 else 1
    int_part <- stringr::str_remove_all(m[1L, 4L], ",")
    dec_part <- if (!is.na(m[1L, 5L]) && nzchar(m[1L, 5L])) paste0(".", m[1L, 5L]) else ""
    base_val <- suppressWarnings(as.numeric(paste0(int_part, dec_part)))
    if (is.na(base_val)) return(NA_real_)
    
    mult_tok <- stringr::str_to_lower(dplyr::coalesce(m[1L, 6L], m[1L, 7L], ""))
    mult <- if (nzchar(mult_tok) && mult_tok %in% names(mult_map)) {
      unname(mult_map[[mult_tok]])
    } else {
      fallback_mult
    }
    sgn * base_val * mult
  }
  
  get_trailing_mult_dbl <- function(tok) {
    if (is.na(tok) || !nzchar(tok)) return(1)
    m <- stringr::str_match(
      tok,
      "(?i)\\d+(?:\\.\\d+)?(?:\\s*(billion|bn|million|mn|thousand)\\b|([kmb])\\b)"
    )
    mt <- stringr::str_to_lower(dplyr::coalesce(m[1L, 2L], m[1L, 3L], ""))
    if (nzchar(mt) && mt %in% names(mult_map)) unname(mult_map[[mt]]) else 1
  }
  
  get_interval_bounds_ls <- function(txt, is_savings = FALSE, pt_val = NA_real_, pt_mult = 1) {
    empty_ci <- list(lo = NA_real_, hi = NA_real_, lo_st = NA_character_, hi_st = NA_character_)
    
    parens <- stringr::str_extract_all(txt, "\\([^()]+\\)")[[1L]]
    cand_inners <- stringr::str_remove_all(parens, "^\\(|\\)$")
    cand_inners <- cand_inners[stringr::str_detect(
      cand_inners,
      "(?i)\\b(?:CI|UI|CrI)\\b|\\d.*(?:\\bto\\b|\\band\\b|;|[\u2013\u2014-]).*\\d"
    )]
    
    ci_inner <- if (length(cand_inners) > 0L) {
      cand_inners[1L]
    } else {
      m2 <- stringr::str_match(txt, "(?i)(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+(.+)$")
      m2[1L, 2L]
    }
    if (is.na(ci_inner)) return(empty_ci)
    
    ci_inner <- stringr::str_remove(ci_inner, "(?i)^(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]*")
    ci_inner <- stringr::str_squish(ci_inner)
    
    parts <- unlist(stringr::str_split(ci_inner, "(?i)\\s+(?:to|and)\\s+|\\s*;\\s*"))
    if (length(parts) != 2L) {
      parts <- unlist(stringr::str_split(
        ci_inner,
        "(?<=\\d|[kKmMbBnN])\\s*[\u2013\u2014-]\\s*(?=[+-]?(?:\\d|[A-Za-z$£€¥]))"
      ))
    }
    if (length(parts) != 2L) return(empty_ci)
    
    lo_mult <- get_trailing_mult_dbl(parts[1L])
    hi_mult <- get_trailing_mult_dbl(parts[2L])
    v1 <- get_scaled_number_dbl(parts[1L], fallback_mult = hi_mult)
    v2 <- get_scaled_number_dbl(parts[2L], fallback_mult = 1)
    if (is.na(v1) || is.na(v2)) return(empty_ci)
    
    if (is_savings && v1 > 0 && v2 > 0) {
      v1 <- -v1
      v2 <- -v2
    }
    
    # Inherit point-estimate scale (e.g. A$18.2 million (95% UI 1.9 to 36.0)) when
    # neither bound has its own unit suffix and scaling puts pt_val inside [lo, hi]
    if (lo_mult == 1 && hi_mult == 1 && pt_mult > 1 && !is.na(pt_val)) {
      raw_lo <- min(v1, v2)
      raw_hi <- max(v1, v2)
      scl_lo <- min(v1 * pt_mult, v2 * pt_mult)
      scl_hi <- max(v1 * pt_mult, v2 * pt_mult)
      pt_outside_raw <- pt_val < (raw_lo - 1e-6) || pt_val > (raw_hi + 1e-6)
      pt_inside_scl  <- pt_val >= (scl_lo - 1e-6) && pt_val <= (scl_hi + 1e-6)
      if (pt_outside_raw && pt_inside_scl) {
        v1 <- v1 * pt_mult
        v2 <- v2 * pt_mult
      }
    }
    
    list(
      lo = min(v1, v2),
      hi = max(v1, v2),
      lo_st = "Numeric",
      hi_st = "Numeric"
    )
  }
  
  get_metric_type_chr <- function(seg, is_inline_arm_seg = FALSE) {
    sl <- stringr::str_to_lower(seg)
    
    is_excluded <- stringr::str_detect(
      sl,
      "\\b(?:icer|icur|inmb|nmb|inhb|nhb|roi|bcr|ratio\\s+of|odds\\s+ratio|hazard\\s+ratio|risk\\s+ratio)\\b|incremental\\s+cost[-\\s]effectiveness|incremental\\s+cost[-\\s]utility|net\\s+(?:monetary|health)\\s+benefit|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio|\\bcost\\s*(?:/|per)\\s*(?:qaly|daly|lyg|life[-\\s]?year|case|responder|remission|avoided|averted)|/\\s*(?:qaly|daly|lyg)"
    )
    if (is_excluded) return(NA_character_)
    
    is_out <- !is.na(get_outcome_measure_chr(seg)) ||
      stringr::str_detect(sl, "\\b(?:outcomes?|effects?|effectiveness|cases?\\s+averted|deaths?\\s+averted)\\b")
    if (is_out) return("Incremental_Outcome")
    
    is_cost <- stringr::str_detect(sl, "\\bcosts?\\b|\\bsavings?\\b|\\bexpenditure\\b") ||
      (is_inline_arm_seg && stringr::str_detect(seg, curr_pat))
    if (is_cost) return("Incremental_Cost")
    
    NA_character_
  }
  
  make_single_metric_row_tb <- function(
    seg, raw_line, pid, cur_analysis, cur_persp, cur_horiz, cur_int, cur_comp, is_inline_arm_seg = FALSE
  ) {
    m_type <- get_metric_type_chr(seg, is_inline_arm_seg = is_inline_arm_seg)
    if (is.na(m_type)) return(NULL)
    
    seg_persp <- dplyr::coalesce(get_perspective_chr(seg), cur_persp)
    seg_horiz <- dplyr::coalesce(get_horizon_chr(seg), cur_horiz)
    seg_meas  <- get_outcome_measure_chr(seg)
    
    pre_ci <- stringr::str_remove(
      seg,
      "\\((?:[^()]*?(?:CI|UI|CrI)|[^()]*?\\d\\s*(?:to|\\band\\b|;|[\u2013\u2014-])\\s*\\d)[^()]*\\).*$"
    )
    pre_ci <- stringr::str_remove(pre_ci, "(?i)\\b(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+.*$")
    pre_ci <- stringr::str_remove_all(pre_ci, "\\([^()]*\\)")
    pre_low <- stringr::str_to_lower(pre_ci)
    
    is_savings <- (m_type == "Incremental_Cost") &&
      stringr::str_detect(pre_low, neg_pat) &&
      !stringr::str_detect(pre_low, "\\b(?:lower\\s+bound|less\\s+than)\\b")
    
    pt_mult <- get_trailing_mult_dbl(pre_ci)
    pt_val  <- get_scaled_number_dbl(pre_ci)
    if (!is.na(pt_val) && is_savings) pt_val <- -pt_val
    
    ci_ls <- get_interval_bounds_ls(
      txt        = seg,
      is_savings = is_savings,
      pt_val     = pt_val,
      pt_mult    = pt_mult
    )
    if (is.na(pt_val) && is.na(ci_ls$lo_st) && is.na(ci_ls$hi_st)) return(NULL)
    
    cost_sub <- if (m_type == "Incremental_Cost") {
      sl <- stringr::str_to_lower(seg)
      if (stringr::str_detect(sl, hc_pat) ||
          stringr::str_detect(sl, "health[-\\s]?care|health\\s+sector|medical|hospital")) {
        "healthcare_utilisation"
      } else if (stringr::str_detect(sl, "\\btotal\\b")) {
        "total"
      } else {
        "unspecified"
      }
    } else {
      NA_character_
    }
    
    tibble::tibble(
      Paper_id = pid,
      Metric_Type = m_type,
      Cost_Subtype = cost_sub,
      CE_Subtype = NA_character_,
      Ext_Analysis_Type = cur_analysis,
      Ext_Perspective = seg_persp,
      Ext_Time_Horizon = seg_horiz,
      Ext_Intervention = cur_int,
      Ext_Comparator = cur_comp,
      Ext_Outcome_Measure = if (m_type == "Incremental_Outcome") seg_meas else NA_character_,
      Ext_Point_Estimate = pt_val,
      Ext_CI_Lower = ci_ls$lo,
      Ext_CI_Upper = ci_ls$hi,
      Ext_CI_Lower_Status = ci_ls$lo_st,
      Ext_CI_Upper_Status = ci_ls$hi_st,
      Ext_Metric_Text = raw_line
    )
  }
  
  get_paper_lines_tb <- function(pid, raw_txt) {
    if (is.na(raw_txt) || !nzchar(stringr::str_squish(raw_txt))) return(empty_ext_tb)
    
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[nzchar(lines_chr)]
    
    cur_analysis <- "Base_Case"
    cur_persp    <- NA_character_
    cur_horiz    <- NA_character_
    cur_int      <- NA_character_
    cur_comp     <- NA_character_
    rows_ls      <- list()
    
    for (ln in lines_chr) {
      ln_low <- stringr::str_to_lower(ln)
      
      if (stringr::str_detect(ln_low, "\\bsensitivity\\s+analys|\\bscenario\\s+analys|\\bsubgroup\\s+analys|\\bthreshold\\s+analys|\\bdsa\\b|\\bpsa\\b")) {
        cur_analysis <- "Sensitivity"
      } else if (stringr::str_detect(ln_low, "\\bbase[-\\s]?case\\b|\\bprimary\\s+analys")) {
        cur_analysis <- "Base_Case"
      }
      
      has_num <- stringr::str_detect(ln, "\\d")
      
      if (!has_num && !is.na(get_perspective_chr(ln)) &&
          stringr::str_detect(ln_low, "^(?:(?:mental\\s+)?health[-\\s]?care(?:\\s+sector|\\s+system|\\s+payer|\\s+provider)?|health\\s+sector|societal|payer|third[-\\s]?party|government|public\\s+sector)(?:\\s+perspective)?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        cur_persp <- get_perspective_chr(ln)
        next
      }
      
      if (!stringr::str_detect(ln_low, "\\b(?:cost|outcome|qaly|daly|lyg|icer|savings|ratio)\\b") &&
          !stringr::str_detect(ln, curr_pat) &&
          stringr::str_detect(ln_low, "^(?:(?:time\\s+horizon|follow[-\\s]?up)[:\\s]+)?(?:\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)(?:\\s+(?:time\\s+horizon|horizon|follow[-\\s]?up))?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        h_det <- get_horizon_chr(ln)
        if (!is.na(h_det)) cur_horiz <- h_det
        next
      }
      
      if (!stringr::str_detect(ln_low, "^(?:incremental|cost|outcome|icer|icur|inmb|nmb|roi|bcr)\\b") &&
          stringr::str_detect(ln, "(?i)\\b(?:vs\\.?|versus|compared\\s+to)\\b") &&
          !stringr::str_detect(ln, "(?i)\\b95%\\s*(?:CI|UI)\\b")) {
        vs_parts <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\s+", n = 2L)[[1L]]
        cur_int  <- get_cleaned_header_chr(vs_parts[1L])
        cur_comp <- get_cleaned_header_chr(vs_parts[2L])
        next
      }
      
      if (!has_num && !stringr::str_detect(ln_low, "\\b(?:dominant|dominated|nr|not\\s+reported|n/a|ns)\\b") &&
          nchar(ln) <= 90L && is.na(get_metric_type_chr(ln))) {
        p_det <- get_perspective_chr(ln)
        if (!is.na(p_det)) {
          cur_persp <- p_det
        } else {
          cur_int <- get_cleaned_header_chr(ln)
        }
        next
      }
      
      # Inline arm-prefixed comma-separated metrics (e.g. "TF-CBT: +A$2,051, +0.09 QALYs, ICER A$22,790/QALY")
      if (stringr::str_detect(ln, "^[^:]{2,70}:\\s*") &&
          !stringr::str_detect(
            ln_low,
            "^(?:incremental|cost|outcome|net|return|benefit|icer|icur|inmb|nmb|inhb|nhb|roi|bcr|base[-\\s]?case|sensitivity|perspective|time\\s+horizon|health\\s+sector|health[-\\s]?care|societal|payer)\\b"
          ) &&
          stringr::str_detect(ln, ",\\s+")) {
        parts <- stringr::str_split(ln, ":\\s*", n = 2L)[[1L]]
        inline_int <- get_cleaned_header_chr(parts[1L])
        comma_segs <- stringr::str_squish(unlist(stringr::str_split(parts[2L], ",\\s+")))
        seg_types  <- vapply(comma_segs, get_metric_type_chr, character(1L), is_inline_arm_seg = TRUE)
        if (dplyr::n_distinct(seg_types[!is.na(seg_types)]) >= 2L) {
          for (cseg in comma_segs) {
            r_tb <- make_single_metric_row_tb(
              seg = cseg, raw_line = ln, pid = pid,
              cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
              cur_int = inline_int, cur_comp = cur_comp, is_inline_arm_seg = TRUE
            )
            if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
          }
          next
        }
      }
      
      # Semicolon-separated multi-metric lines
      semi_segs <- stringr::str_squish(unlist(stringr::str_split(ln, ";\\s+")))
      if (length(semi_segs) > 1L && sum(!is.na(vapply(semi_segs, get_metric_type_chr, character(1L)))) > 1L) {
        for (sseg in semi_segs) {
          r_tb <- make_single_metric_row_tb(
            seg = sseg, raw_line = ln, pid = pid,
            cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
            cur_int = cur_int, cur_comp = cur_comp
          )
          if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
        }
        next
      }
      
      # Compound ") and <num>" outcome lines (e.g. "0.504 PSP points (...) and −0.031 QALYs (...)")
      and_segs <- stringr::str_squish(unlist(stringr::str_split(
        ln,
        "(?<=\\))\\s+and\\s+(?=[+\u2212\u2013-]?\\s*\\d)"
      )))
      if (length(and_segs) > 1L &&
          sum(!is.na(vapply(and_segs, get_metric_type_chr, character(1L)))) > 1L) {
        for (aseg in and_segs) {
          r_tb <- make_single_metric_row_tb(
            seg = aseg, raw_line = ln, pid = pid,
            cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
            cur_int = cur_int, cur_comp = cur_comp
          )
          if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
        }
        next
      }
      
      r_tb <- make_single_metric_row_tb(
        seg = ln, raw_line = ln, pid = pid,
        cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
        cur_int = cur_int, cur_comp = cur_comp
      )
      if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
    }
    
    if (length(rows_ls) == 0L) return(empty_ext_tb)
    dplyr::bind_rows(rows_ls)
  }
  
  purrr::map2_dfr(
    as.character(extended_tb[[id_col]]),
    as.character(extended_tb[[txt_col]]),
    get_paper_lines_tb
  )
}
get_currency_code <- function(
    x_chr,
    country_chr = NULL,
    default_dollar_chr = "AUD_BARE_DOLLAR"
) {
  x_str <- dplyr::coalesce(as.character(x_chr), "")
  n     <- length(x_str)
  
  ctry_low <- if (is.null(country_chr)) {
    rep("", n)
  } else {
    stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(rep_len(as.character(country_chr), n), "")))
  }
  
  has_intl   <- stringr::str_detect(x_str, "(?i)(?:\\b(?:int|intl|ppp)\\$|\\bI\\$|international\\s+dollars?)")
  has_aud    <- stringr::str_detect(x_str, "(?i)(?:AU?D\\$|A\\$|AU\\$|\\bAUD\\b)")
  has_usd    <- stringr::str_detect(x_str, "(?i)(?:USD\\$|US\\$|\\bUSD\\b)")
  has_gbp    <- stringr::str_detect(x_str, "(?i)(?:£|\\bGBP\\b)")
  has_eur    <- stringr::str_detect(x_str, "(?i)(?:€|\\bEUR\\b)")
  has_nzd    <- stringr::str_detect(x_str, "(?i)(?:NZD\\$|NZ\\$|\\bNZD\\b)")
  has_cad    <- stringr::str_detect(x_str, "(?i)(?:CAD\\$|CA\\$|C\\$|\\bCAD\\b)")
  has_sgd    <- stringr::str_detect(x_str, "(?i)(?:SGD\\$|S\\$|\\bSGD\\b)")
  has_hkd    <- stringr::str_detect(x_str, "(?i)(?:HKD\\$|HK\\$|\\bHKD\\b)")
  has_jpy    <- stringr::str_detect(x_str, "(?i)(?:¥|\\bJPY\\b)")
  has_cny    <- stringr::str_detect(x_str, "(?i)(?:\\bCNY\\b|\\bRMB\\b)")
  has_chf    <- stringr::str_detect(x_str, "(?i)\\bCHF\\b")
  has_sek    <- stringr::str_detect(x_str, "(?i)\\bSEK\\b")
  has_nok    <- stringr::str_detect(x_str, "(?i)\\bNOK\\b")
  has_dkk    <- stringr::str_detect(x_str, "(?i)\\bDKK\\b")
  has_kr_amb <- stringr::str_detect(x_str, "(?i)(?<=\\d|\\s)kr\\b")
  has_inr    <- stringr::str_detect(x_str, "(?i)(?:₹|\\bINR\\b)")
  has_krw    <- stringr::str_detect(x_str, "(?i)(?:₩|\\bKRW\\b)")
  has_other  <- stringr::str_detect(x_str, "(?i)(?:\\bZAR\\b|\\bBRL\\b|R\\$|\\bMXN\\b|\\bPLN\\b|zł|\\bTWD\\b|NT\\$|\\bTHB\\b|฿|\\bMYR\\b)")
  has_bare_d <- stringr::str_detect(x_str, "(?i)(?<![A-Z])\\$")
  
  bare_dollar_code <- dplyr::case_when(
    !nzchar(ctry_low)                                                ~ default_dollar_chr,
    stringr::str_detect(ctry_low, "\\baustralia\\b|\\bau\\b")        ~ "AUD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "\\busa\\b|\\bu\\.s\\.|united\\s+states") ~ "USD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "\\bcanada\\b")                    ~ "CAD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "new\\s+zealand|\\bnz\\b")         ~ "NZD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "\\bsingapore\\b")                 ~ "SGD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "hong\\s+kong")                    ~ "HKD_BARE_DOLLAR",
    TRUE                                                             ~ "AMBIGUOUS_DOLLAR"
  )
  
  bare_kr_code <- dplyr::case_when(
    stringr::str_detect(ctry_low, "\\bsweden\\b")  ~ "SEK",
    stringr::str_detect(ctry_low, "\\bnorway\\b")  ~ "NOK",
    stringr::str_detect(ctry_low, "\\bdenmark\\b") ~ "DKK",
    TRUE                                           ~ "AMBIGUOUS_KRONA"
  )
  
  dplyr::case_when(
    has_intl   ~ "INTL_DOLLAR",
    has_usd    ~ "USD",
    has_gbp    ~ "GBP",
    has_eur    ~ "EUR",
    has_nzd    ~ "NZD",
    has_cad    ~ "CAD",
    has_sgd    ~ "SGD",
    has_hkd    ~ "HKD",
    has_jpy    ~ "JPY",
    has_cny    ~ "CNY",
    has_chf    ~ "CHF",
    has_sek    ~ "SEK",
    has_nok    ~ "NOK",
    has_dkk    ~ "DKK",
    has_inr    ~ "INR",
    has_krw    ~ "KRW",
    has_other  ~ "OTHER_FX",
    has_aud    ~ "AUD",
    has_kr_amb ~ bare_kr_code,
    has_bare_d ~ bare_dollar_code,
    TRUE       ~ NA_character_
  )
}


get_detected_dimensions <- function(
    text_chr,
    result_dimension_patterns_ls
) {
  
  if (
    is.na(text_chr) ||
    text_chr == ""
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  text_chr <-
    
    stringr::str_to_lower(
      text_chr
    )
  
  detected_chr <- character()
  
  for (
    
    dimension_chr in
    names(
      result_dimension_patterns_ls
    )
    
  ) {
    
    matched_lgl <-
      
      purrr::some(
        
        result_dimension_patterns_ls[[dimension_chr]],
        
        function(
    pattern_chr
        ) {
          
          stringr::str_detect(
            
            text_chr,
            
            stringr::fixed(
              
              stringr::str_to_lower(
                pattern_chr
              )
              
            )
            
          )
          
        }
    
      )
    
    if (
      matched_lgl
    ) {
      
      detected_chr <-
        
        c(
          detected_chr,
          dimension_chr
        )
      
    }
    
  }
  
  detected_chr <-
    
    unique(
      detected_chr
    )
  
  if (
    length(
      detected_chr
    ) == 0
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  paste(
    detected_chr,
    collapse = "; "
  )
  
}
get_dimension_text <- function(
    
  statistic_text_chr,
  
  dimension_chr,
  
  detected_dimensions_chr,
  
  dimension_separator_patterns_chr = c(
    
    "\\s+and\\s+",
    
    "\\s*&\\s*",
    
    "\\s*;\\s*"
    
  ),
  
  result_dimension_patterns_ls,
  
  result_status_patterns_ls = NULL
  
) {
  
  if (
    
    is.na(statistic_text_chr) ||
    
    is.na(dimension_chr)
    
  ) {
    
    return(
      statistic_text_chr
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      statistic_text_chr
    )
  
  prefix_chr <-
    
    get_prefix_text(
      text_chr
    )
  
  is_multidimension_lgl <- FALSE
  
  if (
    
    !is.na(
      detected_dimensions_chr
    )
    
  ) {
    
    detected_dimensions_vec <-
      
      stringr::str_split(
        
        detected_dimensions_chr,
        
        "\\s*;\\s*"
        
      )[[1]]
    
    is_multidimension_lgl <-
      
      length(
        detected_dimensions_vec
      ) > 1
    
  }
  
  if (
    
    !is_multidimension_lgl
    
  ) {
    
    return(
      
      add_prefix_text(
        
        extracted_chr =
          text_chr,
        
        prefix_chr =
          prefix_chr
        
      )
      
    )
    
  }
  
  separator_regex_chr <-
    
    paste(
      dimension_separator_patterns_chr,
      collapse = "|"
    )
  
  clauses_chr <-
    
    stringr::str_split(
      text_chr,
      separator_regex_chr
    )[[1]]
  
  matching_clauses_chr <-
    
    clauses_chr[
      stringr::str_detect(
        
        stringr::str_to_lower(
          clauses_chr
        ),
        
        stringr::fixed(
          stringr::str_to_lower(
            dimension_chr
          )
        )
        
      )
    ]
  
  if (
    
    length(
      matching_clauses_chr
    ) == 0
    
  ) {
    
    return(
      text_chr
    )
    
  }
  
  hit_chr <-
    
    stringr::str_squish(
      matching_clauses_chr[[1]]
    )
  
  if (
    
    !is.null(
      result_status_patterns_ls
    )
    
  ) {
    
    status_patterns_chr <-
      
      unique(
        
        unlist(
          result_status_patterns_ls,
          use.names = FALSE
        )
        
      )
    
    status_regex_chr <-
      
      paste(
        status_patterns_chr,
        collapse = "|"
      )
    
    text_contains_status_lgl <-
      
      stringr::str_detect(
        
        text_chr,
        
        stringr::regex(
          status_regex_chr,
          ignore_case = TRUE
        )
        
      )
    
    hit_contains_status_lgl <-
      
      stringr::str_detect(
        
        hit_chr,
        
        stringr::regex(
          status_regex_chr,
          ignore_case = TRUE
        )
        
      )
    
    if (
      
      text_contains_status_lgl &&
      
      !hit_contains_status_lgl
      
    ) {
      
      status_text_chr <-
        
        stringr::str_extract(
          
          text_chr,
          
          stringr::regex(
            
            paste0(
              "(",
              status_regex_chr,
              ").*$"
            ),
            
            ignore_case = TRUE
            
          )
          
        )
      
      if (
        
        !is.na(
          status_text_chr
        )
        
      ) {
        
        hit_chr <-
          
          paste(
            hit_chr,
            status_text_chr
          ) %>%
          
          stringr::str_squish()
        
      }
      
    }
    
  }
  
  add_prefix_text(
    
    extracted_chr =
      hit_chr,
    
    prefix_chr =
      prefix_chr
    
  )
  
}
get_first_col_chr <- function(tb, candidates_chr, default_1L = NA_character_) {
  hits <- intersect(candidates_chr, names(tb))
  if (length(hits) > 0L) hits[1L] else default_1L
}
get_high_quality_lgl <- function(quality_vec) {
  q_low <- stringr::str_to_lower(stringr::str_squish(as.character(quality_vec)))
  !is.na(q_low) & q_low %in% c("h", "high", "high quality")
}
get_int_or_na <- function(df, col) {
  if (col %in% names(df)) suppressWarnings(as.integer(df[[col]])) else rep(NA_integer_, nrow(df))
}
get_intervention_category_components <- function(
    intervention_category_chr
) {
  
  if (is.na(intervention_category_chr)) {
    
    return(
      list(
        
        Intervention_Category =
          NA_character_,
        
        Intervention_Subcategory =
          NA_character_
        
      )
    )
    
  }
  
  category_chr <-
    
    intervention_category_chr %>%
    
    stringr::str_extract(
      "^[^(]+"
    ) %>%
    
    stringr::str_squish()
  
  subcategory_chr <-
    
    intervention_category_chr %>%
    
    stringr::str_extract(
      "(?<=\\().*(?=\\))"
    ) %>%
    
    stringr::str_squish()
  
  list(
    
    Intervention_Category =
      dplyr::na_if(
        category_chr,
        ""
      ),
    
    Intervention_Subcategory =
      dplyr::na_if(
        subcategory_chr,
        ""
      )
    
  )
  
}

get_inter_tokens <- function(txt_chr) {
  stop_vec <- c(
    "the", "and", "for", "with", "plus", "to", "of", "in", "on", "a", "an",
    "or", "by", "at", "from", "up", "over", "after", "care", "therapy",
    "intervention", "program", "programme", "sessions", "session", "weekly",
    "individual", "group", "online", "face", "to", "based", "guided", "led"
  )
  words_ls <- stringr::str_extract_all(txt_chr, "[a-z0-9]+")
  lapply(words_ls, function(w_vec) {
    w_vec <- unique(w_vec[nchar(w_vec) >= 2L & !(w_vec %in% stop_vec)])
    w_vec
  })
}
get_menu_tokens_chr <- function(vec) {
  toks <- unlist(stringr::str_split(as.character(vec), "\\s*[|,]\\s*"))
  toks <- stringr::str_remove(toks, stringr::regex("^\\s*(mixed|miced):\\s*", ignore_case = TRUE))
  toks <- stringr::str_squish(toks)
  sort(unique(toks[!is.na(toks) & nzchar(toks) & !toks %in% c("Unspecified", "General / Unspecified", "General / None", "NA")]))
}
get_metric_uncertainty_bounds <- function(
    text_chr,
    metric_pattern_chr,
    metric_role_chr = c("cost", "outcome"),
    require_metric_match_lgl = TRUE
) {
  metric_role_chr <- match.arg(metric_role_chr)
  
  empty_tb <- tibble::tibble(
    CI_Lower = NA_real_,
    CI_Upper = NA_real_,
    CI_Lower_Status = NA_character_,
    CI_Upper_Status = NA_character_
  )
  
  if (is.null(text_chr) || length(text_chr) == 0L || is.na(text_chr[1L])) {
    return(empty_tb)
  }
  
  txt_1 <- stringr::str_squish(as.character(text_chr[1L]))
  if (txt_1 == "") {
    return(empty_tb)
  }
  
  clauses_chr <- unlist(stringr::str_split(txt_1, "\\s*[;\\r\\n]+\\s*|(?<=[.!?])\\s+"))
  clauses_chr <- stringr::str_squish(clauses_chr[stringr::str_squish(clauses_chr) != ""])
  
  # Exclude ICER/CE clauses so CE dominance intervals never leak into cost or outcome bounds
  is_ce_clause_lgl <- stringr::str_detect(
    stringr::str_to_lower(clauses_chr),
    "\\b(icer|cost[- ]effectiveness)\\b|(?:per|/)\\s*(qalys?|dalys?|points?|cases?|relapses?|remissions?|life[- ]?years?)\\b"
  )
  non_ce_clauses_chr <- clauses_chr[!is_ce_clause_lgl]
  
  matched_clauses_chr <- non_ce_clauses_chr[
    stringr::str_detect(stringr::str_to_lower(non_ce_clauses_chr), metric_pattern_chr)
  ]
  
  if (length(matched_clauses_chr) == 0L) {
    if (require_metric_match_lgl) {
      return(empty_tb)
    }
    matched_clauses_chr <- non_ce_clauses_chr
  }
  
  if (length(matched_clauses_chr) == 0L) {
    return(empty_tb)
  }
  
  has_interval_lgl <- stringr::str_detect(
    stringr::str_to_lower(matched_clauses_chr),
    "\\([^)]*\\)|\\b(90%|95%|99%)?\\s*(cr?i|ui|uncertainty interval|confidence interval)\\b"
  )
  
  target_txt_chr <- if (any(has_interval_lgl)) {
    matched_clauses_chr[has_interval_lgl][1L]
  } else {
    matched_clauses_chr[1L]
  }
  
  bounds_tb <- get_uncertainty_bounds_from_text(target_txt_chr)
  
  bounds_tb %>%
    dplyr::mutate(
      CI_Lower_Status = transform_to_normalize_metric_boundary(.data$CI_Lower_Status, metric_role_chr),
      CI_Upper_Status = transform_to_normalize_metric_boundary(.data$CI_Upper_Status, metric_role_chr)
    )
}
get_multidimension_outcome_text <- function(
    
  outcome_text_chr,
  
  outcome_dimension_chr,
  
  multidimension_outcome_patterns_ls
  
) {
  
  if (
    is.na(outcome_dimension_chr)
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  target_anchor_chr <-
    multidimension_outcome_patterns_ls[[outcome_dimension_chr]]
  
  if (
    is.null(
      target_anchor_chr
    )
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  text_lower_chr <-
    
    stringr::str_to_lower(
      outcome_text_chr
    )
  
  anchor_tb <-
    
    purrr::imap_dfr(
      
      multidimension_outcome_patterns_ls,
      
      function(
    pattern_chr,
    dimension_chr
      ) {
        
        loc_int <-
          
          stringr::str_locate(
            text_lower_chr,
            pattern_chr
          )[1]
        
        if (
          is.na(loc_int)
        ) {
          
          return(NULL)
          
        }
        
        tibble::tibble(
          
          Dimension =
            dimension_chr,
          
          Anchor_Start =
            loc_int
          
        )
        
      }
    
    )
  
  if (
    nrow(anchor_tb) == 0 ||
    !"Anchor_Start" %in%
    names(anchor_tb)
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  anchor_tb <-
    
    anchor_tb %>%
    
    dplyr::arrange(
      Anchor_Start
    )
  
  target_row_int <-
    
    which(
      anchor_tb$Dimension ==
        outcome_dimension_chr
    )
  
  if (
    length(
      target_row_int
    ) == 0
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  target_anchor_start_int <-
    
    anchor_tb$Anchor_Start[
      target_row_int
    ]
  
  next_anchor_start_int <-
    
    if (
      target_row_int <
      nrow(anchor_tb)
    ) {
      
      anchor_tb$Anchor_Start[
        target_row_int + 1
      ] - 1
      
    } else {
      
      nchar(
        outcome_text_chr
      )
      
    }
  
  ## NEW LOGIC
  
  anchor_prefix_chr <-
    
    substr(
      
      outcome_text_chr,
      
      max(
        1,
        target_anchor_start_int - 40
      ),
      
      target_anchor_start_int
      
    )
  
  starts_new_clause_lgl <-
    
    stringr::str_detect(
      
      anchor_prefix_chr,
      
      ";\\s*[A-Za-z ]*$"
      
    )
  
  if (
    starts_new_clause_lgl
  ) {
    
    start_int <-
      
      target_anchor_start_int
    
  } else {
    
    prefix_chr <-
      
      substr(
        outcome_text_chr,
        1,
        target_anchor_start_int
      )
    
    number_locs_tb <-
      
      stringr::str_locate_all(
        
        prefix_chr,
        
        "[-−+]?[0-9,.]+"
        
      )[[1]]
    
    start_int <-
      
      if (
        nrow(
          number_locs_tb
        ) > 0
      ) {
        
        number_locs_tb[
          nrow(number_locs_tb),
          "start"
        ]
        
      } else {
        
        target_anchor_start_int
        
      }
    
  }
  
  extracted_chr <-
    
    substr(
      
      outcome_text_chr,
      
      start_int,
      
      next_anchor_start_int
      
    )
  
  stringr::str_squish(
    extracted_chr
  )
  
}

get_normalized_horizon <- function(
    value_chr,
    horizon_patterns_ls) {
  
  if (
    is.na(value_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  value_std_chr <-
    
    stringr::str_to_lower(
      stringr::str_squish(
        value_chr
      )
    )
  
  for (
    canonical_chr in names(
      horizon_patterns_ls
    )
  ) {
    
    variants_chr <-
      
      stringr::str_to_lower(
        
        stringr::str_squish(
          
          horizon_patterns_ls[[canonical_chr]]
          
        )
        
      )
    
    if (
      value_std_chr %in%
      variants_chr
    ) {
      
      return(
        canonical_chr
      )
      
    }
    
  }
  
  value_chr
  
}
get_numeric_result <- function(
    text_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      list(
        
        status =
          NA_character_,
        
        value =
          NA_real_,
        
        scale =
          NA_character_
        
      )
      
    )
    
  }
  
  text_chr <-
    
    text_chr %>%
    
    stringr::str_replace_all(
      stringr::fixed("−"),
      "-"
    ) %>%
    
    stringr::str_replace_all(
      stringr::fixed("–"),
      "-"
    ) %>%
    
    stringr::str_replace_all(
      stringr::fixed("—"),
      "-"
    ) %>%
    
    stringr::str_squish()
  
  text_lower_chr <-
    
    stringr::str_to_lower(
      text_chr
    )
  
  if (
    
    stringr::str_detect(
      text_lower_chr,
      "\\bdominated\\b"
    )
    
  ) {
    
    return(
      
      list(
        
        status =
          "Dominated",
        
        value =
          NA_real_,
        
        scale =
          NA_character_
        
      )
      
    )
    
  }
  
  if (
    
    stringr::str_detect(
      text_lower_chr,
      "\\bdominant\\b"
    )
    
  ) {
    
    return(
      
      list(
        
        status =
          "Dominant",
        
        value =
          NA_real_,
        
        scale =
          NA_character_
        
      )
      
    )
    
  }
  
  scale_chr <-
    
    dplyr::case_when(
      
      stringr::str_detect(
        text_lower_chr,
        "\\bbillion\\b|\\b[0-9.]+\\s*b\\b|\\$[0-9.]+b\\b"
      ) ~
        
        "billion",
      
      stringr::str_detect(
        text_lower_chr,
        "\\bmillion\\b|\\b[0-9.]+\\s*m\\b|\\$[0-9.]+m\\b"
      ) ~
        
        "million",
      
      TRUE ~
        
        NA_character_
      
    )
  
  currency_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      "[+-]?(?:AUD\\$|A\\$|USD\\$|\\$)\\s*[0-9,]+(?:\\.[0-9]+)?"
      
    )
  
  if (
    !is.na(currency_chr)
  ) {
    
    value_chr <-
      
      currency_chr %>%
      
      stringr::str_remove_all(
        "AUD\\$|A\\$|USD\\$|\\$"
      ) %>%
      
      stringr::str_remove_all(
        ","
      )
    
    return(
      
      list(
        
        status =
          "Numeric",
        
        value =
          
          suppressWarnings(
            as.numeric(
              value_chr
            )
          ),
        
        scale =
          scale_chr
        
      )
      
    )
    
  }
  
  number_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      "[+-]?[0-9,]+(?:\\.[0-9]+)?"
      
    )
  
  if (
    !is.na(number_chr)
  ) {
    
    number_chr <-
      
      number_chr %>%
      
      stringr::str_remove_all(
        ","
      )
    
    return(
      
      list(
        
        status =
          "Numeric",
        
        value =
          
          suppressWarnings(
            as.numeric(
              number_chr
            )
          ),
        
        scale =
          scale_chr
        
      )
      
    )
    
  }
  
  list(
    
    status =
      "Unknown",
    
    value =
      NA_real_,
    
    scale =
      scale_chr
    
  )
  
}
get_ontology_outcome_chr <- function(x, ontology_ls = make_he_extraction_ontology_ls()) {
  if (is.na(x) || !nzchar(stringr::str_squish(x))) return(NA_character_)
  xl <- stringr::str_to_lower(x)
  o_tb <- ontology_ls$outcome_measures_tb
  for (i in seq_len(nrow(o_tb))) {
    if (stringr::str_detect(xl, o_tb$pattern[i])) return(o_tb$label[i])
  }
  NA_character_
}
get_ontology_perspective_chr <- function(x, ontology_ls = make_he_extraction_ontology_ls()) {
  if (is.na(x) || !nzchar(stringr::str_squish(x))) return(NA_character_)
  xl <- stringr::str_to_lower(x)
  p_tb <- ontology_ls$perspectives_tb
  for (i in seq_len(nrow(p_tb))) {
    if (stringr::str_detect(xl, p_tb$pattern[i])) return(p_tb$label[i])
  }
  NA_character_
}
get_optional_vec <- function(data_tb, candidate_nms_chr, type_1L_chr = c("character", "numeric", "logical")) {
  type_1L_chr <- match.arg(type_1L_chr)
  matched_nm_1L_chr <- intersect(candidate_nms_chr, names(data_tb))[1]
  if (!is.na(matched_nm_1L_chr)) {
    val <- data_tb[[matched_nm_1L_chr]]
    if (type_1L_chr == "character") return(as.character(val))
    if (type_1L_chr == "numeric")   return(suppressWarnings(as.numeric(val)))
    if (type_1L_chr == "logical")   return(as.logical(val))
  }
  switch(
    type_1L_chr,
    character = rep(NA_character_, nrow(data_tb)),
    numeric   = rep(NA_real_, nrow(data_tb)),
    logical   = rep(FALSE, nrow(data_tb))
  )
}
get_outcome_blocks <- function(
    text_chr,
    outcome_patterns_ls,
    outcome_terminator_patterns_chr,
    keep_unmatched_rows_lgl = TRUE
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Outcome_Type =
          NA_character_,
        
        Outcome_Text =
          NA_character_
        
      )
      
    )
    
  }
  
  matches_tb <-
    
    purrr::imap_dfr(
      
      outcome_patterns_ls,
      
      function(
    patterns_chr,
    outcome_type_chr
      ) {
        
        purrr::map_dfr(
          
          patterns_chr,
          
          function(pattern_chr) {
            
            locs_mtx <-
              
              stringr::str_locate_all(
                
                stringr::str_to_lower(
                  text_chr
                ),
                
                stringr::fixed(
                  stringr::str_to_lower(
                    pattern_chr
                  )
                )
                
              )[[1]]
            
            if (
              nrow(
                locs_mtx
              ) == 0
            ) {
              
              return(
                tibble::tibble()
              )
              
            }
            
            tibble::tibble(
              
              Outcome_Type =
                outcome_type_chr,
              
              start_int =
                locs_mtx[, 1],
              
              end_int =
                locs_mtx[, 2]
              
            )
            
          }
          
        )
        
      }
    
    )
  
  if (
    nrow(matches_tb) == 0
  ) {
    
    if (
      keep_unmatched_rows_lgl
    ) {
      
      return(
        
        tibble::tibble(
          
          Outcome_Type =
            NA_character_,
          
          Outcome_Text =
            
            stringr::str_squish(
              text_chr
            )
          
        )
        
      )
      
    }
    
    return(
      tibble::tibble()
    )
    
  }
  
  matches_tb <-
    
    matches_tb %>%
    
    dplyr::mutate(
      
      match_width =
        
        end_int -
        start_int
      
    ) %>%
    
    dplyr::group_by(
      start_int
    ) %>%
    
    dplyr::slice_max(
      
      match_width,
      
      n = 1,
      
      with_ties = FALSE
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::arrange(
      start_int
    )
  
  #### TEMP
  # matches_tb %>%
  #   print(n = Inf)
  ##### TEMP
  
  matched_label_chr <-
    
    substr(
      
      text_chr,
      
      matches_tb$start_int[1],
      
      matches_tb$end_int[1]
      
    )
  
  outcome_text_chr <-
    
    paste(
      
      matched_label_chr,
      
      substr(
        
        text_chr,
        
        matches_tb$end_int[1] + 1,
        
        nchar(text_chr)
        
      )
      
    )
  
  tibble::tibble(
    
    Outcome_Type =
      
      matches_tb$
      Outcome_Type[1],
    
    Outcome_Text =
      
      get_clean_outcome_text(
        
        outcome_text_chr,
        
        outcome_terminator_patterns_chr =
          outcome_terminator_patterns_chr
        
      )
    
  )
  
}
get_outcome_details <- function(
    outcome_text_chr,
    outcome_dimension_chr,
    outcome_value_patterns_ls
) {
  
  tibble::tibble(
    
    Outcome_Value =
      
      get_outcome_value(
        
        outcome_text_chr,
        
        outcome_dimension_chr,
        
        outcome_value_patterns_ls = outcome_value_patterns_ls
        
      )
    
  )
  
}

get_outcome_value <- function(
    outcome_text_chr,
    outcome_dimension_chr,
    outcome_value_patterns_ls
) {
  
  if (
    is.na(outcome_dimension_chr)
  ) {
    
    return(
      NA_real_
    )
    
  }
  
  pattern_chr <-
    
    outcome_value_patterns_ls[[outcome_dimension_chr]]
  
  if (
    is.null(
      pattern_chr
    )
  ) {
    
    return(
      NA_real_
    )
    
  }
  
  matched_chr <-
    
    stringr::str_extract(
      
      outcome_text_chr,
      
      stringr::regex(
        pattern_chr,
        ignore_case = TRUE
      )
      
    )
  
  if (
    !is.na(
      matched_chr
    )
  ) {
    
    parsed_ls <-
      
      get_numeric_result(
        matched_chr
      )
    
    return(
      parsed_ls$value
    )
    
  }
  # Fallback:
  # Dimension already known from heading,
  # outcome text contains only the value.
  
  parsed_ls <-
    
    get_numeric_result(
      outcome_text_chr
    )
  
  parsed_ls$value
  
}

get_without_horizon_prefix <- function(
    text_chr,
    horizon_chr
) {
  
  sub(
    
    paste0(
      "^",
      horizon_chr,
      "\\s*:\\s*"
    ),
    
    "",
    
    text_chr,
    
    ignore.case = TRUE
    
  )
  
}
get_without_horizon_suffix <- function(
    text_chr,
    horizon_chr
) {
  
    sub(
      
      paste0(
        "\\s*\\(",
        horizon_chr,
        "\\)"
      ),
      
      "",
      
      text_chr,
      
      ignore.case = TRUE
      
    )
  
}
get_perspective_blocks <- function(
    text_chr,
    perspective_patterns_ls) {
  
  perspective_patterns_ls <-
    
    update_to_normalized_list(
      perspective_patterns_ls
    )
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        .Perspective =
          NA_character_,
        
        .Text =
          text_chr
        
      )
      
    )
    
  }
  
  positions_tb <-
    
    purrr::imap_dfr(
      
      perspective_patterns_ls,
      
      function(
    patterns_chr,
    perspective_chr
      ) {
        
        purrr::map_dfr(
          
          patterns_chr,
          
          function(
    pattern_chr
          ) {
            
            loc_mat <-
              
              stringr::str_locate(
                
                text_chr,
                
                stringr::fixed(
                  
                  pattern_chr,
                  
                  ignore_case = TRUE
                  
                )
                
              )
            
            if (
              is.na(
                loc_mat[1, 1]
              )
            ) {
              
              return(
                tibble::tibble()
              )
              
            }
            
            tibble::tibble(
              
              .Perspective =
                perspective_chr,
              
              .Pattern =
                pattern_chr,
              
              Start =
                loc_mat[1, 1],
              
              End =
                loc_mat[1, 2]
              
            )
            
          }
    
        )
        
      }
    
    )
  
  if (
    nrow(
      positions_tb
    ) == 0
  ) {
    
    return(
      
      tibble::tibble(
        
        .Perspective =
          NA_character_,
        
        .Text =
          text_chr
        
      )
      
    )
    
  }
  
  positions_tb <-
    
    positions_tb %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      Is_Nested =
        
        any(
          
          Start >= positions_tb$Start &
            End <= positions_tb$End &
            
            (
              Start != positions_tb$Start |
                End != positions_tb$End
            )
          
        )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::filter(
      !Is_Nested
    ) %>%
    
    dplyr::arrange(
      Start
    )
  
  # NEW: capture shared preamble
  
  shared_preamble_chr <-
    
    if (
      positions_tb$Start[1] > 1
    ) {
      
      stringr::str_squish(
        
        stringr::str_sub(
          
          text_chr,
          
          1,
          
          positions_tb$Start[1] - 1
          
        )
        
      )
      
    } else {
      
      ""
      
    }
  
  positions_tb <-
    
    positions_tb %>%
    
    dplyr::mutate(
      
      Block_End =
        
        dplyr::lead(
          Start
        ) - 1
      
    )
  
  positions_tb$Block_End[
    nrow(
      positions_tb
    )
  ] <-
    
    nchar(
      text_chr
    )
  
  purrr::pmap_dfr(
    
    positions_tb,
    
    function(
    
      .Perspective,
      .Pattern,
      Start,
      End,
      Is_Nested,
      Block_End
      
    ) {
      
      block_chr <-
        
        stringr::str_sub(
          
          text_chr,
          
          Start,
          
          Block_End
          
        )
      
      block_chr <-
        
        stringr::str_remove(
          
          block_chr,
          
          stringr::fixed(
            
            .Pattern,
            
            ignore_case = TRUE
            
          )
          
        )
      
      block_chr <-
        
        stringr::str_remove(
          
          block_chr,
          
          "\\([0-9]+\\)\\s*$"
          
        )
      
      # NEW: prepend shared preamble
      
      if (
        nchar(
          shared_preamble_chr
        ) > 0
      ) {
        
        block_chr <-
          
          paste(
            
            shared_preamble_chr,
            
            block_chr,
            
            sep = " "
            
          )
        
      }
      
      tibble::tibble(
        
        .Perspective =
          .Perspective,
        
        .Text =
          
          stringr::str_squish(
            block_chr
          )
        
      )
      
    }
    
  )
  
}
get_point_estimate <- function(
    text_chr) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      text_chr
    )
  
  text_chr <-
    
    stringr::str_remove(
      
      text_chr,
      
      stringr::regex(
        "\\s*\\(95\\s*%?\\s*(CI|UI).*",
        ignore_case = TRUE
      )
      
    )
  
  text_chr <-
    
    stringr::str_remove(
      
      text_chr,
      
      stringr::regex(
        "\\s*\\(dominant.*",
        ignore_case = TRUE
      )
      
    )
  
  text_chr <-
    
    stringr::str_remove(
      
      text_chr,
      
      stringr::regex(
        "\\s*\\(dominated.*",
        ignore_case = TRUE
      )
      
    )
  
  stringr::str_squish(
    text_chr
  )
  
}
get_prefix_text <- function(
    text_chr
) {
  
  prefix_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      "^[^:]+:"
      
    )
  
  if (
    is.na(
      prefix_chr
    )
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  stringr::str_squish(
    prefix_chr
  )
  
}
get_raw_ce_inputs_ls <- function(config_ls) {
  out_ls <- purrr::map2(
    config_ls$file_names_chr,
    config_ls$sheet_names_chr,
    function(file_nm_1L_chr, sheet_nm_1L_chr) {
      file_path_1L_chr <- file.path(config_ls$input_dir_1L_chr, "Cost_Effectiveness", file_nm_1L_chr)
      if (stringr::str_ends(stringr::str_to_lower(file_nm_1L_chr), "\\.rds")) {
        readRDS(file_path_1L_chr)
      } else {
        readxl::read_xlsx(file_path_1L_chr, sheet = sheet_nm_1L_chr)
      }
    }
  )
  names(out_ls) <- names(config_ls$file_names_chr) %||% config_ls$sheet_names_chr
  stopifnot(
    is.list(out_ls),
    all(c("summary", "extended") %in% names(out_ls)),
    nrow(out_ls$extended) > 0L
  )
  out_ls
}

get_result_intervention_label <- function(
    result_text_chr
) {
  
  if (is.na(result_text_chr))
    return(NA_character_)
  
  label_chr <-
    
    stringr::str_extract(
      result_text_chr,
      "^[^:]+"
    )
  
  label_chr <-
    
    stringr::str_squish(
      label_chr
    )
  
  dplyr::na_if(
    label_chr,
    ""
  )
  
}
get_result_status <- function(
    text_chr,
    result_status_patterns_ls,
    numeric_patterns_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      "Unknown"
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      text_chr
    )
  
  text_lower_chr <-
    
    stringr::str_to_lower(
      text_chr
    )
  
  for (
    status_chr in names(
      result_status_patterns_ls
    )
  ) {
    
    patterns_chr <-
      
      result_status_patterns_ls[[status_chr]]
    
    pattern_regex_chr <-
      
      paste(
        patterns_chr,
        collapse = "|"
      )
    
    if (
      
      stringr::str_detect(
        
        text_lower_chr,
        
        stringr::regex(
          pattern_regex_chr,
          ignore_case = TRUE
        )
        
      )
      
    ) {
      
      return(
        status_chr
      )
      
    }
    
  }
  
  for (
    pattern_chr in
    numeric_patterns_chr
  ) {
    
    if (
      
      stringr::str_detect(
        text_chr,
        pattern_chr
      )
      
    ) {
      
      return(
        "Numeric"
      )
      
    }
    
  }
  
  "Unknown"
  
}
get_statistic_blocks <- function(
    text_chr,
    statistic_patterns_ls,
    keep_unmatched_rows_lgl = TRUE
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Statistic_Type =
          NA_character_,
        
        Statistic_Context =
          NA_character_,
        
        Statistic_Text =
          NA_character_
        
      )
      
    )
    
  }
  
  matches_tb <- purrr::imap_dfr(
    
    statistic_patterns_ls,
    
    function(
    patterns_chr,
    statistic_chr
    ) {
      
      purrr::map_dfr(
        
        patterns_chr,
        
        function(pattern_chr) {
          
          locs_mtx <-
            
            stringr::str_locate_all(
              
              string =
                stringr::str_to_lower(
                  text_chr
                ),
              
              pattern =
                stringr::fixed(
                  stringr::str_to_lower(
                    pattern_chr
                  )
                )
              
            )[[1]]
          
          if (
            nrow(
              locs_mtx
            ) == 0
          ) {
            
            return(
              tibble::tibble()
            )
            
          }
          
          tibble::tibble(
            
            Statistic_Type =
              statistic_chr,
            
            pattern_chr =
              pattern_chr,
            
            start_int =
              locs_mtx[, 1],
            
            end_int =
              locs_mtx[, 2]
            
          )
          
        }
        
      )
      
    }
    
  )
  
  if (
    nrow(matches_tb) == 0
  ) {
    
    if (
      keep_unmatched_rows_lgl
    ) {
      
      return(
        
        tibble::tibble(
          
          Statistic_Type =
            NA_character_,
          
          Statistic_Context =
            NA_character_,
          
          Statistic_Text =
            stringr::str_squish(
              text_chr
            )
          
        )
        
      )
      
    }
    
    return(
      tibble::tibble()
    )
    
  }
  
  matches_tb <-
    
    matches_tb %>%
    
    dplyr::mutate(
      
      match_width =
        end_int - start_int
      
    ) %>%
    
    dplyr::group_by(
      start_int
    ) %>%
    
    dplyr::slice_max(
      
      match_width,
      
      n = 1,
      
      with_ties = FALSE
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::arrange(
      start_int
    )
  
  out_ls <- vector(
    "list",
    nrow(matches_tb)
  )
  
  for (
    i in seq_len(
      nrow(matches_tb)
    )
  ) {
    
    start_pos <-
      
      matches_tb$end_int[i] + 1
    
    end_pos <-
      
      if (
        i < nrow(matches_tb)
      ) {
        
        matches_tb$start_int[
          i + 1
        ] - 1
        
      } else {
        
        nchar(
          text_chr
        )
        
      }
    
    out_ls[[i]] <-
      
      tibble::tibble(
        
        Statistic_Type =
          matches_tb$Statistic_Type[i],
        
        Statistic_Context =
          stringr::str_squish(
            
            substr(
              text_chr,
              matches_tb$start_int[i],
              matches_tb$end_int[i]
            )
            
          ),
        
        Statistic_Text =
          stringr::str_squish(
            substr(
              text_chr,
              start_pos,
              end_pos
            )
          )
        
      )
    
  }
  
  dplyr::bind_rows(
    out_ls
  )
  
}
get_study_perspective_blocks <- function(
    perspective_chr,
    perspective_normalization_ls
) {
  
  if (
    length(perspective_chr) == 0 ||
    is.null(perspective_chr) ||
    all(is.na(perspective_chr))
  ) {
    
    return(
      
      tibble::tibble(
        
        Expanded_Perspective =
          NA_character_
        
      )
      
    )
    
  }
  
  perspective_chr <-
    
    as.character(
      perspective_chr
    )
  
  expanded_chr <-
    
    perspective_chr %>%
    
    stringr::str_split(
      "\\r\\n|\\n|;"
    ) %>%
    
    purrr::pluck(1) %>%
    
    stringr::str_trim()
  
  expanded_chr <-
    
    expanded_chr[
      expanded_chr != ""
    ]
  
  if (
    length(expanded_chr) == 0
  ) {
    
    return(
      
      tibble::tibble(
        
        Expanded_Perspective =
          NA_character_
        
      )
      
    )
    
  }
  
  expanded_chr <-
    
    purrr::map_chr(
      
      expanded_chr,
      
      function(
    x
      ) {
        
        matched_perspective_chr <-
          
          names(
            
            purrr::keep(
              
              perspective_normalization_ls,
              
              ~ any(
                
                stringr::str_to_lower(
                  x
                ) ==
                  
                  stringr::str_to_lower(
                    .x
                  )
                
              )
              
            )
            
          )
        
        if (
          length(
            matched_perspective_chr
          ) > 0
        ) {
          
          matched_perspective_chr[1]
          
        } else {
          
          x
          
        }
        
      }
    
    )
  
  tibble::tibble(
    
    Expanded_Perspective =
      
      unique(
        expanded_chr
      )
    
  )
  
}
get_summary_ce_result_cols <- function(summary_tb) {
  if (is.null(summary_tb) || ncol(summary_tb) == 0L) return(character(0L))
  nms <- names(summary_tb)
  meta_pat <- "(?i)^(?:paper_?id|author|year|title|journal|country|setting|population|target|sample|age|sex|gender|perspective|time_?horizon|horizon|discount|currency|price_?year|intervention|comparator|outcome_?measure|study_?design|model|notes?|comment|source|doi|pmid|url)$"
  non_meta <- nms[!stringr::str_detect(nms, meta_pat)]
  ce_cols  <- non_meta[stringr::str_detect(non_meta, "(?i)(?:result|ce|icer|icur|inmb|nmb|roi|cost.?effect)")]
  if (length(ce_cols) > 0L) ce_cols else non_meta[vapply(summary_tb[non_meta], is.character, logical(1L))]
}
get_temporal_results <- function(
    text_chr,
    horizon_patterns_ls) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Time_Horizon =
          NA_character_,
        
        Temporal_Result_Text =
          NA_character_
        
      )
      
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      text_chr
    )
  
  # =========================================================
  # GRAMMAR A
  # estimate followed by horizon
  # $45,005 (1-year); $2,711 (31-year)
  # =========================================================
  
  estimate_before_hits <-
    
    stringr::str_match_all(
      
      text_chr,
      
      "\\$[^;]+?\\(([^\\)]+)\\)"
      
    )[[1]]
  
  all_horizon_patterns_chr <-
    
    unique(
      
      unlist(
        
        horizon_patterns_ls,
        
        use.names = FALSE
        
      )
      
    )
  
  if (
    nrow(
      estimate_before_hits
    ) > 0
  ) {
    
    keep_idx_lgl <-
      
      purrr::map_lgl(
        
        estimate_before_hits[, 2],
        
        function(label_chr) {
          
          any(
            
            stringr::str_detect(
              
              stringr::str_to_lower(
                label_chr
              ),
              
              stringr::regex(
                
                paste(
                  all_horizon_patterns_chr,
                  collapse = "|"
                ),
                
                ignore_case = TRUE
                
              )
              
            )
            
          )
          
        }
        
      )
    
    estimate_before_hits <-
      
      estimate_before_hits[
        keep_idx_lgl,
        ,
        drop = FALSE
      ]
    
  }
  
  if (
    nrow(
      estimate_before_hits
    ) > 1
  ) {
    
    out_ls <-
      
      purrr::map(
        
        seq_len(
          nrow(
            estimate_before_hits
          )
        ),
        
        function(i) {
          
          estimate_chr <-
            
            stringr::str_trim(
              
              estimate_before_hits[
                i,
                1
              ]
              
            )
          
          horizon_chr <-
            
            stringr::str_trim(
              
              estimate_before_hits[
                i,
                2
              ]
              
            )
          
          estimate_chr <-
            
            get_without_horizon_suffix(estimate_chr,
                                       horizon_chr = horizon_chr)
          
          tibble::tibble(
            
            Time_Horizon =
              horizon_chr,
            
            Temporal_Result_Text =
              get_clean_temporal_segment(estimate_chr)
            
          )
          
        }
        
      )
    
    return(
      
      dplyr::bind_rows(
        out_ls
      )
      
    )
    
  }
  
  # =========================================================
  # GRAMMAR B
  # horizon followed by estimate
  # 6mth: $1,272 ... 1yr: $2,788 ...
  # =========================================================
  
  all_patterns_chr <-
    
    unique(
      
      unlist(
        
        horizon_patterns_ls,
        
        use.names = FALSE
        
      )
      
    )
  
  horizon_regex_chr <-
    
    paste(
      
      stringr::str_replace_all(
        all_patterns_chr,
        "([\\-])",
        "\\\\\\1"
      ),
      
      collapse = "|"
      
    )
  
  matches_mat <-
    
    stringr::str_locate_all(
      
      stringr::str_to_lower(
        text_chr
      ),
      
      stringr::regex(
        horizon_regex_chr,
        ignore_case = TRUE
      )
      
    )[[1]]
  
  if (
    nrow(
      matches_mat
    ) <= 1
  ) {
    
    return(
      
      tibble::tibble(
        
        Time_Horizon =
          NA_character_,
        
        Temporal_Result_Text =
          get_clean_temporal_segment(text_chr)
        
      )
      
    )
    
  }
  
  out_ls <- vector(
    "list",
    nrow(matches_mat)
  )
  
  for (
    i in seq_len(
      nrow(matches_mat)
    )
  ) {
    
    start_pos <-
      
      matches_mat[
        i,
        "start"
      ]
    
    end_pos <-
      
      if (
        i <
        nrow(matches_mat)
      ) {
        
        matches_mat[
          i + 1,
          "start"
        ] - 1
        
      } else {
        
        nchar(
          text_chr
        )
        
      }
    
    segment_chr <-
      
      substr(
        
        text_chr,
        
        start_pos,
        
        end_pos
        
      )
    
    horizon_chr <-
      
      stringr::str_extract(
        
        segment_chr,
        
        stringr::regex(
          horizon_regex_chr,
          ignore_case = TRUE
        )
        
      )
    
    segment_chr <-
      
      get_without_horizon_prefix(
        segment_chr,
        horizon_chr
      )
    
    out_ls[[i]] <-
      
      tibble::tibble(
        
        Time_Horizon =
          horizon_chr,
        
        Temporal_Result_Text =
          
          get_clean_temporal_segment(
            segment_chr
          )
        
      )
    
  }
  
  dplyr::bind_rows(
    out_ls
  )
  
}
get_uncertainty_bounds_from_text <- function(text_chr) {
  empty_res <- tibble::tibble(
    CI_Lower = NA_real_,
    CI_Upper = NA_real_,
    CI_Lower_Status = NA_character_,
    CI_Upper_Status = NA_character_
  )
  
  if (is.null(text_chr) || length(text_chr) == 0L || is.na(text_chr[1L])) {
    return(empty_res)
  }
  
  txt_1 <- stringr::str_squish(as.character(text_chr[1L]))
  if (txt_1 == "") {
    return(empty_res)
  }
  
  minus_class_chr <- "[-–—−]"
  
  parse_single_num_dbl <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_real_)
    
    m_chr <- stringr::str_extract(
      x_chr,
      paste0(
        "(?i)", minus_class_chr, "?\\s*(?:A?\\$)?\\s*\\d[\\d,]*(?:\\.\\d+)?",
        "\\s*(?:billion|million|b|m|k)?"
      )
    )
    if (is.na(m_chr)) return(NA_real_)
    
    mult_dbl <- dplyr::case_when(
      stringr::str_detect(stringr::str_to_lower(m_chr), "billion|\\bb\\b") ~ 1e9,
      stringr::str_detect(stringr::str_to_lower(m_chr), "million|\\bm\\b") ~ 1e6,
      stringr::str_detect(stringr::str_to_lower(m_chr), "\\bk\\b") ~ 1e3,
      TRUE ~ 1
    )
    
    clean_num_chr <- stringr::str_replace_all(
      m_chr,
      paste0("(?i)", minus_class_chr, "|A?\\$|,|\\s|billion|million|b|m|k"),
      ""
    )
    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))
    if (is.na(val_dbl)) return(NA_real_)
    
    sign_dbl <- if (stringr::str_detect(m_chr, paste0("^\\s*", minus_class_chr))) -1 else 1
    sign_dbl * val_dbl * mult_dbl
  }
  
  parse_endpoint <- function(end_chr) {
    if (is.na(end_chr) || stringr::str_squish(end_chr) == "") {
      return(list(val = NA_real_, status = NA_character_))
    }
    low_chr <- stringr::str_to_lower(stringr::str_squish(end_chr))
    
    if (stringr::str_detect(low_chr, "^(nr|not reported|wtp|probability|ce plane)\\b")) {
      return(list(val = NA_real_, status = NA_character_))
    }
    if (stringr::str_detect(low_chr, "\\bdominant\\b|cost[- ]saving")) {
      return(list(val = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(low_chr, "\\bdominated\\b")) {
      return(list(val = NA_real_, status = "Dominated"))
    }
    if (stringr::str_detect(low_chr, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      return(list(val = NA_real_, status = "Similar"))
    }
    
    num_val_dbl <- parse_single_num_dbl(end_chr)
    if (!is.na(num_val_dbl)) {
      return(list(val = num_val_dbl, status = "Numeric"))
    }
    
    list(val = NA_real_, status = NA_character_)
  }
  
  # Collect candidate interval strings from parentheses and explicit CI/UI clauses
  paren_mat <- stringr::str_match_all(txt_1, "\\(([^()]*)\\)")[[1L]]
  paren_matches_chr <- if (nrow(paren_mat) > 0L) paren_mat[, 2L] else character()
  
  interval_pool_chr <- character()
  if (length(paren_matches_chr) > 0L) {
    has_range_lgl <- stringr::str_detect(
      stringr::str_to_lower(paren_matches_chr),
      "\\s+to\\s+|[–—]|\\s+-\\s+"
    )
    interval_pool_chr <- c(interval_pool_chr, paren_matches_chr[has_range_lgl])
  }
  
  ci_clause_chr <- stringr::str_extract(
    txt_1,
    "(?i)(?:90%|95%|99%)?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*[^;\\r\\n]+"
  )
  if (!is.na(ci_clause_chr)) {
    interval_pool_chr <- c(interval_pool_chr, ci_clause_chr)
  }
  
  if (length(interval_pool_chr) == 0L) {
    return(empty_res)
  }
  
  # Prefer a candidate that contains an actual range separator ("to", "–", "—", or " - ")
  sep_pattern_chr <- "(?i)\\s+to\\s+|[–—]|\\s+-\\s+"
  range_cand_chr <- interval_pool_chr[stringr::str_detect(interval_pool_chr, sep_pattern_chr)][1L]
  if (is.na(range_cand_chr)) {
    return(empty_res)
  }
  
  # Strip leading "95% CI:" / "95% UI:" label before splitting bounds
  cleaned_range_chr <- stringr::str_replace(
    range_cand_chr,
    "(?i)^\\s*(?:90%|95%|99%)?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*",
    ""
  )
  
  # Split only on the separator between lower and upper bounds, preserving leading minus signs
  parts_chr <- stringr::str_split(cleaned_range_chr, sep_pattern_chr, n = 2L)[[1L]]
  if (length(parts_chr) < 2L) {
    return(empty_res)
  }
  
  lo_ls <- parse_endpoint(parts_chr[1L])
  hi_ls <- parse_endpoint(parts_chr[2L])
  
  tibble::tibble(
    CI_Lower = lo_ls$val,
    CI_Upper = hi_ls$val,
    CI_Lower_Status = lo_ls$status,
    CI_Upper_Status = hi_ls$status
  )
}
get_varying_features <- function(df_sub, feature_cols_chr) {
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
    
    counts_mat <- vapply(levels_chr, function(lvl_1L) {
      idx <- which(f_vec == lvl_1L)
      c(
        yes_n = sum(y_vec[idx] == "Yes"),
        no_n  = sum(y_vec[idx] == "No"),
        tot_n = length(idx)
      )
    }, integer(3L))
    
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
get_vec_or_na <- function(data_tb, col_name_1L_chr, type_1L_chr = c("character", "numeric")) {
  type_1L_chr <- match.arg(type_1L_chr)
  if (col_name_1L_chr %in% names(data_tb)) {
    val <- data_tb[[col_name_1L_chr]]
    if (type_1L_chr == "character") return(as.character(val))
    if (type_1L_chr == "numeric")   return(suppressWarnings(as.numeric(val)))
  }
  if (type_1L_chr == "character") rep(NA_character_, nrow(data_tb)) else rep(NA_real_, nrow(data_tb))
}
get_vec_typed <- function(data_tb, col_name_1L_chr, type_1L_chr = c("character", "numeric", "integer", "logical")) {
  type_1L_chr <- match.arg(type_1L_chr)
  if (col_name_1L_chr %in% names(data_tb)) {
    val <- data_tb[[col_name_1L_chr]]
    return(switch(
      type_1L_chr,
      character = as.character(val),
      numeric   = suppressWarnings(as.numeric(val)),
      integer   = suppressWarnings(as.integer(val)),
      logical   = as.logical(val)
    ))
  }
  switch(
    type_1L_chr,
    character = rep(NA_character_, nrow(data_tb)),
    numeric   = rep(NA_real_, nrow(data_tb)),
    integer   = rep(NA_integer_, nrow(data_tb)),
    logical   = rep(FALSE, nrow(data_tb))
  )
}
make_active_menu_codebook_tb <- function(menu_tb, source_hq_desc_tb, col_map_ls, codebook_1L_chr, sheet_1L_chr = "Notes & Codes") {
  full_codebook_tb <- transform_to_parse_codebook(codebook_1L_chr, sheet_1L_chr)
  
  supplemental_defs_tb <- tibble::tribble(
    ~Domain,             ~Code,                    ~Label,
    "Disorder",          "ADJUSTMENT",             "Adjustment disorder",
    "Disorder",          "AFFECTIVE",              "Affective disorders (mood, depressive, or bipolar spectrum disorders)",
    "Disorder",          "AGORAPHOBIA",            "Agoraphobia",
    "Disorder",          "INTERNALISING PROBLEMS", "Internalising problems (e.g., anxiety, depression, somatic or withdrawn symptoms in children and young people)",
    "Disorder",          "SEPARATION ANXIETY",     "Separation anxiety disorder",
    "Disorder",          "SOCIAL PHOBIA",          "Social phobia (social anxiety disorder)",
    "Severity",          "FE",                     "First episode or recent-onset (see FIRST EP)",
    "Severity",          "SUBCLINICAL",            "Subclinical / subthreshold symptoms without a formal clinical diagnosis (see SUBTHRESHOLD)",
    "Severity",          "UNDIAGNOSED",            "Undiagnosed population (elevated symptoms or risk without a formal clinical diagnosis)",
    "Intervention Type", "Brief",                  "Brief psychological therapy / brief structured intervention",
    "Intervention Type", "CAT",                    "Cognitive analytic therapy",
    "Intervention Type", "MBCT",                   "Mindfulness-based cognitive therapy",
    "Intervention Type", "MCBT",                   "Mindfulness-based cognitive therapy (MBCT)",
    "Intervention Type", "Mixed",                  "Mixed / multi-component psychological or psychosocial intervention",
    "Intervention Type", "PM",                     "Problem Management Plus (WHO brief psychological intervention)",
    "Intervention Type", "PP",                     "Positive psychology / psychodynamic psychotherapy",
    "Intervention Type", "TF-CBT",                 "Trauma-focused cognitive behavioural therapy"
  ) %>%
    dplyr::mutate(Code_Norm = stringr::str_to_upper(stringr::str_replace_all(.data[["Code"]], "[-_]+", " ")))
  
  known_norm_codes_chr <- unique(c(full_codebook_tb[["Code_Norm"]], supplemental_defs_tb[["Code_Norm"]]))
  raw_intv_type_vec    <- c(
    if (!is.na(col_map_ls[["intv_type"]])) source_hq_desc_tb[[col_map_ls[["intv_type"]]]] else character(),
    menu_tb[["Intervention_Type"]]
  )
  intv_type_codes_chr <- sort(unique(c("Mixed", get_base_menu_codes_chr(raw_intv_type_vec, known_norm_codes_chr))))
  
  active_base_tb <- tibble::tibble(
    Domain = c(
      rep("Intervention Type", length(intv_type_codes_chr)),
      rep("Disorder",          length(get_base_menu_codes_chr(menu_tb[["Disorder"]],   known_norm_codes_chr))),
      rep("Severity",          length(get_base_menu_codes_chr(menu_tb[["Severity"]],   known_norm_codes_chr))),
      rep("Population",        length(get_base_menu_codes_chr(menu_tb[["Population"]], known_norm_codes_chr)))
    ),
    Code = c(
      intv_type_codes_chr,
      get_base_menu_codes_chr(menu_tb[["Disorder"]],   known_norm_codes_chr),
      get_base_menu_codes_chr(menu_tb[["Severity"]],   known_norm_codes_chr),
      get_base_menu_codes_chr(menu_tb[["Population"]], known_norm_codes_chr)
    )
  ) %>%
    dplyr::mutate(Code_Norm = stringr::str_to_upper(stringr::str_replace_all(.data[["Code"]], "[-_]+", " ")))
  
  excel_any_domain_tb <- full_codebook_tb %>%
    dplyr::distinct(.data[["Code_Norm"]], .keep_all = TRUE) %>%
    dplyr::select("Code_Norm", Excel_Code_Any = "Code", Excel_Label_Any = "Label")
  
  active_base_tb %>%
    dplyr::left_join(
      dplyr::select(full_codebook_tb, "Domain", "Code_Norm", Excel_Code = "Code", Excel_Label = "Label"),
      by = c("Domain", "Code_Norm")
    ) %>%
    dplyr::left_join(excel_any_domain_tb, by = "Code_Norm") %>%
    dplyr::left_join(
      dplyr::select(supplemental_defs_tb, "Domain", "Code_Norm", Supp_Label = "Label"),
      by = c("Domain", "Code_Norm")
    ) %>%
    dplyr::transmute(
      Domain = .data[["Domain"]],
      Code   = dplyr::coalesce(.data[["Excel_Code"]], .data[["Excel_Code_Any"]], .data[["Code"]]),
      Label  = dplyr::coalesce(
        .data[["Excel_Label"]],
        .data[["Excel_Label_Any"]],
        .data[["Supp_Label"]],
        "— (Definition not found in codebook)"
      )
    ) %>%
    dplyr::distinct(.data[["Domain"]], .data[["Code"]], .keep_all = TRUE)
}
make_all_pf_summaries_ls <- function(classified_tb) {
  exp_tb <- if (exists("make_export_catalogue_tb", mode = "function")) {
    make_export_catalogue_tb(classified_tb)
  } else {
    classified_tb
  }
  
  list(
    by_pf_cat = make_pf_summary_level_tb(exp_tb, c("PF_Category")),
    by_pf_subcat = make_pf_summary_level_tb(exp_tb, c("PF_Category", "Sub_Category")),
    by_pf_subcat_intervention = make_pf_summary_level_tb(exp_tb, c("PF_Category", "Sub_Category", "Intervention"))
  )
}
make_alpha_footnote_labels_chr <- function(n_int) {
  if (n_int <= 0L) return(character(0L))
  vapply(seq_len(n_int), function(idx) {
    k <- idx
    chars <- character(0L)
    while (k > 0L) {
      rem <- (k - 1L) %% 26L
      chars <- c(letters[rem + 1L], chars)
      k <- (k - 1L) %/% 26L
    }
    paste0(chars, collapse = "")
  }, character(1L))
}

make_ce_classification_summary_tb <- function(classified_tb) {
  classified_tb %>%
    dplyr::count(
      .data$CE_Classification,
      .data$CE_Needs_Escalation_lgl,
      name = "n_rows"
    ) %>%
    dplyr::mutate(
      pct_dbl = round(100 * .data$n_rows / sum(.data$n_rows), 1)
    ) %>%
    dplyr::arrange(dplyr::desc(.data$n_rows))
}
make_ce_ready_input_tb <- function(data_tb) {
  country_chr <- stringr::str_to_lower(stringr::str_trim(
    dplyr::coalesce(get_vec_typed(data_tb, "Country", "character"), "")
  ))
  curr_chr <- stringr::str_to_upper(stringr::str_trim(
    dplyr::coalesce(get_vec_typed(data_tb, "Source_Currency", "character"), "")
  ))
  
  # International = any study whose Country is present and not Australia
  is_intl_lgl <- dplyr::case_when(
    nzchar(country_chr) ~ !stringr::str_detect(country_chr, "\\baustralia\\b"),
    nzchar(curr_chr)    ~ curr_chr != "AUD",
    TRUE                ~ FALSE
  )
  
  data_tb %>%
    dplyr::mutate(
      Is_International = dplyr::coalesce(get_vec_typed(., "Is_International", "logical"), is_intl_lgl),
      CE_Probability = get_vec_typed(., "CE_Probability", "numeric"),
      Study_WTP_AUD = get_vec_typed(., "Study_WTP_AUD", "numeric"),
      Converted_WTP_AUD = get_vec_typed(., "Converted_WTP_AUD", "numeric"),
      SW_Quadrant = get_vec_typed(., "SW_Quadrant", "logical"),
      Cost_P_Value = get_vec_typed(., "Cost_P_Value", "numeric"),
      Outcome_P_Value = get_vec_typed(., "Outcome_P_Value", "numeric")
    )
}

make_ce_source_comparison_tb <- function(
    master_tb,
    extended_ce_tb,
    rel_tol_dbl = 0.01
) {
  master_prep_tb <- master_tb %>%
    dplyr::mutate(
      .row_id_int = dplyr::row_number(),
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      Master_Comp_Key = dplyr::if_else(
        !is.na(.data$Final_Intervention) & !is.na(.data$Final_Comparator) &
          stringr::str_squish(.data$Final_Intervention) != "" &
          stringr::str_squish(.data$Final_Comparator) != "",
        paste(
          stringr::str_squish(stringr::str_to_lower(.data$Final_Intervention)),
          "vs",
          stringr::str_squish(stringr::str_to_lower(.data$Final_Comparator))
        ),
        NA_character_
      )
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(
      Master_Slice_Seq_Int = dplyr::row_number(),
      Master_Slice_N_Int = dplyr::n()
    ) %>%
    dplyr::ungroup()
  
  ext_prep_tb <- extended_ce_tb %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Ext_Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Ext_Time_Horizon, "__NA__")
    )
  
  label_matched_pairs_tb <- dplyr::inner_join(
    master_prep_tb %>% dplyr::filter(!is.na(.data$Master_Comp_Key)),
    ext_prep_tb %>% dplyr::filter(!is.na(.data$Ext_Comp_Key)),
    by = c("Paper_id", ".persp_key", ".horiz_key", "Master_Comp_Key" = "Ext_Comp_Key"),
    relationship = "many-to-many"
  ) %>%
    dplyr::group_by(.data$.row_id_int) %>%
    dplyr::slice(1L) %>%
    dplyr::ungroup()
  
  used_master_ids_int <- label_matched_pairs_tb$.row_id_int
  used_ext_keys_df <- label_matched_pairs_tb %>%
    dplyr::select("Paper_id", ".persp_key", ".horiz_key", "Ext_Slice_Seq_Int") %>%
    dplyr::distinct()
  
  rem_master_tb <- master_prep_tb %>%
    dplyr::filter(!.data$.row_id_int %in% used_master_ids_int) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(Fallback_Seq_Int = dplyr::row_number()) %>%
    dplyr::ungroup()
  
  rem_ext_tb <- ext_prep_tb %>%
    dplyr::anti_join(
      used_ext_keys_df,
      by = c("Paper_id", ".persp_key", ".horiz_key", "Ext_Slice_Seq_Int")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(Fallback_Seq_Int = dplyr::row_number()) %>%
    dplyr::ungroup()
  
  dplyr::bind_rows(
    label_matched_pairs_tb,
    dplyr::full_join(
      rem_master_tb,
      rem_ext_tb,
      by = c("Paper_id", ".persp_key", ".horiz_key", "Fallback_Seq_Int")
    ) %>%
      dplyr::select(-"Fallback_Seq_Int")
  ) %>%
    dplyr::mutate(
      Perspective = dplyr::coalesce(.data$Perspective, .data$Ext_Perspective),
      Time_Horizon = dplyr::coalesce(.data$Time_Horizon, .data$Ext_Time_Horizon),
      has_sum_lgl = !is.na(.data$Cost_Effectiveness_Value) |
        (!is.na(.data$Cost_Effectiveness_Status) & .data$Cost_Effectiveness_Status != ""),
      has_ext_lgl = !is.na(.data$Ext_CE_Value) |
        (!is.na(.data$Ext_CE_Status) & .data$Ext_CE_Status != "Other"),
      rel_diff_dbl = dplyr::if_else(
        !is.na(.data$Cost_Effectiveness_Value) & !is.na(.data$Ext_CE_Value) &
          pmax(abs(.data$Cost_Effectiveness_Value), abs(.data$Ext_CE_Value), na.rm = TRUE) > 0,
        abs(.data$Cost_Effectiveness_Value - .data$Ext_CE_Value) /
          pmax(abs(.data$Cost_Effectiveness_Value), abs(.data$Ext_CE_Value), na.rm = TRUE),
        NA_real_
      ),
      Source_Comparison_Status = dplyr::case_when(
        !is.na(.data$Master_Slice_N_Int) & !is.na(.data$Ext_Slice_N_Int) &
          .data$Master_Slice_N_Int != .data$Ext_Slice_N_Int ~ "Comparison_Count_Mismatch",
        .data$has_sum_lgl & !.data$has_ext_lgl ~ "Summary_Only",
        !.data$has_sum_lgl & .data$has_ext_lgl ~ "Extended_Only",
        !.data$has_sum_lgl & !.data$has_ext_lgl ~ "Neither_Parsed",
        (!is.na(.data$Cost_Effectiveness_Value) != !is.na(.data$Ext_CE_Value)) |
          (!is.na(.data$Cost_Effectiveness_Value) & !is.na(.data$Ext_CE_Value) &
             (is.na(.data$rel_diff_dbl) | .data$rel_diff_dbl > rel_tol_dbl)) ~ "Numeric_Conflict",
        dplyr::coalesce(.data$Cost_Effectiveness_Status, "") !=
          dplyr::coalesce(.data$Ext_CE_Status, "") ~ "Status_Conflict",
        TRUE ~ "Aligned"
      )
    ) %>%
    dplyr::select(
      -".row_id_int",
      -".persp_key",
      -".horiz_key",
      -"Master_Comp_Key",
      -"Master_Slice_Seq_Int",
      -"Ext_Slice_Seq_Int",
      -"has_sum_lgl",
      -"has_ext_lgl",
      -"rel_diff_dbl"
    ) %>%
    dplyr::arrange(
      dplyr::desc(
        .data$Source_Comparison_Status %in%
          c("Numeric_Conflict", "Status_Conflict", "Comparison_Count_Mismatch")
      ),
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon
    )
}
make_ce_summary_tb <- function(classified_tb) {
  classified_tb %>%
    dplyr::count(.data$CE_Classification, .data$CE_Needs_Escalation_lgl, name = "n_rows") %>%
    dplyr::mutate(pct_dbl = round(100 * .data$n_rows / sum(.data$n_rows), 1)) %>%
    dplyr::arrange(dplyr::desc(.data$n_rows))
}
make_clean_class_meta_tb <- function(class_meta_tb) {
  stopifnot(is.data.frame(class_meta_tb))
  
  id_raw <- if ("Paper_id" %in% names(class_meta_tb)) {
    class_meta_tb[["Paper_id"]]
  } else if ("paper_id" %in% names(class_meta_tb)) {
    class_meta_tb[["paper_id"]]
  } else {
    stop("`class_meta_tb` must contain `Paper_id` or `paper_id`.", call. = FALSE)
  }
  
  class_meta_tb %>%
    dplyr::mutate(
      Paper_id = stringr::str_trim(as.character(id_raw)),
      .inter_clean = make_clean_inter_txt(get_vec_typed(., "Intervention description", "character"))
    ) %>%
    dplyr::rename(
      dplyr::any_of(c(
        Class_PF_Category        = "PF category",
        Class_Author_Year        = "Lead author, Year",
        Class_N_Interventions    = "No. of interventions being tested in the single paper (excludes comparators)",
        Class_Country            = "Country",
        Class_Intervention_Desc  = "Intervention description",
        Class_SPT_Code           = "SPT code",
        Class_Format_A           = "Format A - delivery modality",
        Class_Format_B           = "Format B - delivery arrangement",
        Class_Deliverer          = "Intervention deliverer",
        Class_Comparator         = "Comparator",
        Class_Pop_Age_Code       = "Population age code",
        Class_Pop_Other_Code     = "Population other code",
        Class_Severity_Code      = "Severity code",
        Class_Disorder_Code      = "Disorder code",
        Class_Cost_Effective_Raw = "Cost-effective",
        Class_Quality_Raw        = "Quality",
        Class_Flag               = "Flag",
        Class_Population         = "Population"
      ))
    ) %>%
    dplyr::select(-dplyr::any_of("paper_id")) %>%
    dplyr::distinct()
}
make_clean_inter_txt <- function(x_chr) {
  x_chr %>%
    dplyr::coalesce("") %>%
    as.character() %>%
    stringr::str_replace_all("[\\r\\n\\t]+", " ") %>%
    stringr::str_replace_all("^\\s*\\d+\\s*[\\.)]\\s*", "") %>%
    stringr::str_to_lower() %>%
    stringr::str_squish()
}
make_cohort_ce_results_ls <- function(cohort_1L_chr,
                                      ingested_ls,
                                      export_html_1L_lgl = (cohort_1L_chr == "Australia")) {
  paths_ls <- ingested_ls[["paths_ls"]]
  
  if (cohort_1L_chr == "Australia") {
    cfg_ls <- make_vc_pipeline_config_ls(
      batch_id_1L_chr           = "37_aus_baseline",
      input_dir_1L_chr          = paths_ls[["input_dir_1L"]],
      output_dir_1L_chr         = paths_ls[["aus_out_dir_1L"]],
      file_names_chr            = c(summary = "DE QA_AUS Studies_Matt_171126 (1).xlsx", extended = "DE_extended_TEMP_realigned.rds"),
      sheet_names_chr           = c(summary = "DE_AUS", extended = NA_character_),
      macro_cache_path_1L_chr   = paths_ls[["macro_cache_1L"]],
      qa_overrides_tb           = ingested_ls[["qa_overrides_37_tb"]],
      exclude_interventions_chr = "Neuromodulation"
    )
    raw_ls   <- get_raw_ce_inputs_ls(cfg_ls)
    he_cfg   <- make_he_pipeline_config_ls(
      extraction_scope_chr    = "full",
      macro_cache_path_chr    = cfg_ls[["macro_cache_path_1L_chr"]],
      stage1_ontology_ls      = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
      ce_source_overrides_tb  = NULL,
      qa_overrides_tb         = cfg_ls[["qa_overrides_tb"]],
      study_meta_overrides_tb = NULL
    )
    qa_html_1L  <- file.path(cfg_ls[["output_dir_1L_chr"]], "qa_visual_compare.html")
    class_tb    <- ingested_ls[["aus_classifications_tb"]]
  } else {
    cfg_ls <- make_vc_pipeline_config_ls(
      batch_id_1L_chr           = "intl_471_2024aud",
      input_dir_1L_chr          = paths_ls[["input_dir_1L"]],
      output_dir_1L_chr         = paths_ls[["intl_out_dir_1L"]],
      file_names_chr            = c(summary = "intl_summary_in_memory", extended = "intl_extended_in_memory"),
      sheet_names_chr           = c(summary = NA_character_, extended = NA_character_),
      macro_cache_path_1L_chr   = paths_ls[["macro_cache_1L"]],
      qa_overrides_tb           = NULL,
      exclude_interventions_chr = character(0),
      exclude_qa_pattern_1L_chr = "IMPLAUSIBLE"
    )
    cfg_ls[["allow_ce_only_lgl"]] <- TRUE
    raw_ls <- update_intl_raw_ls(ingested_ls[["intl_summary_tb"]], ingested_ls[["intl_extended_tb"]])
    he_cfg <- make_he_pipeline_config_ls(
      extraction_scope_chr      = "ce_only",
      adjust_unconverted_ce_lgl = FALSE,
      macro_cache_path_chr      = cfg_ls[["macro_cache_path_1L_chr"]],
      stage1_ontology_ls        = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
      passthrough_meta_cols_ls  = list(
        summary  = c(
          "Quality", "Cost_Components",
          "CE_Code_Raw", "CE_Effective_Raw", "EAG_PF_Fallback_Chr",
          "Raw_Extended_Results_Text", ".summary_row_id"
        ),
        extended = character(0)
      )
    )
    qa_html_1L <- NULL
    class_tb   <- ingested_ls[["int_classifications_tb"]]
  }
  
  pipe_ls <- make_he_pipeline_results_ls(
    raw_data_ls          = raw_ls,
    assemble_master_fn   = make_stage1_master_ls,
    config_ls            = he_cfg,
    stop_after_stage_chr = "stage5_export",
    html_out_path_chr    = qa_html_1L,
    open_browser_lgl     = FALSE
  )
  
  joined_tb <- pipe_ls %>%
    make_joined_catalogue_tb() %>%
    add_study_classifications(class_meta_tb = class_tb)
  
  if (cohort_1L_chr == "International" && "EAG_PF_Fallback_Chr" %in% names(joined_tb)) {
    joined_tb <- joined_tb %>%
      dplyr::mutate(
        Class_PF_Category = dplyr::if_else(
          is.na(.data[["Class_PF_Category"]]) &
            !is.na(.data[["EAG_PF_Fallback_Chr"]]) &
            !.data[["EAG_PF_Fallback_Chr"]] %in% c("", "Unsure", "Uncategorised"),
          .data[["EAG_PF_Fallback_Chr"]],
          .data[["Class_PF_Category"]]
        )
      )
  }
  
  clean_tb <- joined_tb %>%
    update_to_clean_filtered_catalogue_tb(pipe_res_ls = pipe_ls, config_ls = cfg_ls) %>%
    make_ce_ready_input_tb()
  
  if (cohort_1L_chr == "International") {
    clean_tb <- dplyr::mutate(clean_tb, Is_International = TRUE)
  }
  
  classified_tb <- add_ce_classifications(
    data_tb           = clean_tb,
    t_low_aud_1L_dbl  = cfg_ls[["t_low_aud_1L_dbl"]],
    t_high_aud_1L_dbl = cfg_ls[["t_high_aud_1L_dbl"]],
    wtp_aud_1L_dbl    = cfg_ls[["wtp_aud_1L_dbl"]],
    prob_cut_1L_dbl   = cfg_ls[["prob_cut_1L_dbl"]]
  )
  
  if (cohort_1L_chr == "International") {
    classified_tb <- classified_tb %>%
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
  }
  
  summary_tb <- make_ce_summary_tb(classified_tb)
  html_1L    <- if (export_html_1L_lgl) {
    write_vc_pipeline_outputs(classified_tb = classified_tb, summary_tb = summary_tb, config_ls = cfg_ls)
  } else {
    NA_character_
  }
  
  qa_audit_ls <- if (cohort_1L_chr == "International") {
    make_intl_qa_audit_ls(ingested_ls[["intl_summary_tb"]], pipe_ls, clean_tb, classified_tb)
  } else {
    NULL
  }
  
  list(
    cfg_ls        = cfg_ls,
    pipe_ls       = pipe_ls,
    clean_tb      = clean_tb,
    classified_tb = classified_tb,
    summary_tb    = summary_tb,
    html_path_1L  = html_1L,
    qa_audit_ls   = qa_audit_ls
  )
}

make_eag_menu_bundle_ls <- function(ingested_ls, pooled_analysis_ls, exclude_med_neuro_1L_lgl = TRUE) {
  paths_ls           <- ingested_ls[["paths_ls"]]
  source_hq_tb       <- pooled_analysis_ls[["high_quality"]][["pooled_coded_tb"]]
  source_hq_clean_tb <- transform_to_clean_menu_tb(source_hq_tb)
  source_hq_desc_tb  <- add_intervention_descriptions_tb(
    source_hq_clean_tb,
    aus_ic_tb  = ingested_ls[["aus_classifications_tb"]],
    intl_ic_tb = ingested_ls[["int_classifications_tb"]]
  )
  
  col_map_ls <- list(
    pf_cat       = get_first_col_chr(source_hq_desc_tb, c("Class_PF_Category", "PF_Category")),
    intv_type    = get_first_col_chr(source_hq_desc_tb, c("Class_SPT_Code", "Sub_Category")),
    intervention = get_first_col_chr(source_hq_desc_tb, c("Intervention_Description_Code", "Final_Intervention")),
    intv_desc    = "Intervention_Description_Clean",
    disorder     = get_first_col_chr(source_hq_desc_tb, c("Class_Disorder_Code", "Disorder", "Diagnosis")),
    severity     = get_first_col_chr(source_hq_desc_tb, c("Class_Severity_Code", "Severity")),
    population   = get_first_col_chr(source_hq_desc_tb, c("Class_Pop_Age_Code", "Population age code", "Class_Population", "Population")),
    nominated    = get_first_col_chr(source_hq_desc_tb, c("Nominated", "EAG_Nominated", "Nominated_Status"))
  )
  
  eag_menu_tb <- make_intervention_menu_tb(source_hq_desc_tb, col_map_ls, expand_pf_tokens_1L_lgl = TRUE) %>%
    transform_to_harmonized_ce_menu_tb() %>%
    add_effectiveness_to_menu_tb(ingested_ls[["effectiveness_tb"]]) %>%
    add_nominations_to_menu_tb(ingested_ls[["nominations_tb"]], exclude_med_neuro_1L_lgl = exclude_med_neuro_1L_lgl)
  
  # Build codebook AFTER nominations so nomination-only codes are captured
  active_codebook_tb <- make_active_menu_codebook_tb(
    menu_tb           = eag_menu_tb,
    source_hq_desc_tb = source_hq_desc_tb,
    col_map_ls        = col_map_ls,
    codebook_1L_chr   = paths_ls[["codebook_1L"]]
  )
  
  out_dir_1L  <- paths_ls[["pooled_out_dir_1L"]]
  ref_docx_1L <- file.path(out_dir_1L, "eag_landscape_ref.docx")
  make_landscape_ref_docx(ref_docx_1L)
  
  summary_counts_ls <- list(
    unique_aus_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_aus_total"),  sum(eag_menu_tb[["Aus_Total"]])),
    unique_intl_n = dplyr::coalesce(attr(eag_menu_tb, "unique_intl_total"), sum(eag_menu_tb[["Intl_Total"]])),
    unique_eff_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_eff_total"),  sum(eag_menu_tb[["Eff_Total"]])),
    unique_nom_n  = dplyr::coalesce(attr(eag_menu_tb, "unique_nom_total"),  0L)
  )
  
  list(
    menu_tb           = eag_menu_tb,
    codebook_tb       = active_codebook_tb,
    col_map_ls        = col_map_ls,
    summary_counts_ls = summary_counts_ls,
    report_date_1L    = format(Sys.Date(), "%d %B %Y"),
    ref_docx_1L       = ref_docx_1L
  )
}
make_eag_pipeline_paths_ls <- function(path_to_input_1L_chr,
                                       path_to_output_1L_chr,
                                       functions_path_1L_chr = "R/functions.R",
                                       rmd_template_1L_chr   = "inst/rmd/eag_intervention_menu.Rmd") {
  rds_dir_1L <- file.path(path_to_output_1L_chr, "RDS_Bundles")
  list(
    input_dir_1L          = path_to_input_1L_chr,
    output_dir_1L         = path_to_output_1L_chr,
    rds_dir_1L            = rds_dir_1L,
    functions_path_1L     = functions_path_1L_chr,
    rmd_template_1L       = rmd_template_1L_chr,
    macro_cache_1L        = file.path(path_to_input_1L_chr, "Processing", "macro_index_2024_snapshot.rds"),
    ce_workbook_1L        = file.path(path_to_input_1L_chr, "Cost_Effectiveness", "CostEffectiveness_FINAL.xlsx"),
    intl_summary_1L       = file.path(path_to_input_1L_chr, "Cost_Effectiveness", "ALL_DE_QA_Intl.xlsx"),
    intl_ext_dir_1L       = file.path(path_to_input_1L_chr, "Cost_Effectiveness", "Original data extraction"),
    effectiveness_1L      = file.path(path_to_input_1L_chr, "Effectiveness", "Effectiveness_Evidence_FINAL.xlsx"),
    nominations_1L        = file.path(path_to_input_1L_chr, "Nominations", "Survey_2_FINAL_CL.xlsx"),
    codebook_1L           = file.path(path_to_input_1L_chr, "Note_and_Codes_FINAL.xlsx"),
    qa_overrides_37_1L    = file.path(path_to_output_1L_chr, "Aus_37", "qa_overrides_37papers.csv"),
    aus_out_dir_1L        = file.path(path_to_output_1L_chr, "Aus_37"),
    intl_out_dir_1L       = file.path(path_to_output_1L_chr, "Intl_471"),
    pooled_out_dir_1L     = file.path(path_to_output_1L_chr, "Pooled_Aus_Intl"),
    rds_01_ingest_1L      = file.path(rds_dir_1L, "01_ingested_inputs_ls.rds"),
    rds_02_cohorts_1L     = file.path(rds_dir_1L, "02_cohort_ce_ls.rds"),
    rds_03_pooled_1L      = file.path(rds_dir_1L, "03_pooled_ce_analysis_ls.rds"),
    rds_04_menu_1L        = file.path(rds_dir_1L, "04_eag_menu_bundle_ls.rds")
  )
}
make_export_catalogue_tb <- function(classified_tb) {
  rich_inter_chr <- dplyr::coalesce(
    dplyr::na_if(stringr::str_squish(get_vec_typed(classified_tb, "Class_Intervention_Desc", "character")), ""),
    get_vec_typed(classified_tb, "Final_Intervention", "character")
  )
  
  classified_tb %>%
    dplyr::mutate(
      Intervention_Rich = rich_inter_chr,
      Intervention      = rich_inter_chr
    )
}
make_effectiveness_dist_tb <- function(eff_tb,
                                       target_pf_cats_chr = character(),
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
      Population        = dplyr::if_else(stringr::str_to_lower(.data[["Population"]]) == "unspecified", "Unspecified", stringr::str_to_upper(.data[["Population"]])),
      .eff_raw          = stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(as.character(.data[["Effective"]]), "uncertain"))),
      .eff_bucket       = dplyr::case_when(
        stringr::str_detect(.data[[".eff_raw"]], "^yes\\b|^effective\\b|positive") ~ "Yes",
        stringr::str_detect(.data[[".eff_raw"]], "^no\\b|not effective|ineffective|negative") ~ "No",
        TRUE ~ "Uncertain"
      ),
      .desc_val         = if ("Intervention description" %in% names(eff_tb)) {
        stringr::str_replace_all(as.character(.data[["Intervention description"]]), "[\\r\\n\\t]+", " ") %>%
          stringr::str_squish()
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
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      ) %>%
      dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)
  } else {
    work_tb <- work_tb %>%
      dplyr::mutate(
        PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]], target_pf_cats_chr = target_pf_cats_chr)
      )
  }
  
  grp_vars_chr  <- c("PF_Category", "Intervention_Type", "Disorder", "Population", "Severity")
  pick_cols_chr <- c(".eff_bucket", unname(valid_feature_cols_chr))
  
  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Eff_Total          = dplyr::n(),
      Eff_Yes_N          = sum(.data[[".eff_bucket"]] == "Yes"),
      Eff_No_N           = sum(.data[[".eff_bucket"]] == "No"),
      Eff_Unc_N          = sum(.data[[".eff_bucket"]] == "Uncertain"),
      Eff_Yes_Str        = make_formatted_n_pct(.data[["Eff_Yes_N"]], .data[["Eff_Total"]]),
      Eff_No_Str         = make_formatted_n_pct(.data[["Eff_No_N"]],  .data[["Eff_Total"]]),
      Eff_Unc_Str        = make_formatted_n_pct(.data[["Eff_Unc_N"]], .data[["Eff_Total"]]),
      Effective_Overall  = dplyr::case_when(
        .data[["Eff_Yes_N"]] == .data[["Eff_Total"]] ~ "Yes",
        .data[["Eff_No_N"]]  == .data[["Eff_Total"]] ~ "No",
        .data[["Eff_Unc_N"]] == .data[["Eff_Total"]] ~ "Uncertain",
        TRUE                                         ~ "Varies by feature"
      ),
      Variation_Features = get_varying_features(
        dplyr::pick(dplyr::all_of(pick_cols_chr)),
        valid_feature_cols_chr
      ),
      Evidence_Sources   = make_summary_of_extra_col(.data[[".source_val"]]),
      Eff_Interventions  = make_summary_of_extra_col(.data[[".desc_val"]], sep_1L = " || "),
      .groups            = "drop"
    )
}
make_extraction_results_ls <- function(
    master_tb,
    extended_tb = NULL,
    summary_tb = NULL,
    extraction_scope_chr = c("full", "ce_only"),
    target_currency_chr = "AUD",
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
    overrides_tb = NULL,
    ontology_ls = make_he_extraction_ontology_ls(cost_priority_chr)
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)
  cost_priority_chr    <- match.arg(cost_priority_chr)
  tie_policy_chr       <- match.arg(tie_policy_chr)
  is_full              <- identical(extraction_scope_chr, "full")
  
  # Typed empty fallback guarantees downstream Stage 4 joins/filters never fail in ce_only mode
  empty_ext_tb <- tibble::tibble(
    Paper_id            = character(),
    Metric_Type         = character(),
    Ext_Source          = character(),
    Ext_Analysis_Type   = character(),
    Ext_Perspective     = character(),
    Ext_Time_Horizon    = character(),
    Ext_Intervention    = character(),
    Ext_Comparator      = character(),
    Ext_Outcome_Measure = character(),
    Cost_Subtype        = character(),
    CE_Subtype          = character(),
    Ext_Point_Estimate  = numeric(),
    Ext_Point_Status    = character(),
    Ext_CI_Lower        = numeric(),
    Ext_CI_Upper        = numeric(),
    Ext_CI_Lower_Status = character(),
    Ext_CI_Upper_Status = character(),
    Ext_Metric_Text     = character()
  )
  
  # 1. Master inline CE uncertainty extraction
  master_base_tb <- transform_master_uncertainty_bounds(master_tb)
  
  if (is_full && exists("transform_cost_outcome_uncertainty_bounds", mode = "function")) {
    master_base_tb <- transform_cost_outcome_uncertainty_bounds(master_base_tb)
  }
  
  # 2. Extract candidate blocks according to scope
  ext_cost_out_tb <- if (is_full && !is.null(extended_tb) && "Results" %in% names(extended_tb)) {
    get_cost_outcome_results_from_extended_tb(extended_tb, ontology_ls = ontology_ls)
  } else {
    empty_ext_tb
  }
  
  ext_ce_tb <- if (!is.null(extended_tb) || !is.null(summary_tb)) {
    get_ce_bounds_from_extended_tb(
      extended_tb = extended_tb,
      summary_tb  = summary_tb,
      ontology_ls = ontology_ls
    )
  } else {
    empty_ext_tb
  }
  
  ext_all_tb <- dplyr::bind_rows(ext_cost_out_tb, ext_ce_tb)
  
  # 3. Unified matching & guarded backfilling
  roles_chr <- if (is_full) c("outcome", "cost", "ce") else "ce"
  master_ci_tb <- transform_master_with_ext_cost_outcome_ci(
    master_tb                    = master_base_tb,
    ext_cost_outcome_tb          = ext_all_tb,
    backfill_point_estimates_lgl = backfill_point_estimates_lgl,
    cost_priority_chr            = cost_priority_chr,
    tie_policy_chr               = tie_policy_chr,
    target_currency_chr          = target_currency_chr,
    roles_chr                    = roles_chr,
    ontology_ls                  = ontology_ls
  )
  
  # 4. Apply Gate 2 QA overrides (automatically tags provenance as "QA_Override")
  if (!is.null(overrides_tb) && nrow(overrides_tb) > 0L) {
    master_ci_tb <- transform_with_he_qa_overrides(master_ci_tb, overrides_tb)
  }
  
  # 5. QA audit & unmatched audit
  qa_audit_tb <- make_he_qa_audit_tb(master_ci_tb, ontology_ls = ontology_ls)
  master_ci_tb$QA_Flags <- qa_audit_tb$QA_Flags
  
  non_empty_flags <- qa_audit_tb$QA_Flags[!is.na(qa_audit_tb$QA_Flags) & nzchar(qa_audit_tb$QA_Flags)]
  qa_summary_tb <- if (length(non_empty_flags) == 0L) {
    tibble::tibble(QA_Flags = character(), n = integer())
  } else {
    tibble::tibble(QA_Flags = unlist(stringr::str_split(non_empty_flags, ";\\s*"))) %>%
      dplyr::count(.data$QA_Flags, sort = TRUE)
  }
  
  unmatched_ext_tb <- if (is_full && nrow(ext_cost_out_tb) > 0L) {
    make_unmatched_ext_audit_tb(master_ci_tb, ext_cost_out_tb)
  } else {
    empty_ext_tb %>%
      dplyr::select(
        "Paper_id", "Metric_Type", "Ext_Perspective", "Ext_Time_Horizon",
        "Ext_Intervention", "Ext_Comparator", "Ext_Outcome_Measure",
        "Ext_Point_Estimate", "Ext_CI_Lower", "Ext_CI_Upper", "Ext_Metric_Text"
      )
  }
  
  # 6. Scope-aware KPIs (out-of-scope metrics marked NA rather than alarming 0%)
  kpi_tb <- tibble::tibble(
    Extraction_Scope       = extraction_scope_chr,
    Total_Rows             = nrow(master_ci_tb),
    Total_Papers           = dplyr::n_distinct(master_ci_tb$Paper_id),
    Cost_Point_Coverage    = if (is_full) round(100 * mean(!is.na(master_ci_tb$Incremental_Cost)), 1L) else NA_real_,
    Cost_CI_Coverage       = if (is_full) round(100 * mean(!is.na(master_ci_tb$Cost_CI_Lower_Status)), 1L) else NA_real_,
    Outcome_Point_Coverage = if (is_full) round(100 * mean(!is.na(master_ci_tb$Incremental_Outcome)), 1L) else NA_real_,
    Outcome_CI_Coverage    = if (is_full) round(100 * mean(!is.na(master_ci_tb$Outcome_CI_Lower_Status)), 1L) else NA_real_,
    CE_Point_Coverage      = round(100 * mean(!is.na(master_ci_tb$Cost_Effectiveness_Value) |
                                                dplyr::coalesce(master_ci_tb$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated", "Similar")), 1L),
    CE_CI_Coverage         = round(100 * mean(!is.na(master_ci_tb$CE_CI_Lower_Status)), 1L),
    CE_CI_Backfilled_N     = sum(dplyr::coalesce(master_ci_tb$CE_CI_Source, "") == "Extended_Backfill"),
    Flagged_Rows           = length(non_empty_flags),
    Unmatched_Ext_Items    = nrow(unmatched_ext_tb)
  )
  
  visual_review_tb <- if (exists("make_extracted_vs_source_tb", mode = "function") && !is.null(extended_tb)) {
    make_extracted_vs_source_tb(master_ci_tb, extended_tb, summary_tb)
  } else {
    NULL
  }
  
  list(
    master_ci_tb     = master_ci_tb,
    ext_cost_out_tb  = ext_cost_out_tb,
    ext_ce_tb        = ext_ce_tb,
    qa_audit_tb      = qa_audit_tb,
    qa_summary_tb    = qa_summary_tb,
    unmatched_ext_tb = unmatched_ext_tb,
    kpi_tb           = kpi_tb,
    visual_review_tb = visual_review_tb,
    ontology_ls      = ontology_ls
  )
}


make_extracted_vs_source_tb <- function(
    master_ci_tb,
    extended_tb = NULL,
    summary_tb = NULL
) {
  fmt_val_ci <- function(pt_num, st_chr, lo_num, hi_num, lo_st, hi_st, digits = 2L) {
    pt_str <- dplyr::case_when(
      !is.na(st_chr) & !(st_chr %in% c("Numeric", "")) ~ as.character(st_chr),
      !is.na(pt_num) ~ formatC(pt_num, format = "f", digits = digits, big.mark = ","),
      TRUE ~ "NA"
    )
    lo_str <- dplyr::case_when(
      !is.na(lo_st) & !(lo_st %in% c("Numeric", "")) ~ as.character(lo_st),
      !is.na(lo_num) ~ formatC(lo_num, format = "f", digits = digits, big.mark = ","),
      TRUE ~ "NA"
    )
    hi_str <- dplyr::case_when(
      !is.na(hi_st) & !(hi_st %in% c("Numeric", "")) ~ as.character(hi_st),
      !is.na(hi_num) ~ formatC(hi_num, format = "f", digits = digits, big.mark = ","),
      TRUE ~ "NA"
    )
    paste0(pt_str, " [", lo_str, ", ", hi_str, "]")
  }
  
  base_tb <- master_ci_tb %>%
    dplyr::mutate(
      .row_ord = dplyr::row_number(),
      Paper_id = as.character(.data$Paper_id),
      Context = paste(
        dplyr::coalesce(.data$Perspective, "NA"),
        dplyr::coalesce(.data$Time_Horizon, "NA"),
        dplyr::coalesce(.data$Outcome_Measure, "NA"),
        sep = " | "
      ),
      Comparison = paste(
        dplyr::coalesce(.data$Final_Intervention, "NA"),
        "vs",
        dplyr::coalesce(.data$Final_Comparator, "NA")
      )
    )
  
  cost_rows <- base_tb %>%
    dplyr::transmute(
      .row_ord = .data$.row_ord,
      Paper_id = .data$Paper_id,
      Context = .data$Context,
      Comparison = .data$Comparison,
      Metric = "1_Cost",
      Extracted = fmt_val_ci(
        .data$Incremental_Cost, NA_character_,
        .data$Cost_CI_Lower, .data$Cost_CI_Upper,
        .data$Cost_CI_Lower_Status, .data$Cost_CI_Upper_Status,
        digits = 2L
      ),
      Source_Text = .data$Matched_Cost_Ext_Text,
      Provenance = paste0(
        "Pt:", dplyr::coalesce(.data$Cost_Point_Source, "NA"),
        " | CI:", dplyr::coalesce(.data$Cost_CI_Source, "NA")
      ),
      Match_Confidence = dplyr::coalesce(.data$Cost_Match_Confidence, "Unmatched")
    )
  
  out_rows <- base_tb %>%
    dplyr::transmute(
      .row_ord = .data$.row_ord,
      Paper_id = .data$Paper_id,
      Context = .data$Context,
      Comparison = .data$Comparison,
      Metric = "2_Outcome",
      Extracted = fmt_val_ci(
        .data$Incremental_Outcome, NA_character_,
        .data$Outcome_CI_Lower, .data$Outcome_CI_Upper,
        .data$Outcome_CI_Lower_Status, .data$Outcome_CI_Upper_Status,
        digits = 3L
      ),
      Source_Text = .data$Matched_Outcome_Ext_Text,
      Provenance = paste0(
        "Pt:", dplyr::coalesce(.data$Outcome_Point_Source, "NA"),
        " | CI:", dplyr::coalesce(.data$Outcome_CI_Source, "NA")
      ),
      Match_Confidence = dplyr::coalesce(.data$Outcome_Match_Confidence, "Unmatched")
    )
  
  ce_source_vec <- dplyr::if_else(
    !is.na(base_tb$Matched_CE_Ext_Text),
    paste0("Master: ", dplyr::coalesce(base_tb$Final_Result_Text, "NA"), " || Ext: ", base_tb$Matched_CE_Ext_Text),
    as.character(base_tb$Final_Result_Text)
  )
  
  ce_rows <- base_tb %>%
    dplyr::transmute(
      .row_ord = .data$.row_ord,
      Paper_id = .data$Paper_id,
      Context = .data$Context,
      Comparison = .data$Comparison,
      Metric = "3_CE",
      Extracted = fmt_val_ci(
        .data$Cost_Effectiveness_Value, .data$Cost_Effectiveness_Status,
        .data$CE_CI_Lower, .data$CE_CI_Upper,
        .data$CE_CI_Lower_Status, .data$CE_CI_Upper_Status,
        digits = 2L
      ),
      Source_Text = ce_source_vec,
      Provenance = paste0(
        "Pt:", dplyr::coalesce(.data$CE_Point_Source, "Master_Original"),
        " | CI:", dplyr::coalesce(.data$CE_CI_Source, "NA")
      ),
      Match_Confidence = dplyr::coalesce(.data$CE_Match_Confidence, "Direct")
    )
  
  vis_tb <- dplyr::bind_rows(cost_rows, out_rows, ce_rows) %>%
    dplyr::arrange(.data$.row_ord, .data$Metric) %>%
    dplyr::select(-".row_ord")
  
  # Join 37 raw extended results (1 row per Paper_id)
  if (!is.null(extended_tb) && nrow(extended_tb) > 0L) {
    e_id_col <- intersect(c("Paper_id", "paper_id"), names(extended_tb))[1L]
    e_txt_col <- intersect(c("Results", "Result", "Text"), names(extended_tb))[1L]
    if (!is.na(e_id_col) && !is.na(e_txt_col)) {
      ext_lookup_tb <- extended_tb %>%
        dplyr::transmute(
          Paper_id = as.character(.data[[e_id_col]]),
          .raw_ext = stringr::str_squish(as.character(.data[[e_txt_col]]))
        ) %>%
        dplyr::filter(!is.na(.data$Paper_id), !is.na(.data$.raw_ext), nzchar(.data$.raw_ext)) %>%
        dplyr::group_by(.data$Paper_id) %>%
        dplyr::summarise(
          Raw_Extended_Text = paste(unique(.data$.raw_ext), collapse = "\n---\n"),
          .groups = "drop"
        )
      vis_tb <- dplyr::left_join(vis_tb, ext_lookup_tb, by = "Paper_id")
    }
  }
  
  # Join 43 raw summary CE results (collapsed per Paper_id to prevent row duplication)
  if (!is.null(summary_tb) && nrow(summary_tb) > 0L) {
    s_id_col <- intersect(c("Paper_id", "paper_id"), names(summary_tb))[1L]
    if (!is.na(s_id_col)) {
      s_ctx_cols <- intersect(c("Perspective", "Time_Horizon", "Outcome_Measure", "Final_Intervention", "Intervention"), names(summary_tb))
      s_txt_cols <- get_summary_ce_result_cols(summary_tb)
      if (length(s_txt_cols) == 0L) {
        s_txt_cols <- setdiff(
          names(summary_tb)[vapply(summary_tb, is.character, logical(1L))],
          c(s_id_col, s_ctx_cols)
        )
      }
      if (length(s_txt_cols) > 0L) {
        s_raw_vec <- apply(summary_tb[, s_txt_cols, drop = FALSE], 1L, function(r) {
          vals <- stringr::str_squish(as.character(r))
          vals <- vals[!is.na(vals) & nzchar(vals)]
          paste(unique(vals), collapse = " | ")
        })
        s_ctx_vec <- if (length(s_ctx_cols) > 0L) {
          apply(summary_tb[, s_ctx_cols, drop = FALSE], 1L, function(r) {
            vals <- stringr::str_squish(as.character(r))
            vals <- vals[!is.na(vals) & nzchar(vals)]
            if (length(vals) == 0L) "" else paste0("[", paste(vals, collapse = " | "), "] ")
          })
        } else {
          rep("", nrow(summary_tb))
        }
        
        sum_lookup_tb <- tibble::tibble(
          Paper_id = as.character(summary_tb[[s_id_col]]),
          .ctx_tag = s_ctx_vec,
          .raw_sum = s_raw_vec
        ) %>%
          dplyr::filter(!is.na(.data$Paper_id), !is.na(.data$.raw_sum), nzchar(.data$.raw_sum)) %>%
          dplyr::group_by(.data$Paper_id) %>%
          dplyr::mutate(
            .entry = dplyr::if_else(
              dplyr::n() > 1L & nzchar(.data$.ctx_tag),
              paste0(.data$.ctx_tag, .data$.raw_sum),
              .data$.raw_sum
            )
          ) %>%
          dplyr::summarise(
            Raw_Summary_CE_Text = paste(unique(.data$.entry), collapse = "\n---\n"),
            .groups = "drop"
          )
        
        vis_tb <- dplyr::left_join(vis_tb, sum_lookup_tb, by = "Paper_id")
      }
    }
  }
  
  vis_tb
}
make_formatted_n_pct <- function(n_int, denom_int) {
  dplyr::if_else(
    denom_int == 0L,
    "—",
    sprintf("%d (%d%%)", n_int, as.integer(round(100 * n_int / denom_int)))
  )
}
make_grain_conflict_audit <- function(
    evaluation_unit_tb,
    grain_cols_chr
) {
  evaluation_unit_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grain_cols_chr))) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::ungroup()
}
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
make_he_input_contract_ls <- function(
    extraction_scope_chr = c("full", "ce_only")
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)
  req_ext_results <- identical(extraction_scope_chr, "full")
  
  list(
    extended = tibble::tribble(
      ~canonical,               ~required,       ~aliases,
      "Paper_id",               TRUE,            c("Paper_id", "paper_id", "PAPER_ID", "Study_ID"),
      "Results",                req_ext_results, c("Results", "Result", "Text", "Results_Text"),
      "Author_Year",            TRUE,            c("Author_Year", "Citation", "Study_Label", "Author"),
      "Country",                TRUE,            c("Country", "Study_Country", "Setting_Country"),
      "Year_of_Pricing",        FALSE,           c("Year_of_Pricing", "Price_Year", "Costing_Year", "Year of pricing & Discounting"),
      "ICER_Text",              FALSE,           c("ICER_Text", "ICER/ROI/BCR", "ICER", "ICER_ROI_BCR", "Cost_Effectiveness"),
      "Population extract",     FALSE,           c("Population extract", "Population_Extract", "Population"),
      "Diagnosis",              FALSE,           c("Diagnosis", "Condition"),
      "Setting_Category",       FALSE,           c("Setting_Category", "Setting"),
      "Study design (Cleaned)", FALSE,           c("Study design (Cleaned)", "Study_Design", "Study design"),
      "Intervention_Category",  FALSE,           c("Intervention_Category", "Intervention Category")
    ),
    summary = tibble::tribble(
      ~canonical,                      ~required, ~aliases,
      "Paper_id",                      TRUE,      c("Paper_id", "paper_id", "PAPER_ID", "Study_ID"),
      "Year of pricing & Discounting", FALSE,     c("Year of pricing & Discounting", "Year_of_Pricing", "Price_Year"),
      "Quality",                       FALSE,     c("Quality", "Study_Quality"),
      "Raw_Sum_Costs_Col",             FALSE,     c("Costs", "Incremental Costs", "Cost_Results", "Costs_Text"),
      "Raw_Sum_Out_Col",               FALSE,     c("Outcomes", "Incremental Outcomes", "Outcome_Results", "Outcomes_Text")
    )
  )
}
make_he_extraction_ontology_ls <- function(
    cost_priority_chr = c("total_first", "healthcare_first", "any")
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  
  list(
    cost_priority_chr = cost_priority_chr,
    
    currency_re_chr = "(?i)(?:AUD\\$|USD\\$|NZD\\$|CAD\\$|SGD\\$|HK\\$|A\\$|AU\\$|US\\$|NZ\\$|CA\\$|C\\$|S\\$|R\\$|\\bAUD\\b|\\bUSD\\b|\\bGBP\\b|\\bEUR\\b|\\bCAD\\b|\\bNZD\\b|\\bSGD\\b|\\bHKD\\b|\\bJPY\\b|\\bCNY\\b|\\bRMB\\b|\\bCHF\\b|\\bSEK\\b|\\bDKK\\b|\\bNOK\\b|\\bINR\\b|\\bZAR\\b|\\bBRL\\b|\\bMXN\\b|\\bKRW\\b|\\$|£|€|¥|₹|₩)",
    
    # Require attached single-letter suffixes (62M) vs optional space for full words (18.2 million)
    multipliers_tb = tibble::tribble(
      ~pattern,                                      ~factor,
      "(?i)\\d(?:\\s*(?:billion|bn)|[b])\\b",         1e9,
      "(?i)\\d(?:\\s*(?:million|mn)|[m])\\b",         1e6,
      "(?i)\\d(?:\\s*(?:thousand)|[k])\\b",           1e3
    ),
    
    scale_multipliers = c(
      billion = 1e9, bn = 1e9, b = 1e9,
      million = 1e6, mn = 1e6, m = 1e6,
      thousand = 1e3, k = 1e3
    ),
    
    # Clinical scale names containing numbers so they are never mistaken for point estimates
    scale_names_re_chr = "(?i)\\b(?:K10|PHQ[- ]?9|GAD[- ]?7|EQ[- ]?5D(?:[- ]?[35]L)?|SF[- ]?(?:6D|12|36)|GHQ[- ]?12|AQoL[- ]?(?:4D|8D)|CHU[- ]?9D|HUI[- ]?[23]|BDI[- ]?(?:II|2))\\b",
    
    perspectives_tb = tibble::tribble(
      ~pattern,                                                                                       ~label,
      "societal",                                                                                     "Societal",
      "payer|third[- ]party|government|public\\s+sector|(?:department|ministry)\\s+of\\s+health|medicare|nhs|medicaid", "Payer",
      "(?:mental\\s+)?health[- ]?(?:sector|system|care)|healthcare|clinical|provider",                "Healthcare"
    ),
    
    outcome_measures_tb = tibble::tribble(
      ~pattern,                            ~label,
      "\\bqalys?\\b",                      "QALY",
      "\\bdalys?\\b",                      "DALY",
      "\\blygs?\\b|\\blife[- ]?years?\\b", "LYG",
      "\\bmadrs\\b",                       "MADRS",
      "\\bk10\\b",                         "K10",
      "\\bpsp\\b",                         "PSP",
      "\\bphq[- ]?9\\b",                   "PHQ9",
      "\\bgad[- ]?7\\b",                   "GAD7",
      "\\beq[- ]?5d(?:[- ]?[35]l)?\\b",    "EQ-5D",
      "\\bsf[- ]?36\\b",                   "SF-36",
      "\\bsf[- ]?12\\b",                   "SF-12",
      "\\bsf[- ]?6d\\b",                   "SF-6D",
      "\\bghq[- ]?12\\b",                  "GHQ-12",
      "\\bmde\\b",                         "MDE_DAY",
      "\\brelapses?\\b",                   "RELAPSE",
      "\\bremissions?\\b",                 "REMISSION",
      "\\brecover(?:y|ed)\\b",             "RECOVERY"
    ),
    
    cost_negation_re_chr = "(?i)\\b(?:cost\\s+savings?|net\\s+savings?|cost\\s+reduction|lower|less|cheaper)\\b",
    
    headers_ls = list(
      cost_re_chr    = "^(?:incremental\\s+(?:health\\s*care\\s+)?costs?|net\\s+costs?|cost\\s+savings?)\\b",
      outcome_re_chr = "^incremental\\s+(?:clinical\\s+)?(?:outcomes?|qalys?|dalys?|effectiveness|effects?|utility|utilities)\\b",
      ce_excl_re_chr = "(?i)\\b(icer|icur|cost[- ]effectiveness|cost[- ]utility|inmb|nmb|roi|bcr)\\b|(?:per|/)\\s*(qalys?|dalys?|points?|cases?|relapses?|remissions?|life[- ]?years?)\\b",
      ci_pref_re_chr = "(?i)(?:90%|95%|99%)?(?:\\s+[a-z-]+){0,3}?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*",
      hc_util_re_chr = "health\\s*care\\s*utili[sz]ation|healthcare\\s*utili[sz]ation|utili[sz]ation"
    ),
    
    valid_status_ls = list(
      cost    = c("Numeric", "Cost saving", "Cost increasing"),
      outcome = c("Numeric", "Superior", "Inferior"),
      ce      = c("Numeric", "Dominant", "Dominated", "Similar")
    )
  )
}
make_he_pipeline_config_ls <- function(
    extraction_scope_chr        = c("full", "ce_only"),
    target_country_chr          = "Australia",
    target_currency_chr         = "AUD",
    target_price_year_int       = 2024L,
    adjust_unconverted_ce_lgl   = FALSE,
    cost_priority_chr           = "total_first",
    tie_policy_chr              = "flag_and_leave_na",
    ccemg_order_chr             = "inflate_then_ppp",
    missing_recent_index_chr    = "extrapolate_cagr",
    macro_cache_dir_chr         = "data/cache",
    macro_cache_path_chr        = NULL,
    refresh_macro_cache_lgl     = FALSE,
    grain_cols_chr              = c(
      "Paper_id", "Final_Intervention", "Final_Comparator",
      "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type"
    ),
    ontology_ls                 = make_he_extraction_ontology_ls(cost_priority_chr),
    stage1_ontology_ls          = make_stage1_ontology_ls(),
    passthrough_meta_cols_ls    = list(
      summary  = c("Quality"),
      extended = c("Cost-effective", "Type_of_EE", "No. intervention evaluated")
    ),
    ce_source_overrides_tb      = NULL,
    qa_overrides_tb             = NULL,
    study_meta_overrides_tb     = NULL,
    custom_health_overrides_tb  = NULL,
    custom_input_renames_ls     = list()
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)
  
  if (is.null(macro_cache_path_chr)) {
    macro_cache_path_chr <- file.path(macro_cache_dir_chr, "macro_index_tb.rds")
  } else if (missing(macro_cache_dir_chr)) {
    macro_cache_dir_chr <- dirname(macro_cache_path_chr)
  }
  
  list(
    extraction_scope_chr       = extraction_scope_chr,
    target_country_chr         = target_country_chr,
    target_currency_chr        = target_currency_chr,
    target_price_year_int      = as.integer(target_price_year_int),
    adjust_unconverted_ce_lgl  = adjust_unconverted_ce_lgl,
    cost_priority_chr          = cost_priority_chr,
    tie_policy_chr             = tie_policy_chr,
    ccemg_order_chr            = ccemg_order_chr,
    missing_recent_index_chr   = missing_recent_index_chr,
    macro_cache_dir_chr        = macro_cache_dir_chr,
    macro_cache_path_chr       = macro_cache_path_chr,
    refresh_macro_cache_lgl    = refresh_macro_cache_lgl,
    grain_cols_chr             = grain_cols_chr,
    ontology_ls                = ontology_ls,
    stage1_ontology_ls         = stage1_ontology_ls,
    passthrough_meta_cols_ls   = passthrough_meta_cols_ls,
    ce_source_overrides_tb     = ce_source_overrides_tb,
    qa_overrides_tb            = qa_overrides_tb,
    study_meta_overrides_tb    = study_meta_overrides_tb,
    custom_health_overrides_tb = custom_health_overrides_tb,
    custom_input_renames_ls    = custom_input_renames_ls
  )
}
make_he_pipeline_results_ls <- function(
    raw_data_ls,
    assemble_master_fn,
    config_ls = make_he_pipeline_config_ls(),
    stop_after_stage_chr = c("stage5_export", "stage0_schema", "stage1_master", "stage2_extract", "stage3_pricing", "stage4_harmonise"),
    macro_cache_dir_chr = NULL,
    html_out_path_chr = NULL,
    open_browser_lgl = FALSE
) {
  stop_after_stage_chr <- match.arg(stop_after_stage_chr)
  is_full <- identical(config_ls$extraction_scope_chr, "full")
  res_ls  <- list(config_ls = config_ls, review_gates = list())
  
  # --- STAGE 0: Schema Validation & Input Standardization ---
  res_ls$schema_report_tb <- validate_input_schema(
    raw_data_ls          = raw_data_ls,
    extraction_scope_chr = config_ls$extraction_scope_chr,
    strict_lgl           = TRUE
  )
  res_ls$updated_inputs_ls <- update_input_data_ls(
    raw_data_ls       = raw_data_ls,
    schema_report_tb  = res_ls$schema_report_tb,
    custom_renames_ls = config_ls$custom_input_renames_ls
  )
  if (stop_after_stage_chr == "stage0_schema") return(res_ls)
  
  # --- STAGE 1: Master Table Assembly & Gate 1 Review ---
  s1_ls     <- assemble_master_fn(res_ls$updated_inputs_ls, config_ls)
  master_tb <- s1_ls$master_tb
  
  for (num_col in c("Incremental_Cost", "Incremental_Outcome", "Cost_Effectiveness_Value")) {
    if (!num_col %in% names(master_tb)) master_tb[[num_col]] <- NA_real_
  }
  for (chr_col in c("Incremental_Cost_Type", "Cost_Effectiveness_Status", "Quality")) {
    if (!chr_col %in% names(master_tb)) master_tb[[chr_col]] <- NA_character_
  }
  master_tb <- update_master_with_passthrough_meta(
    master_tb                = master_tb,
    updated_inputs_ls        = res_ls$updated_inputs_ls,
    passthrough_meta_cols_ls = config_ls$passthrough_meta_cols_ls
  )
  if (!is.null(s1_ls$ce_comparison_tb)) {
    master_tb <- transform_to_chosen_ce_source(
      master_tb           = master_tb,
      ce_comparison_tb    = s1_ls$ce_comparison_tb,
      default_source_chr  = "summary",
      source_overrides_tb = config_ls$ce_source_overrides_tb
    )
  }
  
  validation_tb <- validate_master_table(master_tb, config_ls$grain_cols_chr)
  if (!is.null(s1_ls$stage1_diag_ls$dropped_papers_tb) && nrow(s1_ls$stage1_diag_ls$dropped_papers_tb) > 0L) {
    warning(
      sprintf("Stage 1 dropped %d summary paper(s): %s. Inspect pipe_ls$review_gates$gate1_ontology_and_grain$stage1_diag_ls$dropped_papers_tb.",
              nrow(s1_ls$stage1_diag_ls$dropped_papers_tb),
              paste(s1_ls$stage1_diag_ls$dropped_papers_tb$Paper_id, collapse = ", ")),
      call. = FALSE
    )
  }
  res_ls$stage1_ls <- list(
    master_tb        = master_tb,
    validation_tb    = validation_tb,
    grain_audit_tb   = make_grain_conflict_audit(master_tb, config_ls$grain_cols_chr),
    ce_comparison_tb = s1_ls$ce_comparison_tb
  )
  res_ls$review_gates$gate1_ontology_and_grain <- list(
    validation_tb    = validation_tb,
    warning_queue_tb = make_warning_flagged_candidates_tb(master_tb, validation_tb, s1_ls$ce_comparison_tb),
    stage1_diag_ls   = s1_ls$stage1_diag_ls
  )
  if (stop_after_stage_chr == "stage1_master") return(res_ls)
  
  # --- STAGE 2: Extraction, Backfill & Gate 2 Review ---
  he_pipe_ls <- make_extraction_results_ls(
    master_tb                    = master_tb,
    extended_tb                  = res_ls$updated_inputs_ls$extended,
    summary_tb                   = res_ls$updated_inputs_ls$summary,
    extraction_scope_chr         = config_ls$extraction_scope_chr,
    target_currency_chr          = config_ls$target_currency_chr,
    cost_priority_chr            = config_ls$cost_priority_chr,
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr               = config_ls$tie_policy_chr,
    overrides_tb                 = config_ls$qa_overrides_tb,
    ontology_ls                  = config_ls$ontology_ls
  )
  
  res_ls$stage2_ls <- he_pipe_ls
  res_ls$review_gates$gate2_extraction_qa <- list(
    qa_summary_tb    = he_pipe_ls$qa_summary_tb,
    flagged_audit_tb = dplyr::filter(he_pipe_ls$qa_audit_tb, !is.na(.data$QA_Flags)),
    unmatched_ext_tb = he_pipe_ls$unmatched_ext_tb
  )
  if (stop_after_stage_chr == "stage2_extract") return(res_ls)
  
  # --- STAGE 3: Study Pricing Metadata, Macro Indexing & Gate 3 Review ---
  study_meta_tb <- make_study_meta_tb(
    he_pipe_ls            = he_pipe_ls,
    raw_data_ls           = res_ls$updated_inputs_ls,
    manual_overrides_tb   = config_ls$study_meta_overrides_tb,
    target_price_year_int = config_ls$target_price_year_int
  )
  
  resolved_cache_dir <- macro_cache_dir_chr %||%
    config_ls$macro_cache_dir_chr %||%
    dirname(config_ls$macro_cache_path_chr %||% "data/cache/macro_index_tb.rds")
  
  resolved_cache_path <- if (!is.null(macro_cache_dir_chr)) {
    file.path(macro_cache_dir_chr, "macro_index_tb.rds")
  } else {
    config_ls$macro_cache_path_chr %||% file.path(resolved_cache_dir, "macro_index_tb.rds")
  }
  
  if (!dir.exists(resolved_cache_dir)) {
    dir.create(resolved_cache_dir, recursive = TRUE, showWarnings = FALSE)
  }
  
  macro_args_ls <- list(
    cache_path_chr             = resolved_cache_path,
    refresh_cache_lgl          = config_ls$refresh_macro_cache_lgl,
    custom_health_overrides_tb = config_ls$custom_health_overrides_tb
  )
  if ("cache_dir_chr" %in% names(formals(make_macro_index_tb))) {
    macro_args_ls$cache_dir_chr <- resolved_cache_dir
  }
  macro_index_tb <- do.call(make_macro_index_tb, macro_args_ls)
  
  paper_conversion_tb <- make_paper_conversion_tb(
    study_meta_tb            = study_meta_tb,
    macro_index_tb           = macro_index_tb,
    target_country_chr       = config_ls$target_country_chr,
    target_currency_chr      = config_ls$target_currency_chr,
    target_price_year_int    = config_ls$target_price_year_int,
    ccemg_order_chr          = config_ls$ccemg_order_chr,
    missing_recent_index_chr = config_ls$missing_recent_index_chr
  )
  
  res_ls$stage3_ls <- list(
    study_meta_tb       = study_meta_tb,
    macro_index_tb      = macro_index_tb,
    paper_conversion_tb = paper_conversion_tb
  )
  res_ls$review_gates$gate3_pricing_meta <- list(
    pricing_issues_tb = study_meta_tb %>%
      dplyr::filter(
        .data$Price_Year_Mismatch_Lgl |
          stringr::str_starts(.data$Price_Year_Source, "Fallback_|Missing") |
          .data$Currency_Source %in% c("Country_Default", "Missing")
      ),
    missing_factors_tb = paper_conversion_tb %>%
      dplyr::filter(is.na(.data$Health_Combined_Factor) | is.na(.data$General_Combined_Factor))
  )
  if (stop_after_stage_chr == "stage3_pricing") return(res_ls)
  
  # --- STAGE 4: PPP/CPI Harmonisation & Reviewer Audit ---
  # has_full_inf_cols <- !is.null(he_pipe_ls$qa_audit_tb) &&
  #   all(c("Metric", "Inflation_Status") %in% names(he_pipe_ls$qa_audit_tb))
  # 
  # res_ls$inflation_audit_ls <- if (has_full_inf_cols) {
  #   make_inflation_audit_ls(he_pipe_ls)
  # } else if (!is.null(he_pipe_ls$master_ci_tb) && "CE_Inflation_Status" %in% names(he_pipe_ls$master_ci_tb)) {
  #   list(
  #     summary_tb = he_pipe_ls$master_ci_tb %>%
  #       dplyr::count(.data$CE_Inflation_Status, name = "n") %>%
  #       dplyr::mutate(Metric = "3_CE", .before = 1L)
  #   )
  # } else {
  #   list(summary_tb = tibble::tibble(Metric = character(), Inflation_Status = character(), n = integer()))
  # }
  res_ls$inflation_audit_ls <- make_inflation_audit_ls(he_pipe_ls)
  res_ls$stage4_ls <- make_ppp_cpi_harmonised_ls(
    he_pipe_ls                   = he_pipe_ls,
    paper_conversion_tb          = paper_conversion_tb,
    extraction_scope_chr         = config_ls$extraction_scope_chr,
    target_currency_chr          = config_ls$target_currency_chr,
    target_price_year_int        = config_ls$target_price_year_int,
    adjust_unconverted_costs_lgl = is_full,
    adjust_unconverted_ce_lgl    = isTRUE(config_ls$adjust_unconverted_ce_lgl),
    decompose_societal_lgl       = is_full
  )
  if (stop_after_stage_chr == "stage4_harmonise") return(res_ls)
  
  # --- STAGE 5: Visual QA Report & Export ---
  res_ls$visual_compare_tb <- make_visual_compare_tb(
    harm_ls           = res_ls$stage4_ls,
    study_meta_tb     = study_meta_tb,
    updated_inputs_ls = res_ls$updated_inputs_ls
  )
  
  if (!is.null(html_out_path_chr)) {
    res_ls$html_report_path_chr <- write_visual_compare_html(
      visual_compare_tb     = res_ls$visual_compare_tb,
      file_path_chr         = html_out_path_chr,
      target_currency_chr   = config_ls$target_currency_chr,
      target_price_year_int = config_ls$target_price_year_int,
      open_browser_lgl      = open_browser_lgl
    )
  }
  
  res_ls
}
make_he_qa_audit_tb <- function(
    master_ci_tb,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  combine_flags_vec <- function(...) {
    cols_ls <- list(...)
    out_chr <- character(length(cols_ls[[1L]]))
    for (vals in cols_ls) {
      has_val <- !is.na(vals) & nzchar(vals)
      out_chr[has_val] <- ifelse(
        nzchar(out_chr[has_val]),
        paste(out_chr[has_val], vals[has_val], sep = "; "),
        vals[has_val]
      )
    }
    dplyr::na_if(out_chr, "")
  }
  
  n_rows <- nrow(master_ci_tb)
  get_num_col <- function(nm, fallback_nm = NULL) {
    if (nm %in% names(master_ci_tb)) suppressWarnings(as.numeric(master_ci_tb[[nm]]))
    else if (!is.null(fallback_nm) && fallback_nm %in% names(master_ci_tb)) suppressWarnings(as.numeric(master_ci_tb[[fallback_nm]]))
    else rep(NA_real_, n_rows)
  }
  get_chr_col <- function(nm) {
    if (nm %in% names(master_ci_tb)) dplyr::coalesce(master_ci_tb[[nm]], "") else rep("", n_rows)
  }
  
  orig_cost_num <- get_num_col("Master_Orig_Cost", "Incremental_Cost")
  orig_out_num  <- get_num_col("Master_Orig_Outcome", "Incremental_Outcome")
  orig_ce_num   <- get_num_col("Master_Orig_CE", "Cost_Effectiveness_Value")
  ext_cost_num  <- get_num_col("Ext_Matched_Cost")
  ext_out_num   <- get_num_col("Ext_Matched_Outcome")
  ext_ce_num    <- get_num_col("Ext_Matched_CE")
  
  cost_pt_src <- get_chr_col("Cost_Point_Source")
  out_pt_src  <- get_chr_col("Outcome_Point_Source")
  ce_pt_src   <- get_chr_col("CE_Point_Source")
  cost_conf   <- get_chr_col("Cost_Match_Confidence")
  out_conf    <- get_chr_col("Outcome_Match_Confidence")
  ce_conf     <- get_chr_col("CE_Match_Confidence")
  
  v_cost <- ontology_ls$valid_status_ls$cost
  v_out  <- ontology_ls$valid_status_ls$outcome
  v_ce   <- ontology_ls$valid_status_ls$ce
  
  master_ci_tb %>%
    dplyr::mutate(
      cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      ce_num   = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      
      f_cost_asym = dplyr::if_else(xor(is.na(.data$Cost_CI_Lower_Status), is.na(.data$Cost_CI_Upper_Status)), "COST_ASYMMETRIC_BOUNDS", NA_character_),
      f_cost_inv  = dplyr::if_else(!is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) & (.data$Cost_CI_Lower > .data$Cost_CI_Upper), "COST_LOWER_GT_UPPER", NA_character_),
      f_cost_oob  = dplyr::if_else(!is.na(.data$cost_num) & ((!is.na(.data$Cost_CI_Lower) & .data$cost_num < (.data$Cost_CI_Lower - 1e-6)) | (!is.na(.data$Cost_CI_Upper) & .data$cost_num > (.data$Cost_CI_Upper + 1e-6))), "COST_POINT_OUTSIDE_CI", NA_character_),
      f_cost_disagree = dplyr::if_else(!is.na(orig_cost_num) & !is.na(ext_cost_num) & cost_pt_src != "QA_Override" & abs(orig_cost_num - ext_cost_num) > pmax(1, 0.02 * abs(orig_cost_num)), "COST_MASTER_EXT_DISAGREE", NA_character_),
      f_cost_tie  = dplyr::if_else(cost_conf == "Ambiguous_Tie", "COST_AMBIGUOUS_TIE", NA_character_),
      
      f_out_asym = dplyr::if_else(xor(is.na(.data$Outcome_CI_Lower_Status), is.na(.data$Outcome_CI_Upper_Status)), "OUTCOME_ASYMMETRIC_BOUNDS", NA_character_),
      f_out_inv  = dplyr::if_else(!is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) & (.data$Outcome_CI_Lower > .data$Outcome_CI_Upper), "OUTCOME_LOWER_GT_UPPER", NA_character_),
      f_out_oob  = dplyr::if_else(!is.na(.data$out_num) & ((!is.na(.data$Outcome_CI_Lower) & .data$out_num < (.data$Outcome_CI_Lower - 1e-6)) | (!is.na(.data$Outcome_CI_Upper) & .data$out_num > (.data$Outcome_CI_Upper + 1e-6))), "OUTCOME_POINT_OUTSIDE_CI", NA_character_),
      f_out_disagree = dplyr::if_else(!is.na(orig_out_num) & !is.na(ext_out_num) & out_pt_src != "QA_Override" & abs(orig_out_num - ext_out_num) > pmax(1e-3, 0.02 * abs(orig_out_num)), "OUTCOME_MASTER_EXT_DISAGREE", NA_character_),
      f_out_tie  = dplyr::if_else(out_conf == "Ambiguous_Tie", "OUTCOME_AMBIGUOUS_TIE", NA_character_),
      
      f_ce_asym = dplyr::if_else(xor(is.na(.data$CE_CI_Lower_Status), is.na(.data$CE_CI_Upper_Status)), "CE_ASYMMETRIC_BOUNDS", NA_character_),
      f_ce_inv  = dplyr::if_else(!is.na(.data$CE_CI_Lower) & !is.na(.data$CE_CI_Upper) & (.data$CE_CI_Lower > .data$CE_CI_Upper), "CE_LOWER_GT_UPPER", NA_character_),
      f_ce_oob  = dplyr::if_else(!is.na(.data$ce_num) & ((!is.na(.data$CE_CI_Lower) & .data$ce_num < (.data$CE_CI_Lower - 1e-6)) | (!is.na(.data$CE_CI_Upper) & .data$ce_num > (.data$CE_CI_Upper + 1e-6))), "CE_POINT_OUTSIDE_CI", NA_character_),
      f_ce_disagree = dplyr::if_else(!is.na(orig_ce_num) & !is.na(ext_ce_num) & ce_pt_src != "QA_Override" & abs(orig_ce_num - ext_ce_num) > pmax(1, 0.02 * abs(orig_ce_num)), "CE_MASTER_EXT_DISAGREE", NA_character_),
      f_ce_tie  = dplyr::if_else(ce_conf == "Ambiguous_Tie", "CE_AMBIGUOUS_TIE", NA_character_),
      
      f_vocab = dplyr::if_else(
        (!is.na(.data$Cost_CI_Lower_Status) & !(.data$Cost_CI_Lower_Status %in% v_cost)) |
          (!is.na(.data$Cost_CI_Upper_Status) & !(.data$Cost_CI_Upper_Status %in% v_cost)) |
          (!is.na(.data$Outcome_CI_Lower_Status) & !(.data$Outcome_CI_Lower_Status %in% v_out)) |
          (!is.na(.data$Outcome_CI_Upper_Status) & !(.data$Outcome_CI_Upper_Status %in% v_out)) |
          (!is.na(.data$CE_CI_Lower_Status) & !(.data$CE_CI_Lower_Status %in% v_ce)) |
          (!is.na(.data$CE_CI_Upper_Status) & !(.data$CE_CI_Upper_Status %in% v_ce)),
        "STATUS_VOCAB_VIOLATION", NA_character_
      ),
      
      QA_Flags = combine_flags_vec(
        .data$f_cost_asym, .data$f_cost_inv, .data$f_cost_oob, .data$f_cost_disagree, .data$f_cost_tie,
        .data$f_out_asym,  .data$f_out_inv,  .data$f_out_oob,  .data$f_out_disagree,  .data$f_out_tie,
        .data$f_ce_asym,   .data$f_ce_inv,   .data$f_ce_oob,   .data$f_ce_disagree,   .data$f_ce_tie,
        .data$f_vocab
      )
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "QA_Flags", "Perspective", "Time_Horizon", "Outcome_Measure",
      "Final_Intervention", "Final_Comparator",
      "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
      "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source",
      "Cost_Match_Confidence", "Matched_Cost_Ext_Text",
      "Master_Orig_Outcome", "Ext_Matched_Outcome", "Incremental_Outcome",
      "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source",
      "Outcome_Match_Confidence", "Matched_Outcome_Ext_Text",
      "Master_Orig_CE", "Ext_Matched_CE", "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
      "CE_CI_Lower", "CE_CI_Upper", "CE_CI_Lower_Status", "CE_CI_Upper_Status",
      "CE_CI_Source", "CE_Match_Confidence", "Matched_CE_Ext_Text", "Final_Result_Text"
    )))
}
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
write_hq_inter_divergence_html <- function(div_tables_ls, html_out_1L) {
  rmd_tmp_1L <- tempfile(fileext = ".Rmd")
  rds_tmp_1L <- tempfile(fileext = ".rds")
  on.exit(unlink(c(rmd_tmp_1L, rds_tmp_1L)), add = TRUE)
  
  saveRDS(div_tables_ls, rds_tmp_1L)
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
    "make_dt(res_ls[['by_pf_cat_x_intervention_code']])",
    "```",
    "## 2. Domain-Expanded PF x Intervention Description Code (Unpacks Multi-Category Arms)",
    "```{r}",
    "make_dt(res_ls[['by_pf_domain_x_intervention_code']])",
    "```",
    "## 3. By Intervention Description Code Only",
    "```{r}",
    "make_dt(res_ls[['by_intervention_code']])",
    "```"
  ), rmd_tmp_1L)
  
  rmarkdown::render(rmd_tmp_1L, output_file = html_out_1L, quiet = TRUE)
  invisible(html_out_1L)
}

make_inflation_audit_ls <- function(
    he_pipe_ls,
    ratio_tol_dbl = 0.03,
    infl_thresh_dbl = 0.015
) {
  has_full_inf_cols <- !is.null(he_pipe_ls$qa_audit_tb) &&
    all(c("Metric", "Inflation_Status") %in% names(he_pipe_ls$qa_audit_tb))
  
  if (!has_full_inf_cols) {
    summary_tb <- if (!is.null(he_pipe_ls$master_ci_tb) &&
                      "CE_Inflation_Status" %in% names(he_pipe_ls$master_ci_tb)) {
      he_pipe_ls$master_ci_tb %>%
        dplyr::count(Inflation_Status = .data$CE_Inflation_Status, name = "n") %>%
        dplyr::mutate(Metric = "3_CE", .before = 1L)
    } else {
      tibble::tibble(Metric = character(), Inflation_Status = character(), n = integer())
    }
    return(list(summary_tb = summary_tb))
  }
  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id)
    )
  
  ext_cost_tb <- he_pipe_ls$ext_cost_out_tb %>%
    dplyr::filter(.data$Metric_Type == "Incremental_Cost") %>%
    dplyr::mutate(
      Paper_id   = as.character(.data$Paper_id),
      Ext_Source = "Extended"
    )
  
  ext_ce_tb <- he_pipe_ls$ext_ce_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id))
  
  # Compare against native Extended text (not Summary, which mirrors Master)
  if ("Ext_Source" %in% names(ext_ce_tb)) {
    ext_ce_native_tb <- dplyr::filter(ext_ce_tb, .data$Ext_Source == "Extended")
  } else {
    ext_ce_native_tb <- ext_ce_tb
  }
  
  norm_str <- function(x) {
    stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), "")))
  }
  
  strip_tag_prefix <- function(x) {
    stringr::str_squish(stringr::str_remove(dplyr::coalesce(as.character(x), ""), "^\\[[^\\]]+\\]\\s*"))
  }
  
  safe_ratio_dbl <- function(num, den) {
    if (is.na(num) || is.na(den) || abs(den) < 1e-6) return(NA_real_)
    num / den
  }
  
  # Match a single Master row to its native Extended counterpart
  find_native_ext_row <- function(row_df, cand_tb, matched_txt, m_pt) {
    pid <- row_df$Paper_id[1L]
    sub_tb <- cand_tb[cand_tb$Paper_id == pid, , drop = FALSE]
    if (nrow(sub_tb) == 0L) return(NULL)
    
    if ("Ext_Analysis_Type" %in% names(sub_tb) &&
        any(dplyr::coalesce(sub_tb$Ext_Analysis_Type, "Base_Case") == "Base_Case")) {
      sub_tb <- sub_tb[dplyr::coalesce(sub_tb$Ext_Analysis_Type, "Base_Case") == "Base_Case", , drop = FALSE]
    }
    
    # 1. Exact text match if Matched_*_Ext_Text already points to an Extended line
    clean_mtxt <- strip_tag_prefix(matched_txt)
    if (nzchar(clean_mtxt) && !stringr::str_starts(clean_mtxt, "AMBIGUOUS_TIE:")) {
      exact_hit <- which(stringr::str_squish(as.character(sub_tb$Ext_Metric_Text)) == clean_mtxt)
      if (length(exact_hit) >= 1L) return(sub_tb[exact_hit[1L], , drop = FALSE])
    }
    
    # 2. Context-compatible fallback (needed when CE matched Summary instead of Extended)
    m_persp <- norm_str(row_df$Perspective[1L])
    m_horiz <- norm_str(row_df$Time_Horizon[1L])
    m_meas  <- norm_str(row_df$Outcome_Measure[1L])
    
    if (nzchar(m_persp) && m_persp != "unspecified_multi_perspective") {
      keep_p <- !nzchar(norm_str(sub_tb$Ext_Perspective)) | norm_str(sub_tb$Ext_Perspective) == m_persp
      if (any(keep_p)) sub_tb <- sub_tb[keep_p, , drop = FALSE]
    }
    if (nzchar(m_horiz)) {
      keep_h <- !nzchar(norm_str(sub_tb$Ext_Time_Horizon)) | norm_str(sub_tb$Ext_Time_Horizon) == m_horiz
      if (any(keep_h)) sub_tb <- sub_tb[keep_h, , drop = FALSE]
    }
    if (nzchar(m_meas) && "Ext_Outcome_Measure" %in% names(sub_tb)) {
      keep_m <- !nzchar(norm_str(sub_tb$Ext_Outcome_Measure)) | norm_str(sub_tb$Ext_Outcome_Measure) == m_meas
      if (any(keep_m)) sub_tb <- sub_tb[keep_m, , drop = FALSE]
    }
    
    if (nrow(sub_tb) == 1L) return(sub_tb[1L, , drop = FALSE])
    
    # 3. If multiple native Extended rows remain, pick the one with closest plausible CPI ratio
    if (!is.na(m_pt) && abs(m_pt) > 1e-6) {
      ratios <- vapply(sub_tb$Ext_Point_Estimate, function(e) safe_ratio_dbl(m_pt, e), numeric(1L))
      plaus  <- which(!is.na(ratios) & ratios >= 0.90 & ratios <= 2.20)
      if (length(plaus) == 1L) return(sub_tb[plaus[1L], , drop = FALSE])
      if (length(plaus) > 1L) {
        best <- plaus[which.min(abs(ratios[plaus] - 1.15))]
        return(sub_tb[best, , drop = FALSE])
      }
    }
    
    NULL
  }
  
  build_metric_audit_tb <- function(metric_lbl) {
    is_cost <- identical(metric_lbl, "Cost")
    cand_tb <- if (is_cost) ext_cost_tb else ext_ce_native_tb
    
    rows_ls <- lapply(seq_len(nrow(m_tb)), function(i) {
      r <- m_tb[i, , drop = FALSE]
      
      m_pt    <- suppressWarnings(as.numeric(if (is_cost) r$Master_Orig_Cost[1L] else r$Master_Orig_CE[1L]))
      m_pt_st <- if (is_cost) NA_character_ else as.character(r$Cost_Effectiveness_Status[1L])
      m_lo    <- suppressWarnings(as.numeric(if (is_cost) r$Cost_CI_Lower[1L] else r$CE_CI_Lower[1L]))
      m_hi    <- suppressWarnings(as.numeric(if (is_cost) r$Cost_CI_Upper[1L] else r$CE_CI_Upper[1L]))
      m_lo_st <- as.character(if (is_cost) r$Cost_CI_Lower_Status[1L] else r$CE_CI_Lower_Status[1L])
      m_hi_st <- as.character(if (is_cost) r$Cost_CI_Upper_Status[1L] else r$CE_CI_Upper_Status[1L])
      ci_src  <- as.character(if (is_cost) r$Cost_CI_Source[1L] else r$CE_CI_Source[1L])
      pt_src  <- as.character(if (is_cost) r$Cost_Point_Source[1L] else r$CE_Point_Source[1L])
      m_txt   <- as.character(if (is_cost) r$Matched_Cost_Ext_Text[1L] else r$Matched_CE_Ext_Text[1L])
      
      # Only audit rows where Master actually supplied a point estimate or qualitative CE status
      has_master_pt <- !is.na(m_pt) || (!is_cost && dplyr::coalesce(m_pt_st, "") %in% c("Dominant", "Dominated", "Similar"))
      if (!has_master_pt) return(NULL)
      
      ext_row <- find_native_ext_row(r, cand_tb, m_txt, m_pt)
      if (is.null(ext_row)) return(NULL)
      
      e_pt    <- suppressWarnings(as.numeric(ext_row$Ext_Point_Estimate[1L]))
      e_lo    <- suppressWarnings(as.numeric(ext_row$Ext_CI_Lower[1L]))
      e_hi    <- suppressWarnings(as.numeric(ext_row$Ext_CI_Upper[1L]))
      e_lo_st <- as.character(ext_row$Ext_CI_Lower_Status[1L])
      e_hi_st <- as.character(ext_row$Ext_CI_Upper_Status[1L])
      e_txt   <- as.character(ext_row$Ext_Metric_Text[1L])
      
      pt_ratio <- safe_ratio_dbl(m_pt, e_pt)
      
      # Bound & width ratios
      both_num_ci <- identical(m_lo_st, "Numeric") && identical(m_hi_st, "Numeric") &&
        identical(e_lo_st, "Numeric") && identical(e_hi_st, "Numeric") &&
        !is.na(m_lo) && !is.na(m_hi) && !is.na(e_lo) && !is.na(e_hi)
      
      lo_ratio <- if (identical(m_lo_st, "Numeric") && identical(e_lo_st, "Numeric")) {
        safe_ratio_dbl(m_lo, e_lo)
      } else {
        NA_real_
      }
      hi_ratio <- if (identical(m_hi_st, "Numeric") && identical(e_hi_st, "Numeric")) {
        safe_ratio_dbl(m_hi, e_hi)
      } else {
        NA_real_
      }
      width_ratio <- if (both_num_ci && (e_hi - e_lo) > 1e-9) {
        (m_hi - m_lo) / (e_hi - e_lo)
      } else {
        NA_real_
      }
      
      # Prefer width_ratio (zero-crossing safe); fall back to single numeric bound (e.g. [Dominant, $X])
      eff_ci_ratio <- dplyr::coalesce(width_ratio, hi_ratio, lo_ratio)
      
      # Check internal bound consistency when both bounds have ratios (catches 1-sided edits)
      bounds_agree <- TRUE
      if (!is.na(lo_ratio) && !is.na(hi_ratio) && abs(hi_ratio) > 1e-6) {
        bounds_agree <- (abs(lo_ratio - hi_ratio) / max(abs(lo_ratio), abs(hi_ratio))) <= (2 * ratio_tol_dbl)
      }
      
      ext_curr <- if (exists("get_currency_code", mode = "function")) {
        get_currency_code(e_txt)
      } else {
        NA_character_
      }
      
      pt_adj <- !is.na(pt_ratio) && pt_ratio > 0 && abs(pt_ratio - 1) > infl_thresh_dbl
      ci_unadj <- !is.na(eff_ci_ratio) && abs(eff_ci_ratio - 1) <= ratio_tol_dbl
      ci_matches_pt <- !is.na(pt_ratio) && !is.na(eff_ci_ratio) && pt_ratio > 0 &&
        (abs(eff_ci_ratio - pt_ratio) / pt_ratio) <= ratio_tol_dbl
      
      status_lbl <- dplyr::case_when(
        !is.na(pt_ratio) && pt_ratio < 0 ~ "Sign_Mismatch",
        dplyr::coalesce(ci_src, "") == "Extended_Backfill" && pt_adj ~ "Backfill_Mismatch_Risk",
        pt_adj && !is.na(eff_ci_ratio) && ci_matches_pt && bounds_agree ~ "Both_Pt_and_CI_Adjusted",
        pt_adj && !is.na(eff_ci_ratio) && ci_unadj ~ "Point_Adjusted_CI_Unadjusted",
        pt_adj && !is.na(eff_ci_ratio) ~ "Adjusted_But_CI_Ratio_Differs",
        pt_adj && is.na(eff_ci_ratio) ~ "Point_Adjusted_No_Numeric_CI_Pair",
        !is.na(pt_ratio) && !pt_adj && !is.na(eff_ci_ratio) && ci_unadj ~ "Neither_Adjusted_Same_Scale",
        !is.na(pt_ratio) && !pt_adj && !is.na(eff_ci_ratio) ~ "Point_Unadjusted_CI_Differs",
        !is.na(pt_ratio) && !pt_adj && is.na(eff_ci_ratio) ~ "Same_Pt_No_Numeric_CI_Pair",
        is.na(pt_ratio) && !is.na(eff_ci_ratio) && abs(eff_ci_ratio - 1) > infl_thresh_dbl ~ "Qual_Pt_CI_Adjusted",
        is.na(pt_ratio) && !is.na(eff_ci_ratio) ~ "Qual_Pt_CI_Unadjusted",
        TRUE ~ "Qualitative_Only"
      )
      
      tibble::tibble(
        Paper_id           = r$Paper_id[1L],
        Metric             = metric_lbl,
        Perspective        = as.character(r$Perspective[1L]),
        Time_Horizon       = as.character(r$Time_Horizon[1L]),
        Outcome_Measure    = as.character(r$Outcome_Measure[1L]),
        Pt_Source          = pt_src,
        CI_Source          = ci_src,
        Master_Pt          = m_pt,
        Ext_Pt             = e_pt,
        Pt_Ratio           = round(pt_ratio, 4L),
        Master_CI_Lo       = m_lo,
        Master_CI_Hi       = m_hi,
        Ext_CI_Lo          = e_lo,
        Ext_CI_Hi          = e_hi,
        CI_Lo_Ratio        = round(lo_ratio, 4L),
        CI_Hi_Ratio        = round(hi_ratio, 4L),
        CI_Width_Ratio     = round(width_ratio, 4L),
        Effective_CI_Ratio = round(eff_ci_ratio, 4L),
        Ext_Currency       = ext_curr,
        Inflation_Status   = status_lbl,
        Ext_Metric_Text    = e_txt
      )
    })
    
    dplyr::bind_rows(rows_ls)
  }
  
  detail_tb <- dplyr::bind_rows(
    build_metric_audit_tb("Cost"),
    build_metric_audit_tb("CE")
  )
  
  status_counts_tb <- detail_tb %>%
    dplyr::count(.data$Metric, .data$Inflation_Status, sort = TRUE)
  
  paper_summary_tb <- detail_tb %>%
    dplyr::group_by(.data$Paper_id, .data$Metric) %>%
    dplyr::summarise(
      N_Rows              = dplyr::n(),
      Ext_Currency        = paste(unique(stats::na.omit(.data$Ext_Currency)), collapse = ", "),
      Median_Pt_Ratio     = round(stats::median(.data$Pt_Ratio, na.rm = TRUE), 4L),
      Median_CI_Ratio     = round(stats::median(.data$Effective_CI_Ratio, na.rm = TRUE), 4L),
      N_Both_Adjusted     = sum(.data$Inflation_Status == "Both_Pt_and_CI_Adjusted"),
      N_Pt_Only_Adjusted  = sum(.data$Inflation_Status == "Point_Adjusted_CI_Unadjusted"),
      N_Backfill_Risk     = sum(.data$Inflation_Status == "Backfill_Mismatch_Risk"),
      N_Same_Scale        = sum(.data$Inflation_Status == "Neither_Adjusted_Same_Scale"),
      Statuses            = paste(unique(.data$Inflation_Status), collapse = "; "),
      .groups             = "drop"
    )
  
  list(
    status_counts_tb = status_counts_tb,
    paper_summary_tb = paper_summary_tb,
    detail_tb        = detail_tb
  )
}

make_intervention_menu_tb <- function(tb, map_ls, expand_pf_tokens_1L_lgl = TRUE) {
  get_clean_str <- function(df, col_1L, fallback_1L) {
    if (is.null(col_1L) || is.na(col_1L) || !col_1L %in% names(df)) {
      return(rep(fallback_1L, nrow(df)))
    }
    x <- transform_to_clean_pipe_tokens_chr(df[[col_1L]])
    dplyr::if_else(is.na(x) | x %in% c("", "NA", "TBD", "None / NA"), fallback_1L, x)
  }
  
  intv_type_col_1L <- if (!is.null(map_ls[["intv_type"]])) map_ls[["intv_type"]] else map_ls[["pf_subcat"]]
  
  unique_aus_total_1L  <- sum(tb[["Cohort"]] == "Australia", na.rm = TRUE)
  unique_intl_total_1L <- sum(tb[["Cohort"]] == "International", na.rm = TRUE)
  
  work_tb <- tb %>%
    dplyr::mutate(
      .row_id                = dplyr::row_number(),
      PF_Category            = get_clean_str(., map_ls[["pf_cat"]], "Other"),
      .intv_type_raw         = get_clean_str(., intv_type_col_1L, "General / Unspecified"),
      Intervention_Type      = transform_to_norm_intv_type_chr(.data[[".intv_type_raw"]]),
      Intervention           = get_clean_str(., map_ls[["intervention"]], "Unspecified"),
      Intervention_Desc_Raw  = get_clean_str(., map_ls[["intv_desc"]], NA_character_),
      Disorder               = get_clean_str(., map_ls[["disorder"]], "Unspecified"),
      Severity               = get_clean_str(., map_ls[["severity"]], "Unspecified"),
      Population             = get_clean_str(., map_ls[["population"]], "Unspecified"),
      Nominated_Raw          = get_clean_str(., map_ls[["nominated"]], NA_character_),
      .ce_raw                = stringr::str_squish(dplyr::coalesce(as.character(.data[["CE_Classification"]]), "Uncertain")),
      .ce_bucket             = dplyr::case_when(
        stringr::str_detect(.data[[".ce_raw"]], stringr::regex("uncertain", ignore_case = TRUE)) ~ "Uncertain",
        stringr::str_detect(.data[[".ce_raw"]], "^CE(\\s|$|\\()") | .data[[".ce_raw"]] == "Marginally CE" ~ "CE",
        stringr::str_detect(.data[[".ce_raw"]], "^Not CE") ~ "Not_CE",
        TRUE ~ "Uncertain"
      )
    )
  
  if (isTRUE(expand_pf_tokens_1L_lgl)) {
    work_tb <- work_tb %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]])) %>%
      dplyr::distinct(.data[[".row_id"]], .data[["PF_Category"]], .keep_all = TRUE)
  } else {
    work_tb <- work_tb %>%
      dplyr::mutate(PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]]))
  }
  
  grp_vars_chr <- c("PF_Category", "Intervention_Type", "Intervention", "Disorder", "Severity", "Population")
  
  menu_tb <- work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Aus_Papers             = dplyr::n_distinct(.data[["Paper_id"]][.data[["Cohort"]] == "Australia"]),
      Aus_Total              = sum(.data[["Cohort"]] == "Australia"),
      Aus_CE_N               = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "CE"),
      Aus_Not_CE_N           = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "Not_CE"),
      Aus_Unc_N              = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "Uncertain"),
      
      Intl_Papers            = dplyr::n_distinct(.data[["Paper_id"]][.data[["Cohort"]] == "International"]),
      Intl_Total             = sum(.data[["Cohort"]] == "International"),
      Intl_CE_N              = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "CE"),
      Intl_Not_CE_N          = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "Not_CE"),
      Intl_Unc_N             = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "Uncertain"),
      
      Nominated              = make_summary_of_extra_col(.data[["Nominated_Raw"]]),
      Specific_Interventions = make_summary_of_extra_col(.data[["Intervention_Desc_Raw"]], sep_1L = " || "),
      .groups                = "drop"
    ) %>%
    dplyr::mutate(
      Aus_Already_Assessed = .data[["Aus_Total"]] >= 1L,
      Aus_CE_Str           = make_formatted_n_pct(.data[["Aus_CE_N"]], .data[["Aus_Total"]]),
      Aus_Not_CE_Str       = make_formatted_n_pct(.data[["Aus_Not_CE_N"]], .data[["Aus_Total"]]),
      Aus_Unc_Str          = make_formatted_n_pct(.data[["Aus_Unc_N"]], .data[["Aus_Total"]]),
      Intl_CE_Str          = make_formatted_n_pct(.data[["Intl_CE_N"]], .data[["Intl_Total"]]),
      Intl_Not_CE_Str      = make_formatted_n_pct(.data[["Intl_Not_CE_N"]], .data[["Intl_Total"]]),
      Intl_Unc_Str         = make_formatted_n_pct(.data[["Intl_Unc_N"]], .data[["Intl_Total"]])
    ) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )
  
  attr(menu_tb, "unique_aus_total")  <- unique_aus_total_1L
  attr(menu_tb, "unique_intl_total") <- unique_intl_total_1L
  attr(menu_tb, "expanded_pf_cats")  <- isTRUE(expand_pf_tokens_1L_lgl)
  menu_tb
}
make_intl_qa_audit_ls <- function(intl_summary_tb, pipe_intl_ls, clean_intl_tb, classified_intl_tb) {
  retention_tb <- tibble::tibble(
    Stage = c(
      "0. Raw intl_summary_tb",
      "1. Stage 1 master_tb",
      "2. Stage 4 master_ci_tb",
      "3. Clean filtered (clean_intl_tb)",
      "4. Final classified (classified_intl_tb)"
    ),
    Rows = c(
      nrow(intl_summary_tb),
      nrow(pipe_intl_ls[["stage1_ls"]][["master_tb"]]),
      nrow(pipe_intl_ls[["stage4_ls"]][["master_ci_tb"]]),
      nrow(clean_intl_tb),
      nrow(classified_intl_tb)
    ),
    Unique_Papers = c(
      dplyr::n_distinct(stringr::str_squish(as.character(intl_summary_tb[["paper_id"]]))),
      dplyr::n_distinct(pipe_intl_ls[["stage1_ls"]][["master_tb"]][["Paper_id"]]),
      dplyr::n_distinct(pipe_intl_ls[["stage4_ls"]][["master_ci_tb"]][["Paper_id"]]),
      dplyr::n_distinct(clean_intl_tb[["Paper_id"]]),
      dplyr::n_distinct(classified_intl_tb[["Paper_id"]])
    )
  )
  
  reviewer_agreement_tb <- classified_intl_tb %>%
    dplyr::summarise(
      Total_Rows            = dplyr::n(),
      Reviewer_Populated    = sum(!is.na(.data[["CE_Code_Reviewer"]])),
      Exact_Match           = sum(.data[["CE_Algo_Matches_Reviewer_lgl"]], na.rm = TRUE),
      Algo_Needs_Escalation = sum(.data[["CE_Needs_Escalation_Algo_lgl"]], na.rm = TRUE)
    )
  
  non_aud_rows_tb <- classified_intl_tb %>%
    dplyr::filter(stringr::str_detect(
      dplyr::coalesce(.data[["Final_Result_Text"]], ""),
      "[€£¥]|\\b(EUR|GBP|USD|CAD|SEK|NOK|DKK|CHF|JPY|KRW)\\b"
    )) %>%
    dplyr::select("Paper_id", "Country", "Cost_Effectiveness_Status", "Cost_Effectiveness_Value", "Final_Result_Text")
  
  list(
    retention_tb          = retention_tb,
    reviewer_agreement_tb = reviewer_agreement_tb,
    non_aud_rows_tb       = non_aud_rows_tb
  )
}
make_joined_catalogue_tb <- function(pipe_res_ls) {
  mci_tb  <- pipe_res_ls$stage4_ls$master_ci_tb
  meta_tb <- pipe_res_ls$stage3_ls$study_meta_tb
  
  meta_slim_tb <- meta_tb %>%
    dplyr::select(dplyr::any_of(c("Paper_id", "Author_Year", "Country", "Source_Currency", "Study_Quality", "Quality_Tier"))) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  
  joined_tb <- dplyr::left_join(
    mci_tb,
    meta_slim_tb,
    by = "Paper_id",
    suffix = c("", "_meta")
  )
  
  # Coalesce duplicate/suffixed columns cleanly and drop duplicate column names
  for (base_nm_1L_chr in intersect(c("Author_Year", "Country", "Source_Currency"), names(joined_tb))) {
    meta_col_1L_chr <- paste0(base_nm_1L_chr, "_meta")
    if (meta_col_1L_chr %in% names(joined_tb)) {
      joined_tb[[base_nm_1L_chr]] <- dplyr::coalesce(
        as.character(joined_tb[[base_nm_1L_chr]]),
        as.character(joined_tb[[meta_col_1L_chr]])
      )
      joined_tb[[meta_col_1L_chr]] <- NULL
    }
  }
  
  # Remove any exact duplicate column names if present
  joined_tb[, !duplicated(names(joined_tb)), drop = FALSE]
}
make_landscape_ref_docx <- function(ref_path_1L) {
  landscape_sect <- officer::prop_section(
    page_size    = officer::page_size(width = 11.69, height = 8.27, orient = "landscape"),
    page_margins = officer::page_mar(top = 0.47, bottom = 0.47, left = 0.47, right = 0.47, header = 0.25, footer = 0.25, gutter = 0),
    type         = "nextPage"
  )
  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, value = landscape_sect)
  transform_strip_word_numpr(doc[["package_dir"]])
  print(doc, target = ref_path_1L)
  ref_path_1L
}
make_macro_index_tb <- function(
    start_year_int = 1990L,
    end_year_int = as.integer(format(Sys.Date(), "%Y")),  
    cache_path_chr = NULL,
    refresh_cache_lgl = FALSE,
    custom_health_overrides_tb = NULL,
    use_gdp_deflator_for_general_lgl = TRUE
) {
  if (!is.null(cache_path_chr) && file.exists(cache_path_chr) && !isTRUE(refresh_cache_lgl)) {
    message("Loading cached macro_index_tb from: ", cache_path_chr)
    return(readRDS(cache_path_chr))
  }
  
  if (!requireNamespace("WDI", quietly = TRUE)) {
    stop("Package 'WDI' is required. Install with install.packages('WDI').")
  }
  
  # 1. World Bank WDI bulk pull: General GDP Deflator, General CPI, and GDP PPP
  message("Pulling World Bank WDI (GDP Deflator, General CPI, GDP PPP)...")
  wdi_raw_tb <- WDI::WDI(
    country   = "all",
    indicator = c(
      WB_GDP_Deflator = "NY.GDP.DEFL.ZS",
      WB_General_CPI  = "FP.CPI.TOTL",
      WB_General_PPP  = "PA.NUS.PPP"
    ),
    start = start_year_int,
    end   = end_year_int,
    extra = TRUE
  ) %>%
    tibble::as_tibble() %>%
    dplyr::filter(!is.na(.data$iso3c), nzchar(.data$iso3c), .data$region != "Aggregates") %>%
    dplyr::mutate(
      ISO3                 = as.character(.data$iso3c),
      Country              = as.character(.data$country),
      Year                 = as.integer(.data$year),
      General_Price_Index  = if (isTRUE(use_gdp_deflator_for_general_lgl)) {
        dplyr::coalesce(as.numeric(.data$WB_GDP_Deflator), as.numeric(.data$WB_General_CPI))
      } else {
        dplyr::coalesce(as.numeric(.data$WB_General_CPI), as.numeric(.data$WB_GDP_Deflator))
      },
      General_Price_Source = dplyr::case_when(
        isTRUE(use_gdp_deflator_for_general_lgl) & !is.na(.data$WB_GDP_Deflator) ~ "WDI_GDP_Deflator",
        !is.na(.data$WB_General_CPI) ~ "WDI_General_CPI",
        !is.na(.data$WB_GDP_Deflator) ~ "WDI_GDP_Deflator",
        TRUE ~ NA_character_
      ),
      General_PPP          = as.numeric(.data$WB_General_PPP),
      General_PPP_Source   = dplyr::if_else(!is.na(.data$WB_General_PPP), "WDI_GDP_PPP", NA_character_)
    ) %>%
    dplyr::select(
      "ISO3", "Country", "Year",
      "General_Price_Index", "General_Price_Source",
      "General_PPP", "General_PPP_Source",
      "WB_GDP_Deflator", "WB_General_CPI"
    )
  
  # Map ISO3 -> Currency_Code (built-in table for major HEOR countries + countrycode fallback if installed)
  iso3_curr_map <- c(
    AUS = "AUD", USA = "USD", GBR = "GBP", CAN = "CAD", NZL = "NZD",
    AUT = "EUR", BEL = "EUR", CYP = "EUR", DEU = "EUR", ESP = "EUR",
    EST = "EUR", FIN = "EUR", FRA = "EUR", GRC = "EUR", HRV = "EUR",
    IRL = "EUR", ITA = "EUR", LTU = "EUR", LUX = "EUR", LVA = "EUR",
    MLT = "EUR", NLD = "EUR", PRT = "EUR", SVK = "EUR", SVN = "EUR",
    CHE = "CHF", SWE = "SEK", NOR = "NOK", DNK = "DKK", POL = "PLN",
    CZE = "CZK", HUN = "HUF", ISL = "ISK", TUR = "TRY", ISR = "ILS",
    JPN = "JPY", KOR = "KRW", CHN = "CNY", HKG = "HKD", SGP = "SGD",
    TWN = "TWD", IND = "INR", THA = "THB", MYS = "MYR", IDN = "IDR",
    PHL = "PHP", VNM = "VND", ZAF = "ZAR", BRA = "BRL", MEX = "MXN",
    CHL = "CLP", COL = "COP", CRI = "CRC", ARG = "ARS", PER = "PEN"
  )
  
  # 2. OECD SDMX 3.0 bulk pull: Health CPI (COICOP CP06, annual index)
  oecd_hcpi_url <- sprintf(
    "https://sdmx.oecd.org/public/rest/data/OECD.SDD.TPS,DSD_PRICES@DF_PRICES_ALL,1.0/.A.N+HICP.CPI.IX.CP06.N._Z?startPeriod=%d&endPeriod=%d&dimensionAtObservation=AllDimensions&format=csvfilewithlabels",
    start_year_int, end_year_int
  )
  
  oecd_hcpi_tb <- tryCatch({
    message("Pulling OECD Health CPI (COICOP CP06)...")
    raw_hcpi <- readr::read_csv(oecd_hcpi_url, show_col_types = FALSE)
    raw_hcpi %>%
      dplyr::transmute(
        ISO3        = as.character(.data$REF_AREA),
        Year        = suppressWarnings(as.integer(.data$TIME_PERIOD)),
        Methodology = as.character(.data$METHODOLOGY),
        Val         = suppressWarnings(as.numeric(.data$OBS_VALUE))
      ) %>%
      dplyr::filter(!is.na(.data$Val), !is.na(.data$Year)) %>%
      dplyr::mutate(.prio = dplyr::if_else(.data$Methodology == "N", 1L, 2L)) %>%
      dplyr::arrange(.data$ISO3, .data$Year, .data$.prio) %>%
      dplyr::group_by(.data$ISO3, .data$Year) %>%
      dplyr::slice(1L) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        ISO3                = .data$ISO3,
        Year                = .data$Year,
        Health_Price_Index  = .data$Val,
        Health_Price_Source = paste0("OECD_CP06_", .data$Methodology)
      )
  }, error = function(e) {
    warning("OECD Health CPI download failed (continuing with WDI fallback): ", conditionMessage(e))
    tibble::tibble(ISO3 = character(), Year = integer(), Health_Price_Index = numeric(), Health_Price_Source = character())
  })
  
  # 3. OECD SDMX 3.0 bulk pull: Health PPP (A0106, national currency per USD, base USA)
  oecd_hppp_url <- sprintf(
    "https://sdmx.oecd.org/public/rest/data/OECD.SDD.TPS,DSD_PPP@DF_PPP/.A.PPP.A0106..USA?startPeriod=%d&endPeriod=%d&dimensionAtObservation=AllDimensions&format=csvfilewithlabels",
    max(2020L, start_year_int), end_year_int
  )
  
  oecd_hppp_tb <- tryCatch({
    message("Pulling OECD Health PPP (A0106, base USA)...")
    raw_hppp <- readr::read_csv(oecd_hppp_url, show_col_types = FALSE)
    raw_hppp %>%
      dplyr::transmute(
        ISO3              = as.character(.data$REF_AREA),
        Year              = suppressWarnings(as.integer(.data$TIME_PERIOD)),
        Health_PPP        = suppressWarnings(as.numeric(.data$OBS_VALUE)),
        Health_PPP_Source = "OECD_Health_PPP_A0106"
      ) %>%
      dplyr::filter(!is.na(.data$Health_PPP), !is.na(.data$Year)) %>%
      dplyr::distinct(.data$ISO3, .data$Year, .keep_all = TRUE)
  }, error = function(e) {
    warning("OECD Health PPP download failed (continuing with WDI GDP PPP fallback): ", conditionMessage(e))
    tibble::tibble(ISO3 = character(), Year = integer(), Health_PPP = numeric(), Health_PPP_Source = character())
  })
  
  # 4. Assemble unified macro_index_tb
  macro_tb <- wdi_raw_tb %>%
    dplyr::left_join(oecd_hcpi_tb, by = c("ISO3", "Year")) %>%
    dplyr::left_join(oecd_hppp_tb, by = c("ISO3", "Year")) %>%
    dplyr::mutate(
      Currency_Code = unname(iso3_curr_map[.data$ISO3])
    )
  
  if (requireNamespace("countrycode", quietly = TRUE)) {
    miss_curr <- is.na(macro_tb$Currency_Code)
    if (any(miss_curr)) {
      macro_tb$Currency_Code[miss_curr] <- suppressWarnings(
        countrycode::countrycode(macro_tb$ISO3[miss_curr], origin = "iso3c", destination = "iso4217c")
      )
    }
  }
  
  # 5. Apply optional custom jurisdiction overrides (e.g., AIHW Total Health Price Index, UK PSSRU NHSCII)
  #    Expected columns in custom_health_overrides_tb: ISO3, Year, Health_Price_Index, Health_Price_Source
  #    (optional: Health_PPP, Health_PPP_Source)
  if (!is.null(custom_health_overrides_tb) && nrow(custom_health_overrides_tb) > 0L) {
    ovr_tb <- custom_health_overrides_tb %>%
      dplyr::mutate(
        ISO3 = stringr::str_to_upper(stringr::str_squish(as.character(.data$ISO3))),
        Year = as.integer(.data$Year)
      ) %>%
      dplyr::distinct(.data$ISO3, .data$Year, .keep_all = TRUE)
    
    macro_tb <- macro_tb %>%
      dplyr::left_join(
        ovr_tb %>% dplyr::rename_with(~ paste0(".ovr_", .x), -c("ISO3", "Year")),
        by = c("ISO3", "Year")
      )
    
    if (".ovr_Health_Price_Index" %in% names(macro_tb)) {
      has_ovr <- !is.na(macro_tb$.ovr_Health_Price_Index)
      macro_tb$Health_Price_Index[has_ovr] <- as.numeric(macro_tb$.ovr_Health_Price_Index[has_ovr])
      if (".ovr_Health_Price_Source" %in% names(macro_tb)) {
        macro_tb$Health_Price_Source[has_ovr] <- as.character(macro_tb$.ovr_Health_Price_Source[has_ovr])
      } else {
        macro_tb$Health_Price_Source[has_ovr] <- "Custom_Health_Override"
      }
    }
    if (".ovr_Health_PPP" %in% names(macro_tb)) {
      has_ovr_p <- !is.na(macro_tb$.ovr_Health_PPP)
      macro_tb$Health_PPP[has_ovr_p] <- as.numeric(macro_tb$.ovr_Health_PPP[has_ovr_p])
      if (".ovr_Health_PPP_Source" %in% names(macro_tb)) {
        macro_tb$Health_PPP_Source[has_ovr_p] <- as.character(macro_tb$.ovr_Health_PPP_Source[has_ovr_p])
      } else {
        macro_tb$Health_PPP_Source[has_ovr_p] <- "Custom_Health_PPP_Override"
      }
    }
    macro_tb <- dplyr::select(macro_tb, -dplyr::starts_with(".ovr_"))
  }
  
  macro_tb <- macro_tb %>%
    dplyr::select(
      "ISO3", "Country", "Currency_Code", "Year",
      "Health_Price_Index", "Health_Price_Source",
      "General_Price_Index", "General_Price_Source",
      "Health_PPP", "Health_PPP_Source",
      "General_PPP", "General_PPP_Source"
    ) %>%
    dplyr::arrange(.data$ISO3, .data$Year)
  
  if (!is.null(cache_path_chr)) {
    dir.create(dirname(cache_path_chr), recursive = TRUE, showWarnings = FALSE)
    saveRDS(macro_tb, cache_path_chr)
    message("Saved macro_index_tb snapshot to: ", cache_path_chr)
  }
  
  macro_tb
}
make_match_to_ext_bounds <- function(
    m_tb,
    ext_sub_tb,
    is_outcome_lgl = FALSE,
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
    metric_role_chr = NULL,
    ontology_ls = NULL
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)
  
  if (is.null(metric_role_chr)) {
    metric_role_chr <- if (isTRUE(is_outcome_lgl)) "outcome" else "cost"
  } else {
    metric_role_chr <- match.arg(metric_role_chr, c("cost", "outcome", "ce"))
  }
  
  if (!".master_row_id" %in% names(m_tb)) {
    m_tb$.master_row_id <- seq_len(nrow(m_tb))
  }
  
  empty_match_tb <- tibble::tibble(
    .master_row_id             = m_tb$.master_row_id,
    Matched_Ext_Point_Estimate = NA_real_,
    Matched_Ext_Point_Status   = NA_character_,
    Matched_CI_Lower           = NA_real_,
    Matched_CI_Upper           = NA_real_,
    Matched_CI_Lower_Status    = NA_character_,
    Matched_CI_Upper_Status    = NA_character_,
    Matched_Ext_Intervention   = NA_character_,
    Matched_Ext_Source         = NA_character_,
    Matched_Ext_Currency       = NA_character_,
    Matched_Ext_Line           = NA_character_,
    Match_Score                = NA_integer_,
    Match_Confidence           = "Unmatched"
  )
  
  if (is.null(ext_sub_tb) || nrow(ext_sub_tb) == 0L || nrow(m_tb) == 0L) {
    return(empty_match_tb)
  }
  
  # 1. Defensive schema guards on ext_sub_tb (prevents case_when() missing-column errors)
  ext_work_tb <- tibble::as_tibble(ext_sub_tb)
  ext_num_cols <- c("Ext_Point_Estimate", "Ext_CI_Lower", "Ext_CI_Upper")
  ext_chr_cols <- c(
    "Ext_Metric_Text", "Ext_Perspective", "Ext_Time_Horizon",
    "Ext_Intervention", "Ext_Comparator", "Ext_Outcome_Measure",
    "Ext_CI_Lower_Status", "Ext_CI_Upper_Status",
    "Cost_Subtype", "CE_Subtype", "Ext_Currency"
  )
  for (col_nm in ext_num_cols) {
    if (!col_nm %in% names(ext_work_tb)) ext_work_tb[[col_nm]] <- NA_real_
  }
  for (col_nm in ext_chr_cols) {
    if (!col_nm %in% names(ext_work_tb)) ext_work_tb[[col_nm]] <- NA_character_
  }
  if (!"Ext_Point_Status" %in% names(ext_work_tb)) {
    ext_work_tb$Ext_Point_Status <- dplyr::if_else(
      !is.na(ext_work_tb$Ext_Point_Estimate), "Numeric", NA_character_
    )
  }
  if (!"Ext_Analysis_Type" %in% names(ext_work_tb)) {
    ext_work_tb$Ext_Analysis_Type <- "Base_Case"
  }
  if (!"Ext_Source" %in% names(ext_work_tb)) {
    ext_work_tb$Ext_Source <- "Extended"
  }
  
  ext_valid_tb <- ext_work_tb %>%
    dplyr::mutate(
      Paper_id           = as.character(.data$Paper_id),
      Ext_Point_Estimate = suppressWarnings(as.numeric(.data$Ext_Point_Estimate)),
      Ext_CI_Lower       = suppressWarnings(as.numeric(.data$Ext_CI_Lower)),
      Ext_CI_Upper       = suppressWarnings(as.numeric(.data$Ext_CI_Upper))
    ) %>%
    dplyr::filter(
      !is.na(.data$Ext_Point_Estimate) |
        !is.na(.data$Ext_Point_Status) |
        !is.na(.data$Ext_CI_Lower_Status) |
        !is.na(.data$Ext_CI_Upper_Status)
    )
  
  if (nrow(ext_valid_tb) == 0L) return(empty_match_tb)
  
  # Populate Ext_Currency from Ext_Metric_Text when not pre-computed upstream
  if (all(is.na(ext_valid_tb$Ext_Currency)) && exists("get_currency_code", mode = "function")) {
    ext_valid_tb$Ext_Currency <- get_currency_code(ext_valid_tb$Ext_Metric_Text)
  }
  
  ext_counts_tb <- ext_valid_tb %>%
    dplyr::count(.data$Paper_id, name = ".ext_n")
  
  # 2. Defensive schema guards on m_tb
  req_cols_chr <- c(
    "Perspective", "Time_Horizon",
    "Final_Intervention", "Final_Comparator",
    "Outcome_Measure", "Final_Result_Text",
    "Incremental_Cost", "Incremental_Outcome",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "Target_Ext_Intervention"
  )
  
  m_keys_tb <- m_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::select(".master_row_id", "Paper_id", dplyr::any_of(req_cols_chr))
  
  for (col_nm in req_cols_chr) {
    if (!col_nm %in% names(m_keys_tb)) m_keys_tb[[col_nm]] <- NA_character_
  }
  
  m_keys_tb <- m_keys_tb %>%
    dplyr::mutate(
      target_pt_num = if (metric_role_chr == "outcome") {
        suppressWarnings(as.numeric(.data$Incremental_Outcome))
      } else if (metric_role_chr == "ce") {
        suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value))
      } else {
        suppressWarnings(as.numeric(.data$Incremental_Cost))
      }
    )
  
  if (metric_role_chr == "outcome") {
    m_keys_tb <- m_keys_tb %>%
      dplyr::filter(!is.na(.data$Outcome_Measure) | !is.na(.data$target_pt_num))
  }
  
  if (nrow(m_keys_tb) == 0L) return(empty_match_tb)
  
  # 3. Externalizable ontology settings (stopwords & CE subtype regexes)
  stop_w_chr <- if (!is.null(ontology_ls) && !is.null(ontology_ls$matcher_stopwords_chr)) {
    ontology_ls$matcher_stopwords_chr
  } else {
    c(
      "group", "arm", "intervention", "comparator", "vs", "versus",
      "the", "and", "with", "for", "to", "a", "an", "of", "in", "tools"
    )
  }
  
  inmb_re_chr <- if (!is.null(ontology_ls) && !is.null(ontology_ls$ce_subtype_patterns_ls$INMB)) {
    ontology_ls$ce_subtype_patterns_ls$INMB
  } else {
    "\\b(?:i?nmb|i?nhb)\\b|net\\s+(?:monetary|health)\\s+benefit"
  }
  
  roi_re_chr <- if (!is.null(ontology_ls) && !is.null(ontology_ls$ce_subtype_patterns_ls$ROI)) {
    ontology_ls$ce_subtype_patterns_ls$ROI
  } else {
    "\\b(?:roi|bcr)\\b|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio"
  }
  
  # 4. Internal normalization & safe string helpers
  clean_na_low <- function(x_chr) {
    dplyr::na_if(stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x_chr), ""))), "")
  }
  
  norm_horiz_vec <- function(x_chr) {
    h <- clean_na_low(x_chr) %>%
      stringr::str_replace_all("(\\d)\\s*[- ]?\\s*(?:years?|yrs?)\\b", "\\1-year") %>%
      stringr::str_replace_all("(\\d)\\s*[- ]?\\s*(?:months?|mths?|mos?)\\b", "\\1-month") %>%
      stringr::str_replace_all("(\\d)\\s*[- ]?\\s*(?:weeks?|wks?)\\b", "\\1-week") %>%
      stringr::str_replace_all("\\s+", "-")
    dplyr::case_when(
      h == "12-month" ~ "1-year",
      h == "24-month" ~ "2-year",
      h == "36-month" ~ "3-year",
      h == "60-month" ~ "5-year",
      TRUE ~ h
    )
  }
  
  safe_fixed_detect <- function(txt_chr, pat_chr) {
    out_lgl <- rep(FALSE, length(txt_chr))
    ok_lgl  <- !is.na(txt_chr) & !is.na(pat_chr) & nzchar(txt_chr) & nzchar(pat_chr)
    if (any(ok_lgl)) {
      out_lgl[ok_lgl] <- stringr::str_detect(
        txt_chr[ok_lgl],
        stringr::fixed(pat_chr[ok_lgl])
      )
    }
    out_lgl
  }
  
  calc_token_sim_vec <- function(a_chr, b_chr) {
    purrr::map2_dbl(a_chr, b_chr, function(x, y) {
      if (is.na(x) || is.na(y)) return(0)
      tx <- setdiff(unlist(stringr::str_split(stringr::str_replace_all(x, "[^a-z0-9]+", " "), "\\s+")), c("", stop_w_chr, as.character(1:9)))
      ty <- setdiff(unlist(stringr::str_split(stringr::str_replace_all(y, "[^a-z0-9]+", " "), "\\s+")), c("", stop_w_chr, as.character(1:9)))
      if (length(tx) == 0L || length(ty) == 0L) return(0)
      length(intersect(tx, ty)) / length(union(tx, ty))
    })
  }
  
  # 5. Candidate join, conflict rejection & composite scoring
  scored_tb <- m_keys_tb %>%
    dplyr::inner_join(ext_valid_tb, by = "Paper_id", relationship = "many-to-many") %>%
    dplyr::left_join(ext_counts_tb, by = "Paper_id") %>%
    dplyr::mutate(
      low_txt       = clean_na_low(.data$Ext_Metric_Text),
      res_subj_txt  = clean_na_low(stringr::str_remove(.data$Final_Result_Text, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\b.*$")),
      low_m_int     = clean_na_low(.data$Final_Intervention),
      low_m_comp    = clean_na_low(.data$Final_Comparator),
      low_ext_int   = clean_na_low(.data$Ext_Intervention),
      low_ext_comp  = clean_na_low(.data$Ext_Comparator),
      low_tgt_int   = clean_na_low(.data$Target_Ext_Intervention),
      low_m_horiz   = norm_horiz_vec(.data$Time_Horizon),
      low_ext_horiz = norm_horiz_vec(.data$Ext_Time_Horizon),
      low_m_meas    = clean_na_low(.data$Outcome_Measure),
      ce_st_low     = clean_na_low(.data$Cost_Effectiveness_Status),
      ext_pt_st_low = clean_na_low(.data$Ext_Point_Status),
      
      # Hard conflicts
      persp_conflict = !is.na(.data$Perspective) & !is.na(.data$Ext_Perspective) &
        stringr::str_to_lower(.data$Perspective) != stringr::str_to_lower(.data$Ext_Perspective),
      horiz_conflict = !is.na(.data$low_m_horiz) & !is.na(.data$low_ext_horiz) &
        .data$low_m_horiz != .data$low_ext_horiz,
      meas_conflict = metric_role_chr %in% c("outcome", "ce") &
        !is.na(.data$Outcome_Measure) & !is.na(.data$Ext_Outcome_Measure) &
        stringr::str_to_upper(.data$Outcome_Measure) != stringr::str_to_upper(.data$Ext_Outcome_Measure),
      
      m_ce_subtype = dplyr::case_when(
        stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(.data$Final_Result_Text, "")), inmb_re_chr) ~ "INMB",
        stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(.data$Final_Result_Text, "")), roi_re_chr)  ~ "ROI",
        TRUE ~ "ICER"
      ),
      ce_sub_conflict = metric_role_chr == "ce" & !is.na(.data$CE_Subtype) & .data$m_ce_subtype != .data$CE_Subtype,
      
      ce_pt_conflict = metric_role_chr == "ce" & (
        (!is.na(.data$target_pt_num) & !is.na(.data$Ext_Point_Estimate) &
           abs(.data$target_pt_num - .data$Ext_Point_Estimate) > pmax(5, 0.05 * abs(.data$target_pt_num))) |
          (!is.na(.data$ce_st_low) & !is.na(.data$ext_pt_st_low) &
             .data$ce_st_low %in% c("dominant", "dominated") &
             .data$ext_pt_st_low %in% c("dominant", "dominated") &
             .data$ce_st_low != .data$ext_pt_st_low) |
          (!is.na(.data$ce_st_low) & .data$ce_st_low %in% c("dominant", "dominated") & !is.na(.data$Ext_Point_Estimate)) |
          (!is.na(.data$target_pt_num) & !is.na(.data$ext_pt_st_low) & .data$ext_pt_st_low %in% c("dominant", "dominated")) |
          (!is.na(.data$target_pt_num) & !is.na(.data$Ext_CI_Lower) & !is.na(.data$Ext_CI_Upper) &
             (.data$target_pt_num < (.data$Ext_CI_Lower - 1e-6) | .data$target_pt_num > (.data$Ext_CI_Upper + 1e-6)))
      ),
      
      # Positive match signals
      ce_source_bonus = if (metric_role_chr == "ce") {
        dplyr::if_else(dplyr::coalesce(.data$Ext_Source, "") == "Summary", 3L, 0L)
      } else {
        0L
      },
      
      persp_match = !is.na(.data$Perspective) & !is.na(.data$Ext_Perspective) &
        stringr::str_to_lower(.data$Perspective) == stringr::str_to_lower(.data$Ext_Perspective),
      horiz_match = (!is.na(.data$low_m_horiz) & !is.na(.data$low_ext_horiz) &
                       .data$low_m_horiz == .data$low_ext_horiz) |
        safe_fixed_detect(.data$low_txt, .data$low_m_horiz),
      
      int_sim_direct = calc_token_sim_vec(.data$low_m_int, .data$low_ext_int),
      int_sim_res    = calc_token_sim_vec(.data$res_subj_txt, .data$low_ext_int),
      int_pts        = as.integer(round(5 * pmax(.data$int_sim_direct, .data$int_sim_res))),
      
      target_int_match = !is.na(.data$low_tgt_int) & !is.na(.data$low_ext_int) &
        .data$low_tgt_int == .data$low_ext_int,
      
      comp_sim = calc_token_sim_vec(.data$low_m_comp, .data$low_ext_comp),
      comp_pts = as.integer(round(2 * .data$comp_sim)),
      
      meas_match = metric_role_chr %in% c("outcome", "ce") & !is.na(.data$Outcome_Measure) & (
        (!is.na(.data$Ext_Outcome_Measure) &
           stringr::str_to_upper(.data$Outcome_Measure) == stringr::str_to_upper(.data$Ext_Outcome_Measure)) |
          safe_fixed_detect(.data$low_txt, .data$low_m_meas)
      ),
      
      pt_close = dplyr::case_when(
        !is.na(.data$target_pt_num) & !is.na(.data$Ext_Point_Estimate) ~
          abs(.data$target_pt_num - .data$Ext_Point_Estimate) <=
          pmax(if (metric_role_chr == "ce") 1 else 1e-4, 0.02 * abs(.data$target_pt_num)),
        metric_role_chr == "ce" & !is.na(.data$ce_st_low) & !is.na(.data$ext_pt_st_low) &
          .data$ce_st_low %in% c("dominant", "dominated") ~
          .data$ce_st_low == .data$ext_pt_st_low,
        TRUE ~ FALSE
      ),
      
      subtype_bonus = dplyr::case_when(
        metric_role_chr != "cost" ~ 0L,
        cost_priority_chr == "total_first"      & dplyr::coalesce(.data$Cost_Subtype, "") == "total"                  ~  2L,
        cost_priority_chr == "total_first"      & dplyr::coalesce(.data$Cost_Subtype, "") == "healthcare_utilisation" ~ -2L,
        cost_priority_chr == "healthcare_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "healthcare_utilisation" ~  2L,
        cost_priority_chr == "healthcare_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "total"                  ~ -2L,
        TRUE ~ 0L
      ),
      
      analysis_bonus = dplyr::if_else(
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Base_Case",
        3L,
        -4L
      ),
      
      ce_val_num = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      m_cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      m_out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      
      # Economic quadrant & ICER-ratio consistency bonus (Dominant: dC <= 0, dE > 0; Dominated: dC >= 0, dE <= 0)
      ce_consistent_bonus = dplyr::case_when(
        metric_role_chr == "cost" & !is.na(.data$Ext_Point_Estimate) &
          dplyr::coalesce(.data$ce_st_low, "") == "dominant" &
          (is.na(.data$m_out_num) | .data$m_out_num > 0) ~
          dplyr::if_else(.data$Ext_Point_Estimate <= 0, 2L, -2L),
        metric_role_chr == "cost" & !is.na(.data$Ext_Point_Estimate) &
          dplyr::coalesce(.data$ce_st_low, "") == "dominated" &
          (is.na(.data$m_out_num) | .data$m_out_num <= 0) ~
          dplyr::if_else(.data$Ext_Point_Estimate >= 0, 2L, -2L),
        metric_role_chr == "cost" & !is.na(.data$Ext_Point_Estimate) &
          !is.na(.data$ce_val_num) & .data$ce_val_num > 0 &
          !is.na(.data$m_out_num) & .data$m_out_num != 0 &
          abs((.data$Ext_Point_Estimate / .data$m_out_num) - .data$ce_val_num) <= 0.05 * .data$ce_val_num ~ 2L,
        metric_role_chr == "outcome" & !is.na(.data$Ext_Point_Estimate) &
          !is.na(.data$ce_val_num) & .data$ce_val_num > 0 &
          !is.na(.data$m_cost_num) & .data$Ext_Point_Estimate != 0 &
          abs((.data$m_cost_num / .data$Ext_Point_Estimate) - .data$ce_val_num) <= 0.05 * .data$ce_val_num ~ 2L,
        metric_role_chr == "ce" & !is.na(.data$Ext_Point_Estimate) &
          !is.na(.data$m_cost_num) & !is.na(.data$m_out_num) & .data$m_out_num != 0 &
          abs((.data$m_cost_num / .data$m_out_num) - .data$Ext_Point_Estimate) <= 0.05 * abs(.data$Ext_Point_Estimate) ~ 2L,
        TRUE ~ 0L
      ),
      
      has_ci_bonus = if (metric_role_chr == "ce") {
        4L * as.integer(!is.na(.data$Ext_CI_Lower_Status) | !is.na(.data$Ext_CI_Upper_Status))
      } else {
        as.integer(!is.na(.data$Ext_CI_Lower_Status) | !is.na(.data$Ext_CI_Upper_Status))
      },
      
      match_score = dplyr::if_else(
        .data$persp_conflict | .data$horiz_conflict | .data$meas_conflict | .data$ce_sub_conflict | .data$ce_pt_conflict,
        -999L,
        6L * as.integer(.data$pt_close) +
          4L * as.integer(.data$persp_match) +
          3L * as.integer(.data$horiz_match) +
          .data$int_pts +
          4L * as.integer(.data$target_int_match) +
          .data$comp_pts +
          3L * as.integer(.data$meas_match) +
          .data$subtype_bonus +
          .data$analysis_bonus +
          .data$ce_consistent_bonus +
          .data$has_ci_bonus +
          .data$ce_source_bonus +
          1L * as.integer(.data$.ext_n == 1L)
      ),
      
      value_sig = paste(
        round(dplyr::coalesce(.data$Ext_Point_Estimate, -999999999), 6),
        dplyr::coalesce(.data$Ext_Point_Status, "NA"),
        round(dplyr::coalesce(.data$Ext_CI_Lower, -999999999), 6),
        round(dplyr::coalesce(.data$Ext_CI_Upper, -999999999), 6),
        dplyr::coalesce(.data$Ext_CI_Lower_Status, "NA"),
        dplyr::coalesce(.data$Ext_CI_Upper_Status, "NA"),
        sep = "|"
      ),
      
      tag_prefix = dplyr::case_when(
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Sensitivity" & !is.na(.data$Ext_Intervention) ~
          paste0("[Sensitivity | ", .data$Ext_Intervention, "] "),
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Sensitivity" ~
          "[Sensitivity] ",
        !is.na(.data$Ext_Intervention) ~
          paste0("[", .data$Ext_Intervention, "] "),
        TRUE ~ ""
      ),
      
      formatted_line = paste0(.data$tag_prefix, .data$Ext_Metric_Text)
    ) %>%
    dplyr::filter(.data$match_score > 0L)
  
  if (nrow(scored_tb) == 0L) return(empty_match_tb)
  
  # 6. Select top candidate per Master row & resolve ties
  top_tb <- scored_tb %>%
    dplyr::group_by(.data$.master_row_id) %>%
    dplyr::filter(.data$match_score == max(.data$match_score)) %>%
    dplyr::summarise(
      n_distinct_top = dplyr::n_distinct(.data$value_sig),
      top_score      = .data$match_score[1L],
      first_pt       = .data$Ext_Point_Estimate[1L],
      first_pt_st    = .data$Ext_Point_Status[1L],
      first_lo       = .data$Ext_CI_Lower[1L],
      first_hi       = .data$Ext_CI_Upper[1L],
      first_lo_st    = .data$Ext_CI_Lower_Status[1L],
      first_hi_st    = .data$Ext_CI_Upper_Status[1L],
      first_ext_int  = .data$Ext_Intervention[1L],
      first_ext_src  = .data$Ext_Source[1L],
      first_ext_curr = .data$Ext_Currency[1L],
      first_line     = .data$formatted_line[1L],
      tied_lines     = paste(unique(.data$formatted_line), collapse = " || "),
      .groups        = "drop"
    ) %>%
    dplyr::mutate(
      is_tie       = .data$n_distinct_top > 1L,
      suppress_tie = .data$is_tie & (tie_policy_chr == "flag_and_leave_na"),
      Match_Confidence = dplyr::case_when(
        .data$is_tie ~ "Ambiguous_Tie",
        .data$top_score >= 10L ~ "High",
        .data$top_score >= 7L  ~ "Moderate",
        TRUE ~ "Low"
      ),
      Matched_Ext_Point_Estimate = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_pt),
      Matched_Ext_Point_Status   = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_pt_st),
      Matched_CI_Lower           = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_lo),
      Matched_CI_Upper           = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_hi),
      Matched_CI_Lower_Status    = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_lo_st),
      Matched_CI_Upper_Status    = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_hi_st),
      Matched_Ext_Intervention   = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_ext_int),
      Matched_Ext_Source         = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_ext_src),
      Matched_Ext_Currency       = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_ext_curr),
      Matched_Ext_Line           = dplyr::if_else(
        .data$is_tie,
        paste0("AMBIGUOUS_TIE: ", .data$tied_lines),
        .data$first_line
      ),
      Match_Score = .data$top_score
    ) %>%
    dplyr::select(
      ".master_row_id",
      "Matched_Ext_Point_Estimate",
      "Matched_Ext_Point_Status",
      "Matched_CI_Lower", "Matched_CI_Upper",
      "Matched_CI_Lower_Status", "Matched_CI_Upper_Status",
      "Matched_Ext_Intervention",
      "Matched_Ext_Source", "Matched_Ext_Currency",
      "Matched_Ext_Line", "Match_Score", "Match_Confidence"
    )
  
  m_tb %>%
    dplyr::select(".master_row_id") %>%
    dplyr::left_join(top_tb, by = ".master_row_id") %>%
    dplyr::mutate(
      Match_Confidence = dplyr::coalesce(.data$Match_Confidence, "Unmatched")
    )
}
make_new_data_diagnostics_ls <- function(pipe_res) {
  mci <- pipe_res$stage4_ls$master_ci_tb
  list(
    scaled_ci_issues   = validate_scaled_ci_bounds(mci),
    cost_sign_issues   = validate_cost_direction_signs(mci),
    pipe_or_tie_rows   = validate_multi_arm_and_pipe_rows(mci),
    missingness_report = validate_missing_core_fields(mci),
    conversion_flags   = pipe_res$stage4_ls$conversion_audit_tb %>%
      dplyr::filter(.data$Audit_Status != "OK" | is.na(.data$Audit_Status))
  )
}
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

make_non_aus_intl_tb <- function(data_tb) {
  country_chr <- stringr::str_to_lower(stringr::str_trim(
    dplyr::coalesce(get_optional_vec(data_tb, c("Country", "Study_Country"), "character"), "")
  ))
  curr_chr <- stringr::str_to_upper(stringr::str_trim(
    dplyr::coalesce(get_optional_vec(data_tb, c("Source_Currency", "Currency"), "character"), "")
  ))
  
  # International = any study whose Country is present and not Australia
  # (fallback to Source_Currency != "AUD" only when Country is blank)
  is_intl_lgl <- dplyr::case_when(
    nzchar(country_chr) ~ !stringr::str_detect(country_chr, "\\baustralia\\b"),
    nzchar(curr_chr)    ~ curr_chr != "AUD",
    TRUE                ~ FALSE
  )
  
  data_tb %>%
    dplyr::mutate(
      Is_International = is_intl_lgl,
      CE_Probability = dplyr::coalesce(
        get_optional_vec(., c("CE_Probability", "Prob_CE", "Probability_CE", "CE_Prob"), "numeric"),
        NA_real_
      ),
      Converted_AUD_Threshold = dplyr::coalesce(
        get_optional_vec(., c("Converted_AUD_Threshold", "Threshold_AUD", "CE_Threshold_AUD"), "numeric"),
        NA_real_
      ),
      SW_Quadrant = dplyr::coalesce(
        get_optional_vec(., c("SW_Quadrant", "SW_Quadrant_lgl"), "logical"),
        FALSE
      ),
      Cost_P_Value = dplyr::coalesce(
        get_optional_vec(., c("Cost_P_Value", "Cost_p_val", "Cost_P"), "numeric"),
        NA_real_
      ),
      Outcome_P_Value = dplyr::coalesce(
        get_optional_vec(., c("Outcome_P_Value", "Outcome_p_val", "Outcome_P"), "numeric"),
        NA_real_
      )
    )
}
make_paper_conversion_tb <- function(
    study_meta_tb,
    macro_index_tb,
    target_country_chr = "Australia",
    target_currency_chr = "AUD",
    target_price_year_int = 2024L,
    ccemg_order_chr = c("inflate_then_ppp", "ppp_then_inflate"),
    missing_recent_index_chr = c("extrapolate_cagr", "clamp_latest", "na"),
    max_extrap_years_int = 3L
) {
  ccemg_order_chr          <- match.arg(ccemg_order_chr)
  missing_recent_index_chr <- match.arg(missing_recent_index_chr)
  yr1                      <- as.integer(target_price_year_int)
  
  norm_key <- function(x) {
    stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), "")))
  }
  
  std_country <- function(x) {
    xl <- norm_key(x)
    dplyr::case_when(
      xl %in% c("au", "aus", "australia")                                                 ~ "australia",
      xl %in% c("uk", "u.k.", "gbr", "united kingdom", "england", "scotland", "wales")    ~ "united kingdom",
      xl %in% c("us", "u.s.", "usa", "u.s.a.", "united states", "united states of america") ~ "united states",
      xl %in% c("nz", "nzl", "new zealand")                                               ~ "new zealand",
      xl %in% c("ca", "can", "canada")                                                    ~ "canada",
      xl %in% c("nl", "nld", "netherlands", "the netherlands")                            ~ "netherlands",
      xl %in% c("de", "deu", "germany")                                                   ~ "germany",
      xl %in% c("se", "swe", "sweden")                                                    ~ "sweden",
      xl %in% c("no", "nor", "norway")                                                    ~ "norway",
      xl %in% c("dk", "dnk", "denmark")                                                   ~ "denmark",
      xl %in% c("ch", "che", "switzerland")                                               ~ "switzerland",
      xl %in% c("jp", "jpn", "japan")                                                     ~ "japan",
      xl %in% c("sg", "sgp", "singapore")                                                 ~ "singapore",
      xl %in% c("hk", "hkg", "hong kong")                                                 ~ "hong kong",
      TRUE ~ xl
    )
  }
  
  idx_tb <- macro_index_tb %>%
    dplyr::mutate(
      .ctry_key           = std_country(.data$Country),
      .curr_key           = stringr::str_to_upper(stringr::str_squish(as.character(.data$Currency_Code))),
      Year                = suppressWarnings(as.integer(.data$Year)),
      Health_Price_Index  = suppressWarnings(as.numeric(.data$Health_Price_Index)),
      General_Price_Index = suppressWarnings(as.numeric(.data$General_Price_Index)),
      Health_PPP          = suppressWarnings(as.numeric(.data$Health_PPP)),
      General_PPP         = suppressWarnings(as.numeric(.data$General_PPP))
    )
  
  tgt_key  <- std_country(target_country_chr)
  tgt_ctry <- idx_tb %>% dplyr::filter(.data$.ctry_key == tgt_key)
  if (nrow(tgt_ctry) == 0L) {
    stop(sprintf("Target country '%s' not found in macro_index_tb.", target_country_chr))
  }
  
  # Pull a country's full time series (matches Country first, else unique non-EUR currency)
  get_ctry_series <- function(ctry_key, curr_key) {
    sub <- idx_tb[idx_tb$.ctry_key == ctry_key, , drop = FALSE]
    if (nrow(sub) >= 1L) return(sub)
    if (nzchar(curr_key) && curr_key != "EUR") {
      sub2 <- idx_tb[idx_tb$.curr_key == curr_key, , drop = FALSE]
      if (dplyr::n_distinct(sub2$.ctry_key) == 1L) return(sub2)
    }
    idx_tb[0L, , drop = FALSE]
  }
  
  # Resolve a single year from ONE series column, with optional recent-year lag handling
  resolve_year_val <- function(ctry_df, col_nm, yr_int, allow_cagr_lgl = TRUE) {
    if (nrow(ctry_df) == 0L || is.na(yr_int) || !(col_nm %in% names(ctry_df))) {
      return(list(val = NA_real_, status = "Missing"))
    }
    valid <- ctry_df[!is.na(ctry_df[[col_nm]]) & ctry_df[[col_nm]] > 0, c("Year", col_nm), drop = FALSE]
    if (nrow(valid) == 0L) return(list(val = NA_real_, status = "Missing"))
    valid <- valid[order(valid$Year), , drop = FALSE]
    
    exact <- valid[valid$Year == yr_int, , drop = FALSE]
    if (nrow(exact) >= 1L) {
      return(list(val = exact[[col_nm]][1L], status = "Observed"))
    }
    
    # Publication-lag handling only for years strictly AFTER the latest observed year
    y_max <- max(valid$Year)
    gap   <- yr_int - y_max
    if (gap <= 0L || gap > max_extrap_years_int || missing_recent_index_chr == "na") {
      return(list(val = NA_real_, status = "Missing"))
    }
    
    v_max <- valid[[col_nm]][valid$Year == y_max][1L]
    if (missing_recent_index_chr == "clamp_latest" || !isTRUE(allow_cagr_lgl) || nrow(valid) < 2L) {
      return(list(val = v_max, status = sprintf("Clamped_%dyr_From_%d", gap, y_max)))
    }
    
    # Trailing 2-year (or 1-year) CAGR, bounded safely to [-2%, +12%] per year
    anchor_cands <- valid$Year[valid$Year <= (y_max - 1L) & valid$Year >= (y_max - 2L)]
    y_prev       <- if (length(anchor_cands) > 0L) min(anchor_cands) else max(valid$Year[valid$Year < y_max])
    v_prev       <- valid[[col_nm]][valid$Year == y_prev][1L]
    cagr         <- (v_max / v_prev)^(1 / (y_max - y_prev)) - 1
    cagr_capped  <- min(max(cagr, -0.02), 0.12)
    
    list(
      val    = v_max * (1 + cagr_capped)^gap,
      status = sprintf("Projected_%dyr_CAGR_From_%d", gap, y_max)
    )
  }
  
  # Same-series price ratio (t0 -> t1): both endpoints MUST come from the same index column
  resolve_pi_ratio <- function(ctry_df, yr_from, yr_to, track_prefix) {
    if (is.na(yr_from) || is.na(yr_to)) return(list(ratio = NA_real_, fb = NA, status = "Missing"))
    if (yr_from == yr_to) return(list(ratio = 1, fb = FALSE, status = "Same_Year"))
    
    pi_cols <- if (track_prefix == "Health") c("Health_Price_Index", "General_Price_Index") else "General_Price_Index"
    for (col_nm in pi_cols) {
      v_from <- resolve_year_val(ctry_df, col_nm, yr_from, allow_cagr_lgl = TRUE)
      v_to   <- resolve_year_val(ctry_df, col_nm, yr_to,   allow_cagr_lgl = TRUE)
      if (!is.na(v_from$val) && !is.na(v_to$val)) {
        st <- if (v_from$status == "Observed" && v_to$status == "Observed") {
          "Observed"
        } else {
          paste(unique(setdiff(c(v_from$status, v_to$status), "Observed")), collapse = "; ")
        }
        return(list(
          ratio  = v_to$val / v_from$val, # > 1 inflates older years; < 1 deflates 2025/2026 to 2024
          fb     = (track_prefix == "Health" && col_nm == "General_Price_Index"),
          status = st
        ))
      }
    }
    list(ratio = NA_real_, fb = NA, status = "Missing")
  }
  
  # Same-series PPP ratio at year yr_ppp: both source and target MUST come from the same PPP column
  resolve_ppp_ratio <- function(src_df, tgt_df, yr_ppp, same_curr_lgl, track_prefix) {
    if (isTRUE(same_curr_lgl)) return(list(ratio = 1, fb = FALSE, status = "Same_Currency"))
    ppp_cols <- if (track_prefix == "Health") c("Health_PPP", "General_PPP") else "General_PPP"
    for (col_nm in ppp_cols) {
      s_p <- resolve_year_val(src_df, col_nm, yr_ppp, allow_cagr_lgl = FALSE) # never CAGR-extrapolate PPPs; clamp only
      t_p <- resolve_year_val(tgt_df, col_nm, yr_ppp, allow_cagr_lgl = FALSE)
      if (!is.na(s_p$val) && !is.na(t_p$val)) {
        st <- if (s_p$status == "Observed" && t_p$status == "Observed") {
          "Observed"
        } else {
          paste(unique(setdiff(c(s_p$status, t_p$status), "Observed")), collapse = "; ")
        }
        return(list(
          ratio  = t_p$val / s_p$val,
          fb     = (track_prefix == "Health" && col_nm == "General_PPP"),
          status = st
        ))
      }
    }
    list(ratio = NA_real_, fb = NA, status = "Missing")
  }
  
  compute_track_ls <- function(src_df, tgt_df, yr0, yr1, same_curr_lgl, track_prefix) {
    # Order 1 (CCEMG preferred): Inflate/Deflate in source country (yr0 -> yr1), then PPP at yr1 (2024)
    pi1  <- resolve_pi_ratio(src_df, yr0, yr1, track_prefix)
    ppp1 <- resolve_ppp_ratio(src_df, tgt_df, yr1, same_curr_lgl, track_prefix)
    can1 <- !is.na(pi1$ratio) && !is.na(ppp1$ratio)
    
    # Order 2 fallback: PPP at yr0, then Inflate/Deflate in target country (yr0 -> yr1)
    ppp2 <- resolve_ppp_ratio(src_df, tgt_df, yr0, same_curr_lgl, track_prefix)
    pi2  <- resolve_pi_ratio(tgt_df, yr0, yr1, track_prefix)
    can2 <- !is.na(pi2$ratio) && !is.na(ppp2$ratio)
    
    use1 <- (ccemg_order_chr == "inflate_then_ppp" && can1) ||
      (ccemg_order_chr == "ppp_then_inflate" && !can2 && can1)
    
    if (use1) {
      st_parts <- unique(setdiff(c(pi1$status, ppp1$status), c("Observed", "Same_Year", "Same_Currency")))
      return(list(
        cpi      = pi1$ratio,
        ppp      = ppp1$ratio,
        comb     = pi1$ratio * ppp1$ratio,
        method   = "inflate_then_ppp",
        fallback = isTRUE(pi1$fb) || isTRUE(ppp1$fb),
        status   = if (length(st_parts) == 0L) "Observed" else paste(st_parts, collapse = "; ")
      ))
    }
    if (can2) {
      st_parts <- unique(setdiff(c(pi2$status, ppp2$status), c("Observed", "Same_Year", "Same_Currency")))
      return(list(
        cpi      = pi2$ratio,
        ppp      = ppp2$ratio,
        comb     = pi2$ratio * ppp2$ratio,
        method   = "ppp_then_inflate",
        fallback = isTRUE(pi2$fb) || isTRUE(ppp2$fb),
        status   = if (length(st_parts) == 0L) "Observed" else paste(st_parts, collapse = "; ")
      ))
    }
    list(cpi = NA_real_, ppp = NA_real_, comb = NA_real_, method = NA_character_, fallback = NA, status = "Missing")
  }
  
  meta_tb <- study_meta_tb %>%
    dplyr::mutate(
      Paper_id          = as.character(.data$Paper_id),
      Country           = if ("Country" %in% names(study_meta_tb)) as.character(.data$Country) else NA_character_,
      Source_Currency   = if ("Source_Currency" %in% names(study_meta_tb)) stringr::str_to_upper(as.character(.data$Source_Currency)) else NA_character_,
      Source_Price_Year = suppressWarnings(as.integer(.data$Source_Price_Year))
    ) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  
  rows_ls <- lapply(seq_len(nrow(meta_tb)), function(i) {
    pid      <- meta_tb$Paper_id[i]
    ctry_raw <- meta_tb$Country[i]
    ctry_key <- std_country(ctry_raw)
    curr_key <- dplyr::coalesce(meta_tb$Source_Currency[i], "")
    yr0      <- meta_tb$Source_Price_Year[i]
    
    src_df <- get_ctry_series(ctry_key, curr_key)
    resolved_curr <- dplyr::coalesce(
      if (nzchar(curr_key)) curr_key else NA_character_,
      if (nrow(src_df) > 0L) stats::na.omit(src_df$.curr_key)[1L] else NA_character_
    )
    same_curr <- !is.na(resolved_curr) && resolved_curr == stringr::str_to_upper(target_currency_chr)
    
    hc_ls  <- compute_track_ls(src_df, tgt_ctry, yr0, yr1, same_curr, "Health")
    gen_ls <- compute_track_ls(src_df, tgt_ctry, yr0, yr1, same_curr, "General")
    
    adj_dir <- dplyr::case_when(
      is.na(yr0) ~ NA_character_,
      yr0 < yr1  ~ "Inflate",
      yr0 > yr1  ~ "Deflate",
      TRUE       ~ "Same_Year"
    )
    
    tibble::tibble(
      Paper_id                  = pid,
      Country                   = ctry_raw,
      Source_Currency           = resolved_curr,
      Source_Price_Year         = yr0,
      Target_Currency           = target_currency_chr,
      Target_Price_Year         = yr1,
      Adjustment_Direction      = adj_dir,
      Health_CPI_Factor         = round(hc_ls$cpi, 5L),
      Health_PPP_Factor         = round(hc_ls$ppp, 5L),
      Health_Combined_Factor    = round(hc_ls$comb, 5L),
      Health_Index_Fallback_Lgl = hc_ls$fallback,
      Health_Index_Status       = hc_ls$status,
      General_CPI_Factor        = round(gen_ls$cpi, 5L),
      General_PPP_Factor        = round(gen_ls$ppp, 5L),
      General_Combined_Factor   = round(gen_ls$comb, 5L),
      General_Index_Status      = gen_ls$status,
      CCEMG_Method              = dplyr::coalesce(hc_ls$method, gen_ls$method)
    )
  })
  
  dplyr::bind_rows(rows_ls)
}
make_paper_metadata_tb <- function(
    extended_tb,
    summary_tb
) {
  extended_tb %>%
    dplyr::transmute(
      Paper_id = paper_id,
      Author_Year,
      Country,
      Population_Extract = `Population extract`,
      Diagnosis,
      Setting_Category,
      Study_Design = `Study design (Cleaned)`,
      Intervention_Category_Raw = Intervention_Category
    ) %>%
    dplyr::mutate(
      .cat_ls = purrr::map(
        Intervention_Category_Raw,
        get_intervention_category_components
      ),
      Intervention_Category    = purrr::map_chr(.cat_ls, "Intervention_Category"),
      Intervention_Subcategory = purrr::map_chr(.cat_ls, "Intervention_Subcategory")
    ) %>%
    dplyr::select(-.cat_ls) %>%
    dplyr::left_join(
      summary_tb %>%
        dplyr::group_by(Paper_id) %>%
        dplyr::summarise(
          Quality = dplyr::first(stats::na.omit(Quality)),
          .groups = "drop"
        ),
      by = "Paper_id"
    )
}
make_pf_summary_level_tb <- function(data_tb, grp_cols_chr) {
  stopifnot(is.data.frame(data_tb), length(grp_cols_chr) >= 1L)
  
  work_tb <- data_tb %>%
    dplyr::mutate(
      .pf_cat = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_PF_Category", "character")), ""),
        "Unspecified"
      ),
      .sub_cat = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_SPT_Code", "character")), ""),
        "None / NA"
      ),
      .intervention = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Intervention_Rich", "character")), ""),
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Class_Intervention_Desc", "character")), ""),
        dplyr::na_if(stringr::str_squish(get_vec_typed(., "Final_Intervention", "character")), ""),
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
      
      # Significant cost changes only when CI bounds lie strictly on one side of 0
      .cost_saving_lgl = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) &
        (.data$.cost_lo < 0) & (.data$.cost_hi < 0),
      .cost_inc_lgl = !is.na(.data$.cost_lo) & !is.na(.data$.cost_hi) &
        (.data$.cost_lo > 0) & (.data$.cost_hi > 0),
      .cost_unc_lgl = !.data$.cost_saving_lgl & !.data$.cost_inc_lgl,
      
      # Significant outcome changes only when CI bounds lie strictly on one side of 0
      .out_pos_lgl = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) &
        (.data$.out_lo > 0) & (.data$.out_hi > 0),
      .out_neg_lgl = !is.na(.data$.out_lo) & !is.na(.data$.out_hi) &
        (.data$.out_lo < 0) & (.data$.out_hi < 0),
      .out_unc_lgl = !.data$.out_pos_lgl & !.data$.out_neg_lgl,
      
      # Cost-effectiveness counts
      .ce_unc_lgl = stringr::str_detect(.data$.ce_class, stringr::regex("uncertain", ignore_case = TRUE)),
      .ce_yes_lgl = !.data$.ce_unc_lgl &
        (stringr::str_detect(.data$.ce_class, "^CE(\\s|$|\\()") | (.data$.ce_class == "Marginally CE")),
      .ce_no_lgl  = !.data$.ce_unc_lgl & !.data$.ce_yes_lgl &
        stringr::str_detect(.data$.ce_class, "^Not CE")
    )
  
  col_map_chr <- c(
    PF_Category  = ".pf_cat",
    Sub_Category = ".sub_cat",
    Intervention = ".intervention"
  )
  grp_internal_chr <- unname(col_map_chr[grp_cols_chr])
  if (any(is.na(grp_internal_chr))) {
    stop("Unsupported group column(s): ", paste(grp_cols_chr[is.na(grp_internal_chr)], collapse = ", "), call. = FALSE)
  }
  
  out_tb <- work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_internal_chr))) %>%
    dplyr::summarise(
      Comparisons              = dplyr::n(),
      Papers            = dplyr::n_distinct(stats::na.omit(get_vec_typed(dplyr::cur_data_all(), "Paper_id", "character"))),
      `Cost saving`       = sum(.data$.cost_saving_lgl, na.rm = TRUE),
      `Cost increasing`   = sum(.data$.cost_inc_lgl, na.rm = TRUE),
      `Uncertain cost impacts`   = sum(.data$.cost_unc_lgl, na.rm = TRUE),
      `Positive outcomes`  = sum(.data$.out_pos_lgl, na.rm = TRUE),
      `Negating outcomes`  = sum(.data$.out_neg_lgl, na.rm = TRUE),
      `Uncertain outcomes` = sum(.data$.out_unc_lgl, na.rm = TRUE),
      `Cost-effective`                = sum(.data$.ce_yes_lgl, na.rm = TRUE),
      `Not cost-effective`            = sum(.data$.ce_no_lgl, na.rm = TRUE),
      `Uncertain cost-effectiveness`      = sum(.data$.ce_unc_lgl, na.rm = TRUE),
      .groups             = "drop"
    )
  
  for (i in seq_along(grp_cols_chr)) {
    names(out_tb)[names(out_tb) == grp_internal_chr[i]] <- grp_cols_chr[i]
  }
  
  out_tb %>%
    dplyr::arrange(dplyr::desc(.data$Papers), dplyr::across(dplyr::all_of(grp_cols_chr)))
}
make_pooled_ce_analysis_ls <- function(ingested_ls, cohort_ce_ls, export_outputs_1L_lgl = TRUE) {
  paths_ls <- ingested_ls[["paths_ls"]]
  
  # 1. Harmonize & filter both cohorts in a single canonical pass
  aus_harm_tb <- cohort_ce_ls[["aus"]][["classified_tb"]] %>%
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
  
  intl_filt_tb <- cohort_ce_ls[["intl"]][["classified_tb"]] %>%
    update_to_filter_intl() %>%
    transform_to_harmonize_pf_taxonomy() %>%
    dplyr::mutate(Cohort = "International")
  
  pooled_tb <- dplyr::bind_rows(aus_harm_tb, intl_filt_tb)
  
  # 2. All-Quality Summaries & Side-by-Side Tables
  cfg_pooled_ls <- make_vc_pipeline_config_ls(
    batch_id_1L_chr         = "pooled_aus_intl_2024aud",
    input_dir_1L_chr        = paths_ls[["input_dir_1L"]],
    output_dir_1L_chr       = paths_ls[["pooled_out_dir_1L"]],
    file_names_chr          = c(summary = "pooled_in_memory", extended = "pooled_in_memory"),
    sheet_names_chr         = c(summary = NA_character_, extended = NA_character_),
    macro_cache_path_1L_chr = paths_ls[["macro_cache_1L"]]
  )
  summary_pooled_tb <- make_ce_summary_tb(pooled_tb)
  pf_aus_ls         <- make_all_pf_summaries_ls(aus_harm_tb)
  pf_intl_ls        <- make_all_pf_summaries_ls(intl_filt_tb)
  pf_pooled_ls      <- make_all_pf_summaries_ls(pooled_tb)
  
  sbs_ls <- list(
    side_by_side_by_pf_cat    = make_side_by_side_pf_tb(pf_aus_ls[["by_pf_cat"]],    pf_intl_ls[["by_pf_cat"]],    pf_pooled_ls[["by_pf_cat"]],    c("PF_Category")),
    side_by_side_by_pf_subcat = make_side_by_side_pf_tb(pf_aus_ls[["by_pf_subcat"]], pf_intl_ls[["by_pf_subcat"]], pf_pooled_ls[["by_pf_subcat"]], c("PF_Category", "Sub_Category"))
  )
  
  # 3. High-Quality ('H') Filter & Single-Pass Intervention_Description_Code Coding
  intl_code_lookup_tb <- ingested_ls[["intl_summary_tb"]] %>%
    dplyr::mutate(
      .summary_row_id               = dplyr::row_number(),
      .paper_id_chk                 = stringr::str_squish(as.character(.data[["paper_id"]])),
      Intervention_Description_Code = transform_to_normalized_inter_desc_code(.data[["Intervention description code"]])
    ) %>%
    dplyr::select(".summary_row_id", ".paper_id_chk", "Intervention_Description_Code")
  
  intl_hq_coded_tb <- intl_filt_tb %>%
    dplyr::filter(get_high_quality_lgl(.data[["Quality"]])) %>%
    dplyr::select(-dplyr::any_of(c("Intervention_Description_Code", ".paper_id_chk"))) %>%
    dplyr::left_join(intl_code_lookup_tb, by = ".summary_row_id")
  
  stopifnot(all(intl_hq_coded_tb[["Paper_id"]] == intl_hq_coded_tb[[".paper_id_chk"]], na.rm = TRUE))
  intl_hq_coded_tb <- intl_hq_coded_tb %>%
    dplyr::select(-".paper_id_chk") %>%
    dplyr::filter(dplyr::coalesce(.data[["Intervention_Description_Code"]], "") != "Neuromodulation")
  
  aus_hq_coded_tb <- aus_harm_tb %>%
    dplyr::filter(get_high_quality_lgl(.data[["Quality"]])) %>%
    dplyr::mutate(
      Intervention_Description_Code = transform_aus_inter_descriptions(
        final_inter_chr = .data[["Final_Intervention"]],
        pf_cat_chr      = .data[["Class_PF_Category"]],
        spt_code_chr    = .data[["Class_SPT_Code"]]
      )
    )
  
  pooled_hq_coded_tb <- dplyr::bind_rows(aus_hq_coded_tb, intl_hq_coded_tb)
  
  # 4. High-Quality Divergence Tables (Computed Once After Both Cohorts Are Coded)
  pf_aus_hq_ls        <- make_all_pf_summaries_ls(aus_hq_coded_tb)
  pf_intl_hq_ls       <- make_all_pf_summaries_ls(intl_hq_coded_tb)
  pf_pooled_hq_ls     <- make_all_pf_summaries_ls(pooled_hq_coded_tb)
  pf_aus_tok_hq_ls    <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(aus_hq_coded_tb))
  pf_intl_tok_hq_ls   <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(intl_hq_coded_tb))
  pf_pooled_tok_hq_ls <- make_all_pf_summaries_ls(transform_to_expand_pf_tokens(pooled_hq_coded_tb))
  
  hq_div_ls <- list(
    divergence_by_pf_cat               = make_hq_divergence_pf_tb(pf_aus_hq_ls[["by_pf_cat"]],    pf_intl_hq_ls[["by_pf_cat"]],    pf_pooled_hq_ls[["by_pf_cat"]],    c("PF_Category")),
    divergence_by_pf_subcat            = make_hq_divergence_pf_tb(pf_aus_hq_ls[["by_pf_subcat"]], pf_intl_hq_ls[["by_pf_subcat"]], pf_pooled_hq_ls[["by_pf_subcat"]], c("PF_Category", "Sub_Category")),
    divergence_by_pf_domain_tokens     = make_hq_divergence_pf_tb(pf_aus_tok_hq_ls[["by_pf_cat"]], pf_intl_tok_hq_ls[["by_pf_cat"]], pf_pooled_tok_hq_ls[["by_pf_cat"]], c("PF_Category")),
    by_intervention_code               = make_hq_divergence_pf_tb(
      make_grouped_ce_summary_tb(aus_hq_coded_tb,    "Intervention_Description_Code"),
      make_grouped_ce_summary_tb(intl_hq_coded_tb,   "Intervention_Description_Code"),
      make_grouped_ce_summary_tb(pooled_hq_coded_tb, "Intervention_Description_Code"),
      c("Intervention_Description_Code")
    ),
    by_pf_cat_x_intervention_code      = make_hq_divergence_pf_tb(
      make_grouped_ce_summary_tb(aus_hq_coded_tb,    c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(intl_hq_coded_tb,   c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(pooled_hq_coded_tb, c("PF_Category", "Intervention_Description_Code")),
      c("PF_Category", "Intervention_Description_Code")
    ),
    by_pf_domain_x_intervention_code   = make_hq_divergence_pf_tb(
      make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(aus_hq_coded_tb),    c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(intl_hq_coded_tb),   c("PF_Category", "Intervention_Description_Code")),
      make_grouped_ce_summary_tb(transform_to_expand_pf_tokens(pooled_hq_coded_tb), c("PF_Category", "Intervention_Description_Code")),
      c("PF_Category", "Intervention_Description_Code")
    )
  )
  
  # 5. Paper-Level Robustness Check & Retention Summary
  paper_level_hq_tb <- pooled_hq_coded_tb %>%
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
  
  retention_tb <- tibble::tibble(
    Cohort                  = c("Australia", "International", "Pooled"),
    All_Quality_Papers      = c(dplyr::n_distinct(aus_harm_tb[["Paper_id"]]), dplyr::n_distinct(intl_filt_tb[["Paper_id"]]), dplyr::n_distinct(pooled_tb[["Paper_id"]])),
    All_Quality_Comparisons = c(nrow(aus_harm_tb), nrow(intl_filt_tb), nrow(pooled_tb)),
    HQ_Papers               = c(dplyr::n_distinct(aus_hq_coded_tb[["Paper_id"]]), dplyr::n_distinct(intl_hq_coded_tb[["Paper_id"]]), dplyr::n_distinct(pooled_hq_coded_tb[["Paper_id"]])),
    HQ_Comparisons          = c(nrow(aus_hq_coded_tb), nrow(intl_hq_coded_tb), nrow(pooled_hq_coded_tb))
  )
  
  cfg_pooled_hq_ls <- cfg_pooled_ls
  cfg_pooled_hq_ls[["batch_id_1L_chr"]] <- "pooled_aus_intl_hq_2024aud"
  summary_pooled_hq_tb <- make_ce_summary_tb(pooled_hq_coded_tb)
  
  if (export_outputs_1L_lgl) {
    out_dir_1L <- paths_ls[["pooled_out_dir_1L"]]
    # Filtered International re-export (once)
    write_vc_pipeline_outputs(intl_filt_tb, make_ce_summary_tb(intl_filt_tb), cohort_ce_ls[["intl"]][["cfg_ls"]])
    # Pooled All-Quality & High-Quality HTML reports (once each)
    write_vc_pipeline_outputs(pooled_tb,          summary_pooled_tb,    cfg_pooled_ls)
    write_vc_pipeline_outputs(pooled_hq_coded_tb, summary_pooled_hq_tb, cfg_pooled_hq_ls)
    # Consolidated CSV exports
    write_named_csv_ls(sbs_ls,    out_dir_1L, prefix_1L = cfg_pooled_ls[["batch_id_1L_chr"]])
    write_named_csv_ls(hq_div_ls, out_dir_1L, prefix_1L = "pooled_aus_intl_hq")
    # Interactive Intervention-Code Divergence HTML
    write_hq_inter_divergence_html(
      hq_div_ls,
      file.path(out_dir_1L, "pooled_aus_intl_hq_pf_x_intervention_code_divergence.html")
    )
  }
  
  list(
    all_quality = list(
      cfg_ls          = cfg_pooled_ls,
      aus_tb          = aus_harm_tb,
      intl_tb         = intl_filt_tb,
      pooled_tb       = pooled_tb,
      summary_tb      = summary_pooled_tb,
      pf_summaries_ls = list(aus = pf_aus_ls, intl = pf_intl_ls, pooled = pf_pooled_ls),
      side_by_side_ls = sbs_ls
    ),
    high_quality = list(
      cfg_ls          = cfg_pooled_hq_ls,
      aus_coded_tb    = aus_hq_coded_tb,
      intl_coded_tb   = intl_hq_coded_tb,
      pooled_coded_tb = pooled_hq_coded_tb,
      summary_tb      = summary_pooled_hq_tb,
      retention_tb    = retention_tb,
      pf_summaries_ls = list(aus = pf_aus_hq_ls, intl = pf_intl_hq_ls, pooled = pf_pooled_hq_ls),
      divergence_ls   = hq_div_ls,
      paper_level_tb  = paper_level_hq_tb
    )
  )
}
make_ppp_cpi_harmonised_ls <- function(
    he_pipe_ls,
    paper_conversion_tb = NULL,
    extraction_scope_chr = NULL,
    target_currency_chr = "AUD",
    target_price_year_int = 2024L,
    preserve_reviewer_conversions_lgl = TRUE,
    adjust_unconverted_costs_lgl = TRUE,
    adjust_unconverted_ce_lgl = FALSE,
    adjust_ce_ci_backfill_lgl = TRUE,
    decompose_societal_lgl = TRUE,
    allow_empirical_cross_currency_lgl = FALSE,
    min_cpi_same_curr_dbl = 0.85,
    max_cpi_same_curr_dbl = 1.80,
    max_rel_spread_dbl = 0.02,
    same_scale_tol_dbl = 0.01,
    soft_audit_tol_dbl = 0.10,
    implausible_audit_tol_dbl = 0.25
) {
  if (is.null(extraction_scope_chr)) {
    extraction_scope_chr <- if (!is.null(he_pipe_ls$kpi_tb) && "Extraction_Scope" %in% names(he_pipe_ls$kpi_tb)) {
      as.character(he_pipe_ls$kpi_tb$Extraction_Scope[1L])
    } else {
      "full"
    }
  }
  extraction_scope_chr <- match.arg(extraction_scope_chr, c("full", "ce_only"))
  is_full <- identical(extraction_scope_chr, "full")
  
  if (!is_full) {
    adjust_unconverted_costs_lgl <- FALSE
    decompose_societal_lgl       <- FALSE
  }
  
  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id)
    )
  
  n_rows   <- nrow(m_tb)
  res_col  <- intersect(c("Final_Result_Text", "Result_Text", "CE_Result_Text"), names(m_tb))[1L]
  ctry_col <- intersect(c("Country", "Study_Country", "Setting_Country"), names(m_tb))[1L]
  int_col  <- intersect(c("Final_Intervention", "Intervention"), names(m_tb))[1L]
  comp_col <- intersect(c("Final_Comparator", "Comparator"), names(m_tb))[1L]
  
  res_txt  <- if (!is.na(res_col))  as.character(m_tb[[res_col]])  else rep(NA_character_, n_rows)
  ctry_vec <- if (!is.na(ctry_col)) as.character(m_tb[[ctry_col]]) else rep(NA_character_, n_rows)
  
  norm_str  <- function(x) stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), "")))
  strip_tag <- function(x) stringr::str_squish(stringr::str_remove(dplyr::coalesce(as.character(x), ""), "^\\[[^\\]]+\\]\\s*"))
  canon_curr <- function(x) {
    v <- stringr::str_to_upper(stringr::str_squish(as.character(x)))
    v <- stringr::str_remove(v, "_BARE_DOLLAR$")
    dplyr::if_else(is.na(v) | !nzchar(v) | v %in% c("NA", "UNKNOWN", "NR"), NA_character_, v)
  }
  is_dimensionless_ce <- function(x) {
    stringr::str_detect(
      norm_str(x),
      "\\b(?:roi|bcr|return\\s+on\\s+investment|benefit[-\\s]?cost\\s+ratio|probability\\s+of\\s+cost)\\b"
    )
  }
  append_flag <- function(existing, new_flag) {
    if (is.na(existing) || !nzchar(existing)) return(new_flag)
    parts <- unique(c(unlist(stringr::str_split(existing, ";\\s*")), new_flag))
    paste(parts[nzchar(parts)], collapse = "; ")
  }
  remove_flag <- function(existing, drop_flag) {
    if (is.na(existing) || !nzchar(existing)) return(NA_character_)
    parts <- setdiff(unlist(stringr::str_split(existing, ";\\s*")), drop_flag)
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) NA_character_ else paste(parts, collapse = "; ")
  }
  get_rel_round_uncert <- function(x) {
    if (is.na(x) || x == 0) return(0)
    ax <- abs(x)
    s  <- format(signif(ax, 12L), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    if (stringr::str_detect(s, "\\.")) {
      dec      <- nchar(stringr::str_remove(s, "^[^.]*\\."))
      half_ulp <- 0.5 * 10^(-dec)
    } else {
      tz       <- nchar(stringr::str_extract(s, "0*$"))
      half_ulp <- if (tz >= 1L && (nchar(s) - tz) <= 2L) 0.5 * 10^tz else 0.5
    }
    half_ulp / ax
  }
  
  audit_reviewer_factor <- function(rev_ratio, f_track, f_alt, same_curr_lgl, extra_tol = 0) {
    if (is.na(rev_ratio)) {
      return(list(status = NA_character_, flag = NA_character_, rel_diff = NA_real_, reason = NA_character_))
    }
    if (rev_ratio <= 0) {
      return(list(
        status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
        rel_diff = NA_real_, reason = sprintf("Sign flip between Master and Extended (ratio = %.3f)", rev_ratio)
      ))
    }
    
    extra_tol <- dplyr::coalesce(as.numeric(extra_tol), 0)
    refs      <- stats::na.omit(c(f_track, f_alt))
    
    if (length(refs) > 0L) {
      diffs          <- abs(rev_ratio - refs) / refs
      min_diff       <- min(diffs)
      best_ref       <- refs[which.min(diffs)]
      wrong_dir_infl <- same_curr_lgl && (best_ref > 1.02) && (rev_ratio < 0.99)
      wrong_dir_defl <- same_curr_lgl && (best_ref < 0.98) && (rev_ratio > 1.01)
      
      if (wrong_dir_infl || wrong_dir_defl) {
        return(list(
          status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
          rel_diff = round(min_diff, 4L),
          reason = if (wrong_dir_infl) {
            sprintf("Deflated (%.3f) despite positive official inflation (%.3f)", rev_ratio, best_ref)
          } else {
            sprintf("Inflated (%.3f) despite post-target price year requiring deflation (%.3f)", rev_ratio, best_ref)
          }
        ))
      }
      if (min_diff > (implausible_audit_tol_dbl + extra_tol)) {
        return(list(
          status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
          rel_diff = round(min_diff, 4L),
          reason = sprintf("Implied %.3f vs nearest official %.3f (%+.1f%%)", rev_ratio, best_ref, 100 * (rev_ratio / best_ref - 1))
        ))
      }
      if (min_diff > (soft_audit_tol_dbl + extra_tol)) {
        return(list(
          status = "Minor_Source_Diff", flag = "REVIEWER_CONVERSION_SOURCE_DIFF",
          rel_diff = round(min_diff, 4L),
          reason = sprintf("Implied %.3f vs nearest official %.3f (%+.1f%%; likely index/FX source difference)", rev_ratio, best_ref, 100 * (rev_ratio / best_ref - 1))
        ))
      }
      return(list(
        status = "Aligned_With_Official", flag = NA_character_,
        rel_diff = round(min_diff, 4L),
        reason = sprintf("Aligned (implied %.3f vs official %.3f)", rev_ratio, best_ref)
      ))
    }
    
    if (same_curr_lgl && (rev_ratio < 0.85 || rev_ratio > 2.50)) {
      return(list(
        status = "Implausible_Conversion", flag = "REVIEWER_CONVERSION_IMPLAUSIBLE",
        rel_diff = NA_real_,
        reason = sprintf("Same-currency implied factor %.3f outside plausible bounds [0.85, 2.50]", rev_ratio)
      ))
    }
    list(status = "No_Official_Benchmark", flag = NA_character_, rel_diff = NA_real_, reason = "No official benchmark available")
  }
  
  # 1. Detect and canonicalise source currency per paper
  ext_cost_txt_vec <- if ("Matched_Cost_Ext_Text" %in% names(m_tb)) as.character(m_tb$Matched_Cost_Ext_Text) else rep(NA_character_, n_rows)
  ext_ce_txt_vec   <- if ("Matched_CE_Ext_Text" %in% names(m_tb))   as.character(m_tb$Matched_CE_Ext_Text)   else rep(NA_character_, n_rows)
  
  row_src_curr <- canon_curr(dplyr::coalesce(
    get_canonical_currency_chr(get_currency_code(ext_cost_txt_vec, country_chr = ctry_vec)),
    get_canonical_currency_chr(get_currency_code(ext_ce_txt_vec, country_chr = ctry_vec))
  ))
  
  paper_curr_tb <- tibble::tibble(Paper_id = m_tb$Paper_id, .curr = row_src_curr) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      Detected_Source_Currency = {
        v <- unique(stats::na.omit(.data$.curr))
        if (length(v) == 0L) target_currency_chr else v[1L]
      },
      .groups = "drop"
    )
  
  # 2. Recover reviewer-implied CE ratios (NULL-safe for ce_only cuts)
  ext_ce_native_tb <- if (!is.null(he_pipe_ls$ext_ce_tb) && nrow(he_pipe_ls$ext_ce_tb) > 0L) {
    tmp_ce <- he_pipe_ls$ext_ce_tb %>%
      dplyr::mutate(
        Paper_id  = as.character(.data$Paper_id),
        .clean_tx = stringr::str_squish(as.character(.data$Ext_Metric_Text))
      )
    if ("Ext_Source" %in% names(tmp_ce)) dplyr::filter(tmp_ce, .data$Ext_Source == "Extended") else tmp_ce
  } else {
    tibble::tibble(
      Paper_id = character(), .clean_tx = character(), Ext_Point_Estimate = numeric(),
      Ext_Perspective = character(), Ext_Time_Horizon = character(), Ext_Outcome_Measure = character(),
      Ext_CI_Lower = numeric(), Ext_CI_Upper = numeric(),
      Ext_CI_Lower_Status = character(), Ext_CI_Upper_Status = character()
    )
  }
  
  qa_orig_vec <- if ("QA_Flags" %in% names(m_tb)) as.character(m_tb$QA_Flags) else rep(NA_character_, n_rows)
  
  row_ce_emp_ls <- lapply(seq_len(n_rows), function(i) {
    m_ce <- if ("Master_Orig_CE" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Master_Orig_CE[i])) else NA_real_
    if (is.na(m_ce) || abs(m_ce) < 1e-6) return(NULL)
    if (is_dimensionless_ce(res_txt[i]) || is_dimensionless_ce(ext_ce_txt_vec[i])) return(NULL)
    
    pid   <- m_tb$Paper_id[i]
    persp <- as.character(m_tb$Perspective[i])
    
    # A. Direct native Extended CE match
    e_ce <- NA_real_
    m_ce_clean <- strip_tag(ext_ce_txt_vec[i])
    sub_ce <- ext_ce_native_tb[ext_ce_native_tb$Paper_id == pid, , drop = FALSE]
    if (nrow(sub_ce) > 0L) {
      if (nzchar(m_ce_clean) && !stringr::str_starts(m_ce_clean, "AMBIGUOUS_TIE:")) {
        hit <- sub_ce[sub_ce$.clean_tx == m_ce_clean, , drop = FALSE]
        if (nrow(hit) >= 1L) e_ce <- suppressWarnings(as.numeric(hit$Ext_Point_Estimate[1L]))
      }
      if (is.na(e_ce)) {
        mp <- norm_str(persp)
        mh <- norm_str(m_tb$Time_Horizon[i])
        mm <- norm_str(m_tb$Outcome_Measure[i])
        cand <- sub_ce
        if (nzchar(mp) && mp != "unspecified_multi_perspective") {
          kp <- !nzchar(norm_str(cand$Ext_Perspective)) | norm_str(cand$Ext_Perspective) == mp
          if (any(kp)) cand <- cand[kp, , drop = FALSE]
        }
        if (nzchar(mh)) {
          kh <- !nzchar(norm_str(cand$Ext_Time_Horizon)) | norm_str(cand$Ext_Time_Horizon) == mh
          if (any(kh)) cand <- cand[kh, , drop = FALSE]
        }
        if (nzchar(mm) && "Ext_Outcome_Measure" %in% names(cand)) {
          km <- !nzchar(norm_str(cand$Ext_Outcome_Measure)) | norm_str(cand$Ext_Outcome_Measure) == mm
          if (any(km)) cand <- cand[km, , drop = FALSE]
        }
        if (nrow(cand) == 1L) e_ce <- suppressWarnings(as.numeric(cand$Ext_Point_Estimate[1L]))
      }
    }
    
    if (!is.na(e_ce) && abs(e_ce) > 1e-6) {
      return(tibble::tibble(
        .master_row_id = i, Paper_id = pid, Perspective = persp,
        Method = "Direct_CE_Ratio", Emp_Ratio = m_ce / e_ce, Extra_Tol = 0
      ))
    }
    
    # B. Derived ICER fallback (only meaningful when Cost & Outcome exist)
    if (!is_full) return(NULL)
    row_qa_i <- dplyr::coalesce(qa_orig_vec[i], "")
    if (stringr::str_detect(row_qa_i, "COST_MASTER_EXT_DISAGREE|OUTCOME_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI|OUTCOME_AMBIGUOUS_TIE")) {
      return(NULL)
    }
    
    e_cost <- if ("Ext_Matched_Cost" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i])) else NA_real_
    e_out  <- dplyr::coalesce(
      if ("Ext_Matched_Outcome" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_Outcome[i])) else NA_real_,
      suppressWarnings(as.numeric(m_tb$Incremental_Outcome[i]))
    )
    if (!is.na(e_cost) && abs(e_cost) > 1e-6 && !is.na(e_out) && abs(e_out) > 1e-9) {
      r_der <- (m_ce * e_out) / e_cost
      if (!is.na(r_der)) {
        if (r_der <= 0) {
          return(tibble::tibble(
            .master_row_id = i, Paper_id = pid, Perspective = persp,
            Method = "Derived_ICER_Ratio", Emp_Ratio = r_der, Extra_Tol = 0
          ))
        }
        out_meas   <- norm_str(m_tb$Outcome_Measure[i])
        is_qaly_dy <- stringr::str_detect(out_meas, "\\b(?:qaly|daly|lyg|ly)\\b")
        rnd_uncert <- get_rel_round_uncert(e_out) + get_rel_round_uncert(e_cost)
        if ((is_qaly_dy && abs(e_out) < 0.02) || rnd_uncert > 0.10) return(NULL)
        
        return(tibble::tibble(
          .master_row_id = i, Paper_id = pid, Perspective = persp,
          Method = "Derived_ICER_Ratio", Emp_Ratio = r_der, Extra_Tol = rnd_uncert
        ))
      }
    }
    NULL
  })
  
  emp_detail_tb <- dplyr::bind_rows(row_ce_emp_ls)
  if (nrow(emp_detail_tb) == 0L) {
    emp_detail_tb <- tibble::tibble(
      .master_row_id = integer(), Paper_id = character(), Perspective = character(),
      Method = character(), Emp_Ratio = numeric(), Extra_Tol = numeric()
    )
  }
  
  row_ce_emp_map <- stats::setNames(emp_detail_tb$Emp_Ratio, as.character(emp_detail_tb$.master_row_id))
  row_ce_mth_map <- stats::setNames(emp_detail_tb$Method,    as.character(emp_detail_tb$.master_row_id))
  row_ce_tol_map <- stats::setNames(emp_detail_tb$Extra_Tol, as.character(emp_detail_tb$.master_row_id))
  
  emp_paper_tb <- emp_detail_tb %>%
    dplyr::left_join(paper_curr_tb, by = "Paper_id") %>%
    dplyr::mutate(.same_curr = .data$Detected_Source_Currency == target_currency_chr) %>%
    dplyr::filter(
      .data$Emp_Ratio > 0,
      (.data$.same_curr &
         abs(.data$Emp_Ratio - 1) > same_scale_tol_dbl &
         .data$Emp_Ratio >= min_cpi_same_curr_dbl &
         .data$Emp_Ratio <= max_cpi_same_curr_dbl) |
        (!.data$.same_curr)
    ) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      N_Emp_Pairs     = dplyr::n(),
      Emp_Methods     = paste(unique(.data$Method), collapse = "; "),
      Emp_Factor      = stats::median(.data$Emp_Ratio, na.rm = TRUE),
      Emp_Rel_Spread = if (all(is.na(.data$Emp_Ratio))) {
        NA_real_
      } else {
        (max(.data$Emp_Ratio, na.rm = TRUE) / min(.data$Emp_Ratio, na.rm = TRUE)) - 1
      },
      # Emp_Rel_Spread  = (max(.data$Emp_Ratio, na.rm = TRUE) / min(.data$Emp_Ratio, na.rm = TRUE)) - 1,
      Emp_Same_Curr   = all(.data$.same_curr),
      Emp_Factor_Safe = (.data$Emp_Rel_Spread <= max_rel_spread_dbl) &
        (.data$Emp_Same_Curr | .data$N_Emp_Pairs >= 2L | any(.data$Method == "Direct_CE_Ratio")),
      .groups         = "drop"
    )
  
  # 3. Normalise Tier 1 official dual-track paper_conversion_tb
  if (!is.null(paper_conversion_tb) && "Paper_id" %in% names(paper_conversion_tb)) {
    has_hc_col  <- "Health_Combined_Factor" %in% names(paper_conversion_tb)
    has_gen_col <- "General_Combined_Factor" %in% names(paper_conversion_tb)
    has_leg_col <- "Combined_Factor" %in% names(paper_conversion_tb)
    
    off_tb <- paper_conversion_tb %>%
      dplyr::mutate(
        Paper_id           = as.character(.data$Paper_id),
        Off_Source_Curr    = if ("Source_Currency" %in% names(paper_conversion_tb)) canon_curr(.data$Source_Currency) else NA_character_,
        Off_Price_Year     = if ("Source_Price_Year" %in% names(paper_conversion_tb)) suppressWarnings(as.integer(.data$Source_Price_Year)) else NA_integer_,
        Off_Health_Factor  = if (has_hc_col) suppressWarnings(as.numeric(.data$Health_Combined_Factor)) else if (has_leg_col) suppressWarnings(as.numeric(.data$Combined_Factor)) else NA_real_,
        Off_General_Factor = if (has_gen_col) suppressWarnings(as.numeric(.data$General_Combined_Factor)) else if (has_leg_col) suppressWarnings(as.numeric(.data$Combined_Factor)) else NA_real_
      ) %>%
      dplyr::select("Paper_id", "Off_Source_Curr", "Off_Price_Year", "Off_Health_Factor", "Off_General_Factor") %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else {
    off_tb <- tibble::tibble(
      Paper_id = character(), Off_Source_Curr = character(), Off_Price_Year = integer(),
      Off_Health_Factor = numeric(), Off_General_Factor = numeric()
    )
  }
  
  paper_factors_tb <- tibble::tibble(Paper_id = unique(m_tb$Paper_id)) %>%
    dplyr::left_join(paper_curr_tb, by = "Paper_id") %>%
    dplyr::left_join(off_tb, by = "Paper_id") %>%
    dplyr::left_join(emp_paper_tb, by = "Paper_id") %>%
    dplyr::mutate(
      Source_Currency = canon_curr(dplyr::coalesce(.data$Off_Source_Curr, .data$Detected_Source_Currency)),
      Target_Currency = target_currency_chr,
      Conversion_Type = dplyr::if_else(.data$Source_Currency != target_currency_chr, "PPP_and_CPI", "CPI_Only"),
      Has_Official    = !is.na(.data$Off_Health_Factor) | !is.na(.data$Off_General_Factor),
      Conversion_Factor_Source = dplyr::case_when(
        .data$Has_Official ~ "Official_PPP_CPI",
        .data$Conversion_Type == "PPP_and_CPI" & !allow_empirical_cross_currency_lgl ~ "Pending_Official_PPP_CPI",
        .data$Conversion_Type == "PPP_and_CPI" & dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Empirical_Cross_Currency_CE_Ratio",
        .data$Conversion_Type == "CPI_Only" & dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Empirical_Paper_CE_Ratio",
        !is.na(.data$Emp_Factor) & !dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Inconsistent_Skipped",
        TRUE ~ "None"
      ),
      Safe_Health_Factor = dplyr::case_when(
        .data$Conversion_Factor_Source == "Official_PPP_CPI" ~ dplyr::coalesce(.data$Off_Health_Factor, .data$Off_General_Factor),
        .data$Conversion_Factor_Source %in% c("Empirical_Paper_CE_Ratio", "Empirical_Cross_Currency_CE_Ratio") ~ .data$Emp_Factor,
        TRUE ~ NA_real_
      ),
      Safe_General_Factor = dplyr::case_when(
        .data$Conversion_Factor_Source == "Official_PPP_CPI" ~ dplyr::coalesce(.data$Off_General_Factor, .data$Off_Health_Factor),
        .data$Conversion_Factor_Source %in% c("Empirical_Paper_CE_Ratio", "Empirical_Cross_Currency_CE_Ratio") ~ .data$Emp_Factor,
        TRUE ~ NA_real_
      )
    )
  
  hc_fac_map   <- stats::setNames(paper_factors_tb$Safe_Health_Factor, paper_factors_tb$Paper_id)
  gen_fac_map  <- stats::setNames(paper_factors_tb$Safe_General_Factor, paper_factors_tb$Paper_id)
  off_hc_map   <- stats::setNames(paper_factors_tb$Off_Health_Factor, paper_factors_tb$Paper_id)
  off_gen_map  <- stats::setNames(paper_factors_tb$Off_General_Factor, paper_factors_tb$Paper_id)
  emp_fac_map  <- stats::setNames(paper_factors_tb$Emp_Factor, paper_factors_tb$Paper_id)
  emp_safe_map <- stats::setNames(dplyr::coalesce(paper_factors_tb$Emp_Factor_Safe, FALSE), paper_factors_tb$Paper_id)
  src_map      <- stats::setNames(paper_factors_tb$Conversion_Factor_Source, paper_factors_tb$Paper_id)
  type_map     <- stats::setNames(paper_factors_tb$Conversion_Type, paper_factors_tb$Paper_id)
  curr_map     <- stats::setNames(paper_factors_tb$Source_Currency, paper_factors_tb$Paper_id)
  
  ext_cost_lookup_tb <- if (!is.null(he_pipe_ls$ext_cost_out_tb) && nrow(he_pipe_ls$ext_cost_out_tb) > 0L) {
    he_pipe_ls$ext_cost_out_tb %>%
      dplyr::filter(.data$Metric_Type == "Incremental_Cost") %>%
      dplyr::mutate(
        Paper_id  = as.character(.data$Paper_id),
        .clean_tx = stringr::str_squish(as.character(.data$Ext_Metric_Text))
      )
  } else {
    tibble::tibble(
      Paper_id = character(), .clean_tx = character(),
      Ext_CI_Lower = numeric(), Ext_CI_Upper = numeric(),
      Ext_CI_Lower_Status = character(), Ext_CI_Upper_Status = character()
    )
  }
  
  tuple_key_vec <- paste(
    m_tb$Paper_id,
    if (!is.na(int_col)) norm_str(m_tb[[int_col]]) else "",
    if (!is.na(comp_col)) norm_str(m_tb[[comp_col]]) else "",
    norm_str(m_tb$Time_Horizon),
    norm_str(m_tb$Outcome_Measure),
    sep = "||"
  )
  
  native_cost_vec <- vapply(seq_len(n_rows), function(i) {
    ec <- if ("Ext_Matched_Cost" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i])) else NA_real_
    mc <- suppressWarnings(as.numeric(m_tb$Incremental_Cost[i]))
    if (!is.na(ec)) return(ec)
    if (!is.na(mc)) return(mc)
    NA_real_
  }, numeric(1L))
  
  # 4. Snapshot pre-conversion columns BEFORE mutating
  m_tb <- m_tb %>%
    dplyr::mutate(
      Source_Currency                   = unname(curr_map[.data$Paper_id]),
      Target_Currency                   = target_currency_chr,
      Target_Price_Year                 = as.integer(target_price_year_int),
      Conversion_Type                   = unname(type_map[.data$Paper_id]),
      Conversion_Index_Track            = NA_character_,
      Conversion_Factor_Applied         = NA_real_,
      Conversion_Factor_Source          = unname(src_map[.data$Paper_id]),
      Reviewer_Conversion_Status        = NA_character_,
      Societal_Decomposition_Method     = NA_character_,
      Societal_Subtracted_Perspective   = NA_character_,
      Societal_HC_Component_Pre_Conv    = NA_real_,
      Societal_NonHC_Component_Pre_Conv = NA_real_,
      Cost_Pre_Conversion               = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      Cost_CI_Lower_Pre_Conversion      = suppressWarnings(as.numeric(.data$Cost_CI_Lower)),
      Cost_CI_Upper_Pre_Conversion      = suppressWarnings(as.numeric(.data$Cost_CI_Upper)),
      CE_Pre_Conversion                 = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      CE_CI_Lower_Pre_Conversion        = suppressWarnings(as.numeric(.data$CE_CI_Lower)),
      CE_CI_Upper_Pre_Conversion        = suppressWarnings(as.numeric(.data$CE_CI_Upper)),
      Cost_Harmonised_Lgl               = FALSE,
      CE_Harmonised_Lgl                 = FALSE,
      CE_CI_Harmonised_Lgl              = FALSE,
      Harmonisation_Flag                = NA_character_
    )
  
  qa_vec     <- qa_orig_vec
  skipped_ls <- list()
  audit_ls   <- list()
  
  # 5. Row-by-row: Audit reviewer conversions + Harmonise unconverted rows
  for (i in seq_len(n_rows)) {
    pid      <- m_tb$Paper_id[i]
    f_hc     <- unname(hc_fac_map[pid])
    f_gen    <- unname(gen_fac_map[pid])
    off_hc   <- unname(off_hc_map[pid])
    off_gen  <- unname(off_gen_map[pid])
    fac_src  <- unname(src_map[pid])
    conv_typ <- unname(type_map[pid])
    src_curr <- unname(curr_map[pid])
    same_cur <- !is.na(src_curr) && (src_curr == target_currency_chr)
    persp    <- dplyr::coalesce(as.character(m_tb$Perspective[i]), "")
    row_qa   <- dplyr::coalesce(qa_vec[i], "")
    row_flgs <- character()
    
    is_hc_persp  <- persp %in% c("Healthcare", "Payer")
    is_soc_persp <- persp == "Societal"
    row_fac      <- if (is_hc_persp) f_hc else f_gen
    row_off_trk  <- if (is_hc_persp) off_hc else off_gen
    row_off_alt  <- if (is_hc_persp) off_gen else off_hc
    row_track    <- if (is_hc_persp) "Health_PPP_CPI" else "General_GDP_CPI"
    
    # --- A. CE point estimate: audit reviewer conversions; optionally harmonise unconverted CE ---
    ce_is_dimless <- is_dimensionless_ce(ext_ce_txt_vec[i]) || is_dimensionless_ce(res_txt[i])
    ce_is_qual    <- dplyr::coalesce(as.character(m_tb$Cost_Effectiveness_Status[i]), "") %in% c("Dominant", "Dominated", "Similar")
    row_ce_ratio  <- unname(row_ce_emp_map[as.character(i)])
    row_ce_mth    <- unname(row_ce_mth_map[as.character(i)])
    row_ce_tol    <- dplyr::coalesce(unname(row_ce_tol_map[as.character(i)]), 0)
    ce_already_converted <- !is.na(row_ce_ratio) && abs(row_ce_ratio - 1) > same_scale_tol_dbl
    
    if (ce_already_converted) {
      aud_ce <- audit_reviewer_factor(row_ce_ratio, row_off_trk, row_off_alt, same_cur, extra_tol = row_ce_tol)
      m_tb$Reviewer_Conversion_Status[i] <- aud_ce$status
      if (!is.na(aud_ce$flag)) qa_vec[i] <- append_flag(qa_vec[i], aud_ce$flag)
      row_flgs <- c(row_flgs, "CE_PRESERVED_REVIEWER_CONVERSION")
      audit_ls[[length(audit_ls) + 1L]] <- tibble::tibble(
        Paper_id = pid, Perspective = persp, Time_Horizon = as.character(m_tb$Time_Horizon[i]),
        Outcome_Measure = as.character(m_tb$Outcome_Measure[i]),
        Metric = "CE", Ratio_Method = row_ce_mth, Source_Currency = src_curr,
        Reviewer_Implied_Factor = round(row_ce_ratio, 4L),
        Official_Track_Factor = round(row_off_trk, 4L),
        Official_Alt_Factor = round(row_off_alt, 4L),
        Min_Rel_Diff = aud_ce$rel_diff,
        Audit_Status = aud_ce$status,
        Audit_Reason = aud_ce$reason
      )
    } else if (isTRUE(adjust_unconverted_ce_lgl) && !ce_is_dimless && !ce_is_qual) {
      ce_pt_src <- if ("CE_Point_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$CE_Point_Source[i]), "") else ""
      ext_ce_pt <- if ("Ext_Matched_CE" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Ext_Matched_CE[i]))       else NA_real_
      has_ce_disagree <- stringr::str_detect(row_qa, "CE_MASTER_EXT_DISAGREE|CE_POINT_OUTSIDE_CI")
      
      can_unlock_ce <- is.na(m_tb$CE_Pre_Conversion[i]) && !is.na(ext_ce_pt) &&
        !is.na(row_fac) && fac_src %in% c("Official_PPP_CPI", "Empirical_Cross_Currency_CE_Ratio")
      raw_ce_pt <- if (can_unlock_ce) ext_ce_pt else m_tb$CE_Pre_Conversion[i]
      
      if (!is.na(raw_ce_pt) && !has_ce_disagree && !is.na(row_fac) && abs(row_fac - 1) > same_scale_tol_dbl) {
        ce_on_study_year <- can_unlock_ce ||
          (ce_pt_src == "Extended_Backfill") ||
          (!is.na(ext_ce_pt) && abs(ext_ce_pt) > 1e-6 && abs((raw_ce_pt / ext_ce_pt) - 1) <= same_scale_tol_dbl) ||
          (is.na(ext_ce_pt) && fac_src == "Official_PPP_CPI")
        
        if (ce_on_study_year) {
          m_tb$CE_Pre_Conversion[i]         <- raw_ce_pt
          m_tb$Cost_Effectiveness_Value[i]  <- round(raw_ce_pt * row_fac, 2L)
          m_tb$CE_Harmonised_Lgl[i]         <- TRUE
          m_tb$Conversion_Index_Track[i]    <- row_track
          m_tb$Conversion_Factor_Applied[i] <- round(row_fac, 4L)
          if (can_unlock_ce) m_tb$CE_Point_Source[i] <- paste0("Extended_Backfill_", conv_typ)
          row_flgs <- c(row_flgs, paste0("CE_PT_", toupper(row_track)))
          
          if (can_unlock_ce && nrow(ext_ce_native_tb) > 0L) {
            ce_hit <- ext_ce_native_tb[
              ext_ce_native_tb$Paper_id == pid & ext_ce_native_tb$.clean_tx == strip_tag(ext_ce_txt_vec[i]),
              , drop = FALSE
            ]
            if (nrow(ce_hit) >= 1L &&
                identical(as.character(ce_hit$Ext_CI_Lower_Status[1L]), "Numeric") &&
                identical(as.character(ce_hit$Ext_CI_Upper_Status[1L]), "Numeric")) {
              m_tb$CE_CI_Lower_Pre_Conversion[i] <- as.numeric(ce_hit$Ext_CI_Lower[1L])
              m_tb$CE_CI_Upper_Pre_Conversion[i] <- as.numeric(ce_hit$Ext_CI_Upper[1L])
              m_tb$CE_CI_Lower_Status[i]         <- "Numeric"
              m_tb$CE_CI_Upper_Status[i]         <- "Numeric"
            }
          }
        }
      }
    }
    
    # --- B. Cost: Preserve if reviewer-converted; convert if unconverted (full mode only) ---
    cost_pt_src <- if ("Cost_Point_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$Cost_Point_Source[i]), "") else ""
    m_orig_cost <- if ("Master_Orig_Cost" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Master_Orig_Cost[i]))       else NA_real_
    ext_c_pt    <- if ("Ext_Matched_Cost" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i]))       else NA_real_
    
    has_cost_disagree <- stringr::str_detect(row_qa, "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI")
    cost_rev_ratio    <- if (!is.na(m_orig_cost) && !is.na(ext_c_pt) && abs(ext_c_pt) > 1e-6) m_orig_cost / ext_c_pt else NA_real_
    cost_already_converted <- !has_cost_disagree &&
      !is.na(cost_rev_ratio) && cost_rev_ratio > 0 &&
      abs(cost_rev_ratio - 1) > same_scale_tol_dbl
    
    if (is_full && cost_already_converted && isTRUE(preserve_reviewer_conversions_lgl)) {
      aud_c <- audit_reviewer_factor(cost_rev_ratio, row_off_trk, row_off_alt, same_cur, extra_tol = 0)
      if (is.na(m_tb$Reviewer_Conversion_Status[i])) m_tb$Reviewer_Conversion_Status[i] <- aud_c$status
      if (!is.na(aud_c$flag)) qa_vec[i] <- append_flag(qa_vec[i], aud_c$flag)
      row_flgs <- c(row_flgs, "COST_PRESERVED_REVIEWER_CONVERSION")
      audit_ls[[length(audit_ls) + 1L]] <- tibble::tibble(
        Paper_id = pid, Perspective = persp, Time_Horizon = as.character(m_tb$Time_Horizon[i]),
        Outcome_Measure = as.character(m_tb$Outcome_Measure[i]),
        Metric = "Cost", Ratio_Method = "Direct_Cost_Ratio", Source_Currency = src_curr,
        Reviewer_Implied_Factor = round(cost_rev_ratio, 4L),
        Official_Track_Factor = round(row_off_trk, 4L),
        Official_Alt_Factor = round(row_off_alt, 4L),
        Min_Rel_Diff = aud_c$rel_diff,
        Audit_Status = aud_c$status,
        Audit_Reason = aud_c$reason
      )
    } else if (isTRUE(adjust_unconverted_costs_lgl)) {
      can_unlock_blocked <- is.na(m_tb$Cost_Pre_Conversion[i]) && !is.na(ext_c_pt) &&
        !is.na(row_fac) &&
        fac_src %in% c("Official_PPP_CPI", "Empirical_Cross_Currency_CE_Ratio")
      
      raw_pt <- if (can_unlock_blocked) ext_c_pt else m_tb$Cost_Pre_Conversion[i]
      raw_lo <- m_tb$Cost_CI_Lower_Pre_Conversion[i]
      raw_hi <- m_tb$Cost_CI_Upper_Pre_Conversion[i]
      has_ci <- identical(as.character(m_tb$Cost_CI_Lower_Status[i]), "Numeric") &&
        identical(as.character(m_tb$Cost_CI_Upper_Status[i]), "Numeric")
      
      if (can_unlock_blocked && nrow(ext_cost_lookup_tb) > 0L) {
        c_hit <- ext_cost_lookup_tb[
          ext_cost_lookup_tb$Paper_id == pid & ext_cost_lookup_tb$.clean_tx == strip_tag(ext_cost_txt_vec[i]),
          , drop = FALSE
        ]
        if (nrow(c_hit) >= 1L &&
            identical(as.character(c_hit$Ext_CI_Lower_Status[1L]), "Numeric") &&
            identical(as.character(c_hit$Ext_CI_Upper_Status[1L]), "Numeric")) {
          raw_lo <- as.numeric(c_hit$Ext_CI_Lower[1L])
          raw_hi <- as.numeric(c_hit$Ext_CI_Upper[1L])
          has_ci <- TRUE
        }
      }
      
      if (!is.na(raw_pt)) {
        cost_sign_ok <- is.na(ext_c_pt) || (raw_pt * ext_c_pt >= 0)
        cost_on_study_year <- can_unlock_blocked ||
          (cost_pt_src == "Extended_Backfill") ||
          (!is.na(ext_c_pt) && abs(ext_c_pt) > 1e-6 && abs((raw_pt / ext_c_pt) - 1) <= same_scale_tol_dbl) ||
          (is.na(ext_c_pt) && fac_src == "Official_PPP_CPI" && !isTRUE(preserve_reviewer_conversions_lgl))
        
        cost_blocked <- has_cost_disagree || !cost_sign_ok
        
        if (!is.na(row_fac) && cost_on_study_year && !cost_blocked) {
          m_tb$Cost_Pre_Conversion[i] <- raw_pt
          if (has_ci) {
            m_tb$Cost_CI_Lower_Pre_Conversion[i] <- raw_lo
            m_tb$Cost_CI_Upper_Pre_Conversion[i] <- raw_hi
          }
          
          did_decompose <- FALSE
          if (isTRUE(decompose_societal_lgl) && is_soc_persp && !is.na(f_hc) && !is.na(f_gen)) {
            peer_idx <- which(
              tuple_key_vec == tuple_key_vec[i] &
                seq_len(n_rows) != i &
                !is.na(native_cost_vec) &
                !stringr::str_detect(dplyr::coalesce(qa_orig_vec, ""), "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI")
            )
            hc_peers    <- peer_idx[m_tb$Perspective[peer_idx] == "Healthcare"]
            payer_peers <- peer_idx[m_tb$Perspective[peer_idx] == "Payer"]
            chosen_peer <- if (length(hc_peers) >= 1L) hc_peers[1L] else if (length(payer_peers) >= 1L) payer_peers[1L] else NA_integer_
            
            if (!is.na(chosen_peer)) {
              hc_comp    <- native_cost_vec[chosen_peer]
              nonhc_comp <- raw_pt - hc_comp
              adj_pt     <- round((hc_comp * f_hc) + (nonhc_comp * f_gen), 2L)
              
              m_tb$Incremental_Cost[i]                  <- adj_pt
              m_tb$Conversion_Index_Track[i]            <- "Societal_Decomposed_Health_Plus_General"
              m_tb$Societal_Decomposition_Method[i]     <- "Decomposed_HC_Plus_NonHC"
              m_tb$Societal_Subtracted_Perspective[i]   <- as.character(m_tb$Perspective[chosen_peer])
              m_tb$Societal_HC_Component_Pre_Conv[i]    <- hc_comp
              m_tb$Societal_NonHC_Component_Pre_Conv[i] <- nonhc_comp
              m_tb$Conversion_Factor_Applied[i]         <- if (abs(raw_pt) > 1e-6 && (hc_comp * nonhc_comp >= 0)) round(adj_pt / raw_pt, 4L) else round(f_gen, 4L)
              m_tb$Cost_Harmonised_Lgl[i]               <- TRUE
              if (can_unlock_blocked) m_tb$Cost_Point_Source[i] <- paste0("Extended_Backfill_", conv_typ)
              row_flgs <- c(row_flgs, paste0("COST_PT_SOCIETAL_DECOMPOSED_", toupper(conv_typ)))
              
              if (has_ci) {
                same_sign_comps <- (hc_comp * nonhc_comp) >= 0
                ci_fac <- if (same_sign_comps && abs(raw_pt) > 1e-6) (adj_pt / raw_pt) else f_gen
                adj_lo <- round(raw_lo * ci_fac, 2L)
                adj_hi <- round(raw_hi * ci_fac, 2L)
                if (adj_pt >= adj_lo - max(1, 0.01 * abs(adj_pt)) && adj_pt <= adj_hi + max(1, 0.01 * abs(adj_pt))) {
                  m_tb$Cost_CI_Lower[i]        <- adj_lo
                  m_tb$Cost_CI_Upper[i]        <- adj_hi
                  m_tb$Cost_CI_Lower_Status[i] <- "Numeric"
                  m_tb$Cost_CI_Upper_Status[i] <- "Numeric"
                  if (can_unlock_blocked) m_tb$Cost_CI_Source[i] <- paste0("Extended_Backfill_", conv_typ)
                  row_flgs <- c(row_flgs, if (same_sign_comps) "SOCIETAL_CI_BLENDED_FACTOR" else "SOCIETAL_CI_APPROX_GENERAL_INDEX")
                } else {
                  qa_vec[i] <- append_flag(qa_vec[i], "SOCIETAL_CI_DECOMPOSITION_UNSAFE")
                }
              }
              did_decompose <- TRUE
            }
          }
          
          if (!did_decompose) {
            m_tb$Incremental_Cost[i]          <- round(raw_pt * row_fac, 2L)
            m_tb$Conversion_Index_Track[i]    <- row_track
            m_tb$Conversion_Factor_Applied[i] <- round(row_fac, 4L)
            m_tb$Cost_Harmonised_Lgl[i]       <- TRUE
            if (is_soc_persp) m_tb$Societal_Decomposition_Method[i] <- "Total_Societal_General_Index"
            if (can_unlock_blocked) m_tb$Cost_Point_Source[i] <- paste0("Extended_Backfill_", conv_typ)
            row_flgs <- c(row_flgs, paste0("COST_PT_", toupper(row_track)))
            
            if (has_ci) {
              m_tb$Cost_CI_Lower[i]        <- round(raw_lo * row_fac, 2L)
              m_tb$Cost_CI_Upper[i]        <- round(raw_hi * row_fac, 2L)
              m_tb$Cost_CI_Lower_Status[i] <- "Numeric"
              m_tb$Cost_CI_Upper_Status[i] <- "Numeric"
              if (can_unlock_blocked) m_tb$Cost_CI_Source[i] <- paste0("Extended_Backfill_", conv_typ)
              row_flgs <- c(row_flgs, paste0("COST_CI_", toupper(row_track)))
            }
          }
          
          if (can_unlock_blocked && stringr::str_detect(dplyr::coalesce(qa_vec[i], ""), "NON_AUD_CURRENCY")) {
            qa_vec[i] <- remove_flag(qa_vec[i], "NON_AUD_CURRENCY")
          }
        } else if (fac_src %in% c("Inconsistent_Skipped", "Pending_Official_PPP_CPI") && cost_on_study_year && !cost_blocked) {
          skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
            Paper_id = pid, Metric = "Cost", Perspective = persp,
            Source_Currency = src_curr, Reason = fac_src, Pre_Conversion_Pt = raw_pt
          )
        }
      }
    }
    
    # --- C. CE CI scaling (handles both backfilled reviewer-scale & newly harmonised CE rows) ---
    ce_ci_src     <- if ("CE_CI_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$CE_CI_Source[i]), "") else ""
    has_num_ce_ci <- identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") ||
      identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric")
    
    ce_ci_needs_align <- (isTRUE(adjust_ce_ci_backfill_lgl) && ce_ci_src == "Extended_Backfill" &&
                            !is.na(row_ce_ratio) && row_ce_ratio > 0 && abs(row_ce_ratio - 1) > same_scale_tol_dbl) ||
      isTRUE(m_tb$CE_Harmonised_Lgl[i])
    
    if (has_num_ce_ci && !ce_is_dimless && ce_ci_needs_align) {
      rev_status  <- dplyr::coalesce(m_tb$Reviewer_Conversion_Status[i], "")
      use_rev_fac <- !isTRUE(m_tb$CE_Harmonised_Lgl[i]) &&
        isTRUE(preserve_reviewer_conversions_lgl) &&
        isTRUE(unname(emp_safe_map[pid])) &&
        rev_status != "Implausible_Conversion"
      ce_ci_fac   <- if (use_rev_fac) unname(emp_fac_map[pid]) else row_fac
      m_ce_pt     <- suppressWarnings(as.numeric(m_tb$Cost_Effectiveness_Value[i]))
      
      if (!is.na(ce_ci_fac)) {
        new_lo <- if (identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Lower_Pre_Conversion[i])) {
          round(m_tb$CE_CI_Lower_Pre_Conversion[i] * ce_ci_fac, 2L)
        } else {
          m_tb$CE_CI_Lower[i]
        }
        new_hi <- if (identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Upper_Pre_Conversion[i])) {
          round(m_tb$CE_CI_Upper_Pre_Conversion[i] * ce_ci_fac, 2L)
        } else {
          m_tb$CE_CI_Upper[i]
        }
        
        pt_brackets <- TRUE
        if (!is.na(m_ce_pt) && identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") && !is.na(new_lo)) {
          pt_brackets <- pt_brackets && (m_ce_pt >= new_lo - max(1, 0.01 * abs(m_ce_pt)))
        }
        if (!is.na(m_ce_pt) && identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric") && !is.na(new_hi)) {
          pt_brackets <- pt_brackets && (m_ce_pt <= new_hi + max(1, 0.01 * abs(m_ce_pt)))
        }
        
        if (pt_brackets) {
          m_tb$CE_CI_Lower[i]          <- new_lo
          m_tb$CE_CI_Upper[i]          <- new_hi
          m_tb$CE_CI_Source[i]         <- if (use_rev_fac) "Extended_Backfill_Reviewer_Scale" else paste0(ifelse(nzchar(ce_ci_src), ce_ci_src, "Extended_Backfill"), "_", conv_typ)
          m_tb$CE_CI_Harmonised_Lgl[i] <- TRUE
          if (is.na(m_tb$Conversion_Factor_Applied[i])) m_tb$Conversion_Factor_Applied[i] <- round(ce_ci_fac, 4L)
          if (is.na(m_tb$Conversion_Index_Track[i]))    m_tb$Conversion_Index_Track[i]    <- if (use_rev_fac) "Reviewer_Matched_CE_Scale" else row_track
          row_flgs <- c(row_flgs, if (use_rev_fac) "CE_CI_ALIGNED_TO_REVIEWER_SCALE" else paste0("CE_CI_", toupper(row_track)))
        } else {
          qa_vec[i] <- append_flag(qa_vec[i], "CE_CI_CONVERSION_FAILED_BRACKET")
          skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
            Paper_id = pid, Metric = "CE_CI", Perspective = persp,
            Source_Currency = src_curr, Reason = "Scaled CI failed point-inside-CI bracket test", Pre_Conversion_Pt = m_ce_pt
          )
        }
      }
    }
    
    if (length(row_flgs) > 0L) {
      m_tb$Harmonisation_Flag[i] <- paste(unique(row_flgs), collapse = "; ")
    }
  }
  
  m_tb$QA_Flags <- qa_vec
  
  # 6. Build conversion_audit_tb & scope-aware KPI summaries
  conversion_audit_tb <- if (length(audit_ls) > 0L) {
    dplyr::bind_rows(audit_ls) %>%
      dplyr::arrange(
        factor(.data$Audit_Status, levels = c("Implausible_Conversion", "Minor_Source_Diff", "No_Official_Benchmark", "Aligned_With_Official")),
        .data$Paper_id
      )
  } else {
    tibble::tibble(
      Paper_id = character(), Perspective = character(), Time_Horizon = character(), Outcome_Measure = character(),
      Metric = character(), Ratio_Method = character(), Source_Currency = character(),
      Reviewer_Implied_Factor = numeric(), Official_Track_Factor = numeric(), Official_Alt_Factor = numeric(),
      Min_Rel_Diff = numeric(), Audit_Status = character(), Audit_Reason = character()
    )
  }
  
  non_empty_flags <- qa_vec[!is.na(qa_vec) & nzchar(qa_vec)]
  qa_summary_tb <- if (length(non_empty_flags) == 0L) {
    tibble::tibble(QA_Flags = character(), n = integer())
  } else {
    tibble::tibble(QA_Flags = unlist(stringr::str_split(non_empty_flags, ";\\s*"))) %>%
      dplyr::count(.data$QA_Flags, sort = TRUE)
  }
  
  refreshed_kpi_tb <- tibble::tibble(
    Extraction_Scope       = extraction_scope_chr,
    Total_Rows             = n_rows,
    Total_Papers           = dplyr::n_distinct(m_tb$Paper_id),
    Cost_Point_Coverage    = if (is_full) round(100 * mean(!is.na(m_tb$Incremental_Cost)), 1L) else NA_real_,
    Cost_CI_Coverage       = if (is_full) round(100 * mean(!is.na(m_tb$Cost_CI_Lower_Status)), 1L) else NA_real_,
    Outcome_Point_Coverage = if (is_full) round(100 * mean(!is.na(m_tb$Incremental_Outcome)), 1L) else NA_real_,
    Outcome_CI_Coverage    = if (is_full) round(100 * mean(!is.na(m_tb$Outcome_CI_Lower_Status)), 1L) else NA_real_,
    CE_Point_Coverage      = round(100 * mean(!is.na(m_tb$Cost_Effectiveness_Value) |
                                                dplyr::coalesce(m_tb$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated", "Similar")), 1L),
    CE_CI_Coverage         = round(100 * mean(!is.na(m_tb$CE_CI_Lower_Status)), 1L),
    CE_CI_Backfilled_N     = sum(stringr::str_starts(dplyr::coalesce(m_tb$CE_CI_Source, ""), "Extended_Backfill")),
    Flagged_Rows           = length(non_empty_flags),
    Unmatched_Ext_Items    = if (!is.null(he_pipe_ls$unmatched_ext_tb)) nrow(he_pipe_ls$unmatched_ext_tb) else NA_integer_
  )
  
  harmonised_changes_tb <- m_tb %>%
    dplyr::filter(.data$Cost_Harmonised_Lgl | .data$CE_Harmonised_Lgl | .data$CE_CI_Harmonised_Lgl) %>%
    dplyr::select(
      dplyr::any_of(c(
        "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
        "Source_Currency", "Target_Currency", "Conversion_Index_Track",
        "Societal_Decomposition_Method", "Societal_HC_Component_Pre_Conv", "Societal_NonHC_Component_Pre_Conv",
        "Conversion_Factor_Applied", "Conversion_Factor_Source", "Harmonisation_Flag",
        "Cost_Pre_Conversion", "Incremental_Cost",
        "Cost_CI_Lower_Pre_Conversion", "Cost_CI_Upper_Pre_Conversion", "Cost_CI_Lower", "Cost_CI_Upper",
        "CE_Pre_Conversion", "Cost_Effectiveness_Value",
        "CE_CI_Lower_Pre_Conversion", "CE_CI_Upper_Pre_Conversion", "CE_CI_Lower", "CE_CI_Upper"
      ))
    )
  
  harmonised_skipped_tb <- if (length(skipped_ls) > 0L) {
    dplyr::bind_rows(skipped_ls)
  } else {
    tibble::tibble(
      Paper_id = character(), Metric = character(), Perspective = character(),
      Source_Currency = character(), Reason = character(), Pre_Conversion_Pt = numeric()
    )
  }
  
  out_ls <- he_pipe_ls
  out_ls$master_ci_tb          <- dplyr::select(m_tb, -".master_row_id")
  out_ls$qa_summary_tb         <- qa_summary_tb
  out_ls$kpi_tb                <- refreshed_kpi_tb
  out_ls$conversion_factors_tb <- paper_factors_tb
  out_ls$conversion_audit_tb   <- conversion_audit_tb
  out_ls$harmonised_changes_tb <- harmonised_changes_tb
  out_ls$harmonised_skipped_tb <- harmonised_skipped_tb
  out_ls
}
make_reporting_master_tb <- function(
    master_candidate_tb,
    paper_metadata_tb,
    grain_cols_chr
) {
  master_candidate_tb %>%
    dplyr::left_join(paper_metadata_tb, by = "Paper_id") %>%
    dplyr::transmute(
      # Primary key (grain)
      Paper_id,
      Author_Year,
      Final_Intervention,
      Final_Comparator,
      Perspective,
      Time_Horizon,
      Outcome_Measure,
      Statistic_Type,
      
      # Economic results & uncertainty
      Incremental_Cost,
      Incremental_Cost_Type,
      Incremental_Outcome,
      Cost_Effectiveness_Status,
      Cost_Effectiveness_Value,
      CE_CI_Lower        = CI_Lower_Value_Adjusted,
      CE_CI_Upper        = CI_Upper_Value_Adjusted,
      CE_CI_Lower_Status = CI_Lower_Status,
      CE_CI_Upper_Status = CI_Upper_Status,
      
      # Study & intervention metadata
      Evaluation_Method,
      Study_Design,
      Country,
      Population_Extract,
      Diagnosis,
      Setting_Category,
      Intervention_Category,
      Intervention_Subcategory,
      Quality,
      
      # Provenance & completeness
      Economic_Tuple_Completeness,
      Evaluation_Assembly_Mode,
      Comparison_Provenance,
      Cost_Attachment_Method,
      Final_Result_Text
    ) %>%
    dplyr::arrange(
      dplyr::across(dplyr::all_of(grain_cols_chr))
    )
}

make_result_classification <- function(label_chr) {
  
  label_lower_chr <- stringr::str_to_lower(label_chr)
  
  dplyr::case_when(
    
    is.na(label_chr) ~
      NA_character_,
    
    stringr::str_detect(
      label_chr,
      "^[-−]?\\$|^[-−]?[0-9]"
    ) ~
      "Numeric",
    
    stringr::str_detect(
      label_lower_chr,
      "\\s+vs\\s+"
    ) ~
      "Comparison",
    
    stringr::str_detect(
      label_lower_chr,
      "carers? with|patient with"
    ) ~
      "Subgroup",
    
    stringr::str_detect(
      label_lower_chr,
      "dominant|dominated"
    ) ~
      "Status",
    
    stringr::str_detect(
      label_lower_chr,
      "icer|qaly|daly|cost saving"
    ) ~
      "Statistic",
    
    TRUE ~
      "Intervention"
    
  )
  
}
make_reviewer_guide_html <- function(
    visual_compare_tb,
    target_currency_chr = "AUD",
    target_price_year_int = 2024L
) {
  n_rows   <- nrow(visual_compare_tb)
  n_papers <- dplyr::n_distinct(visual_compare_tb$Paper_id)
  qa_vec   <- dplyr::coalesce(as.character(visual_compare_tb$QA_Flags), "")
  n_impl   <- sum(stringr::str_detect(qa_vec, "IMPLAUSIBLE"))
  n_flag   <- sum(nzchar(stringr::str_squish(qa_vec)) & !stringr::str_detect(qa_vec, "IMPLAUSIBLE"))
  n_clean  <- n_rows - n_impl - n_flag
  gen_date <- format(Sys.Date(), "%d %b %Y")
  tgt_yr   <- as.character(as.integer(target_price_year_int))
  tgt_curr <- as.character(target_currency_chr)
  tgt_lbl  <- paste(tgt_yr, tgt_curr)
  
  css_txt <- "
    .he-qa-wrap { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Arial, sans-serif; color: #1f2937; margin-bottom: 12px; }
    .he-qa-header { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 10px; background: #0f172a; color: #f8fafc; padding: 12px 16px; border-radius: 8px 8px 0 0; }
    .he-qa-title { font-size: 16px; font-weight: 700; margin: 0; }
    .he-qa-sub { font-size: 12px; color: #cbd5e1; margin-top: 2px; }
    .he-qa-pills { display: flex; flex-wrap: wrap; gap: 6px; }
    .he-pill { font-size: 12px; font-weight: 600; padding: 3px 9px; border-radius: 999px; background: #1e293b; color: #e2e8f0; border: 1px solid #334155; }
    .he-pill-clean { background: #d1e7dd; color: #0f5132; border-color: #a3cfbb; }
    .he-pill-flag  { background: #fff3cd; color: #664d03; border-color: #ffe69c; }
    .he-pill-impl  { background: #f8d7da; color: #842029; border-color: #f1aeb5; }
    .he-guide-outer { border: 1px solid #cbd5e1; border-top: none; border-radius: 0 0 8px 8px; background: #f8fafc; }
    .he-guide-outer > summary { cursor: pointer; padding: 10px 16px; font-weight: 600; font-size: 13.5px; color: #1e3a8a; list-style: none; display: flex; align-items: center; justify-content: space-between; }
    .he-guide-outer > summary::-webkit-details-marker { display: none; }
    .he-guide-outer > summary::after { content: '+ Expand Guide'; font-size: 12px; font-weight: 600; color: #2563eb; background: #eff6ff; padding: 2px 8px; border-radius: 4px; border: 1px solid #bfdbfe; }
    .he-guide-outer[open] > summary::after { content: '- Collapse Guide'; }
    .he-guide-body { padding: 4px 16px 14px 16px; border-top: 1px solid #e2e8f0; font-size: 13px; line-height: 1.5; }
    .he-sub { border: 1px solid #e2e8f0; border-radius: 6px; background: #ffffff; margin-top: 8px; }
    .he-sub > summary { cursor: pointer; padding: 8px 12px; font-weight: 600; font-size: 13px; color: #0f172a; background: #f1f5f9; border-radius: 6px; }
    .he-sub[open] > summary { border-bottom: 1px solid #e2e8f0; border-radius: 6px 6px 0 0; }
    .he-sub-content { padding: 10px 14px; }
    .he-sub-content p { margin: 0 0 8px 0; }
    .he-sub-content ul, .he-sub-content ol { margin: 4px 0 10px 0; padding-left: 20px; }
    .he-sub-content li { margin-bottom: 5px; }
    .he-sub-content h4 { margin: 12px 0 6px 0; font-size: 13px; color: #1e3a8a; border-bottom: 1px solid #e2e8f0; padding-bottom: 3px; }
    .he-tbl { width: 100%; border-collapse: collapse; margin: 6px 0 10px 0; font-size: 12.5px; }
    .he-tbl th, .he-tbl td { border: 1px solid #e2e8f0; padding: 6px 8px; text-align: left; vertical-align: top; }
    .he-tbl th { background: #f8fafc; font-weight: 600; color: #334155; }
    .he-code { font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: 11.5px; background: #f1f5f9; padding: 1px 4px; border-radius: 3px; color: #0f172a; }
    .he-swatch { display: inline-block; padding: 1px 7px; border-radius: 4px; font-weight: 600; font-size: 11.5px; }
    .he-sw-blue  { background: #eef6ff; color: #1e3a8a; border: 1px solid #bfdbfe; }
    .he-sw-red   { background: #f8d7da; color: #842029; border: 1px solid #f1aeb5; }
    .he-sw-amber { background: #fff3cd; color: #664d03; border: 1px solid #ffe69c; }
    .he-sw-green { background: #d1e7dd; color: #0f5132; border: 1px solid #a3cfbb; }
  "
  
  body_html <- "
  <div class='he-qa-wrap'>
    <div class='he-qa-header'>
      <div>
        <div class='he-qa-title'>Health Economic Extraction &amp; Harmonisation &mdash; Interactive Visual QA</div>
        <div class='he-qa-sub'>Target standard: <strong>__TGT_LBL__</strong> &bull; Generated: __GEN_DATE__ &bull; 1 row = 1 economic comparison (offline standalone)</div>
      </div>
      <div class='he-qa-pills'>
        <span class='he-pill'>__N_PAPERS__ Studies</span>
        <span class='he-pill'>__N_ROWS__ Comparisons</span>
        <span class='he-pill he-pill-clean'>Clean: __N_CLEAN__</span>
        <span class='he-pill he-pill-flag'>Flagged: __N_FLAG__</span>
        <span class='he-pill he-pill-impl'>Implausible: __N_IMPL__</span>
      </div>
    </div>

    <details class='he-guide-outer'>
      <summary>Reviewer Guide, Data Dictionary &amp; Validation Workflow</summary>
      <div class='he-guide-body'>
        <p style='margin-top:8px;'>Use this interactive table to audit extracted incremental costs, outcomes, cost-effectiveness (CE) metrics, and 95% confidence/uncertainty intervals against the original raw extraction sheets. All final monetary outputs are standardised to <strong>__TGT_LBL__</strong>.</p>

        <!-- 1. CORE RULES -->
        <details class='he-sub'>
          <summary>1. Core Pipeline Rules (What Was Automated vs. Preserved)</summary>
          <div class='he-sub-content'>
            <ol>
              <li><strong>Reviewer conversions are never overwritten.</strong> Where the original Master sheet already holds a reviewer-converted __TGT_LBL__ cost or ICER (differing from the native Extended sheet value by &gt;1%), the pipeline preserves the reviewer&rsquo;s number verbatim and audits it against official macroeconomic benchmarks.</li>
              <li><strong>Unconverted &amp; foreign-currency values are harmonised via CCEMG&ndash;EPPI-Centre order.</strong> Unconverted study-year costs and backfilled CIs are inflated (or deflated, for 2025&ndash;2026 price years) in their original local currency to __TGT_YR__ first, then converted to __TGT_CURR__ using __TGT_YR__ Purchasing Power Parities (PPPs).</li>
              <li><strong>Dual-track index routing &amp; Societal decomposition:</strong>
                <ul>
                  <li><em>Healthcare &amp; Payer perspectives</em> use national <strong>Health CPI</strong> (OECD COICOP 06) and <strong>Health PPP</strong> (OECD Health PPP, falling back to World Bank General series where unavailable).</li>
                  <li><em>Societal perspectives</em> are decomposed whenever a matching Healthcare/Payer row exists for the same comparison: the healthcare component uses the <strong>Health track</strong>, and the non-healthcare residual (&Delta;C<sub>Societal</sub> &minus; &Delta;C<sub>Healthcare</sub>) uses the <strong>General track</strong> (World Bank GDP Deflator + GDP PPP). Where no matching Healthcare row exists, total societal cost uses the <strong>General track</strong>.</li>
                </ul>
              </li>
              <li><strong>Confidence interval (CI) alignment:</strong> Backfilled study-year CE CIs are scaled to match the preserved reviewer CE point estimate whenever plausible, and every scaled CI is verified to bracket its point estimate.</li>
            </ol>
          </div>
        </details>

        <!-- 2. NAVIGATION & LEGEND -->
        <details class='he-sub'>
          <summary>2. Navigating Table Controls &amp; Colour Legend</summary>
          <div class='he-sub-content'>
            <h4>Toolbar Column Presets &amp; Controls</h4>
            <ul>
              <li><strong>Cost + Raw:</strong> Comparison ID, pricing metadata, pre- vs. post-conversion costs &amp; CIs, matched snippet, <span class='he-code'>QA_Flags</span>, and raw Summary/Extended cost text.</li>
              <li><strong>Outcome + Raw:</strong> Comparison ID, incremental outcome point estimates &amp; CIs, <span class='he-code'>QA_Flags</span>, and raw outcome text.</li>
              <li><strong>CE + Raw:</strong> Comparison ID, pricing metadata, CE point estimates, status (<span class='he-code'>Dominant</span>/<span class='he-code'>Dominated</span>), pre- vs. post-scaling CE CIs, matched snippet, and raw CE/ICER text.</li>
              <li><strong>QA &amp; Audit:</strong> Compact triage view pairing <span class='he-code'>QA_Status</span>, <span class='he-code'>Reviewer_Conversion_Status</span>, <span class='he-code'>QA_Flags</span>, and original vs. final Cost and CE point estimates.</li>
              <li><strong>Select Columns / Drag Headers:</strong> Toggle any individual column, or drag column headers left/right to place any two columns side-by-side.</li>
              <li><strong>Row Filters &amp; Export:</strong> Use the filter boxes directly below headers (multi-select dropdowns for categories, sliders for numbers, substring search for text). Long text cells scroll internally. <strong>Export Filtered CSV / Excel</strong> exports only the currently filtered rows and visible columns.</li>
            </ul>
            <h4>Visual Colour Legend</h4>
            <table class='he-tbl'>
              <thead><tr><th>Highlight</th><th>Columns</th><th>Meaning</th></tr></thead>
              <tbody>
                <tr><td><span class='he-swatch he-sw-blue'>Light Blue (Bold)</span></td><td><span class='he-code'>Incremental_Cost</span>, <span class='he-code'>Cost_Effectiveness_Value</span></td><td>Final authoritative __TGT_LBL__ values used in downstream synthesis.</td></tr>
                <tr><td><span class='he-swatch he-sw-red'>Red</span></td><td><span class='he-code'>QA_Status</span> (<span class='he-code'>Implausible</span>), <span class='he-code'>Reviewer_Conversion_Status</span></td><td>High-priority discrepancy: sign flip, wrong inflation/deflation direction, or &gt;25% divergence from official benchmarks.</td></tr>
                <tr><td><span class='he-swatch he-sw-amber'>Amber</span></td><td><span class='he-code'>QA_Status</span> (<span class='he-code'>Flagged</span>), <span class='he-code'>Reviewer_Conversion_Status</span></td><td>Needs verification: ambiguous match tie, Master vs. Extended disagreement, CI bracket issue, or 10%&ndash;25% index source difference.</td></tr>
                <tr><td><span class='he-swatch he-sw-green'>Green</span></td><td><span class='he-code'>QA_Status</span> (<span class='he-code'>Clean</span>), <span class='he-code'>Reviewer_Conversion_Status</span></td><td>No automated QA flags triggered; reviewer conversion aligns within 10% of official benchmarks.</td></tr>
              </tbody>
            </table>
          </div>
        </details>

        <!-- 3. DATA DICTIONARY -->
        <details class='he-sub'>
          <summary>3. Field-by-Field Data Dictionary</summary>
          <div class='he-sub-content'>
            <h4>A. Comparison Identity &amp; Triage</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Paper_id</span>, <span class='he-code'>Author_Year</span></td><td>Unique study ID and citation label.</td><td>Copied directly from Master / Extended sheets.</td></tr>
                <tr><td><span class='he-code'>Country</span></td><td>Primary study country for macro index lookup.</td><td>Resolved from study metadata; multi-country strings match the country aligned with <span class='he-code'>Source_Currency</span>.</td></tr>
                <tr><td><span class='he-code'>Perspective</span>, <span class='he-code'>Time_Horizon</span>, <span class='he-code'>Outcome_Measure</span></td><td>Economic perspective, modelling/trial horizon, and effectiveness unit (e.g., QALY, DALY, K10).</td><td>Cleaned labels from Master/Extended sheets (<span class='he-code'>NA</span> where single/unspecified).</td></tr>
                <tr><td><span class='he-code'>QA_Status</span></td><td>Quick triage bucket (<span class='he-code'>Implausible</span>, <span class='he-code'>Flagged</span>, <span class='he-code'>Clean</span>).</td><td>Derived from <span class='he-code'>QA_Flags</span> severity.</td></tr>
                <tr><td><span class='he-code'>Final_Intervention</span> / <span class='he-code'>Final_Comparator</span></td><td>Evaluated intervention and reference comparator arms.</td><td>Standardised arm descriptions from Master extraction.</td></tr>
              </tbody>
            </table>

            <h4>B. Pricing Metadata &amp; Conversion Provenance</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Source_Currency</span></td><td>Original 3-letter ISO currency code (e.g., AUD, GBP, USD, EUR).</td><td>Priority: Summary pricing column &rarr; Extended pricing column &rarr; Extended text currency symbols &rarr; country default.</td></tr>
                <tr><td><span class='he-code'>Source_Price_Year</span></td><td>Original base/costing year of the study.</td><td>Parsed from <span class='he-code'>Year_of_Pricing</span> (Extended) or <span class='he-code'>Year of pricing &amp; Discounting</span> (Summary). Financial years (e.g., 2018&ndash;19) resolve to end year (2019). Falls back to Publication Year &minus; 1 only if unreported.</td></tr>
                <tr><td><span class='he-code'>Conversion_Index_Track</span></td><td>Macroeconomic index track applied to this row.</td><td><span class='he-code'>Health_PPP_CPI</span>, <span class='he-code'>Societal_Decomposed_Health_Plus_General</span>, <span class='he-code'>General_GDP_CPI</span>, or <span class='he-code'>Reviewer_Matched_CE_Scale</span> (<span class='he-code'>NA</span> if untouched).</td></tr>
                <tr><td><span class='he-code'>Conversion_Factor_Applied</span></td><td>Exact numeric multiplier applied to pre-conversion figures.</td><td>Official <span class='he-code'>CPI &times; PPP</span> factor, effective blended ratio for same-sign decomposed Societal rows, or verified reviewer ratio for CE CI scaling.</td></tr>
              </tbody>
            </table>

            <h4>C. Incremental Cost (Pre-Conversion vs. Final __TGT_LBL__)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Master_Orig_Cost</span></td><td>Original incremental cost recorded in Master.</td><td>Copied verbatim prior to backfilling or harmonisation.</td></tr>
                <tr><td><span class='he-code'>Ext_Matched_Cost</span></td><td>Native study-year incremental cost from Extended sheet.</td><td>Parsed from <span class='he-code'>Matched_Cost_Ext_Text</span> in original currency &amp; year.</td></tr>
                <tr><td><span class='he-code'>Cost_Pre_Conversion</span></td><td>Cost value immediately prior to CPI/PPP scaling.</td><td>Equals <span class='he-code'>Master_Orig_Cost</span> if present, else backfilled <span class='he-code'>Ext_Matched_Cost</span>.</td></tr>
                <tr><td><strong><span class='he-code'>Incremental_Cost</span></strong></td><td><strong>Final incremental cost in __TGT_LBL__.</strong></td><td>Preserved reviewer conversion, or <span class='he-code'>Cost_Pre_Conversion</span> adjusted via the assigned index track / Societal decomposition.</td></tr>
                <tr><td><span class='he-code'>Cost_CI_Lower/Upper_Pre_Conversion</span></td><td>95% CI/UI bounds immediately prior to harmonisation.</td><td>Pre-scaling snapshot.</td></tr>
                <tr><td><strong><span class='he-code'>Cost_CI_Lower</span> / <span class='he-code'>Cost_CI_Upper</span></strong></td><td><strong>Final 95% CI/UI bounds in __TGT_LBL__.</strong></td><td>Scaled alongside <span class='he-code'>Incremental_Cost</span> (opposite-sign decomposed Societal CIs use the General index and pass bracket checks).</td></tr>
                <tr><td><span class='he-code'>Cost_Point_Source</span>, <span class='he-code'>Cost_CI_Source</span></td><td>Source provenance of final cost point and CI.</td><td><span class='he-code'>Master</span>, <span class='he-code'>Extended_Backfill</span>, <span class='he-code'>Extended_Backfill_CPI_Only</span>, or <span class='he-code'>Extended_Backfill_PPP_and_CPI</span>.</td></tr>
                <tr><td><span class='he-code'>Matched_Cost_Ext_Text</span></td><td>Exact parsed snippet from Extended matched to this row.</td><td>Automated context match on paper, arm, perspective, and horizon.</td></tr>
              </tbody>
            </table>

            <h4>D. Incremental Outcome (Unscaled)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Incremental_Outcome</span>, <span class='he-code'>Ext_Matched_Outcome</span></td><td>Final and Extended-matched incremental effectiveness (e.g., QALYs, DALYs).</td><td>Extracted from Master or backfilled from Extended; never currency-scaled.</td></tr>
                <tr><td><span class='he-code'>Outcome_CI_Lower</span>, <span class='he-code'>Outcome_CI_Upper</span></td><td>95% CI/UI bounds for incremental outcome.</td><td>Extracted from Master or backfilled from Extended text.</td></tr>
              </tbody>
            </table>

            <h4>E. Cost-Effectiveness (ICER / ROI / BCR / NMB)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th><th>Derivation</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Master_Orig_CE</span>, <strong><span class='he-code'>Cost_Effectiveness_Value</span></strong></td><td>Original Master CE value and final authoritative numeric CE value in __TGT_LBL__.</td><td>Reviewer-converted Master CE values are preserved verbatim (never overwritten).</td></tr>
                <tr><td><span class='he-code'>Cost_Effectiveness_Status</span></td><td>Qualitative quadrant outcome (<span class='he-code'>Dominant</span>, <span class='he-code'>Dominated</span>, <span class='he-code'>Similar</span>).</td><td>Parsed from Master/Summary CE text when non-numeric.</td></tr>
                <tr><td><span class='he-code'>CE_CI_Lower/Upper_Pre_Conversion</span></td><td>CE CI bounds prior to harmonisation.</td><td>Snapshot before backfilled study-year CE CIs were scaled.</td></tr>
                <tr><td><strong><span class='he-code'>CE_CI_Lower</span> / <span class='he-code'>CE_CI_Upper</span></strong></td><td><strong>Final numeric CE CI bounds.</strong></td><td>Scaled to match preserved reviewer CE scale when backfilled from unadjusted Extended text; untouched for dimensionless ROI/BCR or qualitative bounds.</td></tr>
                <tr><td><span class='he-code'>CE_CI_Source</span>, <span class='he-code'>Matched_CE_Ext_Text</span></td><td>Provenance of CE CI and exact matched Extended/Summary CE snippet.</td><td>Used to align backfilled CIs and audit reviewer conversions.</td></tr>
              </tbody>
            </table>

            <h4>F. QA &amp; Harmonisation Audit Fields + G. Raw Ground-Truth Source Text</h4>
            <table class='he-tbl'>
              <thead><tr><th>Column</th><th>Meaning</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>Harmonisation_Flag</span></td><td>Informational log of every automated scaling, preservation, or Societal decomposition action applied.</td></tr>
                <tr><td><span class='he-code'>Reviewer_Conversion_Status</span></td><td>Audit verdict comparing reviewer-implied multiplier against official Health/General benchmarks.</td></tr>
                <tr><td><span class='he-code'>QA_Flags</span></td><td>Semicolon-separated actionable warnings requiring reviewer verification.</td></tr>
                <tr><td><span class='he-code'>Raw_Sum_Pricing</span>, <span class='he-code'>Raw_Ext_Pricing</span></td><td>Verbatim pricing/discounting text from original Summary &amp; Extended sheets.</td></tr>
                <tr><td><span class='he-code'>Raw_Sum_Costs</span>, <span class='he-code'>Raw_Sum_Out</span>, <span class='he-code'>Raw_Sum_CE_2024</span></td><td>Verbatim Costs, Outcomes, and 2024 AUD CE cells from original Summary sheet.</td></tr>
                <tr><td><span class='he-code'>Raw_Ext_Results</span>, <span class='he-code'>Raw_Ext_ICER</span></td><td>Verbatim full Results and ICER/ROI/BCR text blocks from original Extended sheet.</td></tr>
              </tbody>
            </table>
          </div>
        </details>

        <!-- 4. FLAG REFERENCE -->
        <details class='he-sub'>
          <summary>4. Interpreting QA Flags &amp; Harmonisation Codes</summary>
          <div class='he-sub-content'>
            <h4>Actionable Warnings (<span class='he-code'>QA_Flags</span>)</h4>
            <table class='he-tbl'>
              <thead><tr><th>Flag</th><th>Meaning</th><th>What to Check</th></tr></thead>
              <tbody>
                <tr><td><span class='he-code'>REVIEWER_CONVERSION_IMPLAUSIBLE</span></td><td>Sign flip, wrong inflation/deflation direction, or &gt;25% divergence from both Health and General official factors.</td><td>Compare <span class='he-code'>Master_Orig_CE</span> / <span class='he-code'>Master_Orig_Cost</span> against <span class='he-code'>Raw_Sum_CE_2024</span> &amp; <span class='he-code'>Raw_Ext_Results</span> for copy-paste errors, arm shifts, or unit mismatches.</td></tr>
                <tr><td><span class='he-code'>REVIEWER_CONVERSION_SOURCE_DIFF</span></td><td>Reviewer conversion differs by 10%&ndash;25% from the nearest official factor.</td><td>Usually a different published CPI/FX source, or a study-year figure accidentally left uninflated. Verify against <span class='he-code'>Raw_Sum_CE_2024</span>.</td></tr>
                <tr><td><span class='he-code'>*_MASTER_EXT_DISAGREE</span></td><td>Master and matched Extended values disagree beyond conversion/rounding tolerance.</td><td>Check for Master typos, per-patient vs. cohort unit differences, or wrong-arm automated matching.</td></tr>
                <tr><td><span class='he-code'>*_AMBIGUOUS_TIE</span></td><td>Multiple Extended snippets tied equally during matching (<span class='he-code'>AMBIGUOUS_TIE:</span> prefix).</td><td>Read <span class='he-code'>Raw_Ext_Results</span> to confirm the right comparison value was captured or fill missing <span class='he-code'>NA</span>s.</td></tr>
                <tr><td><span class='he-code'>*_POINT_OUTSIDE_CI</span> / <span class='he-code'>*_FAILED_BRACKET</span></td><td>Point estimate falls outside lower&ndash;upper CI bounds (or scaled CI failed bracket verification).</td><td>Check whether a CI from a different arm or metric (e.g., NMB vs. ICER) attached to the row.</td></tr>
              </tbody>
            </table>
            <h4>Informational Audit Codes (<span class='he-code'>Harmonisation_Flag</span> &mdash; Not Errors)</h4>
            <ul>
              <li><span class='he-code'>COST_PRESERVED_REVIEWER_CONVERSION</span> &mdash; Master cost was already converted by reviewers and kept unchanged.</li>
              <li><span class='he-code'>COST_PT_HEALTH_PPP_CPI</span> / <span class='he-code'>COST_PT_GENERAL_GDP_CPI</span> &mdash; Unconverted cost (and CI) harmonised on the Health or General track.</li>
              <li><span class='he-code'>COST_PT_SOCIETAL_DECOMPOSED_*</span> &mdash; Societal cost decomposed into Healthcare (Health track) + Non-Healthcare (General track).</li>
              <li><span class='he-code'>SOCIETAL_CI_BLENDED_FACTOR</span> / <span class='he-code'>SOCIETAL_CI_APPROX_GENERAL_INDEX</span> &mdash; Decomposed Societal CI scaled via exact blended ratio (same-sign components) or General track factor (opposite-sign components, bracket-verified).</li>
              <li><span class='he-code'>CE_CI_ALIGNED_TO_REVIEWER_SCALE</span> &mdash; Backfilled study-year CE CI scaled to match the reviewer&rsquo;s preserved __TGT_LBL__ CE point estimate.</li>
            </ul>
          </div>
        </details>

        <!-- 5. VALIDATION WORKFLOW -->
        <details class='he-sub'>
          <summary>5. Step-by-Step Reviewer Validation Workflow</summary>
          <div class='he-sub-content'>
            <ol>
              <li><strong>Triage Red (<span class='he-code'>Implausible</span>) rows first:</strong> Click <strong>QA &amp; Audit</strong> and filter <span class='he-code'>QA_Status</span> to <strong>Implausible</strong>. Switch to <strong>Cost + Raw</strong> or <strong>CE + Raw</strong> (keeping <span class='he-code'>Paper_id</span> filtered) and check the blue final value against <span class='he-code'>Raw_Sum_CE_2024</span>, <span class='he-code'>Raw_Sum_Costs</span>, and <span class='he-code'>Raw_Ext_Results</span>.</li>
              <li><strong>Work through Amber (<span class='he-code'>Flagged</span>) rows by flag family:</strong> Filter <span class='he-code'>QA_Status</span> to <strong>Flagged</strong>, then filter <span class='he-code'>QA_Flags</span> sequentially for: (a) <span class='he-code'>DISAGREE</span>, (b) <span class='he-code'>OUTSIDE_CI</span> / <span class='he-code'>FAILED_BRACKET</span>, (c) <span class='he-code'>AMBIGUOUS_TIE</span>, and (d) <span class='he-code'>SOURCE_DIFF</span>.</li>
              <li><strong>Spot-check automated harmonisations &amp; Societal splits:</strong> Clear filters, click <strong>Cost + Raw</strong>, and filter <span class='he-code'>Harmonisation_Flag</span> to <span class='he-code'>DECOMPOSED</span> or <span class='he-code'>PPP_AND_CPI</span>. Confirm <span class='he-code'>Source_Currency</span>, <span class='he-code'>Source_Price_Year</span>, and <span class='he-code'>Conversion_Factor_Applied</span> against <span class='he-code'>Raw_Ext_Pricing</span> and <span class='he-code'>Raw_Sum_Pricing</span>.</li>
              <li><strong>Verify Outcome completeness:</strong> Click <strong>Outcome + Raw</strong>, scan rows where <span class='he-code'>Incremental_Outcome</span> is blank, and check <span class='he-code'>Raw_Sum_Out</span> / <span class='he-code'>Raw_Ext_Results</span> to distinguish truly unreported outcomes from unparsed text.</li>
              <li><strong>Export decisions for reproducible updates:</strong> With your filtered subset visible, click <strong>Export Filtered Excel</strong> and add two columns&mdash;<span class='he-code'>Reviewer_Decision</span> (<span class='he-code'>Approved</span> / <span class='he-code'>Edit_Master</span> / <span class='he-code'>Override_Price_Year</span> / <span class='he-code'>Fix_Match</span>) and <span class='he-code'>Reviewer_Note</span>&mdash;so manual corrections feed cleanly back into the R pipeline.</li>
            </ol>
          </div>
        </details>
      </div>
    </details>
  </div>
  "
  
  tokens <- list(
    `__TGT_LBL__`  = tgt_lbl,
    `__TGT_YR__`   = tgt_yr,
    `__TGT_CURR__` = tgt_curr,
    `__GEN_DATE__` = gen_date,
    `__N_PAPERS__` = as.character(n_papers),
    `__N_ROWS__`   = as.character(n_rows),
    `__N_CLEAN__`  = as.character(n_clean),
    `__N_FLAG__`   = as.character(n_flag),
    `__N_IMPL__`   = as.character(n_impl)
  )
  for (nm in names(tokens)) {
    body_html <- gsub(nm, tokens[[nm]], body_html, fixed = TRUE)
  }
  
  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(css_txt)),
    htmltools::HTML(body_html)
  )
}
make_row_footnote_labels_chr <- function(sub_tb) {
  desc_chr     <- stringr::str_squish(as.character(sub_tb[["Specific_Interventions"]]))
  has_desc_lgl <- !is.na(desc_chr) & nzchar(desc_chr) &
    !desc_chr %in% c("—", "-", "NA", "No detailed intervention description recorded.")
  labels_chr   <- rep(NA_character_, nrow(sub_tb))
  if (any(has_desc_lgl)) {
    labels_chr[has_desc_lgl] <- make_alpha_footnote_labels_chr(sum(has_desc_lgl))
  }
  labels_chr
}
make_scaled_numeric_values <- function(
    values_dbl,
    scales_chr,
    scale_multipliers_dbl
) {
  multipliers_dbl <- unname(
    scale_multipliers_dbl[scales_chr]
  )
  multipliers_dbl[is.na(multipliers_dbl)] <- 1
  values_dbl * multipliers_dbl
}
make_sec_a_ce_chr <- function(
    work_tb,
    t_low_aud_1L_dbl  = 64000,
    t_high_aud_1L_dbl = 96000,
    prob_cut_1L_dbl   = 0.60
) {
  wtp_ref_dbl <- dplyr::coalesce(work_tb$.study_wtp_aud_dbl, work_tb$.ce_val_dbl)
  
  dplyr::case_when(
    work_tb$.stat_chr == "ROI" & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl > 1 &
      (!work_tb$.has_prob_lgl & !work_tb$.has_ce_ci_lgl) ~
      "Read paper and make judgement call, check with CM if still unsure",
    work_tb$.stat_chr == "ROI" & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl < 1 &
      (!work_tb$.has_prob_lgl & !work_tb$.has_ce_ci_lgl) ~ "Not CE",
    
    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl > 0 &
      get_ci_excludes_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~ "CE",
    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) & work_tb$.ce_val_dbl < 0 &
      get_ci_excludes_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~ "Not CE",
    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) &
      get_ci_crosses_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~ "Uncertain",
    work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) &
      (!work_tb$.has_prob_lgl & !work_tb$.has_ce_ci_lgl) ~ "Uncertain",
    
    work_tb$.stat_chr == "ICER" & work_tb$.ce_status_chr == "dominated" ~ "Not CE",
    work_tb$.stat_chr == "ICER" & work_tb$.sw_quad_lgl & !is.na(wtp_ref_dbl) &
      wtp_ref_dbl > t_low_aud_1L_dbl ~ "CE",
    work_tb$.stat_chr == "ICER" & work_tb$.sw_quad_lgl & !is.na(wtp_ref_dbl) &
      wtp_ref_dbl < t_low_aud_1L_dbl ~ "Not CE",
    
    work_tb$.stat_chr == "ICER" &
      (work_tb$.ce_status_chr == "dominant" | (!is.na(wtp_ref_dbl) & wtp_ref_dbl < t_low_aud_1L_dbl)) ~
      dplyr::case_when(
        work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl >= prob_cut_1L_dbl ~ "CE",
        work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl < prob_cut_1L_dbl  ~ "Uncertain",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_hi_dbl < t_low_aud_1L_dbl ~ "CE",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_lo_dbl >= t_low_aud_1L_dbl &
          work_tb$.ce_hi_dbl <= t_high_aud_1L_dbl ~ "Marginally CE",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_hi_dbl > t_high_aud_1L_dbl ~ "Uncertain",
        TRUE ~ "Uncertain"
      ),
    
    work_tb$.stat_chr == "ICER" & !is.na(wtp_ref_dbl) &
      wtp_ref_dbl >= t_low_aud_1L_dbl & wtp_ref_dbl <= t_high_aud_1L_dbl ~
      dplyr::case_when(
        work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl >= prob_cut_1L_dbl ~ "Marginally CE",
        work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl < prob_cut_1L_dbl  ~ "Uncertain",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_lo_dbl >= t_low_aud_1L_dbl &
          work_tb$.ce_hi_dbl <= t_high_aud_1L_dbl ~ "Marginally CE",
        work_tb$.has_ce_ci_lgl & work_tb$.ce_hi_dbl > t_high_aud_1L_dbl ~ "Uncertain",
        TRUE ~ "Uncertain"
      ),
    
    work_tb$.stat_chr == "ICER" & !is.na(wtp_ref_dbl) & wtp_ref_dbl > t_high_aud_1L_dbl ~
      dplyr::case_when(
        work_tb$.has_ce_ci_lgl & work_tb$.ce_lo_dbl > t_high_aud_1L_dbl ~ "Not CE",
        work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl < prob_cut_1L_dbl  ~ "Not CE",
        (!work_tb$.has_prob_lgl & !work_tb$.has_ce_ci_lgl)              ~ "Not CE",
        TRUE ~ "Uncertain"
      ),
    
    TRUE ~ NA_character_
  )
}

make_sec_b_ce_chr <- function(work_tb) {
  dplyr::case_when(
    work_tb$.cost_dir_chr == "lower" & work_tb$.qaly_dir_chr == "higher" ~ "CE (Dominant)",
    work_tb$.cost_dir_chr == "lower" & work_tb$.qaly_dir_chr == "ns"     ~ "CE (cost-saving)",
    work_tb$.cost_dir_chr == "higher" & work_tb$.qaly_dir_chr == "lower" ~ "Not CE (Dominated)",
    work_tb$.cost_dir_chr == "higher" & work_tb$.qaly_dir_chr == "higher" ~
      "Check calculated ICER if >/< thresholds",
    work_tb$.cost_dir_chr == "ns" & work_tb$.qaly_dir_chr == "ns"         ~ "Uncertain",
    work_tb$.cost_dir_chr == "ns" & work_tb$.qaly_dir_chr == "higher"     ~ "CE",
    work_tb$.cost_dir_chr == "ns" & work_tb$.qaly_dir_chr == "lower"      ~ "Not CE",
    TRUE ~ NA_character_
  )
}

make_sec_c_ce_chr <- function(work_tb) {
  dplyr::case_when(
    work_tb$.ce_status_chr == "dominant"  ~ "CE",
    work_tb$.ce_status_chr == "dominated" ~ "Not CE",
    TRUE ~ "Uncertain"
  )
}

make_sec_d_ce_chr <- function(
    work_tb,
    base_class_chr,
    t_low_aud_1L_dbl  = 64000,
    t_high_aud_1L_dbl = 96000,
    wtp_aud_1L_dbl    = 96000,
    prob_cut_1L_dbl   = 0.60
) {
  wtp_aud_dbl <- dplyr::coalesce(work_tb$.conv_wtp_aud_dbl, work_tb$.study_wtp_aud_dbl, wtp_aud_1L_dbl)
  
  dplyr::case_when(
    work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl > t_high_aud_1L_dbl &
      work_tb$.stat_chr %in% c("INMB", "NMB") & !is.na(work_tb$.ce_val_dbl) &
      work_tb$.ce_val_dbl > 0 & get_ci_excludes_zero(work_tb$.ce_lo_dbl, work_tb$.ce_hi_dbl) ~
      "Read paper and make judgement call, check with CM if still unsure",
    work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl > t_high_aud_1L_dbl &
      work_tb$.has_prob_lgl & work_tb$.prob_ce_dbl >= prob_cut_1L_dbl ~
      "Judgement call, check with Cathy",
    work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl > t_high_aud_1L_dbl ~
      "Not CE",
    work_tb$.is_intl_lgl & !is.na(wtp_aud_dbl) & wtp_aud_dbl < t_high_aud_1L_dbl ~
      base_class_chr,
    TRUE ~ base_class_chr
  )
}
make_side_by_side_pf_tb <- function(aus_tb, intl_tb, pool_tb, key_cols_chr) {
  prep_cohort_tb <- function(tb, prefix_1L) {
    tb %>%
      dplyr::transmute(
        dplyr::across(dplyr::all_of(key_cols_chr)),
        !!paste0(prefix_1L, "_Papers")      := .data[["Papers"]],
        !!paste0(prefix_1L, "_Comparisons") := .data[["Comparisons"]],
        !!paste0(prefix_1L, "_CE")          := .data[["Cost-effective"]],
        !!paste0(prefix_1L, "_Not_CE")      := .data[["Not cost-effective"]],
        !!paste0(prefix_1L, "_Uncertain")   := .data[["Uncertain cost-effectiveness"]],
        !!paste0(prefix_1L, "_Pct_CE")      := round(100 * .data[["Cost-effective"]] / pmax(.data[["Comparisons"]], 1L), 1)
      )
  }
  
  pool_sbs_tb <- prep_cohort_tb(pool_tb, "Pooled")
  aus_sbs_tb  <- prep_cohort_tb(aus_tb, "Aus")
  intl_sbs_tb <- prep_cohort_tb(intl_tb, "Intl")
  
  count_cols_chr <- grep("_(Papers|Comparisons|CE|Not_CE|Uncertain)$",
                         c(names(pool_sbs_tb), names(aus_sbs_tb), names(intl_sbs_tb)),
                         value = TRUE)
  
  pool_sbs_tb %>%
    dplyr::left_join(aus_sbs_tb, by = key_cols_chr) %>%
    dplyr::left_join(intl_sbs_tb, by = key_cols_chr) %>%
    dplyr::mutate(
      dplyr::across(dplyr::all_of(unique(count_cols_chr)), ~ tidyr::replace_na(.x, 0L))
    ) %>%
    dplyr::arrange(dplyr::desc(.data[["Pooled_Papers"]]), dplyr::desc(.data[["Pooled_Comparisons"]]))
}
make_stage1_master_ls <- function(
    updated_inputs_ls,
    config_ls = make_he_pipeline_config_ls()
) {
  sum_tb  <- updated_inputs_ls$summary
  if (!".summary_row_id" %in% names(sum_tb)) {
    sum_tb <- dplyr::mutate(sum_tb, .summary_row_id = dplyr::row_number())
  }
  ext_tb  <- updated_inputs_ls$extended
  is_full <- identical(config_ls$extraction_scope_chr, "full")
  ont     <- config_ls$stage1_ontology_ls %||% make_stage1_ontology_ls()
  grain_cols_chr <- config_ls$grain_cols_chr
  
  # 1. Detect Summary CE result column(s) dynamically (works across data cuts/price years)
  sum_ce_cols <- if (exists("get_summary_ce_result_cols", mode = "function")) {
    get_summary_ce_result_cols(sum_tb)
  } else {
    grep("cost[- ]effectiveness|icer", names(sum_tb), ignore.case = TRUE, value = TRUE)
  }
  if (length(sum_ce_cols) == 0L) {
    stop("Stage 1: No CE result column detected in summary sheet.", call. = FALSE)
  }
  
  ce_raw_vec <- if (length(sum_ce_cols) == 1L) {
    as.character(sum_tb[[sum_ce_cols[1L]]])
  } else {
    apply(sum_tb[, sum_ce_cols, drop = FALSE], 1L, function(r) {
      v <- stringr::str_squish(as.character(r))
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v) == 0L) NA_character_ else paste(v, collapse = "\n")
    })
  }
  
  # 2. Merge summary + available extended columns safely
  processed_tb <- sum_tb %>%
    dplyr::mutate(
      Paper_id       = as.character(.data$Paper_id),
      CE_Results_Raw = ce_raw_vec
    )
  
  if (!is.null(ext_tb) && nrow(ext_tb) > 0L) {
    ext_join_tb <- ext_tb %>%
      dplyr::mutate(Paper_id = as.character(.data$Paper_id))
    if ("Comparator" %in% names(ext_join_tb)) {
      ext_join_tb <- dplyr::rename(ext_join_tb, Comparator_Ext = "Comparator")
    }
    ext_keep_cols <- intersect(
      c("Paper_id", "Comparator_Ext", "Population extract", "Diagnosis",
        "Setting", "Setting_Category", "Results", "No. intervention evaluated"),
      names(ext_join_tb)
    )
    processed_tb <- dplyr::left_join(
      processed_tb,
      dplyr::select(ext_join_tb, dplyr::all_of(ext_keep_cols)),
      by = "Paper_id"
    )
  }
  
  for (col_nm in c("Perspective", "Evaluation methods", "Time horizon", "Intervention description")) {
    if (!col_nm %in% names(processed_tb)) processed_tb[[col_nm]] <- NA_character_
  }
  processed_tb <- dplyr::mutate(processed_tb, Study_Perspective = .data$Perspective)
  
  # 3. Cost & Outcome extraction from extended$Results (full mode only)
  empty_cost_tb <- tibble::tibble(Paper_id = character(), Cost_Type = character(), Cost_Value = numeric())
  empty_out_tb  <- tibble::tibble(Paper_id = character(), Outcome_Dimension = character(), Outcome_Value = numeric())
  
  has_ext_results <- !is.null(ext_tb) && "Results" %in% names(ext_tb) && nrow(ext_tb) > 0L
  
  if (is_full && has_ext_results) {
    ext_res_tb <- ext_tb %>%
      dplyr::transmute(Paper_id = as.character(.data$Paper_id), Results = .data$Results)
    
    cost_tb <- ext_res_tb %>%
      transform_to_extract_costs(
        source_col                   = Results,
        cost_type_patterns_ls        = ont$cost_type_patterns_ls,
        cost_terminator_patterns_chr = ont$cost_terminator_patterns_chr,
        cost_direction_patterns_ls   = ont$cost_direction_patterns_ls,
        scale_multipliers_dbl        = ont$scale_multipliers_dbl
      )
    
    cost_final_tb <- cost_tb %>%
      dplyr::filter(!is.na(.data$Cost_Type), .data$Cost_Status == "Numeric") %>%
      dplyr::select("Paper_id", "Cost_Type", "Cost_Value")
    
    outcome_tb <- ext_res_tb %>%
      dplyr::rowwise() %>%
      dplyr::mutate(
        Outcome_Blocks = list(
          get_outcome_blocks(
            text_chr                        = .data$Results,
            outcome_patterns_ls             = ont$outcome_patterns_ls,
            outcome_terminator_patterns_chr = ont$outcome_terminator_patterns_chr
          )
        )
      ) %>%
      dplyr::ungroup() %>%
      tidyr::unnest("Outcome_Blocks")
    
    if (nrow(outcome_tb) > 0L) {
      g_ids <- ont$outcome_grammar_paper_ids_ls
      outcome_details_tb <- outcome_tb %>%
        dplyr::mutate(
          Detected_Outcome_Dimensions = purrr::map2_chr(
            .data$Outcome_Type, .data$Outcome_Text,
            function(outcome_type_chr, outcome_text_chr) {
              det <- get_detected_dimensions(outcome_text_chr, ont$outcome_dimension_patterns_ls)
              if (is.na(det) || !nzchar(det)) outcome_type_chr else det
            }
          )
        ) %>%
        transform_to_expand_result_dimensions(
          source_col = Detected_Outcome_Dimensions,
          output_col = "Outcome_Dimension"
        ) %>%
        transform_to_extract_dimension_text(
          source_col                       = Outcome_Text,
          dimension_col                    = Outcome_Dimension,
          detected_dimensions_col          = Detected_Outcome_Dimensions,
          dimension_separator_patterns_chr = ont$result_dimension_separator_patterns_chr,
          output_col                       = "Outcome_Dimension_Text",
          result_dimension_patterns_ls     = ont$result_dimension_patterns_ls,
          result_status_patterns_ls        = ont$result_status_patterns_ls
        ) %>%
        dplyr::mutate(
          Needs_Multidimension_Fix = .data$Detected_Outcome_Dimensions %in% ont$multi_dimension_patterns_chr,
          Final_Outcome_Dimension_Text = dplyr::case_when(
            .data$Needs_Multidimension_Fix ~ purrr::map2_chr(
              .data$Outcome_Text, .data$Outcome_Dimension,
              ~ get_multidimension_outcome_text(
                outcome_text_chr                   = .x,
                outcome_dimension_chr              = .y,
                multidimension_outcome_patterns_ls = ont$multidimension_outcome_patterns_ls
              )
            ),
            TRUE ~ .data$Outcome_Dimension_Text
          )
        ) %>%
        dplyr::rowwise() %>%
        dplyr::mutate(
          Outcome_Details = list(
            get_outcome_details(
              outcome_text_chr          = .data$Final_Outcome_Dimension_Text,
              outcome_dimension_chr     = .data$Outcome_Dimension,
              outcome_value_patterns_ls = ont$outcome_value_patterns_ls
            )
          )
        ) %>%
        dplyr::ungroup() %>%
        tidyr::unnest("Outcome_Details") %>%
        dplyr::mutate(
          Is_Outcome_Ratio = validate_is_outcome_ratio(
            .data$Outcome_Text,
            outcome_ratio_patterns_chr = ont$outcome_ratio_patterns_chr
          ),
          Outcome_Grammar = dplyr::case_when(
            .data$Paper_id %in% (g_ids$Embedded_CE_Tuple      %||% character()) ~ "Embedded_CE_Tuple",
            .data$Paper_id %in% (g_ids$Clinical_Outcome_Table %||% character()) ~ "Clinical_Outcome_Table",
            .data$Paper_id %in% (g_ids$ICER_Only              %||% character()) ~ "ICER_Only",
            .data$Paper_id %in% (g_ids$Narrative              %||% character()) ~ "Narrative",
            .data$Paper_id %in% (g_ids$Non_Standard_Outcome   %||% character()) ~ "Non_Standard_Outcome",
            .data$Is_Outcome_Ratio                                              ~ "Outcome_Ratio",
            TRUE                                                                ~ "Incremental_Outcome"
          )
        )
      
      outcome_final_tb <- outcome_details_tb %>%
        dplyr::filter(.data$Outcome_Grammar == "Incremental_Outcome") %>%
        dplyr::select("Paper_id", "Outcome_Dimension", "Outcome_Value")
    } else {
      outcome_final_tb <- empty_out_tb
    }
  } else {
    cost_final_tb    <- empty_cost_tb
    outcome_final_tb <- empty_out_tb
  }
  
  # 4. Expand & parse Cost-Effectiveness results
  dim_src_cols_chr <- intersect(
    c("Statistic_Context", "CE_Pre_Item_Text", "Statistic_Text", "Outcomes"),
    c(names(processed_tb), "Statistic_Context", "CE_Pre_Item_Text", "Statistic_Text")
  )
  
  processed_tb <- processed_tb %>%
    transform_to_expand_perspectives(
      source_col              = CE_Results_Raw,
      perspective_patterns_ls = ont$perspective_patterns_ls,
      perspective_col         = "Result_Perspective"
    ) %>%
    transform_to_expand_ce_statistics(
      source_col            = CE_Results_Raw,
      statistic_patterns_ls = ont$statistic_patterns_ls,
      statistic_col         = "Statistic_Type",
      statistic_text_col    = "Statistic_Text",
      original_text_col     = "Statistic_Source"
    ) %>%
    transform_to_expand_numbered_items(
      source_col        = Statistic_Text,
      item_nbr_col      = "CE_Item_Nbr",
      item_seq_col      = "CE_Item_Seq",
      item_text_col     = "CE_Item_Text",
      pre_item_text_col = "CE_Pre_Item_Text",
      post_item_text_col = "CE_Post_Item_Text",
      original_text_col = "CE_Raw"
    ) %>%
    dplyr::mutate(
      Intervention_Label = dplyr::if_else(
        !is.na(.data$CE_Item_Nbr),
        stringr::str_extract(.data$CE_Item_Text, "^[^:]+"),
        NA_character_
      )
    ) %>%
    transform_to_extract_ce_perspective(
      source_col          = CE_Item_Text,
      variants_ls         = ont$perspective_patterns_ls,
      perspective_col     = "Result_Perspective",
      original_text_col   = "CE_Item_Text_Original",
      matched_pattern_col = "Matched_Perspective"
    ) %>%
    transform_to_extract_trailing_text(
      source_col           = CE_Item_Text,
      trailing_text_col    = "CE_Trailing_Text",
      section_patterns_chr = ont$trailing_section_patterns_chr
    ) %>%
    dplyr::mutate(Has_Secondary_Block = !is.na(.data$CE_Trailing_Text)) %>%
    transform_to_expand_unnumbered_perspectives(
      source_col  = CE_Item_Text,
      variants_ls = ont$perspective_patterns_ls
    )
  
  # Only pass existing columns into result dimension extraction (safe when Outcomes col absent in ce_only)
  dim_syms <- rlang::syms(intersect(
    c("Statistic_Context", "CE_Pre_Item_Text", "Statistic_Text", "Outcomes"),
    names(processed_tb)
  ))
  
  processed_tb <- processed_tb %>%
    transform_to_extract_result_dimensions(
      source_cols                  = dim_syms,
      result_dimension_patterns_ls = ont$result_dimension_patterns_ls,
      output_col                   = "Detected_Result_Dimensions"
    ) %>%
    transform_to_expand_result_dimensions(
      source_col = Detected_Result_Dimensions,
      output_col = "Result_Dimension"
    ) %>%
    transform_to_extract_dimension_text(
      source_col                       = CE_Item_Text,
      dimension_col                    = "Result_Dimension",
      detected_dimensions_col          = "Detected_Result_Dimensions",
      dimension_separator_patterns_chr = ont$result_dimension_separator_patterns_chr,
      output_col                       = "Dimension_Text",
      result_dimension_patterns_ls     = ont$result_dimension_patterns_ls,
      result_status_patterns_ls        = ont$result_status_patterns_ls
    ) %>%
    transform_to_fill_statistic_type() %>%
    dplyr::mutate(
      Result_Dimension = dplyr::if_else(.data$Statistic_Type == "ROI", NA_character_, .data$Result_Dimension)
    ) %>%
    transform_to_flag_complex_results(
      multi_dimension_patterns_chr = ont$multi_dimension_patterns_chr,
      horizon_patterns_ls          = ont$horizon_patterns_ls
    )
  
  validate_logical_flags(processed_tb$Needs_Horizon_Expansion,  flag_name_chr = "Needs_Horizon_Expansion")
  validate_logical_flags(processed_tb$Needs_Subgroup_Expansion, flag_name_chr = "Needs_Subgroup_Expansion")
  
  processed_tb <- processed_tb %>%
    transform_to_extract_point_estimate_text(source_col = Dimension_Text, output_col = "Point_Estimate_Text") %>%
    transform_to_extract_result_status(
      source_col                = Point_Estimate_Text,
      output_col                = "Result_Status",
      result_status_patterns_ls = ont$result_status_patterns_ls,
      numeric_patterns_chr      = ont$numeric_patterns_chr
    ) %>%
    transform_to_extract_result_value(
      source_col = Point_Estimate_Text,
      status_col = Result_Status,
      output_col = "Result_Value",
      scale_col  = "Result_Value_Scale"
    ) %>%
    transform_to_extract_ci_text(source_col = Dimension_Text) %>%
    transform_to_extract_ci_values() %>%
    dplyr::mutate(
      Result_Value_Adjusted   = dplyr::if_else(dplyr::coalesce(.data$Result_Value_Scale, "")   == "million", .data$Result_Value   * 1e6, .data$Result_Value),
      CI_Lower_Value_Adjusted = dplyr::if_else(dplyr::coalesce(.data$CI_Lower_Value_Scale, "") == "million", .data$CI_Lower_Value * 1e6, .data$CI_Lower_Value),
      CI_Upper_Value_Adjusted = dplyr::if_else(dplyr::coalesce(.data$CI_Upper_Value_Scale, "") == "million", .data$CI_Upper_Value * 1e6, .data$CI_Upper_Value)
    )
  
  # 5. Temporal & subgroup normalization (0-row safe for new cuts)
  needs_h <- dplyr::coalesce(processed_tb$Needs_Horizon_Expansion, FALSE)
  if (any(needs_h)) {
    temporal_expanded_tb <- processed_tb %>%
      dplyr::filter(needs_h) %>%
      transform_to_expand_temporal_results(source_col = Dimension_Text, horizon_patterns_ls = ont$horizon_patterns_ls) %>%
      transform_to_extract_point_estimate_text(source_col = Expanded_Dimension_Text, output_col = "Expanded_Point_Estimate_Text") %>%
      transform_to_extract_result_status(
        source_col                = Expanded_Point_Estimate_Text,
        output_col                = "Expanded_Result_Status",
        result_status_patterns_ls = ont$result_status_patterns_ls,
        numeric_patterns_chr      = ont$numeric_patterns_chr
      ) %>%
      transform_to_extract_result_value(
        source_col = Expanded_Point_Estimate_Text,
        status_col = Expanded_Result_Status,
        output_col = "Expanded_Result_Value",
        scale_col  = "Expanded_Result_Value_Scale"
      )
    normalized_tb <- dplyr::bind_rows(dplyr::filter(processed_tb, !needs_h), temporal_expanded_tb)
  } else {
    normalized_tb <- processed_tb
  }
  
  normalized_tb <- normalized_tb %>%
    transform_to_normalize_time_horizons(source_col = Time_Horizon, horizon_patterns_ls = ont$horizon_patterns_ls)
  
  needs_sg <- dplyr::coalesce(normalized_tb$Needs_Subgroup_Expansion, FALSE)
  if (any(needs_sg)) {
    subgroup_expanded_tb <- normalized_tb %>%
      dplyr::filter(needs_sg) %>%
      transform_to_expand_categorical_results(source_col = Dimension_Text, category_patterns_ls = ont$category_patterns_ls) %>%
      transform_to_extract_point_estimate_text(source_col = Categorical_Result_Text, output_col = "Categorical_Point_Estimate_Text") %>%
      transform_to_extract_result_status(
        source_col                = Categorical_Point_Estimate_Text,
        output_col                = "Categorical_Result_Status",
        result_status_patterns_ls = ont$result_status_patterns_ls,
        numeric_patterns_chr      = ont$numeric_patterns_chr
      ) %>%
      transform_to_extract_result_value(
        source_col = Categorical_Point_Estimate_Text,
        status_col = Categorical_Result_Status,
        output_col = "Categorical_Result_Value",
        scale_col  = "Categorical_Result_Value_Scale"
      )
    final_normalized_tb <- dplyr::bind_rows(dplyr::filter(normalized_tb, !needs_sg), subgroup_expanded_tb)
  } else {
    final_normalized_tb <- normalized_tb
  }
  
  # Ensure optional branch columns exist before coalescing
  for (col_nm in c("Expanded_Result_Status", "Categorical_Result_Status", "Expanded_Dimension_Text",
                   "Categorical_Result_Text", "Expanded_Result_Value_Scale", "Categorical_Result_Value_Scale")) {
    if (!col_nm %in% names(final_normalized_tb)) final_normalized_tb[[col_nm]] <- NA_character_
  }
  for (col_nm in c("Expanded_Result_Value", "Categorical_Result_Value")) {
    if (!col_nm %in% names(final_normalized_tb)) final_normalized_tb[[col_nm]] <- NA_real_
  }
  
  final_normalized_tb <- final_normalized_tb %>%
    dplyr::mutate(
      Final_Result_Status      = dplyr::coalesce(.data$Expanded_Result_Status,      .data$Categorical_Result_Status,      .data$Result_Status),
      Final_Result_Value       = dplyr::coalesce(.data$Expanded_Result_Value,       .data$Categorical_Result_Value,       .data$Result_Value),
      Final_Result_Text        = dplyr::coalesce(.data$Expanded_Dimension_Text,     .data$Categorical_Result_Text,        .data$Point_Estimate_Text),
      Final_Result_Value_Scale = dplyr::coalesce(.data$Expanded_Result_Value_Scale, .data$Categorical_Result_Value_Scale, .data$Result_Value_Scale)
    ) %>%
    transform_to_resolved_perspectives(
      result_perspective_col       = "Result_Perspective",
      study_perspective_col        = "Study_Perspective",
      perspective_normalization_ls = ont$perspective_normalization_ls
    ) %>%
    dplyr::mutate(
      Normalized_Perspective = .data$Final_Perspective,
      Result_Dimension       = dplyr::if_else(.data$Statistic_Type %in% c("INMB", "NMB", "ROI"), NA_character_, .data$Result_Dimension),
      Statistic_Type         = dplyr::case_when(
        is.na(.data$Statistic_Type) &
          dplyr::coalesce(.data$Final_Result_Status, "") %in% c("Numeric", "Dominant", "Dominated", "Similar") &
          stringr::str_detect(stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")), "\\b(CUA|CEA)\\b") ~ "ICER",
        is.na(.data$Statistic_Type) &
          dplyr::coalesce(.data$Final_Result_Status, "") %in% c("Numeric", "Dominant", "Dominated", "Similar") &
          stringr::str_detect(stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")), "\\b(CBA|ROI|BCR)\\b") ~ "BCR",
        is.na(.data$Statistic_Type) &
          dplyr::coalesce(.data$Final_Result_Status, "") %in% c("Numeric", "Dominant", "Dominated", "Similar") &
          stringr::str_detect(stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")), "\\b(CMA|CCA)\\b") ~ "Qualitative_CE",
        TRUE ~ .data$Statistic_Type
      )
    ) %>%
    transform_to_scaled_final_results(scale_multipliers_dbl = ont$scale_multipliers_dbl)
  
  # 6. Intervention catalogue & comparison entity linkage
  int_desc_col <- intersect(c("Intervention description", "Intervention", "Intervention_Description"), names(sum_tb))[1L]
  if (!is.na(int_desc_col)) {
    int_src_tb <- sum_tb %>%
      dplyr::mutate(
        Paper_id           = as.character(.data$Paper_id),
        .int_desc_tmp      = as.character(.data[[int_desc_col]]),
        .persp_tmp         = if ("Perspective" %in% names(sum_tb)) as.character(.data$Perspective) else NA_character_
      )
    intervention_unit_tb <- int_src_tb %>%
      transform_to_expand_numbered_items(
        source_col    = .int_desc_tmp,
        item_nbr_col  = "Intervention_Nbr",
        item_text_col = "Intervention_Text"
      ) %>%
      dplyr::mutate(Intervention_Label = stringr::str_trim(.data$Intervention_Text))
    
    intervention_catalogue_tb <- intervention_unit_tb %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::mutate(Intervention_ID = dplyr::row_number()) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id                      = .data$Paper_id,
        .summary_row_id               = as.integer(.data$.summary_row_id),
        Intervention_ID               = .data$Intervention_ID,
        Intervention_Text             = stringr::str_squish(.data$Intervention_Text),
        Intervention_Label_Normalized = stringr::str_squish(stringr::str_remove(stringr::str_to_lower(.data$Intervention_Text), ":$"))
      ) %>%
      dplyr::distinct()
  } else {
    intervention_unit_tb <- tibble::tibble(Paper_id = character(), .summary_row_id = integer(), Intervention_Text = character())
    intervention_catalogue_tb <- tibble::tibble(
      Paper_id = character(), .summary_row_id = integer(), Intervention_ID = integer(),
      Intervention_Text = character(), Intervention_Label_Normalized = character()
    )
  }
  
  # Gate 1 diagnostic: intervention count vs expected
  intervention_qa_tb <- if (!is.null(ext_tb) && "No. intervention evaluated" %in% names(ext_tb)) {
    intervention_unit_tb %>%
      dplyr::count(.data$Paper_id, name = "Extracted_Interventions") %>%
      dplyr::left_join(
        ext_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Expected_Interventions = .data$`No. intervention evaluated`),
        by = "Paper_id"
      ) %>%
      dplyr::mutate(Difference = .data$Extracted_Interventions - .data$Expected_Interventions) %>%
      dplyr::arrange(.data$Difference)
  } else {
    tibble::tibble()
  }
  
  result_label_tb <- final_normalized_tb %>%
    dplyr::mutate(
      Result_Entity_Label     = purrr::map_chr(.data$Final_Result_Text, get_result_intervention_label),
      Result_Label_Normalized = stringr::str_squish(stringr::str_remove(stringr::str_to_lower(.data$Result_Entity_Label), ":$")),
      Result_Entity_Type      = purrr::map_chr(.data$Result_Entity_Label, make_result_classification)
    )
  
  link_failures_tb <- result_label_tb %>%
    dplyr::left_join(
      dplyr::select(intervention_catalogue_tb, "Paper_id", "Intervention_ID", "Intervention_Label_Normalized") %>%
        dplyr::distinct(.data$Paper_id, .data$Intervention_Label_Normalized, .keep_all = TRUE),
      by = c("Paper_id", "Result_Label_Normalized" = "Intervention_Label_Normalized")
    ) %>%
    dplyr::filter(is.na(.data$Intervention_ID), !is.na(.data$Result_Label_Normalized)) %>%
    dplyr::select("Paper_id", "Result_Entity_Label", "Final_Result_Text") %>%
    dplyr::distinct()
  
  comp_rows_tb <- dplyr::filter(result_label_tb, .data$Result_Entity_Type == "Comparison")
  if (nrow(comp_rows_tb) > 0L) {
    comparison_unit_tb <- comp_rows_tb %>%
      dplyr::mutate(Comparison_Components = purrr::map(.data$Result_Entity_Label, get_comparison_components)) %>%
      tidyr::unnest_wider("Comparison_Components")
  } else {
    comparison_unit_tb <- tibble::tibble(
      Paper_id = character(), Final_Result_Text = character(),
      Comparison_Intervention_Label = character(), Comparison_Comparator_Label = character()
    )
  }
  
  comparison_catalogue_tb <- comparison_unit_tb %>%
    dplyr::distinct(.data$Paper_id, .data$Comparison_Intervention_Label, .data$Comparison_Comparator_Label)
  
  comparison_link_tb <- comparison_unit_tb %>%
    dplyr::transmute(
      Paper_id = .data$Paper_id,
      Final_Result_Text = .data$Final_Result_Text,
      Comparison_Intervention_Label = .data$Comparison_Intervention_Label,
      Comparison_Comparator_Label   = .data$Comparison_Comparator_Label,
      Linkage_Status = dplyr::if_else(!is.na(.data$Comparison_Comparator_Label), "Explicit_Comparison", "Requires_Metadata_Linkage")
    ) %>%
    dplyr::distinct(.data$Paper_id, .data$Final_Result_Text, .keep_all = TRUE)
  
  intervention_link_tb <- result_label_tb %>%
    dplyr::filter(
      .data$Result_Entity_Type == "Intervention",
      !is.na(.data$Result_Entity_Label),
      stringr::str_detect(dplyr::coalesce(.data$Final_Result_Text, ""), ":"),
      !stringr::str_detect(
        stringr::str_to_lower(.data$Result_Entity_Label),
        "^(?:compared\\s+to|versus|vs\\.?|relative\\s+to|against|base\\s*case|primary|sensitivity|scenario|model|overall|total)\\b"
      )
    ) %>%
    dplyr::transmute(
      Paper_id                    = .data$Paper_id,
      Final_Result_Text           = .data$Final_Result_Text,
      Explicit_Intervention_Label = .data$Result_Entity_Label
    ) %>%
    dplyr::distinct(.data$Paper_id, .data$Final_Result_Text, .keep_all = TRUE)
  
  metadata_units_paper_tb <- intervention_catalogue_tb %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      Paper_Metadata_Interventions = paste(sort(unique(.data$Intervention_Text)), collapse = " | "),
      Paper_N_Interventions        = dplyr::n_distinct(.data$Intervention_Text),
      .groups = "drop"
    )
  
  metadata_units_row_tb <- intervention_catalogue_tb %>%
    dplyr::filter(!is.na(.data$.summary_row_id)) %>%
    dplyr::group_by(.data$Paper_id, .data$.summary_row_id) %>%
    dplyr::summarise(
      Row_Metadata_Interventions = paste(sort(unique(.data$Intervention_Text)), collapse = " | "),
      Row_N_Interventions        = dplyr::n_distinct(.data$Intervention_Text),
      .groups = "drop"
    )
  
  comparator_metadata_tb <- if (!is.null(ext_tb) && "Comparator" %in% names(ext_tb)) {
    ext_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Comparator_Metadata = as.character(.data$Comparator)) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else if ("Comparator" %in% names(sum_tb)) {
    sum_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Comparator_Metadata = as.character(.data$Comparator)) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else {
    tibble::tibble(Paper_id = character(), Comparator_Metadata = character())
  }
  
  # 7. Assemble & deduplicate economic evaluation units (preserving .summary_row_id)
  has_sum_row_id <- ".summary_row_id" %in% names(final_normalized_tb)
  
  economic_evaluation_unit_tb <- final_normalized_tb %>%
    dplyr::filter(!is.na(.data$Statistic_Type)) %>%
    dplyr::transmute(
      .summary_row_id           = if (has_sum_row_id) as.integer(.data$.summary_row_id) else NA_integer_,
      Paper_id                  = .data$Paper_id,
      Evaluation_Method         = .data$`Evaluation methods`,
      Perspective               = .data$Normalized_Perspective,
      Time_Horizon              = .data$Time_Horizon,
      Outcome_Measure           = .data$Result_Dimension,
      Statistic_Type            = .data$Statistic_Type,
      Cost_Effectiveness_Value  = .data$Final_Result_Value,
      Cost_Effectiveness_Status = .data$Final_Result_Status,
      CI_Lower_Value_Adjusted   = .data$CI_Lower_Value_Adjusted,
      CI_Upper_Value_Adjusted   = .data$CI_Upper_Value_Adjusted,
      CI_Lower_Status           = .data$CI_Lower_Status,
      CI_Upper_Status           = .data$CI_Upper_Status,
      Final_Result_Text         = .data$Final_Result_Text
    ) %>%
    dplyr::left_join(comparison_link_tb,      by = c("Paper_id", "Final_Result_Text")) %>%
    dplyr::left_join(intervention_link_tb,    by = c("Paper_id", "Final_Result_Text")) %>%
    dplyr::left_join(metadata_units_row_tb,   by = c("Paper_id", ".summary_row_id")) %>%
    dplyr::left_join(metadata_units_paper_tb, by = "Paper_id") %>%
    dplyr::left_join(comparator_metadata_tb,  by = "Paper_id") %>%
    dplyr::mutate(
      Metadata_Interventions = dplyr::coalesce(.data$Row_Metadata_Interventions, .data$Paper_Metadata_Interventions),
      .n_row_int             = dplyr::coalesce(.data$Row_N_Interventions, .data$Paper_N_Interventions, 1L),
      Final_Intervention = dplyr::case_when(
        !is.na(.data$Comparison_Intervention_Label) ~ .data$Comparison_Intervention_Label,
        .data$.n_row_int > 1L & !is.na(.data$Explicit_Intervention_Label) ~ .data$Explicit_Intervention_Label,
        TRUE ~ .data$Metadata_Interventions
      ),
      Final_Comparator   = dplyr::coalesce(.data$Comparison_Comparator_Label,   .data$Comparator_Metadata),
      Evaluation_Assembly_Mode = dplyr::case_when(
        !is.na(.data$Comparison_Comparator_Label) ~ "Explicit_Comparison",
        .data$.n_row_int > 1L & !is.na(.data$Explicit_Intervention_Label) ~ "Explicit_Intervention",
        stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "^\\$|^Dominant|^Dominated") ~ "Result_Only",
        TRUE ~ "Metadata_Linkage"
      )
    )
  
  economic_evaluation_unit_deduplicated_tb <- economic_evaluation_unit_tb %>%
    transform_to_deduplicated_units(grain_cols_chr = grain_cols_chr)
  
  # 8. Attach Costs & Outcomes (full mode only; clean typed NAs in ce_only mode)
  if (is_full && nrow(cost_final_tb) > 0L) {
    cost_selection_tb <- cost_final_tb %>%
      dplyr::mutate(
        Cost_Priority = dplyr::case_when(
          .data$Cost_Type == "Total_Cost"                  ~ 1L,
          .data$Cost_Type == "Healthcare_Utilisation_Cost" ~ 2L,
          .data$Cost_Type == "Mean_Cost"                   ~ 3L,
          .data$Cost_Type == "Intervention_Cost"           ~ 4L,
          TRUE                                             ~ 99L
        )
      ) %>%
      dplyr::arrange(.data$Paper_id, .data$Cost_Priority) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::slice(1L) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id               = .data$Paper_id,
        Incremental_Cost       = .data$Cost_Value,
        Incremental_Cost_Type  = .data$Cost_Type,
        Cost_Attachment_Method = dplyr::if_else(.data$Cost_Type == "Total_Cost", "Preferred_Total_Cost", "Fallback_NonTotalCost")
      )
    
    cost_linkage_elig_tb <- comparison_catalogue_tb %>%
      dplyr::count(.data$Paper_id, name = "Comparisons") %>%
      dplyr::left_join(dplyr::count(cost_final_tb, .data$Paper_id, name = "Costs"), by = "Paper_id") %>%
      dplyr::mutate(Cost_Linkage_Method = dplyr::if_else(!is.na(.data$Costs) & .data$Comparisons == 1L & .data$Costs == 1L, "Sequence", "Default"))
    
    cost_sequence_attached_tb <- comparison_catalogue_tb %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::mutate(Comparison_Seq = dplyr::row_number()) %>%
      dplyr::ungroup() %>%
      dplyr::inner_join(
        cost_final_tb %>%
          dplyr::semi_join(dplyr::filter(cost_linkage_elig_tb, .data$Cost_Linkage_Method == "Sequence"), by = "Paper_id") %>%
          dplyr::group_by(.data$Paper_id) %>%
          dplyr::mutate(Comparison_Seq = dplyr::row_number()) %>%
          dplyr::ungroup() %>%
          dplyr::select("Paper_id", "Comparison_Seq", "Cost_Type", "Cost_Value"),
        by = c("Paper_id", "Comparison_Seq")
      ) %>%
      dplyr::transmute(
        Paper_id                      = .data$Paper_id,
        Comparison_Intervention_Label = .data$Comparison_Intervention_Label,
        Comparison_Comparator_Label   = .data$Comparison_Comparator_Label,
        Incremental_Cost              = .data$Cost_Value,
        Incremental_Cost_Type         = .data$Cost_Type,
        Cost_Attachment_Method        = "Sequence_Linkage"
      )
    
    master_candidate_tb <- economic_evaluation_unit_deduplicated_tb %>%
      transform_to_attached_costs(
        cost_sequence_attached_tb = cost_sequence_attached_tb,
        cost_selection_default_tb = cost_selection_tb,
        cost_unit_cols_chr        = ont$cost_unit_cols_chr
      ) %>%
      transform_to_attached_outcomes(
        outcome_final_tb      = outcome_final_tb,
        outcome_unit_cols_chr = ont$outcome_unit_cols_chr
      )
  } else {
    master_candidate_tb <- economic_evaluation_unit_deduplicated_tb %>%
      dplyr::mutate(
        Incremental_Cost       = NA_real_,
        Incremental_Cost_Type  = NA_character_,
        Cost_Attachment_Method = NA_character_,
        Incremental_Outcome    = NA_real_
      )
  }
  
  # Optional corpus-specific Joinability tags (none hardcoded)
  if (!is.null(ont$joinability_overrides_tb) && nrow(ont$joinability_overrides_tb) > 0L) {
    master_candidate_tb <- dplyr::left_join(
      master_candidate_tb,
      dplyr::mutate(ont$joinability_overrides_tb, Paper_id = as.character(.data$Paper_id)),
      by = "Paper_id"
    ) %>%
      dplyr::mutate(Joinability = dplyr::coalesce(.data$Joinability, "Likely_Joinable"))
  } else {
    master_candidate_tb <- dplyr::mutate(master_candidate_tb, Joinability = "Likely_Joinable")
  }
  
  master_candidate_tb <- master_candidate_tb %>%
    dplyr::mutate(
      Economic_Tuple_Completeness = dplyr::case_when(
        .data$Joinability == "Intervention_Resolution_Required" ~ "Requires_Intervention_Resolution",
        !is.na(.data$Incremental_Cost) & !is.na(.data$Incremental_Outcome) ~ "Complete",
        !is.na(.data$Incremental_Cost) &  is.na(.data$Incremental_Outcome) ~ "Cost_And_CE_Only",
        is.na(.data$Incremental_Cost) & !is.na(.data$Incremental_Outcome) ~ "Outcome_And_CE_Only",
        TRUE ~ "Cost_Effectiveness_Only"
      )
    )
  
  # 9. Paper metadata & reporting master table (guard optional columns absent in new/ce_only cuts)
  sum_meta_opt_cols <- c(
    "Quality", "Year of pricing & Discounting", "Evaluation methods",
    "Time horizon", "Perspective", "Lead author (Year)"
  )
  sum_meta_tb <- sum_tb
  for (col_nm in sum_meta_opt_cols) {
    if (!col_nm %in% names(sum_meta_tb)) sum_meta_tb[[col_nm]] <- NA_character_
  }
  
  paper_metadata_tb <- if (!is.null(ext_tb) && nrow(ext_tb) > 0L) {
    ext_meta_opt_cols <- c(
      "Author_Year", "Country", "Year_of_Pricing", "Population extract",
      "Diagnosis", "Setting_Category", "Study design (Cleaned)", "Intervention_Category"
    )
    ext_meta_tb <- ext_tb
    for (col_nm in ext_meta_opt_cols) {
      if (!col_nm %in% names(ext_meta_tb)) ext_meta_tb[[col_nm]] <- NA_character_
    }
    make_paper_metadata_tb(extended_tb = ext_meta_tb, summary_tb = sum_meta_tb)
  } else {
    sum_stub_ext_tb <- sum_meta_tb %>%
      dplyr::mutate(Paper_id = as.character(.data[["Paper_id"]])) %>%
      dplyr::distinct(.data[["Paper_id"]], .keep_all = TRUE)
    for (col_nm in c(
      "Author_Year", "Country", "Year_of_Pricing", "Population extract",
      "Diagnosis", "Setting_Category", "Study design (Cleaned)", "Intervention_Category"
    )) {
      if (!col_nm %in% names(sum_stub_ext_tb)) sum_stub_ext_tb[[col_nm]] <- NA_character_
    }
    make_paper_metadata_tb(extended_tb = sum_stub_ext_tb, summary_tb = sum_meta_tb)
  }
  
  reporting_master_tb <- make_reporting_master_tb(
    master_candidate_tb = master_candidate_tb,
    paper_metadata_tb   = paper_metadata_tb,
    grain_cols_chr      = grain_cols_chr
  )
  
  # Re-attach .summary_row_id if make_reporting_master_tb() pruned internal columns
  if (has_sum_row_id && !".summary_row_id" %in% names(reporting_master_tb) && ".summary_row_id" %in% names(master_candidate_tb)) {
    row_id_map_tb <- master_candidate_tb %>%
      dplyr::select(dplyr::all_of(c(grain_cols_chr, ".summary_row_id"))) %>%
      dplyr::distinct(dplyr::across(dplyr::all_of(grain_cols_chr)), .keep_all = TRUE)
    reporting_master_tb <- dplyr::left_join(reporting_master_tb, row_id_map_tb, by = grain_cols_chr)
  }
  
  # 10. Extended vs. Summary CE source comparison (feeds Gate 1 & transform_to_chosen_ce_source)
  ce_comparison_tb <- if (has_ext_results &&
                          exists("get_ce_results_from_extended_tb", mode = "function") &&
                          exists("make_ce_source_comparison_tb", mode = "function")) {
    ext_ce_s1_tb <- get_ce_results_from_extended_tb(extended_tb = ext_tb)
    make_ce_source_comparison_tb(master_tb = reporting_master_tb, extended_ce_tb = ext_ce_s1_tb)
  } else {
    NULL
  }
  
  sum_ce_diag_cols <- grep("cost[- ]effectiveness|icer", names(sum_tb), ignore.case = TRUE, value = TRUE)
  dropped_papers_tb <- sum_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::anti_join(
      dplyr::distinct(reporting_master_tb, Paper_id = as.character(.data$Paper_id)),
      by = "Paper_id"
    ) %>%
    dplyr::select(dplyr::any_of(c("Paper_id", "Lead author (Year)", "Evaluation methods", sum_ce_diag_cols))) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

  list(
    master_tb        = reporting_master_tb,
    ce_comparison_tb = ce_comparison_tb,
    stage1_diag_ls   = list(
      intervention_qa_tb = intervention_qa_tb,
      link_failures_tb   = link_failures_tb,
      cost_final_tb      = cost_final_tb,
      outcome_final_tb   = outcome_final_tb,
      dropped_papers_tb  = dropped_papers_tb
    )
  )
}
make_stage1_ontology_ls <- function(
    outcome_grammar_paper_ids_ls = list(
      Embedded_CE_Tuple      = character(),
      Clinical_Outcome_Table = character(),
      ICER_Only              = character(),
      Narrative              = character(),
      Non_Standard_Outcome   = character()
    ),
    joinability_overrides_tb = NULL
) {
  perspective_patterns_ls <- list(
    Healthcare = c(
      "Healthcare perspective:", "Healthcare sector perspective:", "Healthcare sector:",
      "Health sector perspective:", "Health sector:", "Health-care perspective:", "Healthcare:"
    ),
    Payer = c(
      "Healthcare payer:", "Health-care payer:",
      "Australian Government (third-party payer of healthcare services)"
    ),
    Societal = c(
      "Partial societal perspective:", "Societal perspective:",
      "Partial societal:", "Societal:", "Sococietal:"
    )
  )
  
  perspective_normalization_ls <- lapply(perspective_patterns_ls, function(x) stringr::str_remove_all(x, ":"))
  perspective_normalization_ls$Healthcare <- unique(c(perspective_normalization_ls$Healthcare, "Healthcare", "Healthcare (assumed)"))
  perspective_normalization_ls$Societal   <- unique(c(perspective_normalization_ls$Societal,   "Societal", "Partial societal"))
  
  list(
    cost_unit_cols_chr    = c("Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon"),
    outcome_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Time_Horizon"),
    
    cost_type_patterns_ls = list(
      Total_Cost                  = c("incremental costs (total)", "incremental costs", "incremental cost"),
      Healthcare_Utilisation_Cost = c("incremental costs (healthcare utilisation)"),
      Intervention_Cost           = c("intervention cost:", "intervention cost per participant"),
      Cost_Saving                 = c("cost savings"),
      Mean_Cost                   = c("mean cost")
    ),
    cost_terminator_patterns_chr = c(
      "incremental outcomes", "incremental qaly", "incremental qalys",
      "incremental daly", "incremental dalys", "icer", "inmb", "nmb", "roi",
      "probability cost-effective"
    ),
    cost_direction_patterns_ls = list(
      Negative = c("cost savings", "cost-saving", "cost saving", "saving", "savings", "saved", "lower", "less costly", "less"),
      Positive = c("higher", "more costly", "more expensive", "increase", "increased")
    ),
    scale_multipliers_dbl = c(billion = 1e9, million = 1e6),
    
    outcome_dimension_patterns_ls = list(
      QALY    = c("qaly", "qalys"),
      DALY    = c("daly", "dalys"),
      HONOS   = c("honos"),
      PSP     = c("psp point", "psp points"),
      MDE_DAY = c("mde day", "mde days", "major depressive episode", "major depressive episodes"),
      RELAPSE = c("relapse", "relapse case", "relapse cases"),
      K10     = c("k10"),
      MADRS   = c("madrs")
    ),
    outcome_terminator_patterns_chr = c("icer", "inmb", "nmb", "roi", "probability cost-effective"),
    outcome_patterns_ls = list(
      QALY    = c("incremental qalys gained:", "incremental qaly gained:", "incremental qalys:", "incremental qaly:"),
      DALY    = c("incremental dalys averted:", "incremental daly averted:", "incremental dalys:", "incremental daly:"),
      Outcome = c("incremental outcomes:", "incremental outcome:", "outcome:")
    ),
    outcome_value_patterns_ls = list(
      QALY    = "[-−+]?[0-9,.]+\\s+QALYs?",
      DALY    = "[-−+]?[0-9,.]+\\s+DALYs?",
      HONOS   = "[-−+]?[0-9,.]+",
      MDE_DAY = "[-−+]?[0-9,.]+\\s+mde\\s+days?",
      PSP     = "[-−+]?[0-9,.]+\\s+PSP",
      RELAPSE = "[-−+]?[0-9,.]+\\s+relapse",
      K10     = "[-−+]?[0-9,.]+\\s+at\\s+[0-9]+\\s+months|[-−+]?[0-9,.]+\\s+point"
    ),
    outcome_ratio_patterns_chr = c("cost per", "incremental cost per", "icer"),
    multidimension_outcome_patterns_ls = list(
      QALY = "qaly", DALY = "daly", HONOS = "honos",
      MDE_DAY = "mde day", PSP = "psp", RELAPSE = "relapse", K10 = "k10"
    ),
    outcome_grammar_paper_ids_ls = outcome_grammar_paper_ids_ls,
    
    perspective_patterns_ls      = perspective_patterns_ls,
    perspective_normalization_ls = perspective_normalization_ls,
    statistic_patterns_ls = list(
      ICER = c("ICER =", "ICER:", "ICER - "),
      INMB = c("INMB"),
      NMB  = c("Incremental NMB:", "NMB ="),
      ROI  = c("ROI:")
    ),
    trailing_section_patterns_chr = c("Incremental NMB:", "ICER - "),
    result_dimension_patterns_ls = list(
      QALY    = c("qaly gained", "qaly lost"),
      DALY    = c("daly averted"),
      K10     = c("point decreased on k10", "k10"),
      MADRS   = c("madrs point"),
      PSP     = c("psp point"),
      RELAPSE = c("relapse case avoided"),
      MDE_DAY = c("mde day averted")
    ),
    result_dimension_separator_patterns_chr = c("\\s+and\\s+", "\\s*&\\s*", "\\s*;\\s*"),
    result_status_patterns_ls = list(
      Dominated = c("dominated"),
      Dominant  = c("dominant", "cost-saving per", "cost saving per"),
      Similar   = c("no significant difference", "no significant differences", "non-inferior", "noninferior", "equivalent", "equivalence", "cost-neutral", "cost neutral")
    ),
    numeric_patterns_chr         = c("\\$\\s*[0-9]", "[-−]?[0-9]+(?:\\.[0-9]+)?"),
    multi_dimension_patterns_chr = c("QALY; DALY", "QALY; PSP", "QALY; RELAPSE", "DALY; MDE_DAY"),
    horizon_patterns_ls = list(
      `3-month` = c("3-month", "3 month"),
      `6-month` = c("6mth", "6-month", "6 month"),
      `1-year`  = c("1 year", "1-year", "1yr", "1 yr"),
      `31-year` = c("31 year", "31-year")
    ),
    category_patterns_ls     = list(Distress = c("high distress", "low distress")),
    joinability_overrides_tb = joinability_overrides_tb
  )
}
make_stage1_triage_ls <- function(pipe_ls, raw_data_ls) {
  master_tb <- pipe_ls$stage1_ls$master_tb
  sum_tb    <- pipe_ls$updated_inputs_ls$summary %||% raw_data_ls$summary
  diag_ls   <- pipe_ls$review_gates$gate1_ontology_and_grain$stage1_diag_ls
  ce_cmp_tb <- pipe_ls$stage1_ls$ce_comparison_tb
  grain_tb  <- pipe_ls$stage1_ls$grain_audit_tb
  
  # Detect summary CE column(s) for inspecting dropped papers
  sum_ce_cols <- grep("cost[- ]effectiveness|icer", names(sum_tb), ignore.case = TRUE, value = TRUE)
  sum_keep    <- intersect(c("Paper_id", "Evaluation methods", "Perspective", "Time horizon", sum_ce_cols), names(sum_tb))
  
  # 1. Silently dropped papers (present in summary, 0 rows in Stage 1 master)
  dropped_papers_tb <- sum_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::anti_join(
      dplyr::distinct(master_tb, Paper_id = as.character(.data$Paper_id)),
      by = "Paper_id"
    ) %>%
    dplyr::select(dplyr::all_of(sum_keep))
  
  # 2. Unparsed or status/value-mismatched CE rows
  unparsed_ce_tb <- master_tb %>%
    dplyr::filter(
      is.na(.data$Cost_Effectiveness_Status) |
        .data$Cost_Effectiveness_Status %in% c("Unparsed", "Unknown", "Missing") |
        (.data$Cost_Effectiveness_Status == "Numeric" & is.na(.data$Cost_Effectiveness_Value))
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Statistic_Type", "Outcome_Measure", "Perspective", "Time_Horizon",
      "Cost_Effectiveness_Status", "Cost_Effectiveness_Value", "Final_Result_Text"
    )))
  
  # 3. Missing core grain fields (NA Outcome_Measure on ICER, or NA Perspective)
  missing_grain_fields_tb <- master_tb %>%
    dplyr::filter(
      is.na(.data$Perspective) |
        (.data$Statistic_Type %in% c("ICER", "ICUR") & is.na(.data$Outcome_Measure))
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Statistic_Type", "Outcome_Measure", "Perspective",
      "Time_Horizon", "Cost_Effectiveness_Status", "Final_Result_Text"
    )))
  
  # 4. Suspect unexpanded text (multiple currency amounts, bullets, or multiple horizons in 1 unit)
  unexpanded_text_suspects_tb <- master_tb %>%
    dplyr::mutate(
      .txt          = dplyr::coalesce(as.character(.data$Final_Result_Text), ""),
      .n_currency   = stringr::str_count(.data$.txt, "(?:\\$|AUD|USD|GBP|EUR|CAD|NZD|£|€)\\s*-?\\d"),
      .has_multi_yr = stringr::str_count(.data$.txt, "(?i)\\b\\d+\\s*[- ]?(?:year|yr|month|mo|week|wk)s?\\b") >= 2L,
      .has_list_sep = stringr::str_detect(.data$.txt, "(?:^|\\n)\\s*(?:[a-d]\\)|[•\\-\\*])\\s+|;\\s*(?:\\$|AUD|USD|ICER|Dominant)"),
      Suspect_Reason = dplyr::case_when(
        .data$.n_currency >= 3L ~ "3+_Currency_Values_In_Single_Unit",
        .data$.has_multi_yr     ~ "Multiple_Time_Horizons_In_Single_Unit",
        .data$.has_list_sep     ~ "Unsplit_Bullet_Or_Semicolon_Items",
        TRUE                    ~ NA_character_
      )
    ) %>%
    dplyr::filter(!is.na(.data$Suspect_Reason)) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Suspect_Reason", "Statistic_Type", "Outcome_Measure",
      "Perspective", "Time_Horizon", "Cost_Effectiveness_Value", "Final_Result_Text"
    )))
  
  # 5. Entity linkage fallbacks (Result_Only or pipe-concatenated intervention metadata)
  linkage_fallback_tb <- master_tb %>%
    dplyr::filter(
      dplyr::coalesce(.data$Evaluation_Assembly_Mode, "") == "Result_Only" |
        stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|")
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Evaluation_Assembly_Mode", "Final_Intervention",
      "Final_Comparator", "Final_Result_Text"
    )))
  
  # 6. Intervention count mismatches (Extracted vs Expected)
  intervention_mismatch_tb <- if (!is.null(diag_ls$intervention_qa_tb) &&
                                  nrow(diag_ls$intervention_qa_tb) > 0L &&
                                  "Difference" %in% names(diag_ls$intervention_qa_tb)) {
    dplyr::filter(diag_ls$intervention_qa_tb, is.na(.data$Difference) | .data$Difference != 0L)
  } else {
    tibble::tibble()
  }
  
  # 7. Summary vs Extended CE source disagreements (full mode)
  ce_disagreements_tb <- if (!is.null(ce_cmp_tb) && nrow(ce_cmp_tb) > 0L) {
    status_col <- intersect(c("Comparison_Status", "Agreement_Status", "Status"), names(ce_cmp_tb))[1L]
    if (!is.na(status_col)) {
      dplyr::filter(ce_cmp_tb, !stringr::str_detect(dplyr::coalesce(as.character(.data[[status_col]]), ""), "(?i)agree|match|same|only"))
    } else {
      ce_cmp_tb
    }
  } else {
    tibble::tibble()
  }
  
  summary_counts_tb <- tibble::tribble(
    ~Triage_Check,                        ~Count, ~Inspect_Slot,
    "Silently Dropped Papers",            nrow(dropped_papers_tb),          "dropped_papers_tb",
    "Unparsed / NA CE Values",            nrow(unparsed_ce_tb),             "unparsed_ce_tb",
    "Missing Perspective or ICER Outcome",nrow(missing_grain_fields_tb),    "missing_grain_fields_tb",
    "Suspect Unexpanded Multi-Unit Text", nrow(unexpanded_text_suspects_tb),"unexpanded_text_suspects_tb",
    "Entity Linkage Fallbacks",           nrow(linkage_fallback_tb),        "linkage_fallback_tb",
    "Intervention Count Mismatches",      nrow(intervention_mismatch_tb),   "intervention_mismatch_tb",
    "Grain Key Collisions",               if (is.null(grain_tb)) 0L else nrow(grain_tb), "grain_audit_tb",
    "Summary vs Extended CE Conflicts",   nrow(ce_disagreements_tb),        "ce_disagreements_tb"
  )
  
  list(
    summary_counts_tb           = summary_counts_tb,
    dropped_papers_tb           = dropped_papers_tb,
    unparsed_ce_tb              = unparsed_ce_tb,
    missing_grain_fields_tb     = missing_grain_fields_tb,
    unexpanded_text_suspects_tb = unexpanded_text_suspects_tb,
    linkage_fallback_tb         = linkage_fallback_tb,
    intervention_mismatch_tb    = intervention_mismatch_tb,
    link_failures_tb            = diag_ls$link_failures_tb %||% tibble::tibble(),
    grain_audit_tb              = grain_tb %||% tibble::tibble(),
    ce_disagreements_tb         = ce_disagreements_tb
  )
}

make_study_meta_tb <- function(
    he_pipe_ls,
    raw_data_ls = NULL,
    manual_overrides_tb = NULL,
    target_price_year_int = 2024L,
    pub_year_fallback_lag_int = 1L,
    min_valid_year_int = 1990L,
    max_valid_year_int = as.integer(format(Sys.Date(), "%Y"))
) {
  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id))
  
  first_non_na <- function(x) {
    v <- as.character(x)
    v <- v[!is.na(v) & nzchar(stringr::str_squish(v))]
    if (length(v) == 0L) NA_character_ else v[1L]
  }
  
  canon_curr <- function(x) {
    v <- stringr::str_to_upper(stringr::str_squish(as.character(x)))
    v <- stringr::str_remove(v, "_BARE_DOLLAR$")
    dplyr::case_when(
      is.na(v) | !nzchar(v) | v %in% c("NA", "UNKNOWN", "NR") ~ NA_character_,
      v %in% c("AU$", "A$", "AUD$")                           ~ "AUD",
      v %in% c("US$", "USD$")                                 ~ "USD",
      v %in% c("UK£", "£")                                    ~ "GBP",
      v %in% c("€")                                           ~ "EUR",
      v %in% c("NZ$")                                         ~ "NZD",
      v %in% c("CA$", "C$")                                   ~ "CAD",
      TRUE                                                    ~ v
    )
  }
  
  country_to_curr <- function(ctry) {
    xl <- stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(ctry), "")))
    dplyr::case_when(
      xl %in% c("au", "aus", "australia")                                                   ~ "AUD",
      xl %in% c("uk", "u.k.", "gbr", "united kingdom", "england", "scotland", "wales")      ~ "GBP",
      xl %in% c("us", "u.s.", "usa", "u.s.a.", "united states", "united states of america") ~ "USD",
      xl %in% c("nz", "nzl", "new zealand")                                                 ~ "NZD",
      xl %in% c("ca", "can", "canada")                                                      ~ "CAD",
      xl %in% c("nl", "nld", "netherlands", "the netherlands", "de", "deu", "germany",
                "fr", "fra", "france", "es", "esp", "spain", "it", "ita", "italy",
                "ie", "irl", "ireland", "fi", "fin", "finland", "be", "bel", "belgium",
                "at", "aut", "austria", "pt", "prt", "portugal", "gr", "grc", "greece")     ~ "EUR",
      xl %in% c("se", "swe", "sweden")                                                      ~ "SEK",
      xl %in% c("no", "nor", "norway")                                                      ~ "NOK",
      xl %in% c("dk", "dnk", "denmark")                                                     ~ "DKK",
      xl %in% c("ch", "che", "switzerland")                                                 ~ "CHF",
      xl %in% c("jp", "jpn", "japan")                                                       ~ "JPY",
      xl %in% c("kr", "kor", "south korea", "republic of korea")                            ~ "KRW",
      xl %in% c("sg", "sgp", "singapore")                                                   ~ "SGD",
      xl %in% c("hk", "hkg", "hong kong")                                                   ~ "HKD",
      xl %in% c("cn", "chn", "china")                                                       ~ "CNY",
      TRUE ~ NA_character_
    )
  }
  
  # Resolve semicolon/comma-separated countries (e.g. "United Kingdom; Australia" + GBP -> "United Kingdom")
  resolve_primary_country <- function(ctry_raw, curr_code) {
    if (is.na(ctry_raw) || !nzchar(stringr::str_squish(ctry_raw))) return(NA_character_)
    parts <- stringr::str_squish(unlist(stringr::str_split(ctry_raw, "[;,/]")))
    parts <- parts[nzchar(parts)]
    if (length(parts) <= 1L) return(parts[1L])
    if (!is.na(curr_code) && nzchar(curr_code)) {
      part_currs <- country_to_curr(parts)
      hits <- parts[!is.na(part_currs) & part_currs == curr_code]
      if (length(hits) >= 1L) return(hits[1L])
    }
    parts[1L]
  }
  
  # Parse structured pricing strings like "2018–19 AUD\r\nNo discount", "2010/2011", "2017 (GBP)", "NR (assumed 2010)"
  parse_pricing_field <- function(txt) {
    if (is.na(txt) || !nzchar(stringr::str_squish(txt))) {
      return(list(year = NA_integer_, curr = NA_character_, assumed = FALSE))
    }
    # Use first line when multiline (e.g. "2018-19 AUD\r\n5%") so discount line is ignored
    first_ln <- stringr::str_squish(stringr::str_split(txt, "[\\r\\n]+")[[1L]][1L])
    assumed  <- stringr::str_detect(txt, "(?i)assumed|\\*")
    
    # Extract embedded currency code if present
    curr_hit <- stringr::str_extract(
      first_ln,
      "(?i)\\b(AUD|USD|GBP|EUR|CAD|NZD|CHF|SEK|NOK|DKK|JPY|KRW|SGD|HKD|CNY|INR|ZAR|BRL|MXN|PLN|CZK|HUF|ILS|TRY)\\b"
    )
    if (is.na(curr_hit)) {
      curr_hit <- dplyr::case_when(
        stringr::str_detect(first_ln, "£")           ~ "GBP",
        stringr::str_detect(first_ln, "€")           ~ "EUR",
        stringr::str_detect(first_ln, "(?i)AU\\$|A\\$") ~ "AUD",
        stringr::str_detect(first_ln, "(?i)US\\$")   ~ "USD",
        TRUE                                         ~ NA_character_
      )
    }
    
    # Check financial year range first (e.g. 2018-19, 2018–19, 2010/2011, 2013-2014) -> end year
    fy_m <- stringr::str_match(first_ln, "(199\\d|20[0-2]\\d)\\s*[-/\u2013\u2014]\\s*(199\\d|20[0-2]\\d|\\d{2})")
    yr <- NA_integer_
    if (!is.na(fy_m[1L, 1L])) {
      y1 <- as.integer(fy_m[1L, 2L])
      y2_raw <- fy_m[1L, 3L]
      y2 <- if (nchar(y2_raw) == 2L) {
        cand <- as.integer(paste0(substr(as.character(y1), 1L, 2L), y2_raw))
        if (cand < y1) cand + 100L else cand
      } else {
        as.integer(y2_raw)
      }
      yr <- if (!is.na(y2) && y2 >= y1 && (y2 - y1) <= 2L) y2 else y1
    } else {
      y_str <- stringr::str_extract(first_ln, "(199\\d|20[0-2]\\d)")
      if (!is.na(y_str)) yr <- as.integer(y_str)
    }
    
    if (!is.na(yr) && (yr < min_valid_year_int || yr > max_valid_year_int)) yr <- NA_integer_
    list(year = yr, curr = canon_curr(curr_hit), assumed = assumed)
  }
  
  # 1. Base metadata from master_ci_tb
  ctry_col <- intersect(c("Country", "Study_Country", "Setting_Country"), names(m_tb))[1L]
  auth_col <- intersect(c("Author_Year", "Citation", "Study_Label"), names(m_tb))[1L]
  
  base_tb <- m_tb %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      Author_Year = if (!is.na(auth_col)) first_non_na(.data[[auth_col]]) else NA_character_,
      Country_Raw = if (!is.na(ctry_col)) first_non_na(.data[[ctry_col]]) else NA_character_,
      .groups     = "drop"
    ) %>%
    dplyr::mutate(
      Publication_Year = suppressWarnings(as.integer(stringr::str_extract(.data$Author_Year, "(199\\d|20[0-2]\\d)")))
    )
  
  # 2. Extract coded pricing fields from raw_data_ls$summary and raw_data_ls$extended
  extract_sheet_pricing <- function(df, col_candidates, prefix) {
    empty_tb <- tibble::tibble(Paper_id = character())
    empty_tb[[paste0(prefix, "_Raw")]]  <- character()
    empty_tb[[paste0(prefix, "_Year")]] <- integer()
    empty_tb[[paste0(prefix, "_Curr")]] <- character()
    if (is.null(df) || nrow(df) == 0L) return(empty_tb)
    
    id_col <- intersect(c("Paper_id", "paper_id", "PAPER_ID"), names(df))[1L]
    pr_col <- intersect(col_candidates, names(df))[1L]
    if (is.na(id_col) || is.na(pr_col)) return(empty_tb)
    
    sub_tb <- df %>%
      dplyr::transmute(
        Paper_id = as.character(.data[[id_col]]),
        .raw     = as.character(.data[[pr_col]])
      ) %>%
      dplyr::filter(!is.na(.data$Paper_id), nzchar(.data$Paper_id)) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(.raw = first_non_na(.data$.raw), .groups = "drop")
    
    parsed_ls <- lapply(sub_tb$.raw, parse_pricing_field)
    out <- tibble::tibble(Paper_id = sub_tb$Paper_id)
    out[[paste0(prefix, "_Raw")]]  <- sub_tb$.raw
    out[[paste0(prefix, "_Year")]] <- vapply(parsed_ls, `[[`, integer(1L), "year")
    out[[paste0(prefix, "_Curr")]] <- vapply(parsed_ls, `[[`, character(1L), "curr")
    out
  }
  
  sum_df <- if (is.list(raw_data_ls) && "summary" %in% names(raw_data_ls))  raw_data_ls$summary  else NULL
  ext_df <- if (is.list(raw_data_ls) && "extended" %in% names(raw_data_ls)) raw_data_ls$extended else NULL
  
  sum_pr_tb <- extract_sheet_pricing(
    sum_df,
    c("Year of pricing & Discounting", "Year_of_Pricing", "Price_Year", "Costing_Year"),
    "Sum"
  )
  ext_pr_tb <- extract_sheet_pricing(
    ext_df,
    c("Year_of_Pricing", "Year of pricing & Discounting", "Price_Year", "Costing_Year"),
    "Ext"
  )
  
  # 3. Canonicalised native currencies from qa_audit_tb
  qa_curr_tb <- if (!is.null(he_pipe_ls$qa_audit_tb)) {
    he_pipe_ls$qa_audit_tb %>%
      dplyr::mutate(
        Paper_id = as.character(.data$Paper_id),
        .qa_curr = canon_curr(dplyr::coalesce(
          if ("Ext_Cost_Currency" %in% names(.)) as.character(.data$Ext_Cost_Currency) else NA_character_,
          if ("Ext_CE_Currency" %in% names(.))   as.character(.data$Ext_CE_Currency)   else NA_character_
        ))
      ) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(.qa_curr = first_non_na(.data$.qa_curr), .groups = "drop")
  } else {
    tibble::tibble(Paper_id = character(), .qa_curr = character())
  }
  
  # 4. Combine with clear priority + cross-check Summary vs Extended price year
  out_tb <- base_tb %>%
    dplyr::left_join(ext_pr_tb, by = "Paper_id") %>%
    dplyr::left_join(sum_pr_tb, by = "Paper_id") %>%
    dplyr::left_join(qa_curr_tb, by = "Paper_id") %>%
    dplyr::mutate(
      .prelim_curr = dplyr::coalesce(.data$Sum_Curr, .data$Ext_Curr, .data$.qa_curr),
      Country = mapply(resolve_primary_country, .data$Country_Raw, .data$.prelim_curr, USE.NAMES = FALSE),
      .ctry_curr = country_to_curr(.data$Country),
      Source_Currency = canon_curr(dplyr::coalesce(.data$Sum_Curr, .data$Ext_Curr, .data$.qa_curr, .data$.ctry_curr)),
      Currency_Source = dplyr::case_when(
        !is.na(.data$Sum_Curr)   ~ "Summary_Pricing_Col",
        !is.na(.data$Ext_Curr)   ~ "Extended_Pricing_Col",
        !is.na(.data$.qa_curr)   ~ "Extended_Text",
        !is.na(.data$.ctry_curr) ~ "Country_Default",
        TRUE                     ~ "Missing"
      ),
      Source_Price_Year = dplyr::coalesce(
        .data$Ext_Year,
        .data$Sum_Year,
        dplyr::if_else(!is.na(.data$Publication_Year), pmax(min_valid_year_int, .data$Publication_Year - as.integer(pub_year_fallback_lag_int)), NA_integer_)
      ),
      Price_Year_Source = dplyr::case_when(
        !is.na(.data$Ext_Year) ~ "Extended_Year_of_Pricing",
        !is.na(.data$Sum_Year) ~ "Summary_Year_of_Pricing",
        !is.na(.data$Publication_Year) ~ sprintf("Fallback_Pub_Year_Minus_%d", pub_year_fallback_lag_int),
        TRUE ~ "Missing"
      ),
      Price_Year_Evidence = dplyr::case_when(
        !is.na(.data$Ext_Year) ~ .data$Ext_Raw,
        !is.na(.data$Sum_Year) ~ stringr::str_squish(stringr::str_replace_all(.data$Sum_Raw, "[\\r\\n]+", " | ")),
        TRUE                   ~ .data$Author_Year
      ),
      Price_Year_Mismatch_Lgl = !is.na(.data$Ext_Year) & !is.na(.data$Sum_Year) &
        abs(.data$Ext_Year - .data$Sum_Year) > 0L
    ) %>%
    dplyr::select(
      "Paper_id", "Author_Year", "Publication_Year",
      "Country", "Country_Raw",
      "Source_Currency", "Currency_Source",
      "Source_Price_Year", "Price_Year_Source", "Price_Year_Evidence",
      "Ext_Year", "Sum_Year", "Price_Year_Mismatch_Lgl"
    )
  
  # 5. Optional manual overrides
  if (!is.null(manual_overrides_tb) && nrow(manual_overrides_tb) > 0L) {
    ov <- manual_overrides_tb %>%
      dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
    
    out_tb <- out_tb %>%
      dplyr::left_join(ov %>% dplyr::rename_with(~ paste0(".ov_", .x), -"Paper_id"), by = "Paper_id")
    
    if (".ov_Country" %in% names(out_tb)) {
      out_tb$Country <- dplyr::coalesce(as.character(out_tb$.ov_Country), out_tb$Country)
    }
    if (".ov_Source_Currency" %in% names(out_tb)) {
      has_c <- !is.na(out_tb$.ov_Source_Currency)
      out_tb$Source_Currency[has_c] <- canon_curr(out_tb$.ov_Source_Currency[has_c])
      out_tb$Currency_Source[has_c] <- "Manual_Override"
    }
    if (".ov_Source_Price_Year" %in% names(out_tb)) {
      has_y <- !is.na(out_tb$.ov_Source_Price_Year)
      out_tb$Source_Price_Year[has_y]   <- as.integer(out_tb$.ov_Source_Price_Year[has_y])
      out_tb$Price_Year_Source[has_y]   <- "Manual_Override"
      out_tb$Price_Year_Evidence[has_y] <- "Manual_Override"
    }
    out_tb <- dplyr::select(out_tb, -dplyr::starts_with(".ov_"))
  }
  
  out_tb
}
make_styled_9col_tb <- function(classified_tb) {
  author_yr_chr <- dplyr::coalesce(
    get_vec_typed(classified_tb, "Author_Year", "character"),
    get_vec_typed(classified_tb, "Author_Year_meta", "character"),
    ""
  )
  
  author_parsed_chr <- dplyr::coalesce(
    get_vec_typed(classified_tb, ".author_parsed", "character"),
    get_vec_typed(classified_tb, "Author", "character"),
    stringr::str_trim(stringr::str_remove(author_yr_chr, "[,\\s(]*\\b(19|20)\\d{2}\\b.*$"))
  )
  
  yr_parsed_int <- dplyr::coalesce(
    get_vec_typed(classified_tb, ".yr_parsed", "integer"),
    get_vec_typed(classified_tb, "Publication_Year", "integer"),
    suppressWarnings(as.integer(stringr::str_extract(author_yr_chr, "\\b(19|20)\\d{2}\\b")))
  )
  
  ce_status_chr <- get_vec_typed(classified_tb, "Cost_Effectiveness_Status", "character")
  ce_val_num    <- get_vec_typed(classified_tb, "Cost_Effectiveness_Value", "numeric")
  ce_res_chr    <- dplyr::coalesce(
    get_vec_typed(classified_tb, ".ce_result", "character"),
    dplyr::case_when(
      ce_status_chr %in% c("Dominant", "Dominated") ~ ce_status_chr,
      !is.na(ce_val_num) ~ as.character(signif(ce_val_num, 5)),
      TRUE ~ dplyr::coalesce(ce_status_chr, NA_character_)
    )
  )
  
  cost_lo_num <- get_vec_typed(classified_tb, "Cost_CI_Lower", "numeric")
  cost_hi_num <- get_vec_typed(classified_tb, "Cost_CI_Upper", "numeric")
  out_lo_num  <- get_vec_typed(classified_tb, "Outcome_CI_Lower", "numeric")
  out_hi_num  <- get_vec_typed(classified_tb, "Outcome_CI_Upper", "numeric")
  class_chr   <- get_vec_typed(classified_tb, "CE_Classification", "character")
  
  classified_tb %>%
    dplyr::transmute(
      Paper_id = get_vec_typed(., "Paper_id", "character"),
      Author = author_parsed_chr,
      Publication_Year = yr_parsed_int,
      Intervention = get_vec_typed(., "Final_Intervention", "character"),
      Comparator = get_vec_typed(., "Final_Comparator", "character"),
      Time_Horizon = get_vec_typed(., "Time_Horizon", "character"),
      Cost = get_vec_typed(., "Incremental_Cost", "numeric"),
      Outcome = get_vec_typed(., "Incremental_Outcome", "numeric"),
      Cost_Effectiveness_Result = ce_res_chr,
      .cost_shade = dplyr::case_when(
        !is.na(cost_lo_num) & !is.na(cost_hi_num) &
          cost_lo_num < 0 & cost_hi_num < 0 ~ "green_high",
        !is.na(cost_lo_num) & !is.na(cost_hi_num) &
          cost_lo_num > 0 & cost_hi_num > 0 ~ "red_high",
        TRUE ~ "none"
      ),
      .out_shade = dplyr::case_when(
        !is.na(out_lo_num) & !is.na(out_hi_num) &
          out_lo_num > 0 & out_hi_num > 0 ~ "green_high",
        !is.na(out_lo_num) & !is.na(out_hi_num) &
          out_lo_num < 0 & out_hi_num < 0 ~ "red_high",
        TRUE ~ "none"
      ),
      .ce_shade = dplyr::case_when(
        class_chr %in% c("CE", "CE (Dominant)", "CE (cost-saving)") ~ "green_high",
        class_chr == "Marginally CE"                                  ~ "green_mod",
        class_chr %in% c("Not CE", "Not CE (Dominated)")              ~ "red_high",
        !is.na(class_chr) & nzchar(class_chr)                         ~ "red_mod",
        TRUE                                                          ~ "none"
      ),
      .ce_class_label = class_chr
    )
}
make_styled_html_tb <- function(classified_tb) {
  exp_tb <- make_export_catalogue_tb(classified_tb)
  
  author_yr_chr <- dplyr::coalesce(
    get_vec_typed(exp_tb, "Author_Year", "character"),
    get_vec_typed(exp_tb, "Author_Year_meta", "character"),
    ""
  )
  
  author_parsed_chr <- dplyr::coalesce(
    get_vec_typed(exp_tb, ".author_parsed", "character"),
    get_vec_typed(exp_tb, "Author", "character"),
    stringr::str_trim(stringr::str_remove(author_yr_chr, "[,\\s(]*\\b(19|20)\\d{2}\\b.*$"))
  )
  
  yr_parsed_int <- dplyr::coalesce(
    get_vec_typed(exp_tb, ".yr_parsed", "integer"),
    get_vec_typed(exp_tb, "Publication_Year", "integer"),
    suppressWarnings(as.integer(stringr::str_extract(author_yr_chr, "\\b(19|20)\\d{2}\\b")))
  )
  
  ce_status_chr <- get_vec_typed(exp_tb, "Cost_Effectiveness_Status", "character")
  ce_val_num    <- get_vec_typed(exp_tb, "Cost_Effectiveness_Value", "numeric")
  ce_res_chr    <- dplyr::coalesce(
    get_vec_typed(exp_tb, ".ce_result", "character"),
    dplyr::case_when(
      ce_status_chr %in% c("Dominant", "Dominated") ~ ce_status_chr,
      !is.na(ce_val_num) ~ as.character(signif(ce_val_num, 5)),
      TRUE ~ dplyr::coalesce(ce_status_chr, NA_character_)
    )
  )
  
  cost_lo_num <- get_vec_typed(exp_tb, "Cost_CI_Lower", "numeric")
  cost_hi_num <- get_vec_typed(exp_tb, "Cost_CI_Upper", "numeric")
  out_lo_num  <- get_vec_typed(exp_tb, "Outcome_CI_Lower", "numeric")
  out_hi_num  <- get_vec_typed(exp_tb, "Outcome_CI_Upper", "numeric")
  class_chr   <- get_vec_typed(exp_tb, "CE_Classification", "character")
  
  exp_tb %>%
    dplyr::transmute(
      # 1. PF concepts & population groups
      PF_Category     = get_vec_typed(., "Class_PF_Category", "character"),
      SPT_Code        = get_vec_typed(., "Class_SPT_Code", "character"),
      Population      = get_vec_typed(., "Class_Population", "character"),
      Population_Age  = get_vec_typed(., "Class_Pop_Age_Code", "character"),
      Population_Other = get_vec_typed(., "Class_Pop_Other_Code", "character"),
      Severity        = get_vec_typed(., "Class_Severity_Code", "character"),
      Disorder        = get_vec_typed(., "Class_Disorder_Code", "character"),
      
      # 2. Intervention (preferencing rich description) & comparator
      Intervention = get_vec_typed(., "Intervention_Rich", "character"),
      Comparator   = get_vec_typed(., "Final_Comparator", "character"),
      
      # 3. Cost / outcomes / cost-effectiveness results
      Time_Horizon              = get_vec_typed(., "Time_Horizon", "character"),
      Cost                      = get_vec_typed(., "Incremental_Cost", "numeric"),
      Outcome                   = get_vec_typed(., "Incremental_Outcome", "numeric"),
      Cost_Effectiveness_Result = ce_res_chr,
      CE_Classification         = class_chr,
      
      # 4. Paper ID & author information
      Paper_id         = get_vec_typed(., "Paper_id", "character"),
      Author           = author_parsed_chr,
      Publication_Year = yr_parsed_int,
      
      # Hidden styling columns
      .cost_shade = dplyr::case_when(
        !is.na(cost_lo_num) & !is.na(cost_hi_num) &
          cost_lo_num < 0 & cost_hi_num < 0 ~ "green_high",
        !is.na(cost_lo_num) & !is.na(cost_hi_num) &
          cost_lo_num > 0 & cost_hi_num > 0 ~ "red_high",
        TRUE ~ "none"
      ),
      .out_shade = dplyr::case_when(
        !is.na(out_lo_num) & !is.na(out_hi_num) &
          out_lo_num > 0 & out_hi_num > 0 ~ "green_high",
        !is.na(out_lo_num) & !is.na(out_hi_num) &
          out_lo_num < 0 & out_hi_num < 0 ~ "red_high",
        TRUE ~ "none"
      ),
      .ce_shade = dplyr::case_when(
        class_chr %in% c("CE", "CE (Dominant)", "CE (cost-saving)") ~ "green_high",
        class_chr == "Marginally CE"                                  ~ "green_mod",
        class_chr %in% c("Not CE", "Not CE (Dominated)")              ~ "red_high",
        is.na(class_chr) | !nzchar(class_chr) |
          stringr::str_detect(class_chr, stringr::regex("uncertain", ignore_case = TRUE)) ~ "none",
        TRUE                                                          ~ "red_mod"
      )
    )
}
make_summary_dt <- function(summary_tb, page_len_int = 25L) {
  DT::datatable(
    summary_tb,
    filter = "top",
    extensions = "Buttons",
    options = list(
      pageLength = page_len_int,
      deferRender = TRUE,
      dom = "Bfrtip",
      buttons = list("copy", "csv", "excel", "colvis"),
      scrollX = TRUE
    ),
    rownames = FALSE
  )
}
make_summary_of_extra_col <- function(vec, sep_1L = "; ") {
  vals <- unique(stats::na.omit(stringr::str_squish(as.character(vec))))
  vals <- vals[nzchar(vals) & !vals %in% c("NA", "—", "-")]
  if (length(vals) == 0L) "—" else paste(vals, collapse = sep_1L)
}


make_unmatched_ext_audit_tb <- function(master_ci_tb, ext_cost_out_tb) {
  attached_lines_chr <- unique(stats::na.omit(c(
    stringr::str_remove(master_ci_tb$Matched_Cost_Ext_Text, "^\\[[^\\]]+\\]\\s*"),
    stringr::str_remove(master_ci_tb$Matched_Outcome_Ext_Text, "^\\[[^\\]]+\\]\\s*")
  )))
  
  ext_cost_out_tb %>%
    dplyr::filter(
      !is.na(.data$Ext_Point_Estimate) |
        !is.na(.data$Ext_CI_Lower_Status) |
        !is.na(.data$Ext_CI_Upper_Status)
    ) %>%
    dplyr::filter(!(.data$Ext_Metric_Text %in% attached_lines_chr)) %>%
    dplyr::select(
      "Paper_id", "Metric_Type", "Ext_Perspective", "Ext_Time_Horizon",
      "Ext_Intervention", "Ext_Comparator", "Ext_Outcome_Measure",
      "Ext_Point_Estimate", "Ext_CI_Lower", "Ext_CI_Upper", "Ext_Metric_Text"
    )
}
make_unused_fn_audit_tb <- function(
    entry_fns_chr = c(
      "make_he_pipeline_results_ls",
      "make_he_pipeline_config_ls",
      "make_stage1_master_ls",
      "make_stage1_ontology_ls",
      "get_he_overrides_ls",
      "write_he_review_gate_files",
      "make_unused_fn_audit_tb"
    ),
    r_file_chr = NULL,
    envir      = .GlobalEnv
) {
  all_objs_chr <- ls(envir = envir, all.names = FALSE)
  all_fns_chr  <- all_objs_chr[vapply(
    all_objs_chr,
    function(nm) is.function(get(nm, envir = envir, inherits = FALSE)),
    logical(1L)
  )]
  
  collect_ast_symbols <- function(expr) {
    if (is.symbol(expr)) {
      nm <- as.character(expr)
      return(if (nzchar(nm)) nm else character())
    }
    if (is.call(expr)) {
      head_nm <- if (is.symbol(expr[[1L]])) as.character(expr[[1L]]) else ""
      elems <- if (head_nm %in% c("$", "@") && length(expr) >= 2L) {
        list(expr[[1L]], expr[[2L]])
      } else {
        as.list(expr)
      }
      return(unique(unlist(lapply(elems, collect_ast_symbols), use.names = FALSE)))
    }
    if (is.pairlist(expr) || is.expression(expr) || is.list(expr)) {
      return(unique(unlist(lapply(as.list(expr), collect_ast_symbols), use.names = FALSE)))
    }
    character()
  }
  
  callees_ls <- stats::setNames(vector("list", length(all_fns_chr)), all_fns_chr)
  for (fn_nm in all_fns_chr) {
    fn_obj   <- get(fn_nm, envir = envir, inherits = FALSE)
    syms_chr <- unique(c(
      collect_ast_symbols(as.list(formals(fn_obj))),
      collect_ast_symbols(body(fn_obj))
    ))
    callees_ls[[fn_nm]] <- setdiff(intersect(syms_chr, all_fns_chr), fn_nm)
  }
  
  valid_entries_chr <- intersect(entry_fns_chr, all_fns_chr)
  visited_chr       <- valid_entries_chr
  queue_chr         <- valid_entries_chr
  
  while (length(queue_chr) > 0L) {
    curr_fn   <- queue_chr[[1L]]
    queue_chr <- queue_chr[-1L]
    next_fns  <- setdiff(callees_ls[[curr_fn]], visited_chr)
    if (length(next_fns) > 0L) {
      visited_chr <- c(visited_chr, next_fns)
      queue_chr   <- c(queue_chr, next_fns)
    }
  }
  
  callers_vec <- vapply(all_fns_chr, function(target_nm) {
    hits <- names(callees_ls)[vapply(callees_ls, function(x) target_nm %in% x, logical(1L))]
    hits_active <- intersect(hits, visited_chr)
    if (length(hits_active) == 0L) NA_character_ else paste(sort(hits_active), collapse = ", ")
  }, character(1L))
  
  n_callers_vec <- vapply(all_fns_chr, function(target_nm) {
    hits <- names(callees_ls)[vapply(callees_ls, function(x) target_nm %in% x, logical(1L))]
    length(intersect(hits, visited_chr))
  }, integer(1L))
  
  # Extract source file & line ranges directly from in-memory srcrefs
  srcref_tb <- dplyr::bind_rows(lapply(all_fns_chr, function(fn_nm) {
    fn_obj <- get(fn_nm, envir = envir, inherits = FALSE)
    sr     <- utils::getSrcref(fn_obj)
    sf     <- utils::getSrcFilename(fn_obj, full.names = TRUE)
    tibble::tibble(
      Function_Name = fn_nm,
      Source_File   = if (length(sf) == 1L && nzchar(sf)) sf else NA_character_,
      Line_Start    = if (!is.null(sr)) as.integer(sr)[1L] else NA_integer_,
      Line_End      = if (!is.null(sr)) as.integer(sr)[3L] else NA_integer_
    )
  })) %>%
    dplyr::mutate(Line_Count = .data$Line_End - .data$Line_Start + 1L)
  
  # Optional: refine line ranges by parsing explicit file path(s)
  if (!is.null(r_file_chr)) {
    missing_chr <- r_file_chr[!file.exists(r_file_chr)]
    if (length(missing_chr) > 0L) {
      warning(
        "r_file_chr not found: ", paste(missing_chr, collapse = ", "),
        " (getwd() = ", getwd(), "). Falling back to in-memory srcref.",
        call. = FALSE
      )
    }
    existing_chr <- r_file_chr[file.exists(r_file_chr)]
    if (length(existing_chr) > 0L) {
      parsed_rows_ls <- unlist(lapply(existing_chr, function(fp) {
        parsed_exprs <- parse(file = fp, keep.source = TRUE)
        srcrefs      <- utils::getSrcref(parsed_exprs)
        lapply(seq_along(parsed_exprs), function(i) {
          ex <- parsed_exprs[[i]]
          sr <- srcrefs[[i]]
          if (is.null(sr) || !is.call(ex)) return(NULL)
          op <- as.character(ex[[1L]])[1L]
          if (!op %in% c("<-", "=")) return(NULL)
          lhs <- ex[[2L]]
          rhs <- ex[[3L]]
          if (!is.symbol(lhs) || !is.call(rhs) || !identical(as.character(rhs[[1L]])[1L], "function")) {
            return(NULL)
          }
          tibble::tibble(
            Function_Name    = as.character(lhs),
            Source_File_File = fp,
            Line_Start_File  = as.integer(sr)[1L],
            Line_End_File    = as.integer(sr)[3L]
          )
        })
      }), recursive = FALSE)
      
      file_map_tb <- dplyr::bind_rows(parsed_rows_ls) %>%
        dplyr::distinct(.data$Function_Name, .keep_all = TRUE)
      
      if (nrow(file_map_tb) > 0L) {
        srcref_tb <- srcref_tb %>%
          dplyr::left_join(file_map_tb, by = "Function_Name") %>%
          dplyr::mutate(
            Source_File = dplyr::coalesce(.data$Source_File_File, .data$Source_File),
            Line_Start  = dplyr::coalesce(.data$Line_Start_File,  .data$Line_Start),
            Line_End    = dplyr::coalesce(.data$Line_End_File,    .data$Line_End),
            Line_Count  = .data$Line_End - .data$Line_Start + 1L
          ) %>%
          dplyr::select("Function_Name", "Source_File", "Line_Start", "Line_End", "Line_Count")
      }
    }
  }
  
  tibble::tibble(
    Function_Name    = all_fns_chr,
    Status           = dplyr::case_when(
      all_fns_chr %in% valid_entries_chr ~ "Entry_Point",
      all_fns_chr %in% visited_chr       ~ "Active_Helper",
      TRUE                               ~ "Unused_Candidate"
    ),
    Direct_Callers_N = n_callers_vec,
    Called_By        = callers_vec
  ) %>%
    dplyr::left_join(srcref_tb, by = "Function_Name") %>%
    dplyr::arrange(
      factor(.data$Status, levels = c("Unused_Candidate", "Entry_Point", "Active_Helper")),
      .data$Line_Start,
      .data$Function_Name
    )
}
make_vc_pipeline_config_ls <- function(
    batch_id_1L_chr,
    input_dir_1L_chr,
    output_dir_1L_chr,
    file_names_chr,
    sheet_names_chr,
    macro_cache_path_1L_chr,
    qa_overrides_tb           = NULL,
    exclude_interventions_chr = character(0),
    exclude_qa_pattern_1L_chr = "DISAGREE|IMPLAUSIBLE",
    exclude_conv_statuses_chr = c("Implausible_Conversion", "Minor_Source_Diff"),
    t_low_aud_1L_dbl          = 64000,
    t_high_aud_1L_dbl         = 96000,
    wtp_aud_1L_dbl            = 96000,
    prob_cut_1L_dbl           = 0.60,
    html_file_name_1L_chr     = "value_catalogue_9col_classified.html",
    export_prefix_1L_chr      = "value_catalogue_classified"
) {
  stopifnot(
    is.character(batch_id_1L_chr), length(batch_id_1L_chr) == 1L, nzchar(batch_id_1L_chr),
    is.character(input_dir_1L_chr), length(input_dir_1L_chr) == 1L,
    is.character(output_dir_1L_chr), length(output_dir_1L_chr) == 1L,
    length(file_names_chr) == length(sheet_names_chr),
    length(file_names_chr) > 0L
  )
  
  list(
    batch_id_1L_chr           = batch_id_1L_chr,
    input_dir_1L_chr          = input_dir_1L_chr,
    output_dir_1L_chr         = output_dir_1L_chr,
    file_names_chr            = file_names_chr,
    sheet_names_chr           = sheet_names_chr,
    macro_cache_path_1L_chr   = macro_cache_path_1L_chr,
    qa_overrides_tb           = qa_overrides_tb,
    exclude_interventions_chr = exclude_interventions_chr,
    exclude_qa_pattern_1L_chr = exclude_qa_pattern_1L_chr,
    exclude_conv_statuses_chr = exclude_conv_statuses_chr,
    t_low_aud_1L_dbl          = t_low_aud_1L_dbl,
    t_high_aud_1L_dbl         = t_high_aud_1L_dbl,
    wtp_aud_1L_dbl            = wtp_aud_1L_dbl,
    prob_cut_1L_dbl           = prob_cut_1L_dbl,
    html_file_name_1L_chr     = html_file_name_1L_chr,
    export_prefix_1L_chr      = export_prefix_1L_chr
  )
}

make_visual_compare_dt <- function(
    visual_compare_tb,
    page_length_int = 25L,
    scroll_y_chr = "62vh",
    include_guide_lgl = TRUE,
    target_currency_chr = "AUD",
    target_price_year_int = 2024L
) {
  df <- visual_compare_tb %>%
    dplyr::mutate(
      QA_Status = dplyr::case_when(
        stringr::str_detect(dplyr::coalesce(as.character(.data$QA_Flags), ""), "IMPLAUSIBLE") ~ "Implausible",
        !is.na(.data$QA_Flags) & nzchar(stringr::str_squish(as.character(.data$QA_Flags)))    ~ "Flagged",
        TRUE                                                                                   ~ "Clean"
      ),
      .after = "Outcome_Measure"
    )
  
  factor_cols <- intersect(c(
    "Paper_id", "Author_Year", "Country", "Perspective", "Time_Horizon", "Outcome_Measure",
    "QA_Status", "Source_Currency", "Source_Price_Year", "Conversion_Index_Track",
    "Cost_Point_Source", "Cost_CI_Source", "CE_CI_Source",
    "Cost_Effectiveness_Status", "Reviewer_Conversion_Status"
  ), names(df))
  
  df <- df %>%
    dplyr::mutate(dplyr::across(dplyr::all_of(factor_cols), ~ factor(as.character(.x))))
  
  id_cols <- c(
    "Paper_id", "Author_Year", "Perspective", "Time_Horizon", "Outcome_Measure",
    "QA_Status", "Final_Intervention", "Intervention", "Final_Comparator", "Comparator"
  )
  pricing_cols <- c(
    "Country", "Source_Currency", "Source_Price_Year",
    "Conversion_Index_Track", "Conversion_Factor_Applied"
  )
  cost_cols <- c(
    "Master_Orig_Cost", "Ext_Matched_Cost", "Cost_Pre_Conversion", "Incremental_Cost",
    "Cost_CI_Lower_Pre_Conversion", "Cost_CI_Upper_Pre_Conversion", "Cost_CI_Lower", "Cost_CI_Upper",
    "Cost_Point_Source", "Cost_CI_Source", "Matched_Cost_Ext_Text"
  )
  outcome_cols <- c(
    "Incremental_Outcome", "Ext_Matched_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper"
  )
  ce_cols <- c(
    "Master_Orig_CE", "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "CE_CI_Lower_Pre_Conversion", "CE_CI_Upper_Pre_Conversion", "CE_CI_Lower", "CE_CI_Upper",
    "CE_CI_Source", "Matched_CE_Ext_Text"
  )
  qa_cols <- c("Harmonisation_Flag", "Reviewer_Conversion_Status", "QA_Flags")
  raw_cols <- c(
    "Raw_Sum_Pricing", "Raw_Ext_Pricing", "Raw_Sum_Costs", "Raw_Sum_Out",
    "Raw_Sum_CE_2024", "Raw_Ext_Results", "Raw_Ext_ICER"
  )
  
  all_idx <- seq_len(ncol(df)) - 1L
  make_preset_btn <- function(label, keep_cols) {
    show_idx <- which(names(df) %in% keep_cols) - 1L
    hide_idx <- setdiff(all_idx, show_idx)
    list(extend = "colvisGroup", text = label, show = I(show_idx), hide = I(hide_idx))
  }
  
  long_text_cols <- intersect(c(
    "Final_Intervention", "Intervention", "Final_Comparator", "Comparator",
    "Matched_Cost_Ext_Text", "Matched_CE_Ext_Text",
    "Harmonisation_Flag", "QA_Flags", raw_cols
  ), names(df))
  long_text_idx <- which(names(df) %in% long_text_cols) - 1L
  
  scroll_cell_js <- DT::JS(
    "function(data, type, row, meta) {",
    "  if (type !== 'display' || data === null || data === '') return data;",
    "  var esc = $('<div>').text(data).html();",
    "  return '<div style=\"max-height:110px; overflow-y:auto; white-space:normal; min-width:220px; max-width:340px; font-size:12px; line-height:1.35;\">' + esc + '</div>';",
    "}"
  )
  
  col_defs <- if (length(long_text_idx) > 0L) {
    list(list(targets = I(long_text_idx), render = scroll_cell_js))
  } else {
    list()
  }
  
  dt <- DT::datatable(
    df,
    rownames   = FALSE,
    filter     = "top",
    extensions = c("Buttons", "ColReorder"),
    class      = "compact stripe hover cell-border",
    options    = list(
      dom             = "Bfrtip",
      pageLength      = page_length_int,
      lengthMenu      = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "All")),
      scrollX         = TRUE,
      scrollY         = scroll_y_chr,
      scrollCollapse  = TRUE,
      searchHighlight = TRUE,
      colReorder      = TRUE,
      autoWidth       = TRUE,
      columnDefs      = col_defs,
      buttons         = list(
        "pageLength",
        list(extend = "colvis", text = "Select Columns"),
        make_preset_btn("Cost + Raw",    c(id_cols, pricing_cols, cost_cols, "QA_Flags", "Raw_Sum_Pricing", "Raw_Ext_Pricing", "Raw_Sum_Costs", "Raw_Ext_Results")),
        make_preset_btn("Outcome + Raw", c(id_cols, outcome_cols, "QA_Flags", "Raw_Sum_Out", "Raw_Ext_Results")),
        make_preset_btn("CE + Raw",      c(id_cols, pricing_cols, ce_cols, "QA_Flags", "Raw_Sum_CE_2024", "Raw_Ext_ICER", "Raw_Ext_Results")),
        make_preset_btn("QA & Audit",    c(id_cols, pricing_cols, qa_cols, "Master_Orig_Cost", "Incremental_Cost", "Master_Orig_CE", "Cost_Effectiveness_Value")),
        make_preset_btn("All Columns",   names(df)),
        list(
          extend        = "csv",
          text          = "Export Filtered CSV",
          filename      = "visual_compare_filtered",
          exportOptions = list(columns = ":visible", modifier = list(search = "applied"))
        ),
        list(
          extend        = "excel",
          text          = "Export Filtered Excel",
          filename      = "visual_compare_filtered",
          exportOptions = list(columns = ":visible", modifier = list(search = "applied"))
        )
      )
    )
  )
  
  cost_ce_num_cols <- intersect(c(
    "Master_Orig_Cost", "Ext_Matched_Cost", "Cost_Pre_Conversion", "Incremental_Cost",
    "Cost_CI_Lower_Pre_Conversion", "Cost_CI_Upper_Pre_Conversion", "Cost_CI_Lower", "Cost_CI_Upper",
    "Master_Orig_CE", "Cost_Effectiveness_Value",
    "CE_CI_Lower_Pre_Conversion", "CE_CI_Upper_Pre_Conversion", "CE_CI_Lower", "CE_CI_Upper"
  ), names(df))
  
  if (length(cost_ce_num_cols) > 0L) {
    dt <- DT::formatRound(dt, columns = cost_ce_num_cols, digits = 2L, mark = ",")
  }
  if ("Conversion_Factor_Applied" %in% names(df)) {
    dt <- DT::formatRound(dt, columns = "Conversion_Factor_Applied", digits = 3L)
  }
  
  dt <- dt %>%
    DT::formatStyle(
      "QA_Status",
      backgroundColor = DT::styleEqual(c("Implausible", "Flagged", "Clean"), c("#f8d7da", "#fff3cd", "#d1e7dd")),
      fontWeight      = DT::styleEqual(c("Implausible", "Flagged"), c("bold", "bold"))
    )
  
  if ("Reviewer_Conversion_Status" %in% names(df)) {
    dt <- dt %>%
      DT::formatStyle(
        "Reviewer_Conversion_Status",
        backgroundColor = DT::styleEqual(
          c("Implausible_Conversion", "Minor_Source_Diff", "Aligned_With_Official"),
          c("#f8d7da", "#fff3cd", "#d1e7dd")
        )
      )
  }
  if ("Incremental_Cost" %in% names(df)) {
    dt <- dt %>% DT::formatStyle("Incremental_Cost", backgroundColor = "#eef6ff", fontWeight = "bold")
  }
  if ("Cost_Effectiveness_Value" %in% names(df)) {
    dt <- dt %>% DT::formatStyle("Cost_Effectiveness_Value", backgroundColor = "#eef6ff", fontWeight = "bold")
  }
  
  if (isTRUE(include_guide_lgl)) {
    dt <- htmlwidgets::prependContent(
      dt,
      make_reviewer_guide_html(
        visual_compare_tb     = visual_compare_tb,
        target_currency_chr   = target_currency_chr,
        target_price_year_int = target_price_year_int
      )
    )
  }
  
  dt
}

make_visual_compare_tb <- function(
    harm_ls,
    study_meta_tb,
    updated_inputs_ls
) {
  collapse_by_paper <- function(df, cols_chr, out_col) {
    if (is.null(df) || nrow(df) == 0L) {
      return(tibble::tibble(Paper_id = character(), !!out_col := character()))
    }
    present <- intersect(cols_chr, names(df))
    if (length(present) == 0L || !"Paper_id" %in% names(df)) {
      return(tibble::tibble(Paper_id = character(), !!out_col := character()))
    }
    txt_vec <- apply(df[, present, drop = FALSE], 1L, function(r) {
      v <- stringr::str_squish(as.character(r))
      paste(unique(v[!is.na(v) & nzchar(v)]), collapse = " | ")
    })
    tibble::tibble(Paper_id = as.character(df$Paper_id), .val = txt_vec) %>%
      dplyr::filter(!is.na(.data$Paper_id), nzchar(.data$.val)) %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(!!out_col := paste(unique(.data$.val), collapse = "\n---\n"), .groups = "drop")
  }
  
  sum_df <- updated_inputs_ls$summary
  ext_df <- updated_inputs_ls$extended
  ce_sum_cols <- if (!is.null(sum_df) && exists("get_summary_ce_result_cols", mode = "function")) {
    get_summary_ce_result_cols(sum_df)
  } else {
    character()
  }
  
  raw_joins <- list(
    collapse_by_paper(sum_df, "Year of pricing & Discounting", "Raw_Sum_Pricing"),
    collapse_by_paper(ext_df, "Year_of_Pricing",               "Raw_Ext_Pricing"),
    collapse_by_paper(sum_df, "Raw_Sum_Costs_Col",             "Raw_Sum_Costs"),
    collapse_by_paper(sum_df, "Raw_Sum_Out_Col",               "Raw_Sum_Out"),
    collapse_by_paper(sum_df, ce_sum_cols,                     "Raw_Sum_CE_2024"),
    collapse_by_paper(ext_df, "Results",                       "Raw_Ext_Results"),
    collapse_by_paper(ext_df, "ICER_Text",                     "Raw_Ext_ICER")
  )
  
  out_tb <- harm_ls$master_ci_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::left_join(
      study_meta_tb %>%
        dplyr::select(dplyr::any_of(c("Paper_id", "Source_Price_Year", "Price_Year_Source"))) %>%
        dplyr::distinct(.data$Paper_id, .keep_all = TRUE),
      by = "Paper_id"
    )
  
  for (j_tb in raw_joins) {
    out_tb <- dplyr::left_join(out_tb, j_tb, by = "Paper_id")
  }
  
  out_tb
}

make_warning_flagged_candidates_tb <- function(
    master_tb,
    validation_tb,
    ce_comparison_tb = NULL
) {
  active_warnings_tb <- validation_tb %>%
    dplyr::filter(.data$Severity == "Warning", .data$Count > 0L)
  
  flagged_rows_ls <- list()
  
  if ("Identical CE Value Across Perspectives" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Identical CE Value Across Perspectives"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Cost_Effectiveness_Value)) %>%
      dplyr::group_by(.data$Paper_id, .data$Statistic_Type, .data$Cost_Effectiveness_Value) %>%
      dplyr::filter(dplyr::n_distinct(.data$Perspective) > 1L) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(Warning_Check = "Identical CE Value Across Perspectives")
  }
  
  if ("Shared Cost Across Perspective/Horizon" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Shared Cost Across Perspective/Horizon"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Incremental_Cost)) %>%
      dplyr::group_by(.data$Paper_id, .data$Incremental_Cost) %>%
      dplyr::filter(
        dplyr::n_distinct(.data$Perspective) > 1L |
          dplyr::n_distinct(.data$Time_Horizon) > 1L
      ) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(Warning_Check = "Shared Cost Across Perspective/Horizon")
  }
  
  if ("Shared Outcome Across Comparison/Horizon" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Shared Outcome Across Comparison/Horizon"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Incremental_Outcome)) %>%
      dplyr::group_by(.data$Paper_id, .data$Outcome_Measure, .data$Incremental_Outcome) %>%
      dplyr::filter(
        dplyr::n_distinct(paste(.data$Final_Intervention, .data$Final_Comparator)) > 1L |
          dplyr::n_distinct(.data$Time_Horizon) > 1L
      ) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(Warning_Check = "Shared Outcome Across Comparison/Horizon")
  }
  
  if (length(flagged_rows_ls) == 0L) {
    return(
      master_tb %>%
        dplyr::slice(0L) %>%
        dplyr::mutate(Warning_Triggers = character())
    )
  }
  
  queue_tb <- dplyr::bind_rows(flagged_rows_ls) %>%
    dplyr::group_by(
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon,
      .data$Final_Intervention,
      .data$Final_Comparator,
      .data$Outcome_Measure,
      .data$Statistic_Type
    ) %>%
    dplyr::mutate(
      Warning_Triggers = paste(unique(.data$Warning_Check), collapse = "; ")
    ) %>%
    dplyr::select(-"Warning_Check") %>%
    dplyr::distinct() %>%
    dplyr::ungroup()
  
  if (!is.null(ce_comparison_tb) && nrow(ce_comparison_tb) > 0L) {
    join_keys <- intersect(
      names(queue_tb),
      c("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type", "Final_Intervention", "Final_Comparator")
    )
    join_keys <- intersect(join_keys, names(ce_comparison_tb))
    add_cols <- setdiff(
      intersect(c("Source_Comparison_Status", "Ext_CE_Value", "Ext_CE_Status", "Ext_CE_Text"), names(ce_comparison_tb)),
      names(queue_tb)
    )
    if (length(add_cols) > 0L && length(join_keys) > 0L) {
      queue_tb <- queue_tb %>%
        dplyr::left_join(
          ce_comparison_tb %>%
            dplyr::select(dplyr::all_of(c(join_keys, add_cols))) %>%
            dplyr::distinct(dplyr::across(dplyr::all_of(join_keys)), .keep_all = TRUE),
          by = join_keys
        )
    }
  }
  
  queue_tb
}
print_paper <- function(paper_id_chr, pipe_ls, raw_data_ls = NULL) {
  pid <- as.character(paper_id_chr)
  
  print_kv_block <- function(df, cols_chr, heading_chr) {
    cat("\n--- ", heading_chr, " ---\n", sep = "")
    if (is.null(df) || nrow(df) == 0L) {
      cat("(no rows)\n")
      return(invisible(NULL))
    }
    cols_use <- intersect(cols_chr, names(df))
    for (r in seq_len(nrow(df))) {
      if (nrow(df) > 1L) cat(sprintf("[Row %d]\n", r))
      for (col_nm in cols_use) {
        val <- df[[col_nm]][[r]]
        cat(sprintf("  %s: %s\n", col_nm, if (is.na(val)) "<NA>" else as.character(val)))
      }
    }
  }
  
  sum_tb <- pipe_ls$updated_inputs_ls$summary %||% raw_data_ls$summary
  ext_tb <- pipe_ls$updated_inputs_ls$extended %||% raw_data_ls$extended
  
  # 1. Raw source text (untruncated)
  if (!is.null(sum_tb)) {
    sum_ce_cols <- grep("cost[- ]effectiveness|icer", names(sum_tb), ignore.case = TRUE, value = TRUE)
    sum_row <- dplyr::filter(sum_tb, as.character(.data$Paper_id) == pid)
    print_kv_block(
      sum_row,
      c("Paper_id", "Lead author (Year)", "Evaluation methods", "Perspective", "Time horizon",
        "Year of pricing & Discounting", "Intervention description", "Comparator",
        "Costs", "Outcomes", sum_ce_cols, "Quality"),
      paste0("RAW SUMMARY (Paper ", pid, ")")
    )
  }
  
  if (!is.null(ext_tb)) {
    id_col  <- intersect(c("Paper_id", "paper_id"), names(ext_tb))[1L]
    ext_row <- dplyr::filter(ext_tb, as.character(.data[[id_col]]) == pid)
    print_kv_block(
      ext_row,
      c(id_col, "Author_Year", "Country", "Year_of_Pricing", "Type_of_EE",
        "No. intervention evaluated", "Comparator", "ICER_Text", "ICER/ROI/BCR", "Results"),
      paste0("RAW EXTENDED (Paper ", pid, ")")
    )
  }
  
  # 2. Gate 1 Warning Queue & CE Source Comparison
  wq_tb <- pipe_ls$review_gates$gate1_ontology_and_grain$warning_queue_tb
  cat("\n--- GATE 1 WARNING QUEUE ---\n")
  if (!is.null(wq_tb) && "Paper_id" %in% names(wq_tb)) {
    print(dplyr::filter(wq_tb, as.character(.data$Paper_id) == pid), width = Inf, n = Inf)
  } else {
    cat("(none)\n")
  }
  
  cmp_tb <- pipe_ls$stage1_ls$ce_comparison_tb
  cat("\n--- STAGE 1 CE SOURCE COMPARISON (Summary vs Extended) ---\n")
  if (!is.null(cmp_tb) && "Paper_id" %in% names(cmp_tb)) {
    print(dplyr::filter(cmp_tb, as.character(.data$Paper_id) == pid), width = Inf, n = Inf)
  } else {
    cat("(none)\n")
  }
  
  # 3. Stage 1 Master Table rows
  m1_tb <- pipe_ls$stage1_ls$master_tb
  cat("\n--- STAGE 1 MASTER TABLE ---\n")
  print(
    dplyr::filter(m1_tb, as.character(.data$Paper_id) == pid) %>%
      dplyr::select(dplyr::any_of(c(
        "Paper_id", "Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon",
        "Outcome_Measure", "Statistic_Type", "Cost_Effectiveness_Status", "Cost_Effectiveness_Value",
        "CI_Lower_Value_Adjusted", "CI_Upper_Value_Adjusted", "Incremental_Cost",
        "Incremental_Outcome", "Evaluation_Assembly_Mode", "Final_Result_Text"
      ))),
    width = Inf, n = Inf
  )
  
  # 4. Stage 2 QA Audit rows (if available)
  qa_tb <- pipe_ls$stage2_ls$qa_audit_tb
  if (!is.null(qa_tb) && "Paper_id" %in% names(qa_tb)) {
    cat("\n--- STAGE 2 QA AUDIT ---\n")
    print(dplyr::filter(qa_tb, as.character(.data$Paper_id) == pid), width = Inf, n = Inf)
  }
  
  invisible(pid)
}
read_eag_inputs_ls <- function(paths_ls, verbose_1L_lgl = TRUE) {
  aus_classifications_tb <- readxl::read_xlsx(paths_ls[["ce_workbook_1L"]], sheet = "Australian")
  int_classifications_tb <- readxl::read_xlsx(paths_ls[["ce_workbook_1L"]], sheet = "International")
  intl_summary_tb        <- readxl::read_xlsx(paths_ls[["intl_summary_1L"]], sheet = "ALL (BI)")
  
  ext_files_chr <- list.files(
    path       = paths_ls[["intl_ext_dir_1L"]],
    pattern    = "^[^~].*\\.xlsx$",
    full.names = TRUE
  )
  intl_extended_tb <- purrr::map_dfr(ext_files_chr, function(f_1L) {
    data_tb <- readxl::read_xlsx(f_1L)
    if (!"Results" %in% names(data_tb)) {
      data_tb <- dplyr::rename(
        data_tb,
        Results = `Cost-effectiveness outcomes (original currency; not yet converted to 2024 AUD)`
      )
    }
    data_tb %>%
      dplyr::select(c("paper_id", "Results")) %>%
      dplyr::mutate(paper_id = stringr::str_squish(as.character(.data[["paper_id"]])))
  })
  
  eff_1_tb <- readxl::read_xlsx(paths_ls[["effectiveness_1L"]], sheet = "Cochrane + Orygen Evidence") %>%
    dplyr::select(-dplyr::any_of(c(
      "Lead author, Year", "paper_id", "Number of studies (+ types)",
      "Any from Australia?", "Key findings", "Quality", "Setting or context"
    )))
  eff_2_tb <- readxl::read_xlsx(paths_ls[["effectiveness_1L"]], sheet = "APS Review (2024)") %>%
    dplyr::rename(`PF category` = `PF Category:\r\nStructured Psychological Therapies (SPT)`) %>%
    dplyr::select(-dplyr::any_of(c("Level of evidence", "Notes")))
  effectiveness_tb <- dplyr::bind_rows(eff_1_tb, eff_2_tb)
  
  nominations_tb <- readxl::read_xlsx(paths_ls[["nominations_1L"]]) %>%
    dplyr::filter(.data[["Candidate code"]] != "NO") %>%
    dplyr::select(-dplyr::any_of(c(
      "In CE file?", "Is it CE?", "In Effectiveness file?",
      "Other Effectiveness Evidence? (eg grey lit)", "My thoughts", "Notes"
    )))
  
  qa_overrides_37_tb <- if (file.exists(paths_ls[["qa_overrides_37_1L"]])) {
    readr::read_csv(paths_ls[["qa_overrides_37_1L"]], show_col_types = FALSE)
  } else {
    NULL
  }
  
  sum_ids_chr <- unique(stringr::str_squish(as.character(intl_summary_tb[["paper_id"]])))
  cls_ids_chr <- unique(stringr::str_squish(as.character(int_classifications_tb[["paper_id"]])))
  dup_ext_ids <- unique(intl_extended_tb[["paper_id"]][duplicated(intl_extended_tb[["paper_id"]])])
  
  ingest_audit_ls <- list(
    missing_from_extended_ids    = setdiff(sum_ids_chr, unique(intl_extended_tb[["paper_id"]])),
    duplicate_extended_ids       = dup_ext_ids,
    missing_from_intl_class_ids  = setdiff(sum_ids_chr, cls_ids_chr)
  )
  
  if (verbose_1L_lgl) {
    cat(
      "Ingested inputs | Intl summary papers:", length(sum_ids_chr),
      "| Missing from extended:", length(ingest_audit_ls[["missing_from_extended_ids"]]),
      "| Duplicate extended IDs:", length(dup_ext_ids),
      "| Unmatched in Intl PF classifications:", length(ingest_audit_ls[["missing_from_intl_class_ids"]]), "\n"
    )
  }
  
  list(
    paths_ls               = paths_ls,
    aus_classifications_tb = aus_classifications_tb,
    int_classifications_tb = int_classifications_tb,
    intl_summary_tb        = intl_summary_tb,
    intl_extended_tb       = intl_extended_tb,
    effectiveness_tb       = effectiveness_tb,
    nominations_tb         = nominations_tb,
    qa_overrides_37_tb     = qa_overrides_37_tb,
    ingest_audit_ls        = ingest_audit_ls
  )
}
transform_cost_outcome_uncertainty_bounds <- function(
    master_tb,
    cost_text_col_chr = NULL,
    outcome_text_col_chr = NULL,
    cost_pattern_chr = "\\b(cost|costs|incremental\\s+cost|budget|expenditure)\\b",
    outcome_pattern_chr = "\\b(qaly|qalys|daly|dalys|outcome|outcomes|utility|effectiveness|relapse|remission|mde|k10|psp|point|points)\\b"
) {
  n_rows <- nrow(master_tb)
  
  cost_src_chr <- if (!is.null(cost_text_col_chr) && cost_text_col_chr %in% names(master_tb)) {
    master_tb[[cost_text_col_chr]]
  } else if ("Final_Result_Text" %in% names(master_tb)) {
    master_tb$Final_Result_Text
  } else {
    rep(NA_character_, n_rows)
  }
  
  outcome_src_chr <- if (!is.null(outcome_text_col_chr) && outcome_text_col_chr %in% names(master_tb)) {
    master_tb[[outcome_text_col_chr]]
  } else if ("Final_Result_Text" %in% names(master_tb)) {
    master_tb$Final_Result_Text
  } else {
    rep(NA_character_, n_rows)
  }
  
  # Require explicit metric match when reading from shared Final_Result_Text
  req_cost_match_lgl <- is.null(cost_text_col_chr) || !(cost_text_col_chr %in% names(master_tb))
  req_out_match_lgl  <- is.null(outcome_text_col_chr) || !(outcome_text_col_chr %in% names(master_tb))
  
  cost_ci_tb <- purrr::map_dfr(
    cost_src_chr,
    get_metric_uncertainty_bounds,
    metric_pattern_chr = cost_pattern_chr,
    metric_role_chr = "cost",
    require_metric_match_lgl = req_cost_match_lgl
  )
  
  outcome_ci_tb <- purrr::map_dfr(
    outcome_src_chr,
    get_metric_uncertainty_bounds,
    metric_pattern_chr = outcome_pattern_chr,
    metric_role_chr = "outcome",
    require_metric_match_lgl = req_out_match_lgl
  )
  
  master_tb %>%
    dplyr::mutate(
      Cost_CI_Lower = dplyr::coalesce(
        if ("Cost_CI_Lower" %in% names(.)) .data$Cost_CI_Lower else NA_real_,
        cost_ci_tb$CI_Lower
      ),
      Cost_CI_Upper = dplyr::coalesce(
        if ("Cost_CI_Upper" %in% names(.)) .data$Cost_CI_Upper else NA_real_,
        cost_ci_tb$CI_Upper
      ),
      Cost_CI_Lower_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Cost_CI_Lower_Status" %in% names(.)) .data$Cost_CI_Lower_Status else NA_character_,
          "cost"
        ),
        cost_ci_tb$CI_Lower_Status
      ),
      Cost_CI_Upper_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Cost_CI_Upper_Status" %in% names(.)) .data$Cost_CI_Upper_Status else NA_character_,
          "cost"
        ),
        cost_ci_tb$CI_Upper_Status
      ),
      Outcome_CI_Lower = dplyr::coalesce(
        if ("Outcome_CI_Lower" %in% names(.)) .data$Outcome_CI_Lower else NA_real_,
        outcome_ci_tb$CI_Lower
      ),
      Outcome_CI_Upper = dplyr::coalesce(
        if ("Outcome_CI_Upper" %in% names(.)) .data$Outcome_CI_Upper else NA_real_,
        outcome_ci_tb$CI_Upper
      ),
      Outcome_CI_Lower_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Outcome_CI_Lower_Status" %in% names(.)) .data$Outcome_CI_Lower_Status else NA_character_,
          "outcome"
        ),
        outcome_ci_tb$CI_Lower_Status
      ),
      Outcome_CI_Upper_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Outcome_CI_Upper_Status" %in% names(.)) .data$Outcome_CI_Upper_Status else NA_character_,
          "outcome"
        ),
        outcome_ci_tb$CI_Upper_Status
      )
    )
}

transform_master_uncertainty_bounds <- function(master_tb) {
  parsed_ci_tb <- purrr::map_dfr(
    master_tb$Final_Result_Text,
    get_uncertainty_bounds_from_text
  )
  
  master_tb %>%
    dplyr::mutate(
      CE_CI_Lower = dplyr::coalesce(.data$CE_CI_Lower, parsed_ci_tb$CI_Lower),
      CE_CI_Upper = dplyr::coalesce(.data$CE_CI_Upper, parsed_ci_tb$CI_Upper),
      CE_CI_Lower_Status = dplyr::coalesce(
        .data$CE_CI_Lower_Status,
        parsed_ci_tb$CI_Lower_Status
      ),
      CE_CI_Upper_Status = dplyr::coalesce(
        .data$CE_CI_Upper_Status,
        parsed_ci_tb$CI_Upper_Status
      )
    )
}
transform_master_with_ext_cost_outcome_ci <- function(
    master_tb,
    ext_cost_outcome_tb,
    backfill_point_estimates_lgl = TRUE,
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
    target_currency_chr = "AUD",
    roles_chr = c("outcome", "cost", "ce"),
    ontology_ls = NULL
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)
  roles_chr         <- match.arg(roles_chr, c("outcome", "cost", "ce"), several.ok = TRUE)
  
  work_tb <- master_tb %>%
    dplyr::mutate(.master_row_id = dplyr::row_number())
  
  req_num_cols <- c(
    "Incremental_Cost", "Incremental_Outcome", "Cost_Effectiveness_Value",
    "Cost_CI_Lower", "Cost_CI_Upper",
    "Outcome_CI_Lower", "Outcome_CI_Upper",
    "CE_CI_Lower", "CE_CI_Upper"
  )
  req_chr_cols <- c(
    "Cost_Effectiveness_Status",
    "Cost_CI_Lower_Status", "Cost_CI_Upper_Status",
    "Outcome_CI_Lower_Status", "Outcome_CI_Upper_Status",
    "CE_CI_Lower_Status", "CE_CI_Upper_Status"
  )
  for (col_nm in req_num_cols) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_real_
  }
  for (col_nm in req_chr_cols) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_character_
  }
  
  has_ext <- !is.null(ext_cost_outcome_tb) && nrow(ext_cost_outcome_tb) > 0L && "Metric_Type" %in% names(ext_cost_outcome_tb)
  empty_ext <- tibble::tibble(Paper_id = character())
  
  # Helper: point-inside-CI bracket guard (prevents mismatched-scale/arm CI attachment)
  ci_brackets_pt <- function(pt_num, lo_num, hi_num, lo_st, hi_st) {
    ok_lo <- is.na(pt_num) | lo_st != "Numeric" | is.na(lo_num) |
      (pt_num >= lo_num - pmax(1e-4, 0.01 * abs(pt_num)))
    ok_hi <- is.na(pt_num) | hi_st != "Numeric" | is.na(hi_num) |
      (pt_num <= hi_num + pmax(1e-4, 0.01 * abs(pt_num)))
    ok_lo & ok_hi
  }
  
  # 1. Outcome match (skipped cleanly in ce_only mode)
  out_sub <- if ("outcome" %in% roles_chr && has_ext) {
    dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Outcome")
  } else {
    empty_ext
  }
  out_m <- make_match_to_ext_bounds(
    m_tb              = work_tb,
    ext_sub_tb        = out_sub,
    metric_role_chr   = "outcome",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr    = tie_policy_chr,
    ontology_ls       = ontology_ls
  )
  
  work_for_cost_tb <- work_tb %>%
    dplyr::mutate(
      Incremental_Outcome = dplyr::coalesce(
        suppressWarnings(as.numeric(.data$Incremental_Outcome)),
        out_m$Matched_Ext_Point_Estimate
      ),
      Target_Ext_Intervention = out_m$Matched_Ext_Intervention
    )
  
  # 2. Cost match (skipped cleanly in ce_only mode)
  cost_sub <- if ("cost" %in% roles_chr && has_ext) {
    dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Cost")
  } else {
    empty_ext
  }
  cost_m <- make_match_to_ext_bounds(
    m_tb              = work_for_cost_tb,
    ext_sub_tb        = cost_sub,
    metric_role_chr   = "cost",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr    = tie_policy_chr,
    ontology_ls       = ontology_ls
  )
  
  work_for_ce_tb <- work_for_cost_tb %>%
    dplyr::mutate(
      Incremental_Cost = dplyr::coalesce(
        suppressWarnings(as.numeric(.data$Incremental_Cost)),
        cost_m$Matched_Ext_Point_Estimate
      ),
      Target_Ext_Intervention = dplyr::coalesce(
        out_m$Matched_Ext_Intervention,
        cost_m$Matched_Ext_Intervention
      )
    )
  
  # 3. Cost-Effectiveness match
  ce_sub <- if ("ce" %in% roles_chr && has_ext) {
    dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Cost_Effectiveness")
  } else {
    empty_ext
  }
  ce_m <- make_match_to_ext_bounds(
    m_tb              = work_for_ce_tb,
    ext_sub_tb        = ce_sub,
    metric_role_chr   = "ce",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr    = tie_policy_chr,
    ontology_ls       = ontology_ls
  )
  
  orig_cost_num <- suppressWarnings(as.numeric(work_tb$Incremental_Cost))
  orig_out_num  <- suppressWarnings(as.numeric(work_tb$Incremental_Outcome))
  orig_ce_num   <- suppressWarnings(as.numeric(work_tb$Cost_Effectiveness_Value))
  
  # 4. Target-currency & bracket guards before backfilling
  # Non-target currency Extended costs are held in Ext_Matched_Cost (left NA in Incremental_Cost)
  # so Stage 4 (make_ppp_cpi_harmonised_ls) unlocks and PPP/CPI-converts them cleanly.
  cost_non_target_lgl <- dplyr::coalesce(cost_m$Matched_Ext_Source, "Extended") == "Extended" &
    validate_non_target_currency(cost_m$Matched_Ext_Currency, target_currency_chr = target_currency_chr)
  
  ce_is_dimless_lgl <- stringr::str_detect(
    stringr::str_to_lower(dplyr::coalesce(ce_m$Matched_Ext_Line, "")),
    "\\b(?:roi|bcr)\\b|return\\s+on\\s+investment|benefit[-\\s]?cost\\s+ratio"
  )
  ce_non_target_lgl <- dplyr::coalesce(ce_m$Matched_Ext_Source, "Extended") == "Extended" &
    !ce_is_dimless_lgl &
    validate_non_target_currency(ce_m$Matched_Ext_Currency, target_currency_chr = target_currency_chr)
  
  allow_cost_pt_bf <- backfill_point_estimates_lgl & !cost_non_target_lgl & !is.na(cost_m$Matched_Ext_Point_Estimate)
  allow_out_pt_bf  <- backfill_point_estimates_lgl & !is.na(out_m$Matched_Ext_Point_Estimate)
  allow_ce_pt_bf   <- backfill_point_estimates_lgl & !ce_non_target_lgl & !is.na(ce_m$Matched_Ext_Point_Estimate)
  
  final_cost_pt <- dplyr::if_else(!is.na(orig_cost_num), orig_cost_num, dplyr::if_else(allow_cost_pt_bf, cost_m$Matched_Ext_Point_Estimate, NA_real_))
  final_out_pt  <- dplyr::if_else(!is.na(orig_out_num),  orig_out_num,  dplyr::if_else(allow_out_pt_bf,  out_m$Matched_Ext_Point_Estimate,  NA_real_))
  
  allow_cost_ci_bf <- !cost_non_target_lgl &
    (!is.na(cost_m$Matched_CI_Lower_Status) | !is.na(cost_m$Matched_CI_Upper_Status)) &
    ci_brackets_pt(final_cost_pt, cost_m$Matched_CI_Lower, cost_m$Matched_CI_Upper,
                   dplyr::coalesce(cost_m$Matched_CI_Lower_Status, ""), dplyr::coalesce(cost_m$Matched_CI_Upper_Status, ""))
  
  allow_out_ci_bf <- (!is.na(out_m$Matched_CI_Lower_Status) | !is.na(out_m$Matched_CI_Upper_Status)) &
    ci_brackets_pt(final_out_pt, out_m$Matched_CI_Lower, out_m$Matched_CI_Upper,
                   dplyr::coalesce(out_m$Matched_CI_Lower_Status, ""), dplyr::coalesce(out_m$Matched_CI_Upper_Status, ""))
  
  # Allow CE CI backfill even on Extended source when Master CE exists (Stage 4 scales it if needed);
  # block only when Master CE is absent and Extended CE is non-target currency.
  allow_ce_ci_bf <- (!is.na(ce_m$Matched_CI_Lower_Status) | !is.na(ce_m$Matched_CI_Upper_Status)) &
    !(is.na(orig_ce_num) & ce_non_target_lgl)
  
  out_tb <- work_tb %>%
    dplyr::mutate(
      Cost_Point_Source = dplyr::case_when(
        !is.na(orig_cost_num) ~ "Master_Original",
        allow_cost_pt_bf      ~ "Extended_Backfill",
        TRUE                  ~ NA_character_
      ),
      Outcome_Point_Source = dplyr::case_when(
        !is.na(orig_out_num) ~ "Master_Original",
        allow_out_pt_bf      ~ "Extended_Backfill",
        TRUE                 ~ NA_character_
      ),
      CE_Point_Source = dplyr::case_when(
        !is.na(orig_ce_num) | dplyr::coalesce(.data$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated", "Similar") ~ "Master_Original",
        allow_ce_pt_bf | (backfill_point_estimates_lgl & dplyr::coalesce(ce_m$Matched_Ext_Point_Status, "") %in% c("Dominant", "Dominated", "Similar")) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Cost_CI_Source = dplyr::case_when(
        !is.na(.data$Cost_CI_Lower_Status) | !is.na(.data$Cost_CI_Upper_Status) ~ "Master_Original",
        allow_cost_ci_bf ~ "Extended_Backfill",
        TRUE             ~ NA_character_
      ),
      Outcome_CI_Source = dplyr::case_when(
        !is.na(.data$Outcome_CI_Lower_Status) | !is.na(.data$Outcome_CI_Upper_Status) ~ "Master_Original",
        allow_out_ci_bf ~ "Extended_Backfill",
        TRUE            ~ NA_character_
      ),
      CE_CI_Source = dplyr::case_when(
        !is.na(.data$CE_CI_Lower_Status) | !is.na(.data$CE_CI_Upper_Status) ~ "Master_Original",
        allow_ce_ci_bf ~ "Extended_Backfill",
        TRUE           ~ NA_character_
      ),
      
      Master_Orig_Cost    = orig_cost_num,
      Ext_Matched_Cost    = cost_m$Matched_Ext_Point_Estimate,
      Master_Orig_Outcome = orig_out_num,
      Ext_Matched_Outcome = out_m$Matched_Ext_Point_Estimate,
      Master_Orig_CE      = orig_ce_num,
      Ext_Matched_CE      = ce_m$Matched_Ext_Point_Estimate,
      
      Incremental_Cost         = final_cost_pt,
      Incremental_Outcome      = final_out_pt,
      Cost_Effectiveness_Value = dplyr::if_else(!is.na(orig_ce_num), orig_ce_num, dplyr::if_else(allow_ce_pt_bf, ce_m$Matched_Ext_Point_Estimate, NA_real_)),
      Cost_Effectiveness_Status = dplyr::coalesce(
        .data$Cost_Effectiveness_Status,
        dplyr::if_else(
          backfill_point_estimates_lgl & dplyr::coalesce(ce_m$Matched_Ext_Point_Status, "") %in% c("Dominant", "Dominated", "Similar"),
          ce_m$Matched_Ext_Point_Status,
          NA_character_
        )
      ),
      
      Cost_CI_Lower        = dplyr::coalesce(.data$Cost_CI_Lower,        dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Lower, NA_real_)),
      Cost_CI_Upper        = dplyr::coalesce(.data$Cost_CI_Upper,        dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Upper, NA_real_)),
      Cost_CI_Lower_Status = dplyr::coalesce(.data$Cost_CI_Lower_Status, dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Lower_Status, NA_character_)),
      Cost_CI_Upper_Status = dplyr::coalesce(.data$Cost_CI_Upper_Status, dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Upper_Status, NA_character_)),
      
      Outcome_CI_Lower        = dplyr::coalesce(.data$Outcome_CI_Lower,        dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Lower, NA_real_)),
      Outcome_CI_Upper        = dplyr::coalesce(.data$Outcome_CI_Upper,        dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Upper, NA_real_)),
      Outcome_CI_Lower_Status = dplyr::coalesce(.data$Outcome_CI_Lower_Status, dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Lower_Status, NA_character_)),
      Outcome_CI_Upper_Status = dplyr::coalesce(.data$Outcome_CI_Upper_Status, dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Upper_Status, NA_character_)),
      
      CE_CI_Lower        = dplyr::coalesce(.data$CE_CI_Lower,        dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Lower, NA_real_)),
      CE_CI_Upper        = dplyr::coalesce(.data$CE_CI_Upper,        dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Upper, NA_real_)),
      CE_CI_Lower_Status = dplyr::coalesce(.data$CE_CI_Lower_Status, dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Lower_Status, NA_character_)),
      CE_CI_Upper_Status = dplyr::coalesce(.data$CE_CI_Upper_Status, dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Upper_Status, NA_character_)),
      
      Cost_Match_Confidence    = cost_m$Match_Confidence,
      Outcome_Match_Confidence = out_m$Match_Confidence,
      CE_Match_Confidence      = ce_m$Match_Confidence,
      Matched_Cost_Ext_Text    = cost_m$Matched_Ext_Line,
      Matched_Outcome_Ext_Text = out_m$Matched_Ext_Line,
      Matched_CE_Ext_Text      = ce_m$Matched_Ext_Line
    ) %>%
    dplyr::select(-".master_row_id")
  
  stopifnot(nrow(out_tb) == nrow(master_tb))
  out_tb
}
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

transform_reviewer_ce <- function(ce_code_raw_chr, item_nbr_int = NA_integer_) {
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

transform_to_attached_costs <- function(
    evaluation_unit_tb,
    cost_sequence_attached_tb,
    cost_selection_default_tb,
    cost_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon")
) {
  out_tb <- evaluation_unit_tb %>%
    dplyr::mutate(
      .eval_row_id           = dplyr::row_number(),
      Paper_id               = as.character(.data$Paper_id),
      Incremental_Cost       = NA_real_,
      Incremental_Cost_Type  = NA_character_,
      Cost_Attachment_Method = NA_character_
    )
  
  if (nrow(out_tb) == 0L) {
    return(dplyr::select(out_tb, -".eval_row_id"))
  }
  
  # 1. Sequence-linked costs first (1:1 by Paper_id + Comparison labels)
  seq_keys <- c("Paper_id", "Comparison_Intervention_Label", "Comparison_Comparator_Label")
  if (!is.null(cost_sequence_attached_tb) &&
      nrow(cost_sequence_attached_tb) > 0L &&
      all(seq_keys %in% names(out_tb)) &&
      all(seq_keys %in% names(cost_sequence_attached_tb))) {
    
    seq_clean_tb <- cost_sequence_attached_tb %>%
      dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
      dplyr::filter(
        !is.na(.data$Comparison_Intervention_Label),
        !is.na(.data$Comparison_Comparator_Label),
        !is.na(.data$Incremental_Cost)
      ) %>%
      dplyr::distinct(dplyr::across(dplyr::all_of(seq_keys)), .keep_all = TRUE) %>%
      dplyr::select(
        dplyr::all_of(seq_keys),
        .seq_cost   = "Incremental_Cost",
        .seq_type   = "Incremental_Cost_Type",
        .seq_method = "Cost_Attachment_Method"
      )
    
    if (nrow(seq_clean_tb) > 0L) {
      out_tb <- out_tb %>%
        dplyr::left_join(seq_clean_tb, by = seq_keys) %>%
        dplyr::mutate(
          Incremental_Cost       = dplyr::coalesce(.data$.seq_cost,   .data$Incremental_Cost),
          Incremental_Cost_Type  = dplyr::coalesce(.data$.seq_type,   .data$Incremental_Cost_Type),
          Cost_Attachment_Method = dplyr::coalesce(.data$.seq_method, .data$Cost_Attachment_Method)
        ) %>%
        dplyr::select(-".seq_cost", -".seq_type", -".seq_method")
    }
  }
  
  # 2. Guarded paper-level default (only when the paper has 1 distinct cost unit across cost_unit_cols_chr)
  if (!is.null(cost_selection_default_tb) && nrow(cost_selection_default_tb) > 0L) {
    unit_cols <- intersect(cost_unit_cols_chr, names(out_tb))
    
    eligible_papers_chr <- out_tb %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(
        .already_attached = any(!is.na(.data$Incremental_Cost)),
        .n_cost_units     = if (length(unit_cols) > 0L) {
          dplyr::n_distinct(dplyr::pick(dplyr::all_of(unit_cols)))
        } else {
          1L
        },
        .groups = "drop"
      ) %>%
      dplyr::filter(!.data$.already_attached, .data$.n_cost_units == 1L) %>%
      dplyr::pull("Paper_id")
    
    if (length(eligible_papers_chr) > 0L) {
      def_clean_tb <- cost_selection_default_tb %>%
        dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
        dplyr::filter(.data$Paper_id %in% eligible_papers_chr, !is.na(.data$Incremental_Cost)) %>%
        dplyr::distinct(.data$Paper_id, .keep_all = TRUE) %>%
        dplyr::select(
          "Paper_id",
          .def_cost   = "Incremental_Cost",
          .def_type   = "Incremental_Cost_Type",
          .def_method = "Cost_Attachment_Method"
        )
      
      if (nrow(def_clean_tb) > 0L) {
        out_tb <- out_tb %>%
          dplyr::left_join(def_clean_tb, by = "Paper_id") %>%
          dplyr::mutate(
            Incremental_Cost       = dplyr::coalesce(.data$Incremental_Cost,       .data$.def_cost),
            Incremental_Cost_Type  = dplyr::coalesce(.data$Incremental_Cost_Type,  .data$.def_type),
            Cost_Attachment_Method = dplyr::coalesce(.data$Cost_Attachment_Method, .data$.def_method)
          ) %>%
          dplyr::select(-".def_cost", -".def_type", -".def_method")
      }
    }
  }
  
  stopifnot(nrow(out_tb) == nrow(evaluation_unit_tb))
  dplyr::select(out_tb, -".eval_row_id")
}
transform_to_attached_outcomes <- function(
    evaluation_unit_tb,
    outcome_final_tb,
    outcome_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Time_Horizon")
) {
  out_tb <- evaluation_unit_tb %>%
    dplyr::mutate(
      Paper_id            = as.character(.data$Paper_id),
      Incremental_Outcome = NA_real_
    )
  
  if (nrow(out_tb) == 0L || is.null(outcome_final_tb) || nrow(outcome_final_tb) == 0L) {
    return(out_tb)
  }
  
  # Keep only unambiguous 1:1 (Paper_id, Outcome_Dimension) observations
  unambig_out_tb <- outcome_final_tb %>%
    dplyr::mutate(
      Paper_id          = as.character(.data$Paper_id),
      Outcome_Dimension = as.character(.data$Outcome_Dimension),
      Outcome_Value     = suppressWarnings(as.numeric(.data$Outcome_Value))
    ) %>%
    dplyr::filter(!is.na(.data$Outcome_Dimension), !is.na(.data$Outcome_Value)) %>%
    dplyr::group_by(.data$Paper_id, .data$Outcome_Dimension) %>%
    dplyr::filter(dplyr::n_distinct(.data$Outcome_Value) == 1L) %>%
    dplyr::summarise(.att_outcome = .data$Outcome_Value[1L], .groups = "drop")
  
  if (nrow(unambig_out_tb) == 0L) {
    return(out_tb)
  }
  
  # Guarded attachment: safe when all rows for (Paper_id, Outcome_Measure) share 1 comparison + horizon
  # (allows sharing across Healthcare vs. Societal perspectives for the same comparison & horizon)
  unit_cols <- intersect(outcome_unit_cols_chr, names(out_tb))
  
  eligible_pairs_tb <- out_tb %>%
    dplyr::filter(!is.na(.data$Outcome_Measure)) %>%
    dplyr::group_by(.data$Paper_id, .data$Outcome_Measure) %>%
    dplyr::summarise(
      .n_out_units = if (length(unit_cols) > 0L) {
        dplyr::n_distinct(dplyr::pick(dplyr::all_of(unit_cols)))
      } else {
        1L
      },
      .groups = "drop"
    ) %>%
    dplyr::filter(.data$.n_out_units == 1L) %>%
    dplyr::select("Paper_id", "Outcome_Measure")
  
  if (nrow(eligible_pairs_tb) == 0L) {
    return(out_tb)
  }
  
  safe_out_tb <- eligible_pairs_tb %>%
    dplyr::inner_join(
      unambig_out_tb,
      by = c("Paper_id", "Outcome_Measure" = "Outcome_Dimension")
    )
  
  if (nrow(safe_out_tb) > 0L) {
    out_tb <- out_tb %>%
      dplyr::left_join(safe_out_tb, by = c("Paper_id", "Outcome_Measure")) %>%
      dplyr::mutate(Incremental_Outcome = dplyr::coalesce(.data$Incremental_Outcome, .data$.att_outcome)) %>%
      dplyr::select(-".att_outcome")
  }
  
  stopifnot(nrow(out_tb) == nrow(evaluation_unit_tb))
  out_tb
}


transform_to_chosen_ce_source <- function(
    master_tb,
    ce_comparison_tb,
    default_source_chr = "summary",
    source_overrides_tb = NULL
) {
  matched_lookup_tb <- ce_comparison_tb %>%
    dplyr::filter(
      !is.na(.data$Final_Intervention) |
        !is.na(.data$Final_Comparator) |
        !is.na(.data$Cost_Effectiveness_Status)
    ) %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      .int_key = tidyr::replace_na(.data$Final_Intervention, "__NA__"),
      .comp_key = tidyr::replace_na(.data$Final_Comparator, "__NA__")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key, .data$.int_key, .data$.comp_key) %>%
    dplyr::mutate(.match_idx_int = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      "Paper_id",
      ".persp_key",
      ".horiz_key",
      ".int_key",
      ".comp_key",
      ".match_idx_int",
      "Source_Comparison_Status",
      "Master_Slice_N_Int",
      "Ext_Slice_N_Int",
      "Ext_CE_Value",
      "Ext_CE_Status",
      "Ext_CI_Lower",
      "Ext_CI_Upper",
      "Ext_CI_Lower_Status",
      "Ext_CI_Upper_Status",
      "Ext_CE_Text"
    )
  
  out_tb <- master_tb %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      .int_key = tidyr::replace_na(.data$Final_Intervention, "__NA__"),
      .comp_key = tidyr::replace_na(.data$Final_Comparator, "__NA__")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key, .data$.int_key, .data$.comp_key) %>%
    dplyr::mutate(.match_idx_int = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(
      matched_lookup_tb,
      by = c("Paper_id", ".persp_key", ".horiz_key", ".int_key", ".comp_key", ".match_idx_int")
    )
  
  if (!is.null(source_overrides_tb) && nrow(source_overrides_tb) > 0L) {
    ov_clean_tb <- source_overrides_tb %>%
      dplyr::mutate(
        ov_persp = if ("Perspective" %in% names(.)) .data$Perspective else NA_character_,
        ov_horiz = if ("Time_Horizon" %in% names(.)) .data$Time_Horizon else NA_character_,
        ov_int = if ("Final_Intervention" %in% names(.)) .data$Final_Intervention else NA_character_,
        ov_comp = if ("Final_Comparator" %in% names(.)) .data$Final_Comparator else NA_character_,
        .specificity_int = (!is.na(.data$ov_persp)) + (!is.na(.data$ov_horiz)) +
          (!is.na(.data$ov_int)) + (!is.na(.data$ov_comp))
      ) %>%
      dplyr::select("Paper_id", "ov_persp", "ov_horiz", "ov_int", "ov_comp", ".specificity_int", "Chosen_Source")
    
    out_tb <- out_tb %>%
      dplyr::left_join(ov_clean_tb, by = "Paper_id", relationship = "many-to-many") %>%
      dplyr::mutate(
        .ov_match_lgl =
          (is.na(.data$ov_persp) | dplyr::coalesce(.data$Perspective, "") == dplyr::coalesce(.data$ov_persp, "")) &
          (is.na(.data$ov_horiz) | dplyr::coalesce(.data$Time_Horizon, "") == dplyr::coalesce(.data$ov_horiz, "")) &
          (is.na(.data$ov_int) | dplyr::coalesce(.data$Final_Intervention, "") == dplyr::coalesce(.data$ov_int, "")) &
          (is.na(.data$ov_comp) | dplyr::coalesce(.data$Final_Comparator, "") == dplyr::coalesce(.data$ov_comp, "")),
        .eff_spec_int = dplyr::if_else(.data$.ov_match_lgl, .data$.specificity_int, -1L)
      ) %>%
      dplyr::group_by(
        .data$Paper_id,
        .data$.persp_key,
        .data$.horiz_key,
        .data$.int_key,
        .data$.comp_key,
        .data$.match_idx_int
      ) %>%
      dplyr::slice_max(order_by = .data$.eff_spec_int, n = 1L, with_ties = FALSE) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(
        Active_CE_Source = dplyr::if_else(
          .data$.eff_spec_int >= 0L & !is.na(.data$Chosen_Source),
          .data$Chosen_Source,
          default_source_chr
        )
      ) %>%
      dplyr::select(
        -"ov_persp",
        -"ov_horiz",
        -"ov_int",
        -"ov_comp",
        -".specificity_int",
        -"Chosen_Source",
        -".ov_match_lgl",
        -".eff_spec_int"
      )
  } else {
    out_tb <- out_tb %>%
      dplyr::mutate(Active_CE_Source = default_source_chr)
  }
  
  out_tb %>%
    dplyr::mutate(
      Source_Comparison_Status = dplyr::coalesce(.data$Source_Comparison_Status, "Summary_Only"),
      use_ext_lgl = .data$Active_CE_Source == "extended" &
        (!is.na(.data$Ext_CE_Value) | (!is.na(.data$Ext_CE_Status) & .data$Ext_CE_Status != "Other")),
      Cost_Effectiveness_Value = dplyr::if_else(
        .data$use_ext_lgl,
        .data$Ext_CE_Value,
        .data$Cost_Effectiveness_Value
      ),
      Cost_Effectiveness_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CE_Status),
        .data$Ext_CE_Status,
        .data$Cost_Effectiveness_Status
      ),
      CE_CI_Lower = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Lower),
        .data$Ext_CI_Lower,
        .data$CE_CI_Lower
      ),
      CE_CI_Upper = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Upper),
        .data$Ext_CI_Upper,
        .data$CE_CI_Upper
      ),
      CE_CI_Lower_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Lower_Status),
        .data$Ext_CI_Lower_Status,
        .data$CE_CI_Lower_Status
      ),
      CE_CI_Upper_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Upper_Status),
        .data$Ext_CI_Upper_Status,
        .data$CE_CI_Upper_Status
      ),
      Final_Result_Text = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CE_Text),
        .data$Ext_CE_Text,
        .data$Final_Result_Text
      ),
      CE_Source_Used = dplyr::if_else(.data$use_ext_lgl, "extended", "summary")
    ) %>%
    dplyr::select(
      -".persp_key",
      -".horiz_key",
      -".int_key",
      -".comp_key",
      -".match_idx_int",
      -"Master_Slice_N_Int",
      -"Ext_Slice_N_Int",
      -"Ext_CE_Value",
      -"Ext_CE_Status",
      -"Ext_CI_Lower",
      -"Ext_CI_Upper",
      -"Ext_CI_Lower_Status",
      -"Ext_CI_Upper_Status",
      -"Ext_CE_Text",
      -"use_ext_lgl"
    )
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
transform_to_clean_menu_tb <- function(tb) {
  out_tb <- tb
  
  pipe_cols_chr <- intersect(
    c("Class_PF_Category", "Class_SPT_Code", "Class_Disorder_Code", "Class_Severity_Code", "Class_Pop_Age_Code", "Intervention_Description_Code"),
    names(out_tb)
  )
  for (cn in pipe_cols_chr) {
    out_tb[[cn]] <- transform_to_clean_pipe_tokens_chr(out_tb[[cn]])
  }
  
  if ("Class_Disorder_Code" %in% names(out_tb)) {
    out_tb[["Class_Disorder_Code"]] <- transform_to_clean_code_str(out_tb[["Class_Disorder_Code"]], NA_character_, domain_1L = "disorder")
  }
  if ("Class_Severity_Code" %in% names(out_tb)) {
    out_tb[["Class_Severity_Code"]] <- transform_to_clean_code_str(out_tb[["Class_Severity_Code"]], NA_character_, domain_1L = "severity")
  }
  if ("Class_SPT_Code" %in% names(out_tb)) {
    out_tb[["Class_SPT_Code"]] <- transform_to_clean_code_str(out_tb[["Class_SPT_Code"]], "General / Unspecified", domain_1L = "spt")
  }
  
  out_tb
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
transform_to_clean_single_desc <- function(desc_chr, extra_prefixes_chr = character()) {
  desc_chr %>%
    transform_to_strip_leading_arm_num() %>%
    transform_to_strip_category_prefix(extra_prefixes_chr = extra_prefixes_chr) %>%
    transform_to_strip_leading_arm_num()
}
transform_to_deduplicated_units <- function(
    .data,
    grain_cols_chr
) {
  .data %>%
    dplyr::distinct(
      dplyr::across(dplyr::all_of(grain_cols_chr)),
      .keep_all = TRUE
    ) %>%
    dplyr::mutate(
      Comparison_Provenance = "Reported"
    )
}
transform_to_expand_categorical_results <- function(
    .data,
    source_col,
    category_patterns_ls,
    category_type_col = "Category_Type",
    category_label_col = "Category_Label",
    expanded_text_col =  "Categorical_Result_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  category_type_col <- rlang::sym(
    category_type_col
  )
  
  category_label_col <- rlang::sym(
    category_label_col
  )
  
  expanded_text_col <- rlang::sym(
    expanded_text_col
  )
  
  .data %>%
    
    transform_to_extract_categorical_results(
      
      source_col =
        !!source_col,
      
      category_patterns_ls =
        category_patterns_ls,
      
      output_col =
        "Categorical_Results"
      
    ) %>%
    
    tidyr::unnest(
      Categorical_Results
    ) %>%
    
    dplyr::rename(
      
      !!category_type_col :=
        Category_Type,
      
      !!category_label_col :=
        Category_Label,
      
      !!expanded_text_col :=
        Categorical_Result_Text
      
    )
  
}

transform_to_expand_ce_statistics <- function(
    .data,
    source_col,
    statistic_patterns_ls,
    statistic_col = "Statistic_Type",
    statistic_text_col = "Statistic_Text",
    original_text_col = NULL,
    keep_unmatched_rows_lgl = TRUE) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  statistic_col <- rlang::sym(
    statistic_col
  )
  
  statistic_text_col <- rlang::sym(
    statistic_text_col
  )
  
  if (!is.null(
    original_text_col
  )) {
    
    original_text_col <- rlang::sym(
      original_text_col
    )
    
  }
  

  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .original_text_chr =
        
        as.character(
          !!source_col
        )
      
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .stats_ls =
        
        list(
          
          get_statistic_blocks(
            
            text_chr =
              
              as.character(
                !!source_col
              ),
            
            statistic_patterns_ls =
              statistic_patterns_ls,
            
            keep_unmatched_rows_lgl =
              keep_unmatched_rows_lgl
            
          )
          
        )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    tidyr::unnest(
      .stats_ls
    ) %>%
    
    dplyr::rename(
      
      !!statistic_col :=
        Statistic_Type,
      
      !!statistic_text_col :=
        Statistic_Text
      
    )
  
  if (!is.null(
    original_text_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          
          .original_text_chr
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      
      -tidyselect::any_of(
        
        c(
          ".original_text_chr"
        )
        
      )
      
    )
  
}
transform_to_expand_numbered_items <- function(
    .data,
    source_col,
    item_nbr_col = "Item_Nbr",
    item_seq_col = "Item_Seq",
    item_text_col = "Item_Text",
    pre_item_text_col = "Pre_Item_Text",
    post_item_text_col = "Post_Item_Text",
    original_text_col = NULL,
    keep_unmatched_rows_lgl = TRUE) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  item_nbr_col <- rlang::sym(
    item_nbr_col
  )
  
  item_seq_col <- rlang::sym(
    item_seq_col
  )
  
  item_text_col <- rlang::sym(
    item_text_col
  )
  
  pre_item_text_col <- rlang::sym(
    pre_item_text_col
  )
  
  post_item_text_col <- rlang::sym(
    post_item_text_col
  )
  
  if (!is.null(
    original_text_col
  )) {
    
    original_text_col <- rlang::sym(
      original_text_col
    )
    
  }
  
  split_numbered_items <- function(
    text_chr) {
    
    if (is.na(
      text_chr
    )) {
      
      return(
        
        tibble::tibble(
          
          item_nbr_chr =
            NA_character_,
          
          item_seq_int =
            NA_integer_,
          
          item_text_chr =
            NA_character_,
          
          pre_item_text_chr =
            NA_character_,
          
          post_item_text_chr =
            NA_character_
          
        )
        
      )
      
    }
    
    locs_mtx <-
      
      stringr::str_locate_all(
        
        text_chr,
        
        "\\([0-9]+\\)"
        
      )[[1]]
    
    if (nrow(
      locs_mtx
    ) == 0) {
      
      if (
        keep_unmatched_rows_lgl
      ) {
        
        return(
          
          tibble::tibble(
            
            item_nbr_chr =
              NA_character_,
            
            item_seq_int =
              1L,
            
            item_text_chr =
              stringr::str_squish(
                text_chr
              ),
            
            pre_item_text_chr =
              stringr::str_squish(
                text_chr
              ),
            
            post_item_text_chr =
              NA_character_
            
          )
          
        )
        
      }
      
      return(
        
        tibble::tibble(
          
          item_nbr_chr =
            character(),
          
          item_seq_int =
            integer(),
          
          item_text_chr =
            character(),
          
          pre_item_text_chr =
            character(),
          
          post_item_text_chr =
            character()
          
        )
        
      )
      
    }
    
    pre_item_text_chr <-
      
      stringr::str_squish(
        
        substr(
          
          text_chr,
          
          1,
          
          locs_mtx[
            1,
            1
          ] - 1
          
        )
        
      )
    
    post_item_text_chr <-
      
      NA_character_
    
    outp_ls <- vector(
      
      mode = "list",
      
      length =
        nrow(
          locs_mtx
        )
      
    )
    
    for (
      
      i in seq_len(
        nrow(
          locs_mtx
        )
      )
      
    ) {
      
      item_nbr_chr <-
        
        substr(
          
          text_chr,
          
          locs_mtx[
            i,
            1
          ],
          
          locs_mtx[
            i,
            2
          ]
          
        )
      
      if (
        
        i <
        nrow(
          locs_mtx
        )
        
      ) {
        
        item_end_int <-
          
          locs_mtx[
            i + 1,
            1
          ] - 1
        
      } else {
        
        item_end_int <-
          
          nchar(
            text_chr
          )
        
      }
      
      item_text_chr <-
        
        substr(
          
          text_chr,
          
          locs_mtx[
            i,
            2
          ] + 1,
          
          item_end_int
          
        )
      
      if (
        
        i ==
        nrow(
          locs_mtx
        )
        
      ) {
        
        post_item_text_chr <-
          
          stringr::str_squish(
            
            item_text_chr
            
          )
        
      }
      
      outp_ls[[i]] <-
        
        tibble::tibble(
          
          item_nbr_chr =
            item_nbr_chr,
          
          item_seq_int =
            i,
          
          item_text_chr =
            stringr::str_squish(
              item_text_chr
            ),
          
          pre_item_text_chr =
            pre_item_text_chr,
          
          post_item_text_chr =
            ifelse(
              i ==
                nrow(
                  locs_mtx
                ),
              post_item_text_chr,
              NA_character_
            )
          
        )
      
    }
    
    dplyr::bind_rows(
      outp_ls
    )
    
  }
  
  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .original_text_chr =
        
        as.character(
          !!source_col
        )
      
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .items_ls = list(
        
        split_numbered_items(
          
          as.character(
            !!source_col
          )
          
        )
        
      )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    tidyr::unnest(
      .items_ls
    ) %>%
    
    dplyr::mutate(
      
      !!item_nbr_col :=
        item_nbr_chr,
      
      !!item_seq_col :=
        item_seq_int,
      
      !!item_text_col :=
        item_text_chr,
      
      !!pre_item_text_col :=
        pre_item_text_chr,
      
      !!post_item_text_col :=
        post_item_text_chr
      
    )
  
  if (!is.null(
    original_text_col
  )) {
    
    outp_tb <-
      
      outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          
          .original_text_chr
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      
      -tidyselect::any_of(
        c(
          "item_nbr_chr",
          "item_seq_int",
          "item_text_chr",
          "pre_item_text_chr",
          "post_item_text_chr",
          ".original_text_chr"
        )
      )
      
    )
  
}
transform_to_expand_perspectives <- function(
    .data,
    source_col,
    perspective_patterns_ls,
    perspective_col = "Result_Perspective") {
  
  source_col <- rlang::ensym(source_col)
  perspective_col <- rlang::ensym(perspective_col)
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .perspective_blocks =
        
        list(
          
          get_perspective_blocks(
            
            text_chr =
              as.character(
                !!source_col
              ),
            
            perspective_patterns_ls =
              perspective_patterns_ls
            
          )
          
        )
      
    ) %>%
    
    tidyr::unnest(
      .perspective_blocks
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::mutate(
      
      !!perspective_col :=
        .Perspective,
      
      !!source_col :=
        .Text
      
    ) %>%
    
    dplyr::select(
      
      -.Perspective,
      -.Text
      
    )
  
}
transform_to_expand_result_dimensions <- function(
    .data,
    source_col = Detected_Result_Dimensions,
    output_col = "Result_Dimension") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  
  .data %>%
    
    dplyr::mutate(
      
      .dimension_ls =
        
        stringr::str_split(
          
          as.character(
            !!source_col
          ),
          
          pattern =
            "\\s*;\\s*"
          
        )
      
    ) %>%
    
    tidyr::unnest(
      .dimension_ls
    ) %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        dplyr::na_if(
          .dimension_ls,
          "NA"
        )
      
    ) %>%
    
    dplyr::select(
      -.dimension_ls
    )
  
}

transform_to_expand_temporal_results <- function(
    .data,
    source_col,
    horizon_patterns_ls,
    horizon_col = "Time_Horizon",
    expanded_text_col = "Expanded_Dimension_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  horizon_col <- rlang::sym(
    horizon_col
  )
  
  expanded_text_col <- rlang::sym(
    expanded_text_col
  )
  
  tmp_tb <-
    
    .data %>%
    
    transform_to_extract_temporal_results(
      
      source_col =
        !!source_col,
      
      horizon_patterns_ls =
        horizon_patterns_ls,
      
      output_col =
        "Temporal_Results"
      
    ) %>%
    
    tidyr::unnest(
      Temporal_Results
    )
  
  tmp_tb %>%
    
    dplyr::mutate(
      
      Temporal_Result_Text =
        
        stringr::str_remove(
          Temporal_Result_Text,
          ";$"
        ),
      
      Temporal_Result_Text =
        
        get_clean_temporal_segment(
          Temporal_Result_Text
        )
      
    ) %>%
    
    dplyr::rename(
      
      !!horizon_col :=
        Time_Horizon,
      
      !!expanded_text_col :=
        Temporal_Result_Text
      
    )
  
}

transform_to_expand_unnumbered_perspectives <- function( # Could this be more general (e.g., pass a perspectives fn if req, etc)
    .data,
    source_col,
    variants_ls,
    perspective_col = "Perspective",
    perspective_text_col = NULL) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  perspective_col <- rlang::sym(
    perspective_col
  )
  
  if (!is.null(
    perspective_text_col
  )) {
    
    perspective_text_col <- rlang::sym(
      perspective_text_col
    )
    
  }
  
  extract_blocks <- function(
    text_chr,
    variants_ls) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          perspective_chr =
            NA_character_,
          
          perspective_text_chr =
            NA_character_
          
        )
        
      )
      
    }
    
    matches_tb <- purrr::imap_dfr(
      
      variants_ls,
      
      function(
    patterns_chr,
    perspective_chr
      ) {
        
        purrr::map_dfr(
          
          patterns_chr,
          
          function(pattern_chr) {
            
            locs_mtx <-
              
              stringr::str_locate_all(
                
                string =
                  stringr::str_to_lower(
                    text_chr
                  ),
                
                pattern =
                  stringr::fixed(
                    stringr::str_to_lower(
                      pattern_chr
                    )
                  )
                
              )[[1]]
            
            if (
              nrow(
                locs_mtx
              ) == 0
            ) {
              
              return(
                tibble::tibble()
              )
              
            }
            
            tibble::tibble(
              
              perspective_chr =
                perspective_chr,
              
              pattern_chr =
                pattern_chr,
              
              start_int =
                locs_mtx[,1],
              
              end_int =
                locs_mtx[,2]
              
            )
            
          }
          
        )
        
      }
    
    )
    
    if (
      nrow(
        matches_tb
      ) == 0
    ) {
      
      return(
        
        tibble::tibble(
          
          perspective_chr =
            NA_character_,
          
          perspective_text_chr =
            text_chr
          
        )
        
      )
      
    }
    
    matches_tb <- matches_tb %>%
      
      dplyr::mutate(
        
        width_int =
          end_int -
          start_int
        
      ) %>%
      
      dplyr::group_by(
        start_int
      ) %>%
      
      dplyr::slice_max(
        width_int,
        n = 1,
        with_ties = FALSE
      ) %>%
      
      dplyr::ungroup() %>%
      
      dplyr::arrange(
        start_int
      )
    
    out_ls <- vector(
      "list",
      nrow(matches_tb)
    )
    
    for (
      
      i in seq_len(
        nrow(matches_tb)
      )
      
    ) {
      
      start_pos <-
        matches_tb$end_int[i] + 1
      
      end_pos <-
        
        if (
          i < nrow(matches_tb)
        ) {
          
          matches_tb$
            start_int[
              i + 1
            ] - 1
          
        } else {
          
          nchar(
            text_chr
          )
          
        }
      
      out_ls[[i]] <-
        
        tibble::tibble(
          
          perspective_chr =
            
            matches_tb$
            perspective_chr[
              i
            ],
          
          perspective_text_chr =
            
            stringr::str_squish(
              
              substr(
                
                text_chr,
                
                start_pos,
                
                end_pos
                
              )
              
            )
          
        )
      
    }
    
    dplyr::bind_rows(
      out_ls
    )
    
  }
  
  numbered_tb <- .data %>%
    
    dplyr::filter(
      !is.na(
        CE_Item_Nbr
      )
    )
  
  unnumbered_tb <- .data %>%
    
    dplyr::filter(
      is.na(
        CE_Item_Nbr
      )
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .perspectives_ls = list(
        
        extract_blocks(
          
          as.character(
            !!source_col
          ),
          
          variants_ls
          
        )
        
      )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    tidyr::unnest(
      .perspectives_ls
    ) %>%
    
    dplyr::mutate(
      
      !!perspective_col :=
        
        dplyr::coalesce(
          
          .data[[rlang::as_string(
            perspective_col
          )]],
          
          perspective_chr
          
        )
      
    )
  
  if (
    
    !is.null(
      perspective_text_col
    )
    
  ) {
    
    unnumbered_tb <-
      
      unnumbered_tb %>%
      
      dplyr::mutate(
        
        !!perspective_text_col :=
          
          perspective_text_chr
        
      )
    
  } else {
    
    unnumbered_tb <-
      
      unnumbered_tb %>%
      
      dplyr::mutate(
        
        !!source_col :=
          
          perspective_text_chr
        
      )
    
  }
  
  dplyr::bind_rows(
    
    numbered_tb,
    
    unnumbered_tb
    
  ) %>%
    
    dplyr::select(
      
      -tidyselect::any_of(
        c(
          "perspective_chr",
          "perspective_text_chr",
          ".perspectives_ls"
        )
      )
      
    )
  
}

transform_to_extract_categorical_results <- function(
    .data,
    source_col,
    category_patterns_ls,
    output_col = "Categorical_Results") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  extract_categories <- function(
    text_chr,
    category_patterns_ls) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          Category_Type =
            NA_character_,
          
          Category_Label =
            NA_character_,
          
          Categorical_Result_Text =
            NA_character_
          
        )
        
      )
      
    }
    
    results_ls <- list()
    
    for (
      category_type_chr in names(
        category_patterns_ls
      )
    ) {
      
      labels_chr <-
        
        category_patterns_ls[[category_type_chr]]
      
      for (
        label_chr in labels_chr
      ) {
        
        pattern_chr <-
          
          paste0(
            "(Dominant|Dominated|\\$[0-9,]+(?:\\.[0-9]+)?)\\s*\\(",
            label_chr,
            "\\)"
          )
        
        hit_chr <-
          
          stringr::str_match(
            
            text_chr,
            
            stringr::regex(
              pattern_chr,
              ignore_case = TRUE
            )
            
          )[, 2]
        
        if (
          !is.na(hit_chr)
        ) {
          
          results_ls <-
            
            c(
              
              results_ls,
              
              list(
                
                tibble::tibble(
                  
                  Category_Type =
                    category_type_chr,
                  
                  Category_Label =
                    label_chr,
                  
                  Categorical_Result_Text =
                    hit_chr
                  
                )
                
              )
              
            )
          
        }
        
      }
      
    }
    
    if (
      length(
        results_ls
      ) == 0
    ) {
      
      return(
        
        tibble::tibble(
          
          Category_Type =
            NA_character_,
          
          Category_Label =
            NA_character_,
          
          Categorical_Result_Text =
            text_chr
          
        )
        
      )
      
    }
    
    dplyr::bind_rows(
      results_ls
    )
    
  }
  
  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map(
          
          !!source_col,
          
          ~ extract_categories(
            .x,
            category_patterns_ls
          )
          
        )
      
    )
  
}
transform_to_extract_ce_perspective <- function(
    .data,
    source_col,
    variants_ls,
    perspective_col = "Perspective",
    original_text_col = NULL,
    matched_pattern_col = NULL) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  perspective_col <- rlang::sym(
    perspective_col
  )
  
  perspective_col_chr <-
    
    rlang::as_string(
      perspective_col
    )
  
  if (!is.null(
    original_text_col
  )) {
    
    original_text_col <- rlang::sym(
      original_text_col
    )
    
  }
  
  if (!is.null(
    matched_pattern_col
  )) {
    
    matched_pattern_col <- rlang::sym(
      matched_pattern_col
    )
    
  }
  
  existing_perspective_chr <-
    
    if (
      perspective_col_chr %in%
      names(.data)
    ) {
      
      as.character(
        .data[[perspective_col_chr]]
      )
      
    } else {
      
      rep(
        NA_character_,
        nrow(.data)
      )
      
    }
  
  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .working_chr =
        
        as.character(
          !!source_col
        ),
      
      .perspective_chr =
        
        existing_perspective_chr,
      
      .matched_pattern_chr =
        
        NA_character_
      
    )
  
  for (
    perspective_chr in
    names(
      variants_ls
    )
  ) {
    
    for (
      pattern_chr in
      variants_ls[[perspective_chr]]
    ) {
      
      matched_lgl <-
        
        is.na(
          outp_tb$.perspective_chr
        ) &
        
        stringr::str_detect(
          
          string =
            
            stringr::str_to_lower(
              outp_tb$.working_chr
            ),
          
          pattern =
            
            stringr::fixed(
              
              stringr::str_to_lower(
                pattern_chr
              )
              
            )
          
        )
      
      outp_tb <-
        
        outp_tb %>%
        
        dplyr::mutate(
          
          .perspective_chr =
            
            dplyr::if_else(
              
              matched_lgl,
              
              perspective_chr,
              
              .perspective_chr
              
            ),
          
          .matched_pattern_chr =
            
            dplyr::if_else(
              
              matched_lgl,
              
              pattern_chr,
              
              .matched_pattern_chr
              
            )
          
        )
      
    }
    
  }
  
  if (!is.null(
    original_text_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          
          .working_chr
        
      )
    
  }
  
  outp_tb <- outp_tb %>%
    
    dplyr::mutate(
      
      !!source_col :=
        
        purrr::map2_chr(
          
          .working_chr,
          
          .matched_pattern_chr,
          
          function(
    text_chr,
    pattern_chr
          ) {
            
            if (
              !is.na(
                pattern_chr
              )
            ) {
              
              text_chr <-
                
                stringr::str_remove(
                  
                  string =
                    
                    stringr::str_trim(
                      text_chr
                    ),
                  
                  pattern =
                    
                    stringr::fixed(
                      
                      pattern_chr,
                      
                      ignore_case = TRUE
                      
                    )
                  
                )
              
            }
            
            stringr::str_squish(
              text_chr
            )
            
          }
    
        ),
    
    !!perspective_col :=
      
      .perspective_chr
    
    )
  
  if (!is.null(
    matched_pattern_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!matched_pattern_col :=
          
          .matched_pattern_chr
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      
      -.working_chr,
      -.perspective_chr,
      -.matched_pattern_chr
      
    )
  
}
transform_to_extract_ci_text <- function(
    .data,
    source_col,
    lower_col = "CI_Lower_Text",
    upper_col = "CI_Upper_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  lower_col <- rlang::sym(
    lower_col
  )
  
  upper_col <- rlang::sym(
    upper_col
  )
  

  ci_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!source_col
      ),
      
      get_confidence_interval
      
    )
  
  .data %>%
    
    dplyr::mutate(
      
      !!lower_col :=
        
        purrr::map_chr(
          ci_ls,
          "lower"
        ),
      
      !!upper_col :=
        
        purrr::map_chr(
          ci_ls,
          "upper"
        )
      
    )
  
}

transform_to_extract_ci_values <- function(
    .data,
    lower_text_col = "CI_Lower_Text",
    upper_text_col = "CI_Upper_Text") {
  
  lower_text_col <- rlang::ensym(
    lower_text_col
  )
  
  upper_text_col <- rlang::ensym(
    upper_text_col
  )
  
  lower_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!lower_text_col
      ),
      
      get_numeric_result
      
    )
  
  upper_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!upper_text_col
      ),
      
      get_numeric_result
      
    )
  
  .data %>%
    
    dplyr::mutate(
      
      CI_Lower_Status =
        
        purrr::map_chr(
          lower_ls,
          "status"
        ),
      
      CI_Lower_Value =
        
        purrr::map_dbl(
          lower_ls,
          "value"
        ),
      
      CI_Lower_Value_Scale =
        
        purrr::map_chr(
          lower_ls,
          "scale"
        ),
      
      CI_Upper_Status =
        
        purrr::map_chr(
          upper_ls,
          "status"
        ),
      
      CI_Upper_Value =
        
        purrr::map_dbl(
          upper_ls,
          "value"
        ),
      
      CI_Upper_Value_Scale =
        
        purrr::map_chr(
          upper_ls,
          "scale"
        )
      
    )
  
}
transform_to_extract_costs <- function(
    .data,
    source_col,
    cost_type_patterns_ls,
    cost_terminator_patterns_chr,
    cost_direction_patterns_ls,
    scale_multipliers_dbl
) {
  source_col <- rlang::ensym(source_col)
  
  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Cost_Blocks = list(
        get_cost_blocks(
          text_chr = as.character(!!source_col),
          cost_type_patterns_ls = cost_type_patterns_ls,
          cost_terminator_patterns_chr = cost_terminator_patterns_chr
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(Cost_Blocks) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Cost_Details = list(
        get_cost_details(
          cost_text_chr = Cost_Text,
          cost_direction_patterns_ls = cost_direction_patterns_ls,
          scale_multipliers_dbl = scale_multipliers_dbl
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(Cost_Details) %>%
    dplyr::mutate(
      Is_Cost_Ratio = validate_is_cost_ratio(Cost_Text)
    ) %>%
    dplyr::filter(!Is_Cost_Ratio) %>%
    dplyr::select(-Is_Cost_Ratio)
}
transform_to_extract_dimension_text <- function(
    
  .data,
  
  source_col,
  
  result_dimension_patterns_ls,
  
  dimension_col = "Result_Dimension",
  
  detected_dimensions_col =
    "Detected_Result_Dimensions",
  
  dimension_separator_patterns_chr = c(
    
    "\\s+and\\s+",
    
    "\\s*&\\s*",
    
    "\\s*;\\s*"
    
  ),
  
  output_col = "Dimension_Specific_Text",
  
  result_status_patterns_ls = NULL
  
) {
  
  source_col <-
    rlang::ensym(
      source_col
    )
  
  dimension_col <-
    rlang::ensym(
      dimension_col
    )
  
  detected_dimensions_col <-
    rlang::ensym(
      detected_dimensions_col
    )
  
  output_col <-
    rlang::ensym(
      output_col
    )
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        get_dimension_text(
          
          statistic_text_chr =
            as.character(
              !!source_col
            ),
          
          dimension_chr =
            as.character(
              !!dimension_col
            ),
          
          detected_dimensions_chr =
            as.character(
              !!detected_dimensions_col
            ),
          
          dimension_separator_patterns_chr =
            dimension_separator_patterns_chr,
          
          result_dimension_patterns_ls =
            result_dimension_patterns_ls,
          
          result_status_patterns_ls =
            result_status_patterns_ls
          
        )
      
    ) %>%
    
    dplyr::ungroup()
  
}
transform_to_extract_point_estimate_text <- function(
    .data,
    source_col,
    output_col = "Point_Estimate_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  
  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        vapply(
          
          as.character(
            !!source_col
          ),
          
          get_point_estimate,
          
          character(1)
          
        )
      
    )
  
}
transform_to_extract_result_dimensions <- function(
    .data,
    source_cols,
    result_dimension_patterns_ls,
    output_col = "Detected_Result_Dimensions") {
  
  output_col <- rlang::sym(
    output_col
  )
  
  source_cols_chr <-
    
    vapply(
      
      source_cols,
      
      rlang::as_name,
      
      character(1)
      
    )
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .all_text_chr =
        
        paste(
          
          dplyr::c_across(
            dplyr::all_of(
              source_cols_chr
            )
          ),
          
          collapse = " "
          
        ),
      
      !!output_col :=
        
        get_detected_dimensions(
          
          text_chr =
            .all_text_chr,
          
          result_dimension_patterns_ls =
            result_dimension_patterns_ls
          
        )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::select(
      -.all_text_chr
    )
  
}
transform_to_extract_result_status <- function(
    .data,
    source_col,
    output_col = "Result_Status",
    result_status_patterns_ls = list(
      Dominated = c(
        "dominated"
      ),
      Dominant = c(
        "dominant"
      ),
      Similar = c(
        "no significant difference",
        "no significant differences",
        "non-inferior",
        "noninferior",
        "equivalent",
        "equivalence"
      )
    ),
    numeric_patterns_chr = c(
      "\\$\\s*[0-9]",
      "[-−]?[0-9]+(?:\\.[0-9]+)?"
    )
) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  

  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map_chr(
          
          !!source_col,
          
          ~ get_result_status(
            
            text_chr = .x,
            
            result_status_patterns_ls =
              result_status_patterns_ls,
            
            numeric_patterns_chr =
              numeric_patterns_chr
            
          )
          
        )
      
    )
  
}
transform_to_extract_result_value <- function(
    .data,
    source_col,
    status_col = "Result_Status",
    output_col = "Result_Value",
    scale_col = "Result_Value_Scale"
) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  status_col <- rlang::ensym(
    status_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  
  scale_col <- rlang::sym(
    scale_col
  )
  
  values_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!source_col
      ),
      
      get_numeric_result
      
    )
  
  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map_dbl(
          values_ls,
          "value"
        ),
      
      !!scale_col :=
        
        purrr::map_chr(
          values_ls,
          "scale"
        )
      
    )
  
}

transform_to_extract_temporal_results <- function(
    .data,
    source_col,
    horizon_patterns_ls,
    output_col = "Temporal_Results") {
  
  source_col <- rlang::ensym(
    source_col
  )
  

  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map(
          
          !!source_col,
          
          ~ get_temporal_results(
            .x,
            horizon_patterns_ls = horizon_patterns_ls
          )
          
        )
      
    )
  
}

transform_to_extract_trailing_text <- function(
    .data,
    source_col,
    trailing_text_col = "CE_Trailing_Text",
    section_patterns_chr =
      c(
        "Incremental NMB:",
        "ICER - ",
        "ICER:",
        "ROI:",
        "INMB"
      )) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  trailing_text_col <- rlang::sym(
    trailing_text_col
  )
  
  outp_tb <- .data
  
  outp_tb[[rlang::as_string(
    trailing_text_col
  )]] <- NA_character_
  
  for (
    
    i in seq_len(
      nrow(outp_tb)
    )
    
  ) {
    
    txt_chr <-
      
      outp_tb[[rlang::as_string(
        source_col
      )]][i]
    
    if (
      is.na(txt_chr)
    ) {
      
      next
    }
    
    locs_int <- integer()
    
    for (
      pattern_chr in
      section_patterns_chr
    ) {
      
      loc_int <-
        
        stringr::str_locate(
          txt_chr,
          stringr::fixed(
            pattern_chr
          )
        )[1]
      
      if (
        !is.na(loc_int)
      ) {
        
        locs_int <-
          c(
            locs_int,
            loc_int
          )
        
      }
      
    }
    
    if (
      length(
        locs_int
      ) == 0
    ) {
      
      next
    }
    
    split_int <-
      min(
        locs_int
      )
    
    if (
      split_int < 25
    ) {
      
      next
    }
    
    outp_tb[[rlang::as_string(
      trailing_text_col
    )]][i] <-
      
      stringr::str_squish(
        
        substr(
          
          txt_chr,
          
          split_int,
          
          nchar(
            txt_chr
          )
          
        )
        
      )
    
    outp_tb[[rlang::as_string(
      source_col
    )]][i] <-
      
      stringr::str_squish(
        
        substr(
          
          txt_chr,
          
          1,
          
          split_int - 1
          
        )
        
      )
    
  }
  
  outp_tb
  
}
transform_to_fill_statistic_type <- function(
    .data,
    statistic_col = "Statistic_Type",
    source_col = CE_Pre_Item_Text) {
  
  statistic_col <- rlang::sym(
    statistic_col
  )
  
  source_col <- rlang::ensym(
    source_col
  )
  
  .data %>%
    
    dplyr::mutate(
      
      !!statistic_col :=
        
        dplyr::case_when(
          
          !is.na(
            !!statistic_col
          ) ~
            
            as.character(
              !!statistic_col
            ),
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "ICER",
              ignore_case = TRUE
            )
            
          ) ~
            
            "ICER",
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "\\bROI\\b",
              ignore_case = TRUE
            )
            
          ) ~
            
            "ROI",
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "\\bINMB\\b",
              ignore_case = TRUE
            )
            
          ) ~
            
            "INMB",
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "\\bNMB\\b",
              ignore_case = TRUE
            )
            
          ) ~
            
            "NMB",
          
          TRUE ~
            
            NA_character_
          
        )
      
    )
  
}
transform_to_flag_complex_results <- function(
    .data,
    result_dimensions_col = "Detected_Result_Dimensions",
    dimension_text_col = "Dimension_Text",
    multi_dimension_patterns_chr = c(
      "QALY; DALY",
      "QALY; PSP",
      "QALY; RELAPSE",
      "DALY; MDE_DAY"
    ),
    horizon_patterns_ls = list(
      `3-month` = c(
        "3-month",
        "3 month"
      ),
      `6-month` = c(
        "6mth",
        "6-month",
        "6 month"
      ),
      `1-year` = c(
        "1 year",
        "1-year",
        "1yr",
        "1 yr"
      ),
      `31-year` = c(
        "31 year",
        "31-year"
      )
    ),
    subgroup_patterns_ls = list(
      Distress = c(
        "high distress",
        "low distress"
      )
    )
) {
  
  result_dimensions_col <-
    rlang::ensym(
      result_dimensions_col
    )
  
  dimension_text_col <-
    rlang::ensym(
      dimension_text_col
    )
  
  horizon_patterns_chr <-
    
    unique(
      
      unlist(
        horizon_patterns_ls,
        use.names = FALSE
      )
      
    )
  
  subgroup_patterns_chr <-
    
    unique(
      
      unlist(
        subgroup_patterns_ls,
        use.names = FALSE
      )
      
    )
  
  horizon_regex_chr <-
    
    paste(
      horizon_patterns_chr,
      collapse = "|"
    )
  
  subgroup_regex_chr <-
    
    paste(
      subgroup_patterns_chr,
      collapse = "|"
    )
  
  .data %>%
    
    dplyr::mutate(
      
      Multi_Dimension_Result =
        
        as.character(
          !!result_dimensions_col
        ) %in%
        
        multi_dimension_patterns_chr,
      
      Has_Multiple_Horizons =
        
        dplyr::coalesce(
          
          stringr::str_count(
            
            stringr::str_to_lower(
              
              as.character(
                !!dimension_text_col
              )
              
            ),
            
            stringr::regex(
              horizon_regex_chr,
              ignore_case = TRUE
            )
            
          ) > 1,
          
          FALSE
          
        ),
      
      Needs_Horizon_Expansion =
        
        Has_Multiple_Horizons,
      
      Needs_Subgroup_Expansion =
        
        dplyr::coalesce(
          
          stringr::str_count(
            
            stringr::str_to_lower(
              
              as.character(
                !!dimension_text_col
              )
              
            ),
            
            stringr::regex(
              subgroup_regex_chr,
              ignore_case = TRUE
            )
            
          ) > 1,
          
          FALSE
          
        )
      
    )
  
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
transform_to_harmonize_pf_taxonomy <- function(tb) {
  pf_clean_chr <- vapply(tb[["Class_PF_Category"]], function(val_1L) {
    raw <- stringr::str_squish(dplyr::coalesce(as.character(val_1L), ""))
    if (!nzchar(raw) || raw %in% c("NA", "TBD", "Unspecified", "<NA>")) return(NA_character_)
    
    # Insert missing pipe delimiter where lowercase/closing-paren meets Uppercase
    raw_split <- stringr::str_replace_all(raw, "([a-z\\)])([A-Z])", "\\1 | \\2")
    tokens_chr <- unlist(stringr::str_split(raw_split, "\\s*\\|\\s*"))
    norm_chr <- vapply(tokens_chr, transform_to_normalized_pf_token, character(1L))
    norm_chr <- sort(unique(stats::na.omit(norm_chr)))
    
    if (length(norm_chr) == 0L) NA_character_ else paste(norm_chr, collapse = " | ")
  }, character(1L))
  
  tb %>%
    dplyr::mutate(
      Class_PF_Category = pf_clean_chr,
      Class_SPT_Code    = stringr::str_squish(as.character(.data[["Class_SPT_Code"]])),
      Class_SPT_Code    = dplyr::if_else(
        is.na(.data[["Class_SPT_Code"]]) | .data[["Class_SPT_Code"]] %in% c("", "NA"),
        NA_character_,
        .data[["Class_SPT_Code"]]
      ),
      Class_SPT_Code    = stringr::str_replace_all(
        .data[["Class_SPT_Code"]],
        c("^MIXED:" = "Mixed:", "\\bTF CBT\\b" = "TF-CBT")
      )
    )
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
    
    # Split space-joined duplicate pairs like "CBT+ CBT" or "CBT CBT+" when base codes match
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
    
    # Collapse same-base tokens (e.g., "CBT+" and "CBT" -> "CBT+")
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
transform_to_normalize_metric_boundary <- function(
    status_chr,
    metric_role_chr = c("cost", "outcome")
) {
  metric_role_chr <- match.arg(metric_role_chr)
  low_chr <- stringr::str_to_lower(dplyr::coalesce(status_chr, ""))
  
  if (metric_role_chr == "cost") {
    return(dplyr::case_when(
      low_chr %in% c("cost saving", "cost-saving") ~ "Cost saving",
      low_chr %in% c("cost increasing", "cost-increasing") ~ "Cost increasing",
      status_chr == "Numeric" ~ "Numeric",
      TRUE ~ NA_character_
    ))
  }
  
  dplyr::case_when(
    low_chr %in% c("superior") ~ "Superior",
    low_chr %in% c("inferior") ~ "Inferior",
    status_chr == "Numeric" ~ "Numeric",
    TRUE ~ NA_character_
  )
}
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




transform_to_normalize_time_horizons <- function(
    .data,
    source_col = "Time_Horizon",
    horizon_patterns_ls) {
  
  source_col <- rlang::ensym(
    source_col
  )
  

  .data %>%
    
    dplyr::mutate(
      
      !!source_col :=
        
        purrr::map_chr(
          
          !!source_col,
          
          ~ get_normalized_horizon(
            .x,
            horizon_patterns_ls
          )
          
        )
      
    )
  
}
transform_to_normalized_pf_token <- function(tok_1L_chr) {
  x <- stringr::str_squish(dplyr::coalesce(as.character(tok_1L_chr), ""))
  if (!nzchar(x) || x %in% c("NA", "TBD", "Unspecified", "<NA>")) return(NA_character_)
  
  key <- stringr::str_to_lower(x)
  key <- stringr::str_replace_all(key, "\\s*&\\s*", " and ")
  key <- stringr::str_squish(key)
  
  dplyr::case_when(
    key %in% c("structured psychological therapies (spt)", "structured psychological therapies") ~
      "Structured Psychological Therapies (SPT)",
    key %in% c("primary care", "primary care team", "primary care teams") ~
      "Primary Care",
    key %in% c("clinical community treatment team", "clinical community treatment teams") ~
      "Clinical Community Treatment Teams",
    key %in% c("other structured / lifestyle interventions", "other structured/lifestyle interventions") ~
      "Other Structured / Lifestyle Interventions",
    key %in% c("screen and guide", "screen and guide treatment") ~
      "Screen & Guide",
    key %in% c("support and rehabilitation services") ~
      "Support and Rehabilitation Services",
    key %in% c("support and rehabilitation services (individual)") ~
      "Support and Rehabilitation Services (Individual)",
    key %in% c("family and carer support") ~
      "Family and Carer Support",
    key %in% c("acute inpatient services (hospital)") ~
      "Acute Inpatient Services (Hospital)",
    key %in% c("peer work") ~
      "Peer Work",
    key %in% c("consultation liaison") ~
      "Consultation Liaison",
    key %in% c("care coordination and liaison services") ~
      "Care Coordination and Liaison Services",
    key %in% c("acute care teams", "acute care team") ~
      "Acute Care Teams",
    key %in% c("day programs", "day program") ~
      "Day Programs",
    key %in% c("sub-acute services (residential)") ~
      "Sub-Acute Services (Residential)",
    key %in% c("sub-acute services (hospital)") ~
      "Sub-Acute Services (Hospital)",
    stringr::str_detect(key, "^sub-acute services \\(step") ~
      "Sub-Acute Services (Step Up / Step Down)",
    stringr::str_detect(key, "^non-acute extended treatment") ~
      "Non-Acute Extended Treatment and Rehabilitation Services",
    stringr::str_detect(key, "^mass promotion of help-seeking") ~
      "Mass Promotion of Help-Seeking Attitudes and Behaviours",
    key %in% c("other multi") ~
      "Other Multi",
    TRUE ~ x
  )
}
transform_to_parse_codebook <- function(xlsx_1L, sheet_1L) {
  raw_tb <- readxl::read_excel(
    path      = xlsx_1L,
    sheet     = sheet_1L,
    skip      = 0L,
    col_names = FALSE
  )
  
  col1_chr <- dplyr::na_if(stringr::str_squish(as.character(raw_tb[[1L]])), "")
  col2_chr <- if (ncol(raw_tb) >= 2L) dplyr::na_if(stringr::str_squish(as.character(raw_tb[[2L]])), "") else rep(NA_character_, nrow(raw_tb))
  
  tibble::tibble(col1 = col1_chr, col2 = col2_chr) %>%
    dplyr::filter(!(is.na(.data[["col1"]]) & is.na(.data[["col2"]]))) %>%
    dplyr::filter(!(
      stringr::str_to_lower(dplyr::coalesce(.data[["col1"]], "")) == "code" &
        stringr::str_to_lower(dplyr::coalesce(.data[["col2"]], "")) %in% c("meaning", "description", "definition", "label")
    )) %>%
    dplyr::mutate(
      is_banner   = !is.na(.data[["col1"]]) & is.na(.data[["col2"]]),
      Raw_Section = dplyr::if_else(.data[["is_banner"]], .data[["col1"]], NA_character_)
    ) %>%
    tidyr::fill("Raw_Section", .direction = "down") %>%
    dplyr::filter(!.data[["is_banner"]], !is.na(.data[["col1"]]), !is.na(.data[["col2"]])) %>%
    dplyr::transmute(
      Raw_Section = dplyr::coalesce(.data[["Raw_Section"]], "General / Coding Rules"),
      Domain = dplyr::case_when(
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "subcat|spt|therap|intervention") ~ "Intervention Type",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "pop.*age|age")                   ~ "Population",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "pop")                            ~ "Population (Other)",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "disorder|diag|condition")        ~ "Disorder",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "sever")                          ~ "Severity",
        TRUE                                                                                                 ~ "General / Coding Rules"
      ),
      Code      = .data[["col1"]],
      Code_Norm = stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(.data[["col1"]]), "[-_]+", " ")),
      Label     = .data[["col2"]]
    ) %>%
    dplyr::distinct(.data[["Domain"]], .data[["Code_Norm"]], .keep_all = TRUE)
}
transform_to_resolved_perspectives <- function(
    .data,
    result_perspective_col = "Result_Perspective",
    study_perspective_col = "Study_Perspective",
    perspective_normalization_ls
) {
  res_sym   <- rlang::sym(result_perspective_col)
  study_sym <- rlang::sym(study_perspective_col)
  
  .data %>%
    dplyr::mutate(
      .study_persp_ls = purrr::map(
        as.character(!!study_sym),
        ~ get_study_perspective_blocks(
          perspective_chr = .x,
          perspective_normalization_ls = perspective_normalization_ls
        )$Expanded_Perspective
      ),
      .n_study_persp_int = purrr::map_int(.study_persp_ls, length),
      Final_Perspective = dplyr::case_when(
        !is.na(!!res_sym) & !!res_sym != "" ~ as.character(!!res_sym),
        .n_study_persp_int == 1L            ~ purrr::map_chr(.study_persp_ls, 1),
        .n_study_persp_int > 1L             ~ "Unspecified_Multi_Perspective",
        TRUE                                ~ NA_character_
      )
    ) %>%
    dplyr::select(-.study_persp_ls, -.n_study_persp_int)
}
transform_to_scaled_final_results <- function(
    .data,
    scale_multipliers_dbl
) {
  .data %>%
    dplyr::mutate(
      Final_Result_Status = dplyr::coalesce(
        Expanded_Result_Status,
        Categorical_Result_Status,
        Result_Status
      ),
      Final_Result_Value_Raw = dplyr::coalesce(
        Expanded_Result_Value,
        Categorical_Result_Value,
        Result_Value
      ),
      Final_Result_Value_Scale = dplyr::coalesce(
        Expanded_Result_Value_Scale,
        Categorical_Result_Value_Scale,
        Result_Value_Scale
      ),
      Final_Result_Value = make_scaled_numeric_values(
        values_dbl = Final_Result_Value_Raw,
        scales_chr = Final_Result_Value_Scale,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      .pt_mult_tmp = dplyr::coalesce(unname(scale_multipliers_dbl[Final_Result_Value_Scale]), 1),
      .ci_lo_scale_eff = dplyr::if_else(
        (is.na(CI_Lower_Value_Scale) | !nzchar(CI_Lower_Value_Scale)) &
          !is.na(Final_Result_Value_Scale) & nzchar(Final_Result_Value_Scale) &
          .pt_mult_tmp > 1 & !is.na(CI_Lower_Value) & abs(CI_Lower_Value) < .pt_mult_tmp,
        Final_Result_Value_Scale,
        CI_Lower_Value_Scale
      ),
      .ci_hi_scale_eff = dplyr::if_else(
        (is.na(CI_Upper_Value_Scale) | !nzchar(CI_Upper_Value_Scale)) &
          !is.na(Final_Result_Value_Scale) & nzchar(Final_Result_Value_Scale) &
          .pt_mult_tmp > 1 & !is.na(CI_Upper_Value) & abs(CI_Upper_Value) < .pt_mult_tmp,
        Final_Result_Value_Scale,
        CI_Upper_Value_Scale
      ),
      CI_Lower_Value_Adjusted = make_scaled_numeric_values(
        values_dbl = CI_Lower_Value,
        scales_chr = .ci_lo_scale_eff,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      CI_Upper_Value_Adjusted = make_scaled_numeric_values(
        values_dbl = CI_Upper_Value,
        scales_chr = .ci_hi_scale_eff,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      Final_Result_Text = dplyr::coalesce(
        Expanded_Dimension_Text,
        Categorical_Result_Text,
        Point_Estimate_Text
      )
    ) %>%
    dplyr::select(-".pt_mult_tmp", -".ci_lo_scale_eff", -".ci_hi_scale_eff")
}
transform_to_sentence_cap <- function(x) {
  ifelse(
    nzchar(x),
    paste0(stringr::str_to_upper(stringr::str_sub(x, 1L, 1L)), stringr::str_sub(x, 2L)),
    x
  )
}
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
transform_to_strip_category_prefix <- function(desc_chr, extra_prefixes_chr = character()) {
  if (length(desc_chr) == 0L) return(desc_chr)
  
  known_prefixes_chr <- c(
    "service model", "service models", "care pathway", "care pathways",
    "psychotherapy", "psychological therapy", "psychological therapies",
    "psychological intervention", "psychological interventions",
    "psychological group intervention", "psychosocial intervention",
    "psychosocial support", "stepped care", "collaborative care",
    "primary care setting", "primary care", "secondary care setting",
    "inpatient setting", "outpatient setting", "community setting",
    "school setting", "workplace setting", "digital / e-health",
    "digital health", "e-health", "ehealth", "telehealth", "telemedicine",
    "lifestyle therapy", "lifestyle intervention", "exercise",
    "physical activity", "psychoeducation", "peer support", "peer work",
    "case management", "care coordination", "screening", "case-finding",
    "prevention", "early intervention", "rehabilitation",
    "vocational support", "supported employment", "family therapy",
    "parenting intervention", "policy/guideline reform",
    "policy / guideline reform", "guideline reform", "workforce training",
    "pharmacotherapy", "neuromodulation", "iapt services", "camhs",
    "multicomponent", "other"
  )
  
  extra_clean_chr <- extra_prefixes_chr %>%
    as.character() %>%
    stringr::str_squish() %>%
    stringr::str_to_lower()
  extra_clean_chr <- extra_clean_chr[!is.na(extra_clean_chr) & nzchar(extra_clean_chr) & !extra_clean_chr %in% c("na", "unspecified", "mixed")]
  
  all_known_chr <- unique(c(known_prefixes_chr, extra_clean_chr))
  
  vapply(desc_chr, function(txt) {
    if (is.na(txt) || !nzchar(txt)) return(txt)
    m <- stringr::str_match(txt, "^(\\(?\\d{1,2}\\)?[\\.)]\\s*)?([^:]{2,90}?)\\s*:\\s*(.+)$")
    if (is.na(m[1L, 1L])) return(txt)
    
    arm_prefix_1L <- dplyr::coalesce(m[1L, 2L], "")
    cand_label_1L <- stringr::str_squish(m[1L, 3L])
    cand_low_1L   <- stringr::str_to_lower(cand_label_1L)
    rest_1L       <- stringr::str_squish(m[1L, 4L])
    
    is_cat_prefix <- cand_low_1L %in% all_known_chr ||
      stringr::str_detect(cand_low_1L, "^training for health professionals\\b") ||
      stringr::str_detect(cand_low_1L, "^(primary|secondary|tertiary|inpatient|outpatient|community|school|workplace)\\s+care\\b") ||
      stringr::str_detect(cand_low_1L, "\\b(setting|service model|guideline reform)\\b$")
    
    if (is_cat_prefix && nzchar(rest_1L)) {
      paste0(arm_prefix_1L, transform_to_sentence_cap(rest_1L))
    } else {
      txt
    }
  }, character(1L), USE.NAMES = FALSE)
}
transform_to_strip_leading_arm_num <- function(desc_chr) {
  vapply(desc_chr, function(txt) {
    if (is.na(txt) || !nzchar(txt)) return(txt)
    cleaned <- txt %>%
      stringr::str_squish() %>%
      stringr::str_remove("^\\(?\\d{1,2}\\)\\s*") %>%
      stringr::str_remove("^\\d{1,2}\\.\\s+") %>%
      stringr::str_squish()
    transform_to_sentence_cap(cleaned)
  }, character(1L), USE.NAMES = FALSE)
}

transform_to_strip_trailing_plus <- function(x) {
  dplyr::if_else(
    stringr::str_ends(x, stringr::fixed("+")),
    stringr::str_sub(x, 1L, -2L),
    x
  )
}
transform_strip_word_numpr <- function(pkg_dir_1L) {
  if (!requireNamespace("xml2", quietly = TRUE)) return(invisible(FALSE))
  
  styles_xml_1L <- file.path(pkg_dir_1L, "word", "styles.xml")
  if (file.exists(styles_xml_1L)) {
    xml_doc <- xml2::read_xml(styles_xml_1L)
    ns <- xml2::xml_ns(xml_doc)
    num_nodes <- xml2::xml_find_all(xml_doc, ".//w:style//w:numPr", ns = ns)
    if (length(num_nodes) > 0L) {
      xml2::xml_remove(num_nodes)
      xml2::write_xml(xml_doc, styles_xml_1L)
    }
  }
  
  doc_xml_1L <- file.path(pkg_dir_1L, "word", "document.xml")
  if (file.exists(doc_xml_1L)) {
    doc_xml <- xml2::read_xml(doc_xml_1L)
    ns <- xml2::xml_ns(doc_xml)
    heading_num_nodes <- xml2::xml_find_all(
      doc_xml,
      ".//w:pPr[w:pStyle[contains(@w:val, 'Heading') or contains(@w:val, 'Titre') or contains(@w:val, 'TOC')]]/w:numPr",
      ns = ns
    )
    if (length(heading_num_nodes) > 0L) {
      xml2::xml_remove(heading_num_nodes)
      xml2::write_xml(doc_xml, doc_xml_1L)
    }
  }
  
  invisible(TRUE)
}
transform_word_toc <- function(docx_1L, date_str_1L, font_1L = "Arial") {
  doc <- officer::read_docx(docx_1L)
  transform_strip_word_numpr(doc[["package_dir"]])
  doc <- tryCatch(
    officer::cursor_reach(doc, keyword = "Value in Mind Expert Advisory Group and Project Team"),
    error = function(e) {
      tryCatch(
        officer::cursor_reach(doc, keyword = date_str_1L),
        error = function(e2) officer::cursor_begin(doc)
      )
    }
  )
  doc <- officer::body_add_break(doc)
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext(
        "Table of Contents",
        prop = officer::fp_text(bold = TRUE, font.size = 16, font.family = font_1L, color = "#1E293B")
      )
    )
  )
  doc <- officer::body_add_toc(doc, level = 1L)
  doc <- officer::body_add_break(doc)
  print(doc, target = docx_1L)
}
transform_with_he_qa_overrides <- function(master_ci_tb, overrides_tb) {
  if (is.null(overrides_tb) || nrow(overrides_tb) == 0L) return(master_ci_tb)
  
  out_tb <- master_ci_tb
  has_comp_col <- "Final_Comparator" %in% names(overrides_tb)
  
  provenance_map <- c(
    Incremental_Cost          = "Cost_Point_Source",
    Cost_CI_Lower             = "Cost_CI_Source",
    Cost_CI_Upper             = "Cost_CI_Source",
    Cost_CI_Lower_Status      = "Cost_CI_Source",
    Cost_CI_Upper_Status      = "Cost_CI_Source",
    Incremental_Outcome       = "Outcome_Point_Source",
    Outcome_CI_Lower          = "Outcome_CI_Source",
    Outcome_CI_Upper          = "Outcome_CI_Source",
    Outcome_CI_Lower_Status   = "Outcome_CI_Source",
    Outcome_CI_Upper_Status   = "Outcome_CI_Source",
    Cost_Effectiveness_Value  = "CE_Point_Source",
    Cost_Effectiveness_Status = "CE_Point_Source",
    CE_CI_Lower               = "CE_CI_Source",
    CE_CI_Upper               = "CE_CI_Source",
    CE_CI_Lower_Status        = "CE_CI_Source",
    CE_CI_Upper_Status        = "CE_CI_Source"
  )
  
  numeric_ci_status_map <- c(
    Cost_CI_Lower    = "Cost_CI_Lower_Status",
    Cost_CI_Upper    = "Cost_CI_Upper_Status",
    Outcome_CI_Lower = "Outcome_CI_Lower_Status",
    Outcome_CI_Upper = "Outcome_CI_Upper_Status",
    CE_CI_Lower      = "CE_CI_Lower_Status",
    CE_CI_Upper      = "CE_CI_Upper_Status"
  )
  
  for (i in seq_len(nrow(overrides_tb))) {
    ov <- overrides_tb[i, ]
    
    int_match_lgl <- if (!"Final_Intervention" %in% names(ov) || is.na(ov$Final_Intervention)) {
      rep(TRUE, nrow(out_tb))
    } else if (stringr::str_starts(ov$Final_Intervention, "contains:")) {
      pat <- stringr::str_remove(ov$Final_Intervention, "^contains:")
      stringr::str_detect(dplyr::coalesce(out_tb$Final_Intervention, ""), stringr::fixed(pat))
    } else {
      dplyr::coalesce(out_tb$Final_Intervention, "") == ov$Final_Intervention
    }
    
    comp_match_lgl <- if (!has_comp_col || is.na(ov$Final_Comparator)) {
      rep(TRUE, nrow(out_tb))
    } else if (stringr::str_starts(ov$Final_Comparator, "contains:")) {
      pat <- stringr::str_remove(ov$Final_Comparator, "^contains:")
      stringr::str_detect(dplyr::coalesce(out_tb$Final_Comparator, ""), stringr::fixed(pat))
    } else {
      dplyr::coalesce(out_tb$Final_Comparator, "") == ov$Final_Comparator
    }
    
    idx <- which(
      as.character(out_tb$Paper_id) == as.character(ov$Paper_id) &
        (!"Perspective"     %in% names(ov) || is.na(ov$Perspective)     | dplyr::coalesce(out_tb$Perspective, "")     == ov$Perspective) &
        (!"Time_Horizon"    %in% names(ov) || is.na(ov$Time_Horizon)    | dplyr::coalesce(out_tb$Time_Horizon, "")    == ov$Time_Horizon) &
        (!"Outcome_Measure" %in% names(ov) || is.na(ov$Outcome_Measure) | dplyr::coalesce(out_tb$Outcome_Measure, "") == ov$Outcome_Measure) &
        int_match_lgl &
        comp_match_lgl
    )
    
    if (length(idx) == 0L) next
    fld <- as.character(ov$Field_Name)
    if (!fld %in% names(out_tb)) next
    
    if (is.numeric(out_tb[[fld]])) {
      val_num <- suppressWarnings(as.numeric(ov$Override_Value))
      out_tb[[fld]][idx] <- val_num
      if (fld %in% names(numeric_ci_status_map)) {
        st_col <- numeric_ci_status_map[[fld]]
        if (st_col %in% names(out_tb)) {
          out_tb[[st_col]][idx] <- ifelse(is.na(val_num), NA_character_, "Numeric")
        }
      }
    } else {
      out_tb[[fld]][idx] <- as.character(ov$Override_Value)
    }
    
    # Auto-stamp provenance as QA_Override so make_he_qa_audit_tb() suppresses false disagreement flags
    if (fld %in% names(provenance_map)) {
      src_col <- provenance_map[[fld]]
      if (src_col %in% names(out_tb)) {
        out_tb[[src_col]][idx] <- "QA_Override"
      }
    }
  }
  
  out_tb
}
update_input_data_ls <- function(
    raw_data_ls,
    schema_report_tb,
    custom_renames_ls = list()
) {
  out_ls <- raw_data_ls
  
  for (sheet_nm in unique(schema_report_tb$Sheet)) {
    if (is.null(out_ls[[sheet_nm]])) next
    df <- tibble::as_tibble(out_ls[[sheet_nm]])
    if (sheet_nm == "summary"  && !".summary_row_id"  %in% names(df)) df$.summary_row_id  <- seq_len(nrow(df))
    if (sheet_nm == "extended" && !".extended_row_id" %in% names(df)) df$.extended_row_id <- seq_len(nrow(df))
    if (!is.null(custom_renames_ls[[sheet_nm]])) {
      ren_map <- custom_renames_ls[[sheet_nm]]
      ren_map <- ren_map[ren_map %in% names(df)]
      if (length(ren_map) > 0L) df <- dplyr::rename(df, !!!ren_map)
    }
    
    sub_rep <- schema_report_tb %>%
      dplyr::filter(.data$Sheet == sheet_nm, .data$Status == "Mapped_Alias")
    for (k in seq_len(nrow(sub_rep))) {
      old_nm <- sub_rep$Matched_Col[k]
      new_nm <- sub_rep$Canonical[k]
      if (old_nm %in% names(df) && !(new_nm %in% names(df))) {
        df[[new_nm]] <- df[[old_nm]]
      }
    }
    
    if ("Paper_id" %in% names(df)) {
      df$Paper_id <- stringr::str_squish(as.character(df$Paper_id))
    }
    if (sheet_nm == "extended" && "Paper_id" %in% names(df) && !"paper_id" %in% names(df)) {
      df$paper_id <- df$Paper_id
    }
    
    out_ls[[sheet_nm]] <- df
  }
  
  out_ls
}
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
      # Paper-level fields consumed by make_paper_metadata_tb()
      Author_Year              = stringr::str_squish(as.character(.data[["Lead author (Year)"]])),
      Year_of_Pricing          = as.character(.data[["Year of pricing & Discounting"]]),
      `Population extract`     = as.character(.data[["Target population"]]),
      Diagnosis                = NA_character_,
      Setting_Category         = as.character(.data[["Delivery Setting"]]),
      `Study design (Cleaned)` = as.character(.data[["Study design"]]),
      Intervention_Category    = NA_character_,
      `Evaluation methods`     = as.character(.data[["Evaluation method"]]),
      # Row-level passthrough audit & reviewer classification metadata
      Cost_Components          = as.character(.data[["Costs"]]),
      CE_Code_Raw              = stringr::str_trim(as.character(.data[["CE Code"]])),
      CE_Effective_Raw         = stringr::str_trim(as.character(.data[["Cost-effective"]])),
      EAG_PF_Fallback_Chr      = stringr::str_squish(as.character(.data[["EAG Planning Framework category"]]))
    ) %>%
    dplyr::left_join(ext_collapsed_tb, by = "Paper_id")
  
  list(summary = sum_prep_tb, extended = NULL)
}
update_master_with_passthrough_meta <- function(
    master_tb,
    updated_inputs_ls,
    passthrough_meta_cols_ls = "auto",
    sheet_int_cols_ls = list(
      summary  = c("Intervention", "Intervention description", "Final_Intervention"),
      extended = c("Intervention", "Intervention_Type")
    ),
    sheet_row_id_cols_ls = list(
      summary  = ".summary_row_id",
      extended = ".extended_row_id"
    ),
    ambiguous_int_policy_chr = c("leave_na", "collapse_paper"),
    min_token_sim_dbl = 0.50
) {
  ambiguous_int_policy_chr <- match.arg(ambiguous_int_policy_chr)
  if (nrow(master_tb) == 0L || is.null(passthrough_meta_cols_ls) || length(passthrough_meta_cols_ls) == 0L) {
    return(master_tb)
  }
  
  auto_exclude_chr <- c(
    "No.", "Paper_id", "paper_id", ".summary_row_id", ".extended_row_id",
    "Results", "ICER_Text", "ICER/ROI/BCR",
    "Costs", "Outcomes", "Raw_Sum_Costs_Col", "Raw_Sum_Out_Col",
    "Notes", "Cost_Components", "Intervention description",
    "Year of pricing & Discounting", "Year_of_Pricing", "Discounting"
  )
  
  norm_key <- function(x) {
    dplyr::na_if(stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), ""))), "")
  }
  
  tokenize_arm <- function(x) {
    if (is.na(x) || !nzchar(x)) return(character())
    stop_w <- c("group", "arm", "intervention", "comparator", "vs", "versus", "the", "and", "with", "for", "to", "a", "an", "of", "in")
    setdiff(unlist(stringr::str_split(stringr::str_replace_all(x, "[^a-z0-9]+", " "), "\\s+")), c("", stop_w))
  }
  
  token_jaccard <- function(a, b) {
    ta <- tokenize_arm(a)
    tb <- tokenize_arm(b)
    if (length(ta) == 0L || length(tb) == 0L) return(0)
    length(intersect(ta, tb)) / length(union(ta, tb))
  }
  
  coerce_to_template <- function(val, template) {
    if (is.factor(val)) val <- as.character(val)
    if (is.integer(template))   return(suppressWarnings(as.integer(val)))
    if (is.numeric(template))   return(suppressWarnings(as.numeric(val)))
    if (is.logical(template))   return(as.logical(val))
    if (is.character(template)) return(as.character(val))
    val
  }
  
  # Resolve a single column from one input sheet onto every row of master_tb
  resolve_col_for_master <- function(m_tb, df, col_nm, sheet_nm, row_id_col, sheet_int_col) {
    n_m <- nrow(m_tb)
    raw_vals <- df[[col_nm]]
    if (is.factor(raw_vals)) raw_vals <- as.character(raw_vals)
    
    # Preserve scalar type unless collapse_paper forces character concatenation
    empty_typed <- raw_vals[rep(NA_integer_, n_m)]
    out_vec     <- empty_typed
    ambig_pids  <- character()
    
    # Tier 1: Exact row-ID join if preserved through Stage 1
    if (!is.null(row_id_col) && row_id_col %in% names(m_tb) && row_id_col %in% names(df)) {
      hit_idx <- match(m_tb[[row_id_col]], df[[row_id_col]])
      matched <- !is.na(hit_idx)
      out_vec[matched] <- raw_vals[hit_idx[matched]]
      if (all(matched | is.na(m_tb[[row_id_col]]))) {
        return(list(values = out_vec, ambig_pids = ambig_pids))
      }
    }
    
    # Build per-Paper_id slices from input sheet
    df_pid <- as.character(df$Paper_id)
    keep   <- !is.na(df_pid) & nzchar(df_pid)
    df_sub <- df[keep, , drop = FALSE]
    df_pid <- df_pid[keep]
    df_val <- raw_vals[keep]
    df_int <- if (!is.na(sheet_int_col)) norm_key(df_sub[[sheet_int_col]]) else rep(NA_character_, length(df_pid))
    
    m_pid       <- as.character(m_tb$Paper_id)
    m_int_raw   <- if ("Intervention" %in% names(m_tb))       norm_key(m_tb$Intervention)       else rep(NA_character_, n_m)
    m_int_final <- if ("Final_Intervention" %in% names(m_tb)) norm_key(m_tb$Final_Intervention) else rep(NA_character_, n_m)
    
    idx_by_pid <- split(seq_along(df_pid), df_pid)
    need_fill  <- which(is.na(out_vec))
    
    for (i in need_fill) {
      pid <- m_pid[i]
      s_idx <- idx_by_pid[[pid]]
      if (is.null(s_idx) || length(s_idx) == 0L) next
      
      cand_vals <- df_val[s_idx]
      non_na    <- !is.na(cand_vals) & (!is.character(cand_vals) | nzchar(stringr::str_squish(as.character(cand_vals))))
      if (!any(non_na)) next
      
      u_vals <- unique(cand_vals[non_na])
      
      # Tier 2: Column is invariant within this Paper_id -> unambiguous paper-level value
      if (length(u_vals) == 1L) {
        out_vec[i] <- u_vals[1L]
        next
      }
      
      # Tier 3: Column varies within Paper_id -> match on (Paper_id, Intervention)
      cand_ints <- df_int[s_idx]
      m_keys    <- unique(stats::na.omit(c(m_int_raw[i], m_int_final[i])))
      
      matched_idx <- integer()
      if (!is.na(sheet_int_col) && length(m_keys) > 0L) {
        # 3a. Exact normalized intervention match
        for (mk in m_keys) {
          hits <- which(!is.na(cand_ints) & cand_ints == mk & non_na)
          if (length(hits) > 0L) {
            matched_idx <- hits
            break
          }
        }
        # 3b. Unambiguous substring or token-Jaccard match within this Paper_id
        if (length(matched_idx) == 0L) {
          valid_cands <- which(!is.na(cand_ints) & non_na)
          if (length(valid_cands) > 0L) {
            sims <- vapply(valid_cands, function(ci) {
              max(vapply(m_keys, function(mk) {
                if (stringr::str_detect(cand_ints[ci], stringr::fixed(mk)) ||
                    stringr::str_detect(mk, stringr::fixed(cand_ints[ci]))) {
                  0.90
                } else {
                  token_jaccard(mk, cand_ints[ci])
                }
              }, numeric(1L)))
            }, numeric(1L))
            best_sim <- max(sims)
            if (best_sim >= min_token_sim_dbl) {
              top_cands <- valid_cands[sims == best_sim]
              if (length(unique(cand_vals[top_cands])) == 1L) {
                matched_idx <- top_cands[1L]
              }
            }
          }
        }
      }
      
      if (length(matched_idx) > 0L && length(unique(cand_vals[matched_idx])) == 1L) {
        out_vec[i] <- cand_vals[matched_idx[1L]]
      } else if (ambiguous_int_policy_chr == "collapse_paper") {
        if (!is.character(out_vec)) out_vec <- as.character(out_vec)
        out_vec[i] <- paste(unique(stringr::str_squish(as.character(u_vals))), collapse = "; ")
      } else {
        ambig_pids <- c(ambig_pids, pid)
      }
    }
    
    list(values = out_vec, ambig_pids = unique(ambig_pids))
  }
  
  out_tb <- master_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id))
  
  sheet_order_chr <- intersect(c("summary", "extended"), names(updated_inputs_ls))
  
  for (sheet_nm in sheet_order_chr) {
    df <- updated_inputs_ls[[sheet_nm]]
    if (is.null(df) || nrow(df) == 0L || !"Paper_id" %in% names(df)) next
    
    if (identical(passthrough_meta_cols_ls, "auto")) {
      sum_ce_cols <- if (sheet_nm == "summary" && exists("get_summary_ce_result_cols", mode = "function")) {
        get_summary_ce_result_cols(df)
      } else {
        character()
      }
      target_cols <- setdiff(names(df), c(auto_exclude_chr, sum_ce_cols))
    } else if (is.list(passthrough_meta_cols_ls)) {
      target_cols <- intersect(passthrough_meta_cols_ls[[sheet_nm]] %||% character(), names(df))
    } else {
      target_cols <- intersect(as.character(passthrough_meta_cols_ls), names(df))
    }
    
    sheet_int_col <- intersect(sheet_int_cols_ls[[sheet_nm]] %||% character(), names(df))[1L]
    row_id_col    <- sheet_row_id_cols_ls[[sheet_nm]] %||% NULL
    
    for (col_nm in target_cols) {
      res <- resolve_col_for_master(out_tb, df, col_nm, sheet_nm, row_id_col, sheet_int_col)
      
      if (length(res$ambig_pids) > 0L) {
        message(sprintf(
          "Passthrough [%s$%s]: left NA for %d paper(s) with arm-level variation that could not be unambiguously matched (%s)",
          sheet_nm, col_nm, length(res$ambig_pids), paste(head(res$ambig_pids, 5L), collapse = ", ")
        ))
      }
      
      if (col_nm %in% names(out_tb)) {
        cur  <- out_tb[[col_nm]]
        fill <- coerce_to_template(res$values, cur)
        miss <- is.na(cur) | (is.character(cur) & !nzchar(as.character(cur)))
        out_tb[[col_nm]][miss] <- fill[miss]
      } else {
        out_tb[[col_nm]] <- res$values
      }
    }
  }
  
  stopifnot(nrow(out_tb) == nrow(master_tb))
  out_tb
}
update_to_clean_filtered_catalogue_tb <- function(joined_tb, pipe_res_ls, config_ls) {
  allow_ce_only_lgl <- isTRUE(config_ls[["allow_ce_only_lgl"]])
  author_yr_chr <- dplyr::coalesce(get_vec_typed(joined_tb, "Author_Year", "character"), "")
  ce_rev_raw_chr <- dplyr::coalesce(get_vec_typed(joined_tb, "CE_Code_Raw", "character"), "")

  prep_tb <- joined_tb %>%
    dplyr::mutate(
      .persp_norm = dplyr::coalesce(get_vec_typed(., "Perspective", "character"), ""),
      .author_parsed = dplyr::coalesce(
        get_vec_typed(., "Author", "character"),
        stringr::str_trim(stringr::str_remove(author_yr_chr, "[,\\s(]*\\b(19|20)\\d{2}\\b.*$"))
      ),
      .yr_parsed = dplyr::coalesce(
        get_vec_typed(., "Publication_Year", "integer"),
        suppressWarnings(as.integer(stringr::str_extract(author_yr_chr, "\\b(19|20)\\d{2}\\b")))
      ),
      .ce_status_norm = get_vec_typed(., "Cost_Effectiveness_Status", "character"),
      .ce_val_num     = get_vec_typed(., "Cost_Effectiveness_Value", "numeric"),
      .ce_result = dplyr::case_when(
        .data[[".ce_status_norm"]] %in% c("Dominant", "Dominated") ~ .data[[".ce_status_norm"]],
        !is.na(.data[[".ce_val_num"]]) ~ as.character(signif(.data[[".ce_val_num"]], 5)),
        TRUE ~ .data[[".ce_status_norm"]]
      ),
      .has_complete_trio = !is.na(get_vec_typed(., "Incremental_Cost", "numeric")) &
        !is.na(get_vec_typed(., "Incremental_Outcome", "numeric")) &
        (!is.na(.data[[".ce_val_num"]]) | .data[[".ce_status_norm"]] %in% c("Dominant", "Dominated")),
      .is_dom_sub = .data[[".ce_status_norm"]] %in% c("Dominant", "Dominated"),
      .has_any_ce = !is.na(.data[[".ce_val_num"]]) | !is.na(.data[[".ce_status_norm"]]) | nzchar(ce_rev_raw_chr)
    ) %>%
    dplyr::group_by(
      .data[["Paper_id"]],
      .data[["Final_Intervention"]],
      .data[["Final_Comparator"]],
      .data[["Time_Horizon"]]
    ) %>%
    dplyr::mutate(
      .has_hc    = any(.data[[".persp_norm"]] == "Healthcare", na.rm = TRUE),
      .has_payer = any(.data[[".persp_norm"]] == "Payer", na.rm = TRUE),
      .has_soc   = any(.data[[".persp_norm"]] == "Societal", na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(
      dplyr::case_when(
        .data[[".has_hc"]]    ~ .data[[".persp_norm"]] == "Healthcare",
        .data[[".has_payer"]] ~ .data[[".persp_norm"]] == "Payer",
        allow_ce_only_lgl & .data[[".has_soc"]] ~ .data[[".persp_norm"]] == "Societal",
        allow_ce_only_lgl ~ TRUE,
        TRUE ~ FALSE
      ),
      if (allow_ce_only_lgl) .data[[".has_any_ce"]] else (.data[[".has_complete_trio"]] | .data[[".is_dom_sub"]])
    )

  if (length(config_ls[["exclude_interventions_chr"]]) > 0L) {
    excl_pat_1L_chr <- paste0("^(", paste(stringr::str_escape(config_ls[["exclude_interventions_chr"]]), collapse = "|"), ")")
    prep_tb <- prep_tb %>%
      dplyr::filter(!stringr::str_detect(dplyr::coalesce(get_vec_typed(., "Final_Intervention", "character"), ""), excl_pat_1L_chr))
  }

  if (nzchar(config_ls[["exclude_qa_pattern_1L_chr"]])) {
    qa_chr <- dplyr::coalesce(get_vec_typed(prep_tb, "QA_Flags", "character"), "")
    prep_tb <- prep_tb %>%
      dplyr::filter(!stringr::str_detect(qa_chr, config_ls[["exclude_qa_pattern_1L_chr"]]))
  }

  conv_audit_tb <- pipe_res_ls[["stage4_ls"]][["conversion_audit_tb"]]
  if (!is.null(conv_audit_tb) && length(config_ls[["exclude_conv_statuses_chr"]]) > 0L) {
    join_cols_chr <- intersect(
      c("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure"),
      intersect(names(prep_tb), names(conv_audit_tb))
    )
    if (length(join_cols_chr) > 0L) {
      flagged_keys_tb <- conv_audit_tb %>%
        dplyr::filter(
          .data[["Audit_Status"]] %in% config_ls[["exclude_conv_statuses_chr"]],
          dplyr::if_all(dplyr::all_of(join_cols_chr), ~ !is.na(.x))
        ) %>%
        dplyr::distinct(dplyr::across(dplyr::all_of(join_cols_chr)))

      if (nrow(flagged_keys_tb) > 0L) {
        prep_tb <- dplyr::anti_join(
          prep_tb,
          flagged_keys_tb,
          by = join_cols_chr,
          na_matches = "never"
        )
      }
    }
  }

  prep_tb
}
update_to_filter_intl <- function(tb) {
  neuromod_med_pat_1L_chr <- paste0(
    "(neuromodulation|\\bect\\b|electroconvulsive|\\brtms\\b|\\bitbs\\b|\\bdtms\\b|\\btdcs\\b|",
    "transcranial|deep brain|\\bdbs\\b|neurofeedback|vagus nerve|cranial electrostimulation|",
    "alpha-stim|^pharmacotherapy$|\\bsertraline\\b|\\besketamine\\b|\\bketamine\\b)"
  )
  
  out_tb <- tb %>%
    transform_to_harmonize_pf_taxonomy() %>%
    dplyr::mutate(
      # Fix 3 parser-bleed numeric artifacts identified in QA
      Cost_Effectiveness_Value = dplyr::case_when(
        .data[["Paper_id"]] == "5464" & .data[["Cost_Effectiveness_Value"]] > 1e9 ~ 22915,
        .data[["Paper_id"]] == "5759" & .data[["Cost_Effectiveness_Value"]] > 1e9 ~ 27848,
        .data[["Paper_id"]] == "5706" & .data[["Cost_Effectiveness_Value"]] > 1e6 ~ 1.52,
        TRUE ~ .data[["Cost_Effectiveness_Value"]]
      ),
      Statistic_Type = dplyr::if_else(
        .data[["Paper_id"]] == "5706" & .data[["Cost_Effectiveness_Value"]] == 1.52,
        "BCR",
        .data[["Statistic_Type"]]
      ),
      # Normalize perspective labels
      Perspective_Raw = .data[["Perspective"]],
      Perspective = dplyr::case_when(
        stringr::str_detect(.data[["Perspective"]], stringr::regex("^healthcare", ignore_case = TRUE)) ~ "Healthcare",
        stringr::str_detect(.data[["Perspective"]], stringr::regex("^payer", ignore_case = TRUE))      ~ "Payer",
        stringr::str_detect(.data[["Perspective"]], stringr::regex("societal", ignore_case = TRUE))    ~ "Societal",
        TRUE ~ .data[["Perspective"]]
      ),
      .persp_rank = dplyr::case_when(
        .data[["Perspective"]] == "Healthcare"                    ~ 1L,
        .data[["Perspective"]] == "Payer"                         ~ 2L,
        .data[["Perspective"]] == "Societal"                      ~ 3L,
        .data[["Perspective"]] == "Provider"                      ~ 4L,
        .data[["Perspective"]] == "Unspecified_Multi_Perspective" ~ 5L,
        TRUE                                                      ~ 6L
      ),
      .out_rank = dplyr::case_when(
        toupper(dplyr::coalesce(.data[["Outcome_Measure"]], "")) == "QALY" ~ 1L,
        toupper(dplyr::coalesce(.data[["Outcome_Measure"]], "")) == "DALY" ~ 2L,
        TRUE                                                               ~ 3L
      ),
      # Flag out-of-scope medications / procedures / neuromodulation
      .is_sole_med_proc = !is.na(.data[["Class_PF_Category"]]) &
        stringr::str_squish(.data[["Class_PF_Category"]]) == "Medications and procedures (out of scope)",
      .is_neuromod_or_med_arm = stringr::str_detect(
        paste(
          dplyr::coalesce(.data[["Final_Intervention"]], ""),
          dplyr::coalesce(.data[["Class_SPT_Code"]], "")
        ),
        stringr::regex(neuromod_med_pat_1L_chr, ignore_case = TRUE)
      ),
      # Clean "Medications and procedures (out of scope)" token from multi-arm study labels
      Class_PF_Category = dplyr::if_else(
        !is.na(.data[["Class_PF_Category"]]) & !.data[[".is_sole_med_proc"]],
        stringr::str_squish(
          stringr::str_remove_all(
            .data[["Class_PF_Category"]],
            "(^|\\s*\\|\\s*)Medications and procedures \\(out of scope\\)(\\s*\\|\\s*|$)"
          )
        ),
        .data[["Class_PF_Category"]]
      ),
      Class_PF_Category = dplyr::na_if(.data[["Class_PF_Category"]], "")
    ) %>%
    # 1. Exclude medications, procedures, and neuromodulation
    dplyr::filter(!.data[[".is_sole_med_proc"]], !.data[[".is_neuromod_or_med_arm"]]) %>%
    # 2. Highest-priority perspective per comparison (Healthcare > Payer > Societal)
    dplyr::group_by(
      .data[["Paper_id"]],
      .data[["Final_Intervention"]],
      .data[["Final_Comparator"]],
      .data[["Time_Horizon"]]
    ) %>%
    dplyr::filter(.data[[".persp_rank"]] == min(.data[[".persp_rank"]], na.rm = TRUE)) %>%
    # 3. Outcome priority per comparison (QALY > DALY > Other)
    dplyr::filter(.data[[".out_rank"]] == min(.data[[".out_rank"]], na.rm = TRUE)) %>%
    dplyr::ungroup() %>%
    # 4. Drop redundant "Unknown" header stubs when a substantive CE row exists for that slice
    dplyr::group_by(
      .data[["Paper_id"]],
      .data[["Final_Intervention"]],
      .data[["Final_Comparator"]],
      .data[["Time_Horizon"]],
      .data[["Perspective"]],
      .data[["Outcome_Measure"]]
    ) %>%
    dplyr::mutate(
      .has_substantive_ce = any(
        dplyr::coalesce(.data[["Cost_Effectiveness_Status"]], "Unknown") != "Unknown" |
          !is.na(.data[["Cost_Effectiveness_Value"]])
      )
    ) %>%
    dplyr::filter(!.data[[".has_substantive_ce"]] | dplyr::coalesce(.data[["Cost_Effectiveness_Status"]], "Unknown") != "Unknown") %>%
    dplyr::ungroup() %>%
    dplyr::select(-".persp_rank", -".out_rank", -".is_sole_med_proc", -".is_neuromod_or_med_arm", -".has_substantive_ce")
  
  out_tb
}
update_to_normalized_list <- function(
    patterns_ls
) {
  
  purrr::map(
    
    patterns_ls,
    
    function(patterns_chr) {
      
      patterns_chr %>%
        
        unique() %>%
        
        .[
          
          order(
            nchar(.),
            decreasing = TRUE
          )
          
        ]
      
    }
    
  )
  
}
validate_cost_direction_signs <- function(master_ci_tb) {
  if (!"Incremental_Cost" %in% names(master_ci_tb)) return(tibble::tibble())
  txt_col <- if ("Matched_Cost_Ext_Text" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Matched_Cost_Ext_Text, master_ci_tb$Final_Result_Text, "")
  } else if ("Final_Result_Text" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Final_Result_Text, "")
  } else {
    rep("", nrow(master_ci_tb))
  }
  
  master_ci_tb %>%
    dplyr::mutate(
      .cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      .cost_txt = txt_col,
      .says_saving = stringr::str_detect(stringr::str_to_lower(.data$.cost_txt), "cost saving|net saving|savings"),
      .saving_pos = .data$.says_saving & !is.na(.data$.cost_num) & .data$.cost_num > 0
    ) %>%
    dplyr::filter(.data$.saving_pos | stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "COST_MASTER_EXT_DISAGREE")) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Final_Intervention", "Perspective", "Statistic_Type",
      "Incremental_Cost", "Cost_Point_Source", ".cost_txt", "QA_Flags"
    )))
}
validate_cross_sheet_alignment <- function(
    summary_tb,
    extended_tb,
    schema_report_tb         = NULL,
    stop_on_severe_shift_lgl = TRUE,
    min_other_score_dbl      = 10,
    min_score_margin_dbl     = 6,
    severe_min_n_int         = 4L,
    severe_min_prop_dbl      = 0.25
) {
  resolve_col <- function(df, sheet_nm, canonical_chr, fallback_chr) {
    if (!is.null(schema_report_tb)) {
      hit <- schema_report_tb$Matched_Col[
        schema_report_tb$Sheet == sheet_nm &
          schema_report_tb$Canonical == canonical_chr &
          !is.na(schema_report_tb$Matched_Col)
      ]
      if (length(hit) > 0L && hit[[1L]] %in% names(df)) return(hit[[1L]])
    }
    cand <- intersect(fallback_chr, names(df))
    if (length(cand) > 0L) cand[[1L]] else NA_character_
  }
  
  s_id   <- resolve_col(summary_tb,  "summary",  "Paper_id",                      c("Paper_id", "paper_id"))
  e_id   <- resolve_col(extended_tb, "extended", "paper_id",                      c("paper_id", "Paper_id"))
  s_auth <- resolve_col(summary_tb,  "summary",  "Lead author (Year)",            c("Lead author (Year)", "Author_Year"))
  e_auth <- resolve_col(extended_tb, "extended", "Author_Year",                   c("Author_Year", "Lead author (Year)"))
  s_yr   <- resolve_col(summary_tb,  "summary",  "Year of pricing & Discounting", c("Year of pricing & Discounting", "Year_of_Pricing"))
  e_yr   <- resolve_col(extended_tb, "extended", "Year_of_Pricing",               c("Year_of_Pricing"))
  e_res  <- resolve_col(extended_tb, "extended", "Results",                       c("Results", "ICER_Text"))
  s_ce   <- grep("cost[- ]effectiveness|icer", names(summary_tb), ignore.case = TRUE, value = TRUE)
  
  if (is.na(s_id) || is.na(e_id)) {
    return(list(report_rows_tb = tibble::tibble(), detail_tb = tibble::tibble()))
  }
  
  get_col_chr <- function(df, col_nm) {
    if (!is.na(col_nm) && col_nm %in% names(df)) as.character(df[[col_nm]]) else rep(NA_character_, nrow(df))
  }
  
  sum_text_cols <- unique(c(
    intersect(c("Target population", "Intervention description", "Comparator", "Costs", "Outcomes", "Delivery settings"), names(summary_tb)),
    s_ce
  ))
  
  sum_agg <- summary_tb %>%
    dplyr::mutate(.pid = as.character(.data[[s_id]])) %>%
    dplyr::group_by(.data$.pid) %>%
    dplyr::summarise(
      Sum_Author  = dplyr::first(stats::na.omit(get_col_chr(dplyr::pick(dplyr::everything()), s_auth))),
      Sum_Surname = stringr::str_to_lower(stringr::str_extract(.data$Sum_Author, "^[A-Za-z'\\-]+")),
      Sum_PubYr   = stringr::str_extract(.data$Sum_Author, "(19|20)\\d{2}"),
      Sum_PriceYr = dplyr::first(stats::na.omit(stringr::str_extract(get_col_chr(dplyr::pick(dplyr::everything()), s_yr), "(19|20)\\d{2}"))),
      Sum_Text    = paste(stats::na.omit(unlist(dplyr::pick(dplyr::all_of(sum_text_cols)), use.names = FALSE)), collapse = " "),
      .groups     = "drop"
    ) %>%
    dplyr::rename(Paper_id = ".pid")
  
  ext_agg <- tibble::tibble(
    Paper_id    = as.character(extended_tb[[e_id]]),
    Ext_Author  = get_col_chr(extended_tb, e_auth),
    Ext_PriceYr = stringr::str_extract(get_col_chr(extended_tb, e_yr), "(19|20)\\d{2}"),
    Ext_Results = get_col_chr(extended_tb, e_res)
  ) %>%
    dplyr::mutate(
      Ext_Surname = stringr::str_to_lower(stringr::str_extract(.data$Ext_Author, "^[A-Za-z'\\-]+")),
      Ext_PubYr   = stringr::str_extract(.data$Ext_Author, "(19|20)\\d{2}")
    ) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  
  joined <- dplyr::inner_join(sum_agg, ext_agg, by = "Paper_id")
  n_p    <- nrow(joined)
  
  stop_toks <- c(
    "cost", "costs", "qaly", "qalys", "daly", "dalys", "icer", "dominant", "dominated",
    "incremental", "perspective", "health", "healthcare", "sector", "societal", "total",
    "intervention", "control", "usual", "care", "year", "years", "month", "months",
    "point", "points", "gained", "averted", "lower", "higher", "from", "with", "that",
    "this", "were", "mean", "difference", "differences", "statistically", "significant",
    "probability", "effective", "effectiveness", "bias", "corrected", "bootstrap", "group",
    "groups", "study", "model", "based", "analysis", "adults", "people", "patients",
    "reported", "both", "across", "between", "compared", "comparator", "table", "results",
    "abstract", "section", "follow", "base", "case", "provider", "system", "service", "services"
  )
  tok_fn <- function(x) {
    x <- stringr::str_to_lower(dplyr::coalesce(as.character(x), ""))
    nums  <- stringr::str_extract_all(stringr::str_remove_all(x, ","), "\\b\\d{2,}(?:\\.\\d+)?\\b")[[1L]]
    words <- stringr::str_extract_all(x, "\\b[a-z]{4,}\\b")[[1L]]
    setdiff(unique(c(words, nums)), stop_toks)
  }
  
  sum_toks_ls <- stats::setNames(lapply(joined$Sum_Text, tok_fn), joined$Paper_id)
  doc_freq    <- table(unlist(sum_toks_ls, use.names = FALSE))
  idf_score   <- function(a, b) {
    ov <- intersect(a, b)
    if (length(ov) == 0L) return(0)
    dfv <- as.numeric(doc_freq[ov]); dfv[is.na(dfv)] <- 1
    sum(log((n_p + 1) / dfv))
  }
  
  self_sc <- best_other_sc <- rep(NA_real_, n_p)
  best_other_pid <- rep(NA_character_, n_p)
  
  for (i in seq_len(n_p)) {
    rt <- tok_fn(joined$Ext_Results[[i]])
    if (length(rt) == 0L) next
    sc_vec <- vapply(sum_toks_ls, function(st) idf_score(rt, st), numeric(1L))
    pid    <- joined$Paper_id[[i]]
    self_sc[[i]] <- sc_vec[[pid]]
    other_vec    <- sc_vec[names(sc_vec) != pid]
    if (length(other_vec) > 0L) {
      best_other_pid[[i]] <- names(other_vec)[which.max(other_vec)]
      best_other_sc[[i]]  <- max(other_vec)
    }
  }
  
  res_norm <- stringr::str_squish(dplyr::coalesce(joined$Ext_Results, ""))
  dup_res  <- nzchar(res_norm) & (duplicated(res_norm) | duplicated(res_norm, fromLast = TRUE))
  
  detail_tb <- joined %>%
    dplyr::mutate(
      Author_Mismatch    = !is.na(.data$Sum_Surname) & !is.na(.data$Ext_Surname) &
        (.data$Sum_Surname != .data$Ext_Surname | .data$Sum_PubYr != .data$Ext_PubYr),
      PriceYr_Mismatch   = !is.na(.data$Sum_PriceYr) & !is.na(.data$Ext_PriceYr) &
        .data$Sum_PriceYr != .data$Ext_PriceYr,
      Duplicate_Results  = dup_res,
      Self_Token_Score   = round(self_sc, 1),
      Best_Other_Paper   = best_other_pid,
      Best_Other_Score   = round(best_other_sc, 1),
      Results_Misaligned = !is.na(self_sc) & !is.na(best_other_sc) &
        (best_other_sc >= min_other_score_dbl) &
        (best_other_sc >= self_sc + min_score_margin_dbl)
    ) %>%
    dplyr::select(
      "Paper_id", "Sum_Author", "Ext_Author", "Author_Mismatch",
      "Sum_PriceYr", "Ext_PriceYr", "PriceYr_Mismatch",
      "Duplicate_Results", "Self_Token_Score", "Best_Other_Paper",
      "Best_Other_Score", "Results_Misaligned"
    )
  
  n_auth <- sum(detail_tb$Author_Mismatch,    na.rm = TRUE)
  n_yr   <- sum(detail_tb$PriceYr_Mismatch,   na.rm = TRUE)
  n_dup  <- sum(detail_tb$Duplicate_Results,  na.rm = TRUE)
  n_mis  <- sum(detail_tb$Results_Misaligned, na.rm = TRUE)
  severe <- n_mis >= severe_min_n_int && (n_mis / max(1L, n_p)) >= severe_min_prop_dbl
  
  fmt_ids <- function(flag) {
    ids <- detail_tb$Paper_id[which(flag)]
    if (length(ids) == 0L) "All aligned" else paste(ids, collapse = ", ")
  }
  
  if (n_auth > 0L) warning("Stage 0 Author_Year mismatch on Paper_id(s): ", fmt_ids(detail_tb$Author_Mismatch), call. = FALSE)
  if (n_yr   > 0L) warning("Stage 0 Year_of_Pricing mismatch on Paper_id(s): ", fmt_ids(detail_tb$PriceYr_Mismatch), call. = FALSE)
  if (n_dup  > 0L) warning("Stage 0 duplicate extended$Results on Paper_id(s): ", fmt_ids(detail_tb$Duplicate_Results), call. = FALSE)
  
  if (isTRUE(stop_on_severe_shift_lgl) && severe) {
    stop(sprintf(
      "Stage 0 HALT: %d of %d papers (%.0f%%) show misaligned `extended$Results` text (suspected Excel partial-column sort/paste). First affected IDs: %s.",
      n_mis, n_p, 100 * n_mis / n_p,
      paste(head(detail_tb$Paper_id[which(detail_tb$Results_Misaligned)], 10L), collapse = ", ")
    ), call. = FALSE)
  }
  
  report_rows_tb <- tibble::tribble(
    ~Sheet,        ~Canonical,                   ~Required, ~Matched_Col,                            ~Status,
    "cross_sheet", "Author_Year_Parity",         FALSE,     fmt_ids(detail_tb$Author_Mismatch),      if (n_auth == 0L) "PASS" else "WARNING",
    "cross_sheet", "Year_of_Pricing_Parity",     FALSE,     fmt_ids(detail_tb$PriceYr_Mismatch),     if (n_yr   == 0L) "PASS" else "WARNING",
    "cross_sheet", "Duplicate_Extended_Results", FALSE,     fmt_ids(detail_tb$Duplicate_Results),    if (n_dup  == 0L) "PASS" else "WARNING",
    "cross_sheet", "Results_Content_Alignment",  TRUE,      fmt_ids(detail_tb$Results_Misaligned),   if (severe) "SEVERE_SHIFT" else if (n_mis == 0L) "PASS" else "WARNING"
  )
  
  list(report_rows_tb = report_rows_tb, detail_tb = detail_tb)
}


validate_extended_column_boundary <- function(summary_tb, extended_tb) {
  pairs_ls <- list(
    list(ext = "Cost_Components",      sum = "Costs"),
    list(ext = "Consequence_Measures", sum = "Outcomes"),
    list(ext = "Intervention_Type",    sum = "Intervention description"),
    list(ext = "Comparator",           sum = "Comparator"),
    list(ext = "Setting",              sum = "Delivery settings")
  )
  tok <- function(x) {
    x <- stringr::str_to_lower(dplyr::coalesce(as.character(x), ""))
    setdiff(unique(stringr::str_extract_all(x, "\\b[a-z]{4,}\\b")[[1L]]),
            c("with", "from", "that", "this", "care", "cost", "costs", "health", "mental", "setting"))
  }
  sum_agg <- summary_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(dplyr::across(dplyr::everything(), ~ paste(unique(stats::na.omit(as.character(.x))), collapse = " ")), .groups = "drop")
  
  dplyr::bind_rows(lapply(pairs_ls, function(p) {
    if (!p$ext %in% names(extended_tb) || !p$sum %in% names(sum_agg)) return(NULL)
    joined <- dplyr::inner_join(
      dplyr::transmute(extended_tb, Paper_id = as.character(.data$paper_id), Ext_Val = .data[[p$ext]]),
      dplyr::transmute(sum_agg, Paper_id = .data$Paper_id, Sum_Val = .data[[p$sum]]),
      by = "Paper_id"
    )
    sum_toks <- stats::setNames(lapply(joined$Sum_Val, tok), joined$Paper_id)
    res <- vapply(seq_len(nrow(joined)), function(i) {
      et <- tok(joined$Ext_Val[[i]])
      if (length(et) == 0L) return(NA_real_)
      scores <- vapply(sum_toks, function(st) length(intersect(et, st)), integer(1L))
      self_s <- scores[[joined$Paper_id[[i]]]]
      max_other <- max(scores[names(scores) != joined$Paper_id[[i]]])
      as.numeric(self_s >= max_other && self_s > 0L)
    }, numeric(1L))
    tibble::tibble(
      Col_Idx       = match(p$ext, names(extended_tb)),
      Extended_Col  = p$ext,
      Summary_Col   = p$sum,
      Self_Best_Pct = round(100 * mean(res, na.rm = TRUE), 1)
    )
  }))
}
validate_input_schema <- function(
    raw_data_ls,
    extraction_scope_chr = c("full", "ce_only"),
    contract_ls = make_he_input_contract_ls(extraction_scope_chr),
    strict_lgl = TRUE,
    check_cross_sheet_lgl = TRUE,
    stop_on_severe_shift_lgl = TRUE
) {
  extraction_scope_chr <- match.arg(extraction_scope_chr)
  norm_nm <- function(x) stringr::str_squish(stringr::str_to_lower(x))
  
  report_ls <- purrr::imap(contract_ls, function(spec_tb, sheet_nm) {
    df <- raw_data_ls[[sheet_nm]]
    if (is.null(df)) {
      # In ce_only mode, extended sheet can be omitted if summary holds metadata & CE
      sheet_status <- if (sheet_nm == "extended" && extraction_scope_chr == "ce_only") {
        "Missing_Optional_Sheet"
      } else {
        "Missing_Sheet"
      }
      return(tibble::tibble(
        Sheet       = sheet_nm,
        Canonical   = spec_tb$canonical,
        Required    = spec_tb$required & (sheet_status == "Missing_Sheet"),
        Matched_Col = NA_character_,
        Status      = sheet_status
      ))
    }
    
    raw_cols <- names(df)
    raw_norm <- norm_nm(raw_cols)
    
    purrr::pmap_dfr(spec_tb, function(canonical, required, aliases) {
      hit_idx <- match(norm_nm(aliases), raw_norm)
      hit_idx <- hit_idx[!is.na(hit_idx)]
      matched <- if (length(hit_idx) > 0L) raw_cols[hit_idx[1L]] else NA_character_
      
      status <- dplyr::case_when(
        !is.na(matched) & matched == canonical ~ "Exact_Match",
        !is.na(matched)                        ~ "Mapped_Alias",
        required                               ~ "MISSING_REQUIRED",
        TRUE                                   ~ "Missing_Optional"
      )
      tibble::tibble(
        Sheet       = sheet_nm,
        Canonical   = canonical,
        Required    = required,
        Matched_Col = matched,
        Status      = status
      )
    })
  })
  
  report_tb <- dplyr::bind_rows(report_ls)
  
  # Ensure at least one CE source column is present
  sum_ce_cols <- if (!is.null(raw_data_ls$summary) && exists("get_summary_ce_result_cols", mode = "function")) {
    get_summary_ce_result_cols(raw_data_ls$summary)
  } else {
    character()
  }
  has_ext_ce <- any(report_tb$Sheet == "extended" &
                      report_tb$Canonical %in% c("ICER_Text", "Results") &
                      report_tb$Status %in% c("Exact_Match", "Mapped_Alias"))
  
  report_tb <- dplyr::bind_rows(
    report_tb,
    tibble::tibble(
      Sheet       = "summary",
      Canonical   = "<CE_Result_Cols>",
      Required    = !has_ext_ce,
      Matched_Col = if (length(sum_ce_cols) > 0L) paste(sum_ce_cols, collapse = "; ") else NA_character_,
      Status      = dplyr::case_when(
        length(sum_ce_cols) > 0L ~ "Detected",
        has_ext_ce               ~ "Missing_Optional",
        TRUE                     ~ "MISSING_REQUIRED"
      )
    )
  )
  
  n_missing_req <- sum(report_tb$Status %in% c("MISSING_REQUIRED", "Missing_Sheet"))
  if (isTRUE(strict_lgl) && n_missing_req > 0L) {
    print(dplyr::filter(report_tb, .data$Status %in% c("MISSING_REQUIRED", "Missing_Sheet")))
    stop(sprintf("Input schema check failed (%s mode): %d required field(s) missing.", extraction_scope_chr, n_missing_req), call. = FALSE)
  }

  if (isTRUE(check_cross_sheet_lgl) && !is.null(raw_data_ls$summary) && !is.null(raw_data_ls$extended) &&
      exists("validate_cross_sheet_alignment", mode = "function")) {
    cs_ls <- validate_cross_sheet_alignment(
      summary_tb               = raw_data_ls$summary,
      extended_tb              = raw_data_ls$extended,
      schema_report_tb         = report_tb,
      stop_on_severe_shift_lgl = isTRUE(strict_lgl) && isTRUE(stop_on_severe_shift_lgl)
    )
    report_tb <- dplyr::bind_rows(report_tb, cs_ls$report_rows_tb)
    attr(report_tb, "cross_sheet_alignment_tb") <- cs_ls$detail_tb
  }

  report_tb
}
validate_is_cost_ratio <- function(
    text_chr
) {
  
  stringr::str_detect(
    
    stringr::str_to_lower(
      text_chr
    ),
    
    "cost\\s+per|per\\s+qaly|per\\s+daly|per\\s+mde|per\\s+relapse|per\\s+point"
    
  )
  
}
validate_is_outcome_ratio <- function(
    text_chr,
    outcome_ratio_patterns_chr
) {
  
  pattern_chr <-
    
    paste(
      
      outcome_ratio_patterns_chr,
      
      collapse = "|"
      
    )
  
  stringr::str_detect(
    
    stringr::str_to_lower(
      text_chr
    ),
    
    pattern_chr
    
  )
  
}

validate_logical_flags <- function(
    x,
    flag_name_chr
) {
  
  if (
    any(
      is.na(x)
    )
  ) {
    
    stop(
      paste(
        flag_name_chr,
        "contains NA values."
      ),
      call. = FALSE
    )
    
  }
  
}
validate_master_table <- function(
    master_tb,
    grain_cols_chr
) {
  n_dups_int <- master_tb %>%
    dplyr::count(dplyr::across(dplyr::all_of(grain_cols_chr))) %>%
    dplyr::filter(n > 1) %>%
    nrow()
  
  n_self_loops_int <- master_tb %>%
    dplyr::filter(
      !is.na(Final_Comparator) &
        Final_Intervention == Final_Comparator
    ) %>%
    nrow()
  
  n_ci_inverted_int <- master_tb %>%
    dplyr::filter(
      !is.na(CE_CI_Lower) &
        !is.na(CE_CI_Upper) &
        CE_CI_Lower > CE_CI_Upper
    ) %>%
    nrow()
  
  # Plausibility warnings (suspicious, not strictly impossible)
  n_cost_shared_int <- master_tb %>%
    dplyr::filter(!is.na(Incremental_Cost)) %>%
    dplyr::group_by(Paper_id, Incremental_Cost) %>%
    dplyr::filter(
      dplyr::n_distinct(Perspective) > 1 |
        dplyr::n_distinct(Time_Horizon) > 1
    ) %>%
    nrow()
  
  n_outcome_shared_int <- master_tb %>%
    dplyr::filter(!is.na(Incremental_Outcome)) %>%
    dplyr::group_by(Paper_id, Outcome_Measure, Incremental_Outcome) %>%
    dplyr::filter(
      dplyr::n_distinct(paste(Final_Intervention, Final_Comparator)) > 1 |
        dplyr::n_distinct(Time_Horizon) > 1
    ) %>%
    nrow()
  
  n_icer_persp_clone_int <- master_tb %>%
    dplyr::filter(!is.na(Cost_Effectiveness_Value)) %>%
    dplyr::group_by(Paper_id, Statistic_Type, Cost_Effectiveness_Value) %>%
    dplyr::filter(dplyr::n_distinct(Perspective) > 1) %>%
    nrow()
  
  tibble::tribble(
    ~Check,                                         ~Severity, ~Count,
    "Duplicate Grain Keys",                         "Error",   n_dups_int,
    "Self-Loop Comparisons",                        "Error",   n_self_loops_int,
    "Inverted CIs (Low > High)",                    "Error",   n_ci_inverted_int,
    "Missing Quality",                              "Error",   sum(is.na(master_tb$Quality)),
    "Missing Perspective",                          "Error",   sum(is.na(master_tb$Perspective) | master_tb$Perspective == ""),
    "Shared Cost Across Perspective/Horizon",       "Warning", n_cost_shared_int,
    "Shared Outcome Across Comparison/Horizon",     "Warning", n_outcome_shared_int,
    "Identical CE Value Across Perspectives",       "Warning", n_icer_persp_clone_int
  )
}
validate_missing_core_fields <- function(master_ci_tb) {
  core_cols <- intersect(
    c(
      "Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon",
      "Outcome_Measure", "Statistic_Type", "Incremental_Cost", "Incremental_Outcome",
      "Cost_Effectiveness_Value", "Cost_Effectiveness_Status"
    ),
    names(master_ci_tb)
  )
  tibble::tibble(
    Column  = core_cols,
    NA_Rows = purrr::map_int(core_cols, ~ sum(is.na(master_ci_tb[[.x]]))),
    Pct_NA  = round(100 * .data$NA_Rows / nrow(master_ci_tb), 1)
  )
}
validate_multi_arm_and_pipe_rows <- function(master_ci_tb) {
  master_ci_tb %>%
    dplyr::filter(
      stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\||;") |
        stringr::str_detect(dplyr::coalesce(.data$Final_Comparator, ""), "\\||;") |
        stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "AMBIGUOUS_TIE")
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Final_Intervention", "Final_Comparator",
      "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type",
      "Final_Result_Text", "QA_Flags"
    )))
}


validate_non_target_currency <- function(curr_code_chr, target_currency_chr = "AUD") {
  canon <- get_canonical_currency_chr(curr_code_chr)
  !is.na(canon) & canon != target_currency_chr
}


validate_pipeline_regression <- function(
    final_normalized_tb,
    target_counts_int = c(132L,2L),
    target_papers_chr = c("511")
) {
  
  stopifnot(
    
    nrow(
      final_normalized_tb
    ) == target_counts_int[1]
    
  )
  
  stopifnot(
    
    sum(
      is.na(
        final_normalized_tb$
          Statistic_Type
      )
    ) == target_counts_int[2]
    
  )
  
  stopifnot(
    
    all(
      
      final_normalized_tb %>%
        
        dplyr::filter(
          Paper_id %in% target_papers_chr
        ) %>%
        
        dplyr::pull(
          Final_Result_Status
        ) == "Dominant"
      
    )
    
  )
  
}
write_ce_9col_html_report <- function(
    classified_tb,
    out_dir_1L_chr,
    file_name_1L_chr = "value_catalogue_v0_5_9col_classified.html"
) {
  dir.create(out_dir_1L_chr, showWarnings = FALSE, recursive = TRUE)
  report_tb <- make_styled_9col_tb(classified_tb)
  
  # Keep only the 9 visible columns in the exported table while using helper columns for styling
  visible_9col_tb <- report_tb %>%
    dplyr::select(
      "Paper_id", "Author", "Publication_Year", "Intervention", "Comparator",
      "Time_Horizon", "Cost", "Outcome", "Cost_Effectiveness_Result"
    )
  
  hidden_idx_vec <- which(
    names(report_tb) %in% c(".cost_shade", ".out_shade", ".ce_shade", ".ce_class_label")
  ) - 1L
  
  dt_widget <- DT::datatable(
    report_tb,
    filter = "top",
    extensions = "Buttons",
    options = list(
      pageLength = 25,
      dom = "Bfrtip",
      buttons = list("copy", "csv", "excel", "colvis"),
      scrollX = TRUE,
      columnDefs = list(
        list(visible = FALSE, targets = hidden_idx_vec)
      )
    ),
    rownames = FALSE
  ) %>%
    DT::formatStyle(
      "Cost",
      valueColumns = ".cost_shade",
      backgroundColor = DT::styleEqual(
        c("green_high", "red_high", "none"),
        c("#bbf7d0", "#fecaca", NA)
      ),
      color = DT::styleEqual(
        c("green_high", "red_high", "none"),
        c("#14532d", "#7f1d1d", NA)
      ),
      fontWeight = DT::styleEqual(
        c("green_high", "red_high", "none"),
        c("600", "600", "400")
      )
    ) %>%
    DT::formatStyle(
      "Outcome",
      valueColumns = ".out_shade",
      backgroundColor = DT::styleEqual(
        c("green_high", "red_high", "none"),
        c("#bbf7d0", "#fecaca", NA)
      ),
      color = DT::styleEqual(
        c("green_high", "red_high", "none"),
        c("#14532d", "#7f1d1d", NA)
      ),
      fontWeight = DT::styleEqual(
        c("green_high", "red_high", "none"),
        c("600", "600", "400")
      )
    ) %>%
    DT::formatStyle(
      "Cost_Effectiveness_Result",
      valueColumns = ".ce_shade",
      backgroundColor = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("#bbf7d0", "#dcfce7", "#fecaca", "#fee2e2", NA)
      ),
      color = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("#14532d", "#166534", "#7f1d1d", "#991b1b", NA)
      ),
      fontWeight = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("700", "600", "700", "500", "400")
      )
    )
  
  out_file_1L_chr <- file.path(out_dir_1L_chr, file_name_1L_chr)
  htmlwidgets::saveWidget(
    widget = dt_widget,
    file = out_file_1L_chr,
    selfcontained = TRUE
  )
  invisible(out_file_1L_chr)
}
write_ce_classified_out <- function(classified_tb, summary_tb, out_dir_1L_chr, prefix_1L_chr = "value_catalogue_v0_5_classified") {
  dir.create(out_dir_1L_chr, showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(classified_tb, file.path(out_dir_1L_chr, paste0(prefix_1L_chr, ".csv")))
  saveRDS(classified_tb, file.path(out_dir_1L_chr, paste0(prefix_1L_chr, ".rds")))
  readr::write_csv(summary_tb, file.path(out_dir_1L_chr, paste0(prefix_1L_chr, "_summary.csv")))
  invisible(out_dir_1L_chr)
}
write_eag_intervention_menu <- function(paths_ls,
                                         menu_bundle_ls,
                                         formats_chr = c("pdf", "docx", "html")) {
  font_1L        <- if (.Platform[["OS.type"]] == "windows") "Arial" else "Helvetica"
  out_dir_1L     <- paths_ls[["pooled_out_dir_1L"]]
  report_date_1L <- menu_bundle_ls[["report_date_1L"]]
  rmd_src_1L     <- normalizePath(paths_ls[["rmd_template_1L"]], winslash = "/", mustWork = TRUE)
  bundle_rds_1L  <- normalizePath(paths_ls[["rds_04_menu_1L"]],  winslash = "/", mustWork = TRUE)
  fn_path_1L     <- normalizePath(paths_ls[["functions_path_1L"]], winslash = "/", mustWork = TRUE)
  ref_docx_1L    <- normalizePath(menu_bundle_ls[["ref_docx_1L"]], winslash = "/", mustWork = TRUE)
  
  fmt_map_chr <- c(pdf = "pdf_document", docx = "word_document", html = "html_document")
  for (ext_1L in formats_chr) {
    fmt_1L   <- fmt_map_chr[[ext_1L]]
    out_file <- file.path(out_dir_1L, sprintf("eag_intervention_menu.%s", ext_1L))
    out_opts <- if (ext_1L == "docx") list(reference_docx = ref_docx_1L) else list()
    
    rmarkdown::render(
      input         = rmd_src_1L,
      output_format = fmt_1L,
      output_file   = out_file,
      output_options = out_opts,
      params        = list(
        report_date_1L    = report_date_1L,
        bundle_rds_1L     = bundle_rds_1L,
        functions_path_1L = fn_path_1L,
        font_1L           = font_1L
      ),
      quiet         = TRUE
    )
    if (ext_1L == "docx") {
      transform_word_toc(out_file, report_date_1L, font_1L = font_1L)
    }
  }
  invisible(out_dir_1L)
}
write_named_csv_ls <- function(tables_ls, out_dir_1L, prefix_1L = "") {
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)
  paths_chr <- vapply(names(tables_ls), function(nm) {
    fname_1L <- if (nzchar(prefix_1L)) sprintf("%s_%s.csv", prefix_1L, nm) else sprintf("%s.csv", nm)
    fpath_1L <- file.path(out_dir_1L, fname_1L)
    readr::write_csv(tables_ls[[nm]], fpath_1L)
    fpath_1L
  }, character(1L))
  invisible(paths_chr)
}
write_pf_summaries_outputs <- function(classified_tb, config_ls) {
  dir.create(config_ls$output_dir_1L_chr, showWarnings = FALSE, recursive = TRUE)

  summaries_ls <- make_all_pf_summaries_ls(classified_tb)

  base_prefix_1L_chr <- file.path(
    config_ls$output_dir_1L_chr,
    paste0(config_ls$batch_id_1L_chr, "_pf_summaries")
  )

  readr::write_csv(summaries_ls$by_pf_cat, paste0(base_prefix_1L_chr, "_by_pf_cat.csv"))
  readr::write_csv(summaries_ls$by_pf_subcat, paste0(base_prefix_1L_chr, "_by_pf_subcat.csv"))
  readr::write_csv(summaries_ls$by_pf_subcat_intervention, paste0(base_prefix_1L_chr, "_by_pf_subcat_intervention.csv"))
  saveRDS(summaries_ls, paste0(base_prefix_1L_chr, ".rds"))

  tmp_dir_1L_chr <- tempfile(pattern = "vc_rmd_")
  dir.create(tmp_dir_1L_chr, recursive = TRUE)
  tmp_data_rds_1L_chr <- file.path(tmp_dir_1L_chr, "summaries.rds")
  tmp_rmd_1L_chr      <- file.path(tmp_dir_1L_chr, "report.Rmd")
  tmp_html_1L_chr     <- file.path(tmp_dir_1L_chr, "report.html")
  saveRDS(summaries_ls, tmp_data_rds_1L_chr)

  rmd_lines_chr <- c(
    "---",
    sprintf("title: Value Catalogue Summaries - %s", config_ls$batch_id_1L_chr),
    "params:",
    sprintf("  data_rds: %s", gsub("/", "/", tmp_data_rds_1L_chr)),
    "output:",
    "  html_document:",
    "    self_contained: true",
    "    smart: false",
    "    md_extensions: -smart",
    "    theme: null",
    "    highlight: null",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)",
    "sum_ls <- readRDS(params$data_rds)",
    "make_dt <- function(tb) {",
    "  num_cols_chr <- names(tb)[vapply(tb, is.numeric, logical(1L))]",
    "  unc_cols_chr <- num_cols_chr[grepl('(uncertain|indeterminate|equivocal|inconclusive|neutral)', num_cols_chr, ignore.case = TRUE)]",
    "  neg_pat_1L_chr <- '(higher.*cost|cost.*higher|cost.*increas|worse|worsen|declin|negative|neg_|_neg|harm|dominated|(non|not|in)[ _.-]*cost[ _.-]*effective|cost[ _.-]*ineffective|non[ _.-]*ce|not[ _.-]*ce|unfavo)'",
    "  pos_pat_1L_chr <- '(lower.*cost|cost.*lower|cost.*sav|cost.*decreas|cost.*reduc|better|improv|positive|pos_|_pos|benefit|gain|dominant|cost[ _.-]*effective|favo)'",
    "  neg_cols_chr <- setdiff(num_cols_chr[grepl(neg_pat_1L_chr, num_cols_chr, ignore.case = TRUE)], unc_cols_chr)",
    "  pos_cols_chr <- setdiff(num_cols_chr[grepl(pos_pat_1L_chr, num_cols_chr, ignore.case = TRUE)], union(neg_cols_chr, unc_cols_chr))",
    "  dt_obj <- DT::datatable(",
    "    tb,",
    "    filter = 'top',",
    "    extensions = 'Buttons',",
    "    options = list(",
    "      pageLength = 25,",
    "      deferRender = TRUE,",
    "      dom = 'Bfrtip',",
    "      buttons = list('copy', 'csv', 'excel', 'colvis'),",
    "      scrollX = TRUE",
    "    ),",
    "    rownames = FALSE",
    "  )",
    "  if (length(pos_cols_chr) > 0L) {",
    "    dt_obj <- DT::formatStyle(",
    "      dt_obj,",
    "      columns = pos_cols_chr,",
    "      backgroundColor = DT::styleInterval(0, c('transparent', '#dcfce7')),",
    "      color = DT::styleInterval(0, c('#9ca3af', '#166534')),",
    "      fontWeight = DT::styleInterval(0, c('normal', '600'))",
    "    )",
    "  }",
    "  if (length(neg_cols_chr) > 0L) {",
    "    dt_obj <- DT::formatStyle(",
    "      dt_obj,",
    "      columns = neg_cols_chr,",
    "      backgroundColor = DT::styleInterval(0, c('transparent', '#fee2e2')),",
    "      color = DT::styleInterval(0, c('#9ca3af', '#991b1b')),",
    "      fontWeight = DT::styleInterval(0, c('normal', '600'))",
    "    )",
    "  }",
    "  dt_obj",
    "}",
    "```",
    "",
    "<style>",
    "body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; margin: 24px; color: #111827; }",
    ".subtitle { color: #4b5563; margin-bottom: 16px; }",
    ".tab-bar { display: flex; gap: 8px; margin-bottom: 16px; border-bottom: 1px solid #e5e7eb; padding-bottom: 8px; }",
    ".tab-btn { padding: 8px 14px; border: 1px solid #d1d5db; background: #f9fafb; border-radius: 6px; cursor: pointer; font-weight: 600; }",
    ".tab-btn.active { background: #111827; color: #ffffff; border-color: #111827; }",
    ".tab-panel { visibility: hidden; height: 0; overflow: hidden; }",
    ".tab-panel.active { visibility: visible; height: auto; overflow: visible; }",
    "</style>",
    "<p class=\"subtitle\">Costs &amp; outcomes count statistically significant changes (CI strictly outside 0) vs. uncertain; CE counts reflect CE_Classification.</p>",
    "<div class=\"tab-bar\">",
    "  <button type=\"button\" class=\"tab-btn active\" onclick=\"showTab('pf_cat', this)\">1. By PF Category</button>",
    "  <button type=\"button\" class=\"tab-btn\" onclick=\"showTab('pf_subcat', this)\">2. By PF Cat &amp; Sub-cat</button>",
    "  <button type=\"button\" class=\"tab-btn\" onclick=\"showTab('pf_interven', this)\">3. By PF Cat, Sub-cat &amp; Intervention</button>",
    "</div>",
    "",
    "<div id=\"pf_cat\" class=\"tab-panel active\">",
    "<h3>Summary by PF Category</h3>",
    "",
    "```{r dt_cat}",
    "make_dt(sum_ls$by_pf_cat)",
    "```",
    "",
    "</div>",
    "<div id=\"pf_subcat\" class=\"tab-panel\">",
    "<h3>Summary by PF Category &amp; Sub-category</h3>",
    "",
    "```{r dt_subcat}",
    "make_dt(sum_ls$by_pf_subcat)",
    "```",
    "",
    "</div>",
    "<div id=\"pf_interven\" class=\"tab-panel\">",
    "<h3>Summary by PF Category, Sub-category &amp; Intervention</h3>",
    "",
    "```{r dt_interven}",
    "make_dt(sum_ls$by_pf_subcat_intervention)",
    "```",
    "",
    "</div>",
    "<script>",
    "function showTab(tabId, btnEl) {",
    "  document.querySelectorAll('.tab-panel').forEach(function(el) { el.classList.remove('active'); });",
    "  document.querySelectorAll('.tab-btn').forEach(function(el) { el.classList.remove('active'); });",
    "  var activePanel = document.getElementById(tabId);",
    "  activePanel.classList.add('active');",
    "  btnEl.classList.add('active');",
    "  window.dispatchEvent(new Event('resize'));",
    "  if (window.jQuery && jQuery.fn.dataTable) {",
    "    jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust().draw(false);",
    "  }",
    "}",
    "</script>"
  )

  writeLines(rmd_lines_chr, tmp_rmd_1L_chr)

  rmarkdown::render(
    input             = tmp_rmd_1L_chr,
    output_file       = basename(tmp_html_1L_chr),
    output_dir        = tmp_dir_1L_chr,
    intermediates_dir = tmp_dir_1L_chr,
    knit_root_dir     = tmp_dir_1L_chr,
    quiet             = TRUE,
    envir             = new.env(parent = globalenv())
  )

  html_target_1L_chr <- file.path(
    config_ls$output_dir_1L_chr,
    paste0(config_ls$batch_id_1L_chr, "_pf_summaries_interactive.html")
  )

  copied_lgl <- file.copy(from = tmp_html_1L_chr, to = html_target_1L_chr, overwrite = TRUE)
  unlink(tmp_dir_1L_chr, recursive = TRUE, force = TRUE)

  if (!isTRUE(copied_lgl) || !file.exists(html_target_1L_chr)) {
    stop("Failed to copy interactive summary HTML to: ", html_target_1L_chr, call. = FALSE)
  }

  invisible(list(
    summaries_ls = summaries_ls,
    html_path    = html_target_1L_chr
  ))
}
write_pruned_functions_file <- function(
    retire_map_tb,
    in_file_chr              = NULL,
    out_file_chr             = NULL,
    keep_fns_chr             = character(),
    drop_leading_comments_lgl = TRUE,
    collapse_blank_lines_lgl = TRUE,
    verify_parse_lgl         = TRUE
) {
  # 1. Resolve target function names to retire
  if (is.character(retire_map_tb)) {
    target_fns_chr <- unique(stats::na.omit(retire_map_tb))
  } else {
    stopifnot(is.data.frame(retire_map_tb), "Function_Name" %in% names(retire_map_tb))
    tbl <- retire_map_tb
    if ("Status" %in% names(tbl)) {
      tbl <- dplyr::filter(tbl, .data$Status == "Unused_Candidate")
    }
    target_fns_chr <- unique(stats::na.omit(as.character(tbl$Function_Name)))
  }
  target_fns_chr <- setdiff(target_fns_chr, keep_fns_chr)
  
  if (length(target_fns_chr) == 0L) {
    stop("No functions remain to retire after applying `keep_fns_chr`.", call. = FALSE)
  }
  
  # 2. Auto-detect input file from retire_map_tb$Source_File if omitted
  if (is.null(in_file_chr)) {
    cand_files <- if (is.data.frame(retire_map_tb) && "Source_File" %in% names(retire_map_tb)) {
      unique(stats::na.omit(as.character(retire_map_tb$Source_File)))
    } else {
      character()
    }
    cand_files <- cand_files[file.exists(cand_files)]
    if (length(cand_files) == 0L) {
      stop("Provide `in_file_chr` explicitly; no existing file found in `retire_map_tb$Source_File`.", call. = FALSE)
    }
    in_file_chr <- cand_files[[1L]]
  }
  if (!file.exists(in_file_chr)) {
    stop("Input file not found: ", in_file_chr, " (getwd() = ", getwd(), ")", call. = FALSE)
  }
  
  # 3. Build default output path and block overwriting the original file
  if (is.null(out_file_chr)) {
    out_file_chr <- file.path(
      dirname(in_file_chr),
      paste0(tools::file_path_sans_ext(basename(in_file_chr)), "_clean.R")
    )
  }
  
  in_norm  <- tolower(normalizePath(in_file_chr,  winslash = "/", mustWork = TRUE))
  out_norm <- tolower(normalizePath(out_file_chr, winslash = "/", mustWork = FALSE))
  if (identical(in_norm, out_norm)) {
    stop("Refusing to overwrite `in_file_chr`. Supply a different `out_file_chr`.", call. = FALSE)
  }
  
  # 4. Parse original file directly from disk for exact top-level expression spans
  lines_chr    <- readLines(in_file_chr, warn = FALSE)
  parsed_exprs <- parse(file = in_file_chr, keep.source = TRUE)
  srcrefs      <- utils::getSrcref(parsed_exprs)
  
  drop_lgl     <- rep(FALSE, length(lines_chr))
  removed_rows <- list()
  
  for (i in seq_along(parsed_exprs)) {
    ex <- parsed_exprs[[i]]
    sr <- srcrefs[[i]]
    if (is.null(sr) || !is.call(ex) || length(ex) < 3L) next
    
    op <- if (is.symbol(ex[[1L]])) as.character(ex[[1L]]) else ""
    if (!op %in% c("<-", "=")) next
    
    lhs      <- ex[[2L]]
    rhs      <- ex[[3L]]
    rhs_head <- if (is.call(rhs) && is.symbol(rhs[[1L]])) as.character(rhs[[1L]]) else ""
    if (!is.symbol(lhs) || !identical(rhs_head, "function")) next
    
    fn_nm <- as.character(lhs)
    if (!fn_nm %in% target_fns_chr) next
    
    sr_int   <- as.integer(sr)
    start_ln <- sr_int[[1L]]
    end_ln   <- sr_int[[3L]]
    
    # Optionally include contiguous doc comments directly above the function (preserving section banners)
    if (isTRUE(drop_leading_comments_lgl) && start_ln > 1L) {
      prev_ln <- start_ln - 1L
      while (prev_ln >= 1L) {
        txt               <- lines_chr[[prev_ln]]
        is_comment        <- grepl("^\\s*#", txt)
        is_section_banner <- grepl("^\\s*#\\s*[=\\-]{4,}|#{4,}\\s*$", txt)
        if (!is_comment || is_section_banner) break
        start_ln <- prev_ln
        prev_ln  <- prev_ln - 1L
      }
    }
    
    drop_lgl[start_ln:end_ln] <- TRUE
    removed_rows[[length(removed_rows) + 1L]] <- tibble::tibble(
      Function_Name = fn_nm,
      Line_Start    = start_ln,
      Line_End      = end_ln,
      Lines_Removed = end_ln - start_ln + 1L
    )
  }
  
  removed_tb    <- dplyr::bind_rows(removed_rows)
  found_fns_chr <- if (nrow(removed_tb) > 0L) unique(removed_tb$Function_Name) else character()
  not_found_chr <- setdiff(target_fns_chr, found_fns_chr)
  
  # 5. Filter lines and tidy excess blank-line runs
  kept_lines_chr <- lines_chr[!drop_lgl]
  if (isTRUE(collapse_blank_lines_lgl) && length(kept_lines_chr) > 2L) {
    is_blank       <- !nzchar(trimws(kept_lines_chr))
    keep_blank_lgl <- rep(TRUE, length(kept_lines_chr))
    blank_run      <- 0L
    for (k in seq_along(kept_lines_chr)) {
      if (is_blank[[k]]) {
        blank_run <- blank_run + 1L
        if (blank_run > 2L) keep_blank_lgl[[k]] <- FALSE
      } else {
        blank_run <- 0L
      }
    }
    kept_lines_chr <- kept_lines_chr[keep_blank_lgl]
  }
  
  # 6. Write clean file and verify valid R syntax
  out_dir <- dirname(out_file_chr)
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }
  writeLines(kept_lines_chr, con = out_file_chr, useBytes = FALSE)
  
  if (isTRUE(verify_parse_lgl)) {
    parse(file = out_file_chr)
  }
  
  message(sprintf(
    "Wrote %s: removed %d function(s) (%d -> %d lines; -%d lines). Original untouched: %s",
    out_file_chr,
    nrow(removed_tb),
    length(lines_chr),
    length(kept_lines_chr),
    length(lines_chr) - length(kept_lines_chr),
    in_file_chr
  ))
  if (length(not_found_chr) > 0L) {
    message(
      "Note: ", length(not_found_chr),
      " target function(s) not defined in `in_file_chr` (likely sourced interactively or from another file): ",
      paste(not_found_chr, collapse = ", ")
    )
  }
  
  list(
    in_file_chr      = in_file_chr,
    out_file_chr     = out_file_chr,
    removed_tb       = removed_tb,
    not_found_chr    = not_found_chr,
    lines_before_int = length(lines_chr),
    lines_after_int  = length(kept_lines_chr)
  )
}
write_rds_bundle <- function(obj_ls, rds_path_1L) {
  dir.create(dirname(rds_path_1L), recursive = TRUE, showWarnings = FALSE)
  saveRDS(obj_ls, rds_path_1L)
  invisible(rds_path_1L)
}
write_rendered_interventions_menu <- function(fmt_1L, ext_1L, rmd_1L = rmd_path_1L, dir_1L = out_dir_1L,
                                              date_str_1L = report_date_1L, font_name_1L = font_1L) {
  out_file_1L <- file.path(dir_1L, paste0("eag_intervention_menu.", ext_1L))
  tryCatch({
    rmarkdown::render(
      input         = rmd_1L,
      output_format = fmt_1L,
      output_file   = out_file_1L,
      quiet         = TRUE
    )
    if (identical(ext_1L, "docx")) {
      transform_word_toc(out_file_1L, date_str_1L = date_str_1L, font_1L = font_name_1L)
    }
    cat("Rendered", toupper(ext_1L), "successfully:", out_file_1L, "\n")
  }, error = function(e) {
    cat("Failed to render", toupper(ext_1L), ":", conditionMessage(e), "\n")
  })
}
write_vc_pipeline_outputs <- function(classified_tb, summary_tb, config_ls) {
  dir.create(config_ls$output_dir_1L_chr, showWarnings = FALSE, recursive = TRUE)

  export_tb <- make_export_catalogue_tb(classified_tb)

  prefix_path_1L_chr <- file.path(
    config_ls$output_dir_1L_chr,
    paste0(config_ls$export_prefix_1L_chr, "_", config_ls$batch_id_1L_chr)
  )
  readr::write_csv(export_tb, paste0(prefix_path_1L_chr, ".csv"))
  saveRDS(export_tb, paste0(prefix_path_1L_chr, ".rds"))
  readr::write_csv(summary_tb, paste0(prefix_path_1L_chr, "_summary.csv"))

  report_tb <- make_styled_html_tb(classified_tb)
  hidden_idx_vec <- which(names(report_tb) %in% c(".cost_shade", ".out_shade", ".ce_shade")) - 1L

  col_defs_ls <- list()
  if (length(hidden_idx_vec) > 0L) {
    col_defs_ls <- list(list(visible = FALSE, targets = hidden_idx_vec))
  }

  dt_widget <- DT::datatable(
    report_tb,
    filter = "top",
    extensions = "Buttons",
    options = list(
      pageLength = 25,
      dom = "Bfrtip",
      buttons = list("copy", "csv", "excel", "colvis"),
      scrollX = TRUE,
      columnDefs = col_defs_ls
    ),
    rownames = FALSE
  ) %>%
    DT::formatStyle(
      "Cost",
      valueColumns = ".cost_shade",
      backgroundColor = DT::styleEqual(c("green_high", "red_high", "none"), c("#bbf7d0", "#fecaca", NA)),
      color = DT::styleEqual(c("green_high", "red_high", "none"), c("#14532d", "#7f1d1d", NA)),
      fontWeight = DT::styleEqual(c("green_high", "red_high", "none"), c("600", "600", "400"))
    ) %>%
    DT::formatStyle(
      "Outcome",
      valueColumns = ".out_shade",
      backgroundColor = DT::styleEqual(c("green_high", "red_high", "none"), c("#bbf7d0", "#fecaca", NA)),
      color = DT::styleEqual(c("green_high", "red_high", "none"), c("#14532d", "#7f1d1d", NA)),
      fontWeight = DT::styleEqual(c("green_high", "red_high", "none"), c("600", "600", "400"))
    ) %>%
    DT::formatStyle(
      "Cost_Effectiveness_Result",
      valueColumns = ".ce_shade",
      backgroundColor = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("#bbf7d0", "#dcfce7", "#fecaca", "#fee2e2", NA)
      ),
      color = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("#14532d", "#166534", "#7f1d1d", "#991b1b", NA)
      ),
      fontWeight = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("700", "600", "700", "500", "400")
      )
    )

  html_path_1L_chr <- file.path(
    config_ls$output_dir_1L_chr,
    paste0(config_ls$batch_id_1L_chr, "_", config_ls$html_file_name_1L_chr)
  )

  tmp_html_1L_chr <- tempfile(pattern = "vc_report_", fileext = ".html")
  htmlwidgets::saveWidget(
    widget        = dt_widget,
    file          = tmp_html_1L_chr,
    selfcontained = TRUE
  )

  copied_lgl <- file.copy(from = tmp_html_1L_chr, to = html_path_1L_chr, overwrite = TRUE)
  unlink(tmp_html_1L_chr, force = TRUE)

  if (!isTRUE(copied_lgl) || !file.exists(html_path_1L_chr)) {
    stop("Failed to copy HTML report to: ", html_path_1L_chr, call. = FALSE)
  }

  pf_summaries_out_ls <- write_pf_summaries_outputs(
    classified_tb = classified_tb,
    config_ls     = config_ls
  )

  invisible(structure(
    html_path_1L_chr,
    pf_summaries_html_path = pf_summaries_out_ls$html_path,
    pf_summaries_ls        = pf_summaries_out_ls$summaries_ls
  ))
}
write_visual_compare_html <- function(
    visual_compare_tb,
    file_path_chr = "visual_compare_interactive.html",
    target_currency_chr = "AUD",
    target_price_year_int = 2024L,
    open_browser_lgl = TRUE
) {
  vc_dt <- make_visual_compare_dt(
    visual_compare_tb     = visual_compare_tb,
    include_guide_lgl     = TRUE,
    target_currency_chr   = target_currency_chr,
    target_price_year_int = target_price_year_int
  )
  
  out_dir <- dirname(file_path_chr)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  # Save inside target directory so pandoc self-contained bundling works cleanly on nested paths
  old_wd <- setwd(out_dir)
  on.exit(setwd(old_wd), add = TRUE)
  
  htmlwidgets::saveWidget(
    widget        = vc_dt,
    file          = basename(file_path_chr),
    selfcontained = TRUE,
    title         = sprintf("HE Extraction & Harmonisation Visual QA (%d %s)", target_price_year_int, target_currency_chr)
  )
  
  full_path <- normalizePath(basename(file_path_chr), mustWork = FALSE)
  message("Saved standalone interactive QA report to: ", full_path)
  if (isTRUE(open_browser_lgl)) utils::browseURL(full_path)
  invisible(full_path)
}
