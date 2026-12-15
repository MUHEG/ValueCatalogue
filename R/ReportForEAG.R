# ==============================================================================
# 1. Helper & Normalization Functions (ready4fun Style)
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

transform_to_sentence_cap <- function(x) {
  ifelse(
    nzchar(x),
    paste0(stringr::str_to_upper(stringr::str_sub(x, 1L, 1L)), stringr::str_sub(x, 2L)),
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

transform_to_norm_pf_cat_chr <- function(vec, target_pf_cats_chr = character()) {
  target_clean_chr <- unique(stringr::str_squish(as.character(target_pf_cats_chr)))
  target_clean_chr <- target_clean_chr[!is.na(target_clean_chr) & nzchar(target_clean_chr)]
  target_low_chr   <- stringr::str_to_lower(target_clean_chr)
  target_sing_chr  <- stringr::str_remove(target_low_chr, "s$")
  
  vapply(as.character(vec), function(val) {
    s <- stringr::str_squish(val)
    s_low <- stringr::str_to_lower(s)
    
    if (is.na(s) || !nzchar(s) ||
        s_low %in% c("na", "other", "other multi", "other muti", "unspecified", "general / unspecified", "none", "none / na")) {
      return("Other")
    }
    if (s_low == "support and rehabilitation services (individual)") {
      return("Support and Rehabilitation Services")
    }
    
    if (length(target_clean_chr) > 0L) {
      # 1. Exact case-insensitive match
      exact_idx <- match(s_low, target_low_chr)
      if (!is.na(exact_idx)) return(target_clean_chr[exact_idx])
      
      # 2. Singular / plural match (e.g., "Clinical Community Treatment Team" -> "... Teams")
      sing_idx <- match(stringr::str_remove(s_low, "s$"), target_sing_chr)
      if (!is.na(sing_idx)) return(target_clean_chr[sing_idx])
      
      # 3. SPT abbreviation -> matching Psychological Therapies chapter in menu
      if (s_low == "spt") {
        spt_hits <- which(stringr::str_detect(target_low_chr, "^(structured\\s+)?psychological\\s+therap"))
        if (length(spt_hits) > 0L) return(target_clean_chr[spt_hits[1L]])
      }
      
      # 4. Consultation Liaison -> Care Coordination and Liaison Consultation
      if (s_low %in% c("consultation liaison", "consultation-liaison")) {
        cl_hits <- which(stringr::str_detect(target_low_chr, "\\bliaison\\b"))
        if (length(cl_hits) > 0L) return(target_clean_chr[cl_hits[1L]])
      }
    }
    
    s
  }, character(1L), USE.NAMES = FALSE)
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

transform_to_clean_single_desc <- function(desc_chr, extra_prefixes_chr = character()) {
  desc_chr %>%
    transform_to_strip_leading_arm_num() %>%
    transform_to_strip_category_prefix(extra_prefixes_chr = extra_prefixes_chr) %>%
    transform_to_strip_leading_arm_num()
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

get_menu_tokens_chr <- function(vec) {
  toks <- unlist(stringr::str_split(as.character(vec), "\\s*[|,]\\s*"))
  toks <- stringr::str_remove(toks, stringr::regex("^\\s*(mixed|miced):\\s*", ignore_case = TRUE))
  toks <- stringr::str_squish(toks)
  sort(unique(toks[!is.na(toks) & nzchar(toks) & !toks %in% c("Unspecified", "General / Unspecified", "General / None", "NA")]))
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

# ==============================================================================
# 2. Join Detailed Descriptions from Australian & International Classifications
# ==============================================================================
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

# ==============================================================================
# 3. Build CE Menu Strata & Effectiveness Distribution, Then Integrate
# ==============================================================================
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
      Variation_Features = detect_varying_features_1L(
        dplyr::pick(dplyr::all_of(pick_cols_chr)),
        valid_feature_cols_chr
      ),
      Evidence_Sources   = make_summary_of_extra_col(.data[[".source_val"]]),
      Eff_Interventions  = make_summary_of_extra_col(.data[[".desc_val"]], sep_1L = " || "),
      .groups            = "drop"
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

# ==============================================================================
# 4. Codebook Parser & Word/Render Helpers
# ==============================================================================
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

# transform_word_toc <- function(docx_1L, date_str_1L, font_1L = "Arial") {
#   doc <- officer::read_docx(docx_1L)
#   transform_strip_word_numpr(doc[["package_dir"]])
#   doc <- tryCatch(
#     officer::cursor_reach(doc, keyword = date_str_1L),
#     error = function(e) officer::cursor_begin(doc)
#   )
#   doc <- officer::body_add_break(doc)
#   doc <- officer::body_add_fpar(
#     doc,
#     officer::fpar(
#       officer::ftext(
#         "Table of Contents",
#         prop = officer::fp_text(bold = TRUE, font.size = 16, font.family = font_1L, color = "#1E293B")
#       )
#     )
#   )
#   doc <- officer::body_add_toc(doc, level = 1L)
#   doc <- officer::body_add_break(doc)
#   print(doc, target = docx_1L)
# }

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

# ==============================================================================
# 5. Execute Data Preparation, Integration, Codebook Lookup & Rendering
# ==============================================================================
source_hq_tb <- if (exists("classified_pooled_hq_coded_tb")) {
  classified_pooled_hq_coded_tb
} else {
  classified_pooled_hq_tb
}

aus_ic_obj         <- if (exists("aus_classifications_tb")) aus_classifications_tb else NULL
intl_ic_obj        <- if (exists("int_classifications_tb")) int_classifications_tb else NULL
eff_source_obj     <- if (exists("effectiveness_tb")) effectiveness_tb else NULL

source_hq_clean_tb <- transform_to_clean_menu_tb(source_hq_tb)
source_hq_desc_tb  <- add_intervention_descriptions_tb(source_hq_clean_tb, aus_ic_tb = aus_ic_obj, intl_ic_tb = intl_ic_obj)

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

ce_only_menu_tb <- make_intervention_menu_tb(source_hq_desc_tb, col_map_ls, expand_pf_tokens_1L_lgl = TRUE)
eag_menu_tb     <- add_effectiveness_to_menu_tb(ce_only_menu_tb, eff_source_obj)

# Parse Codebook & Match Active Base Codes Across Integrated Menu
codebook_file_1L  <- file.path(path_to_input_1L_chr, "Note_and_Codes_FINAL.xlsx")
codebook_sheet_1L <- "Notes & Codes"

full_codebook_tb <- transform_to_parse_codebook(codebook_file_1L, codebook_sheet_1L)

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
  dplyr::mutate(
    Code_Norm = stringr::str_to_upper(stringr::str_replace_all(.data[["Code"]], "[-_]+", " "))
  )

known_norm_codes_chr <- unique(c(full_codebook_tb[["Code_Norm"]], supplemental_defs_tb[["Code_Norm"]]))

raw_intv_type_vec   <- c(
  if (!is.na(col_map_ls[["intv_type"]])) source_hq_desc_tb[[col_map_ls[["intv_type"]]]] else character(),
  eag_menu_tb[["Intervention_Type"]]
)
intv_type_codes_chr <- sort(unique(c("Mixed", get_base_menu_codes_chr(raw_intv_type_vec, known_norm_codes_chr))))

active_base_tb <- tibble::tibble(
  Domain = c(
    rep("Intervention Type", length(intv_type_codes_chr)),
    rep("Disorder",          length(get_base_menu_codes_chr(eag_menu_tb[["Disorder"]],   known_norm_codes_chr))),
    rep("Severity",          length(get_base_menu_codes_chr(eag_menu_tb[["Severity"]],   known_norm_codes_chr))),
    rep("Population",        length(get_base_menu_codes_chr(eag_menu_tb[["Population"]], known_norm_codes_chr)))
  ),
  Code = c(
    intv_type_codes_chr,
    get_base_menu_codes_chr(eag_menu_tb[["Disorder"]],   known_norm_codes_chr),
    get_base_menu_codes_chr(eag_menu_tb[["Severity"]],   known_norm_codes_chr),
    get_base_menu_codes_chr(eag_menu_tb[["Population"]], known_norm_codes_chr)
  )
) %>%
  dplyr::mutate(
    Code_Norm = stringr::str_to_upper(stringr::str_replace_all(.data[["Code"]], "[-_]+", " "))
  )

excel_any_domain_tb <- full_codebook_tb %>%
  dplyr::distinct(.data[["Code_Norm"]], .keep_all = TRUE) %>%
  dplyr::select("Code_Norm", Excel_Code_Any = "Code", Excel_Label_Any = "Label")

active_codebook_tb <- active_base_tb %>%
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

cat("=== Unmapped Codebook Entries Remaining:", sum(stringr::str_starts(active_codebook_tb[["Label"]], "—")), "===\n")

# ==============================================================================
# 6. Save RDS Inputs, Build Landscape Word Reference & Render PDF, Word, HTML
# ==============================================================================
out_dir_1L     <- cfg_pooled_hq_ls[["output_dir_1L_chr"]]
menu_rds_1L    <- file.path(out_dir_1L, "eag_intervention_menu_data.rds")
cb_rds_1L      <- file.path(out_dir_1L, "eag_codebook_lookup.rds")
ref_docx_1L    <- file.path(out_dir_1L, "eag_landscape_ref.docx")
report_date_1L <- format(Sys.Date(), "%d %B %Y")

saveRDS(eag_menu_tb, menu_rds_1L)
saveRDS(active_codebook_tb, cb_rds_1L)
make_landscape_ref_docx(ref_docx_1L)

# ==============================================================================
# Write Clean R Markdown Template (Non-Recursive Heading Lookup) & Render
# ==============================================================================
rmd_path_1L <- file.path(out_dir_1L, "eag_intervention_menu.Rmd")
font_1L     <- if (.Platform[["OS.type"]] == "windows") "Arial" else "Helvetica"

rmd_lines_chr <- c(
  "---",
  "title: \"A menu of candidate services and supports for review at Meeting 1 of the Value in Mind Expert Advisory Group\"",
  sprintf("date: \"%s\"", report_date_1L),
  "output:",
  "  pdf_document:",
  "    toc: true",
  "    toc_depth: 1",
  "    number_sections: false",
  "    latex_engine: xelatex",
  "  word_document:",
  "    toc: false",
  "    number_sections: false",
  sprintf("    reference_docx: \"%s\"", gsub("\\\\", "/", ref_docx_1L)),
  "  html_document:",
  "    toc: true",
  "    toc_float: true",
  "    toc_depth: 1",
  "    number_sections: false",
  "    self_contained: true",
  "geometry: \"a4paper,landscape,margin=12mm\"",
  sprintf("mainfont: \"%s\"", font_1L),
  sprintf("sansfont: \"%s\"", font_1L),
  "header-includes:",
  "  - \\let\\oldtableofcontents\\tableofcontents",
  "  - \\renewcommand{\\tableofcontents}{\\clearpage\\oldtableofcontents\\clearpage}",
  "---",
  "",
  "```{r setup, include=FALSE}",
  "knitr::opts_chunk[['set']](echo = FALSE, message = FALSE, warning = FALSE)",
  "library(dplyr)",
  "library(stringr)",
  "library(flextable)",
  "library(officer)",
  "",
  sprintf("menu_tb     <- readRDS('%s')", gsub("\\\\", "/", menu_rds_1L)),
  sprintf("codebook_tb <- readRDS('%s')", gsub("\\\\", "/", cb_rds_1L)),
  "",
  "unique_aus_n  <- dplyr::coalesce(attr(menu_tb, 'unique_aus_total'),  sum(menu_tb[['Aus_Total']]))",
  "unique_intl_n <- dplyr::coalesce(attr(menu_tb, 'unique_intl_total'), sum(menu_tb[['Intl_Total']]))",
  "unique_eff_n  <- dplyr::coalesce(attr(menu_tb, 'unique_eff_total'),  sum(menu_tb[['Eff_Total']]))",
  "",
  "flextable::set_flextable_defaults(",
  sprintf("  font.family = '%s',", font_1L),
  "  font.size = 7.5,",
  "  padding.top = 3,",
  "  padding.bottom = 3,",
  "  padding.left = 3.5,",
  "  padding.right = 3.5,",
  "  border.color = '#CBD5E1'",
  ")",
  "",
  "transform_to_strip_trailing_plus <- function(x) {",
  "  dplyr::if_else(stringr::str_ends(x, stringr::fixed('+')), stringr::str_sub(x, 1L, -2L), x)",
  "}",
  "",
  "transform_to_sentence_cap <- function(x) {",
  "  ifelse(nzchar(x), paste0(stringr::str_to_upper(stringr::str_sub(x, 1L, 1L)), stringr::str_sub(x, 2L)), x)",
  "}",
  "",
  "transform_to_escaped_md <- function(x) {",
  "  currency_1L <- intToUtf8(36L)",
  "  stringr::str_replace_all(x, stringr::fixed(currency_1L), paste0('\\\\', currency_1L))",
  "}",
  "",
  "make_alpha_footnote_labels_chr <- function(n_int) {",
  "  if (n_int <= 0L) return(character(0L))",
  "  vapply(seq_len(n_int), function(idx) {",
  "    k <- idx",
  "    chars <- character(0L)",
  "    while (k > 0L) {",
  "      rem <- (k - 1L) %% 26L",
  "      chars <- c(letters[rem + 1L], chars)",
  "      k <- (k - 1L) %/% 26L",
  "    }",
  "    paste0(chars, collapse = '')",
  "  }, character(1L))",
  "}",
  "",
  "get_intv_type_heading_chr <- function(intv_type_1L, cb_tb) {",
  "  if (is.na(intv_type_1L) || intv_type_1L %in% c('General / Unspecified', 'General / None', 'Unspecified', '')) {",
  "    return('General / Unspecified Intervention Type')",
  "  }",
  "  if (stringr::str_to_lower(intv_type_1L) == 'mixed') {",
  "    return('Mixed')",
  "  }",
  "  if (is.null(cb_tb) || nrow(cb_tb) == 0L) return(intv_type_1L)",
  "",
  "  sub_cb <- dplyr::filter(cb_tb, .data[['Domain']] == 'Intervention Type') %>%",
  "    dplyr::mutate(Code_Norm = stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(.data[['Code']]), '[-_]+', ' ')))",
  "",
  "  lookup_single_code_1L <- function(code_1L) {",
  "    has_plus <- stringr::str_ends(code_1L, stringr::fixed('+'))",
  "    norm_q   <- stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(code_1L), '[-_]+', ' '))",
  "    hit_idx  <- match(norm_q, sub_cb[['Code_Norm']])",
  "    if (!is.na(hit_idx) && !stringr::str_starts(sub_cb[['Label']][hit_idx], '—')) {",
  "      lbl <- transform_to_sentence_cap(sub_cb[['Label']][hit_idx])",
  "      if (has_plus) lbl <- paste0(lbl, ' (plus additional components)')",
  "      return(lbl)",
  "    }",
  "    NA_character_",
  "  }",
  "",
  "  direct_hit_1L <- lookup_single_code_1L(intv_type_1L)",
  "  if (!is.na(direct_hit_1L)) return(direct_hit_1L)",
  "",
  "  parts <- unlist(stringr::str_split(intv_type_1L, '\\\\s*[|]\\\\s*|\\\\s+'))",
  "  parts <- parts[!is.na(parts) & nzchar(parts) & !stringr::str_to_upper(parts) %in% c('NA', 'NONE', 'TBD')]",
  "  if (length(parts) == 0L) return(intv_type_1L)",
  "",
  "  if (length(parts) > 1L) {",
  "    base_p <- stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(parts), '[-_]+', ' '))",
  "    plus_p <- stringr::str_ends(parts, stringr::fixed('+'))",
  "    uniq_b <- unique(base_p)",
  "    parts  <- vapply(uniq_b, function(bk) {",
  "      idx <- which(base_p == bk)",
  "      if (any(plus_p[idx])) parts[idx[plus_p[idx]][1L]] else parts[idx[1L]]",
  "    }, character(1L), USE.NAMES = FALSE)",
  "  }",
  "",
  "  if (length(parts) == 1L) {",
  "    single_hit_1L <- lookup_single_code_1L(parts[1L])",
  "    return(if (!is.na(single_hit_1L)) single_hit_1L else parts[1L])",
  "  }",
  "",
  "  part_hits_chr <- vapply(parts, lookup_single_code_1L, character(1L), USE.NAMES = FALSE)",
  "  if (all(!is.na(part_hits_chr))) {",
  "    return(transform_to_sentence_cap(paste(unique(part_hits_chr), collapse = ' + ')))",
  "  }",
  "",
  "  paste(parts, collapse = ' | ')",
  "}",
  "",
  "make_intv_type_menu_ft <- function(sub_tb, fn_labels_chr) {",
  "  disp_tb <- sub_tb %>%",
  "    dplyr::transmute(",
  "      Category    = sprintf('%s (%s)', .data[['Intervention']], fn_labels_chr),",
  "      Disorder    = .data[['Disorder']],",
  "      Severity    = .data[['Severity']],",
  "      Population  = .data[['Population']],",
  "      Aus_CE      = .data[['Aus_CE_Str']],",
  "      Aus_Not_CE  = .data[['Aus_Not_CE_Str']],",
  "      Aus_Unc     = .data[['Aus_Unc_Str']],",
  "      Intl_CE     = .data[['Intl_CE_Str']],",
  "      Intl_Not_CE = .data[['Intl_Not_CE_Str']],",
  "      Intl_Unc    = .data[['Intl_Unc_Str']],",
  "      Effective   = .data[['Effective_Overall']],",
  "      Variation   = .data[['Variation_Features']],",
  "      Nominated   = .data[['Nominated']]",
  "    )",
  "",
  "  ft <- flextable::flextable(disp_tb) %>%",
  "    flextable::set_header_labels(",
  "      Aus_CE      = 'CE',",
  "      Aus_Not_CE  = 'Not CE',",
  "      Aus_Unc     = 'Uncertain',",
  "      Intl_CE     = 'CE',",
  "      Intl_Not_CE = 'Not CE',",
  "      Intl_Unc    = 'Uncertain',",
  "      Effective   = 'Effective',",
  "      Variation   = 'Variation by Feature',",
  "      Nominated   = 'Nominated'",
  "    ) %>%",
  "    flextable::add_header_row(",
  "      values = c('Category & Target Population Hierarchy', 'Australian Economic Evaluations', 'International Economic Evaluations', 'Effectiveness & Nomination'),",
  "      colwidths = c(4L, 3L, 3L, 3L)",
  "    ) %>%",
  "    flextable::theme_box() %>%",
  "    flextable::bg(part = 'header', bg = '#1E293B') %>%",
  "    flextable::color(part = 'header', color = '#FFFFFF') %>%",
  "    flextable::bold(part = 'header', bold = TRUE) %>%",
  "    flextable::align(j = 1:4, align = 'left', part = 'all') %>%",
  "    flextable::align(j = 5:13, align = 'center', part = 'all') %>%",
  "    flextable::align(j = 12, align = 'left', part = 'body') %>%",
  "    flextable::merge_v(j = c('Category', 'Disorder')) %>%",
  "    flextable::valign(j = 1:2, valign = 'top', part = 'body')",
  "",
  "  widths_num <- c(1.30, 0.90, 0.78, 0.88, 0.65, 0.67, 0.74, 0.65, 0.67, 0.74, 0.86, 1.16, 0.65)",
  "  for (idx in seq_along(widths_num)) {",
  "    ft <- flextable::width(ft, j = idx, width = widths_num[idx])",
  "  }",
  "",
  "  assessed_rows <- which(sub_tb[['Aus_Already_Assessed']])",
  "  if (length(assessed_rows) > 0L) {",
  "    ft <- ft %>%",
  "      flextable::bg(i = assessed_rows, j = 1:4, bg = '#E2E8F0', part = 'body') %>%",
  "      flextable::color(i = assessed_rows, j = 1:4, color = '#475569', part = 'body')",
  "  }",
  "",
  "  aus_ce_pos   <- which(sub_tb[['Aus_CE_N']] > 0L)",
  "  intl_ce_pos  <- which(sub_tb[['Intl_CE_N']] > 0L)",
  "  aus_nce_pos  <- which(sub_tb[['Aus_Not_CE_N']] > 0L)",
  "  intl_nce_pos <- which(sub_tb[['Intl_Not_CE_N']] > 0L)",
  "  aus_unc_pos  <- which(sub_tb[['Aus_Unc_N']] > 0L)",
  "  intl_unc_pos <- which(sub_tb[['Intl_Unc_N']] > 0L)",
  "",
  "  if (length(aus_ce_pos) > 0L)   ft <- ft %>% flextable::bg(i = aus_ce_pos,   j = 5,  bg = '#D1FAE5') %>% flextable::color(i = aus_ce_pos,   j = 5,  color = '#065F46') %>% flextable::bold(i = aus_ce_pos,   j = 5)",
  "  if (length(intl_ce_pos) > 0L)  ft <- ft %>% flextable::bg(i = intl_ce_pos,  j = 8,  bg = '#D1FAE5') %>% flextable::color(i = intl_ce_pos,  j = 8,  color = '#065F46') %>% flextable::bold(i = intl_ce_pos,  j = 8)",
  "  if (length(aus_nce_pos) > 0L)  ft <- ft %>% flextable::bg(i = aus_nce_pos,  j = 6,  bg = '#FEE2E2') %>% flextable::color(i = aus_nce_pos,  j = 6,  color = '#991B1B') %>% flextable::bold(i = aus_nce_pos,  j = 6)",
  "  if (length(intl_nce_pos) > 0L) ft <- ft %>% flextable::bg(i = intl_nce_pos, j = 9,  bg = '#FEE2E2') %>% flextable::color(i = intl_nce_pos, j = 9,  color = '#991B1B') %>% flextable::bold(i = intl_nce_pos, j = 9)",
  "  if (length(aus_unc_pos) > 0L)  ft <- ft %>% flextable::bg(i = aus_unc_pos,  j = 7,  bg = '#FEF3C7') %>% flextable::color(i = aus_unc_pos,  j = 7,  color = '#92400E')",
  "  if (length(intl_unc_pos) > 0L) ft <- ft %>% flextable::bg(i = intl_unc_pos, j = 10, bg = '#FEF3C7') %>% flextable::color(i = intl_unc_pos, j = 10, color = '#92400E')",
  "",
  "  eff_low <- stringr::str_to_lower(sub_tb[['Effective_Overall']])",
  "  nom_low <- stringr::str_to_lower(sub_tb[['Nominated']])",
  "",
  "  eff_pos <- which(eff_low == 'yes')",
  "  eff_neg <- which(eff_low == 'no')",
  "  eff_unc <- which(eff_low == 'uncertain')",
  "  eff_var <- which(eff_low == 'varies by feature')",
  "  nom_yes <- which(stringr::str_detect(nom_low, '^yes\\\\b|nominated|true|1'))",
  "",
  "  if (length(eff_pos) > 0L) ft <- ft %>% flextable::bg(i = eff_pos, j = 11, bg = '#D1FAE5') %>% flextable::color(i = eff_pos, j = 11, color = '#065F46') %>% flextable::bold(i = eff_pos, j = 11)",
  "  if (length(eff_neg) > 0L) ft <- ft %>% flextable::bg(i = eff_neg, j = 11, bg = '#FEE2E2') %>% flextable::color(i = eff_neg, j = 11, color = '#991B1B') %>% flextable::bold(i = eff_neg, j = 11)",
  "  if (length(eff_unc) > 0L) ft <- ft %>% flextable::bg(i = eff_unc, j = 11, bg = '#FEF3C7') %>% flextable::color(i = eff_unc, j = 11, color = '#92400E')",
  "  if (length(eff_var) > 0L) ft <- ft %>% flextable::bg(i = eff_var, j = 11, bg = '#E0E7FF') %>% flextable::color(i = eff_var, j = 11, color = '#3730A3') %>% flextable::bold(i = eff_var, j = 11)",
  "  if (length(nom_yes) > 0L) ft <- ft %>% flextable::bg(i = nom_yes, j = 13, bg = '#DBEAFE') %>% flextable::color(i = nom_yes, j = 13, color = '#1E40AF') %>% flextable::bold(i = nom_yes, j = 13)",
  "",
  "  for (col_idx in 5:13) {",
  "    zero_rows <- which(disp_tb[[col_idx]] %in% c('0 (0%)', '—'))",
  "    if (length(zero_rows) > 0L) {",
  "      ft <- flextable::color(ft, i = zero_rows, j = col_idx, color = '#94A3B8', part = 'body')",
  "    }",
  "  }",
  "",
  "  ft",
  "}",
  "",
  "write_row_interventions_note <- function(sub_tb, fn_labels_chr) {",
  "  cat('\\n\\n**Note — Included services and supports;**\\n\\n')",
  "  for (r_idx in seq_len(nrow(sub_tb))) {",
  "    raw_desc_1L <- sub_tb[['Specific_Interventions']][r_idx]",
  "    if (is.na(raw_desc_1L) || raw_desc_1L == '—') {",
  "      desc_clean_1L <- 'No detailed intervention description recorded.'",
  "    } else {",
  "      items_chr     <- unlist(stringr::str_split(raw_desc_1L, stringr::fixed(' || ')))",
  "      desc_clean_1L <- transform_to_escaped_md(paste(items_chr, collapse = '; '))",
  "    }",
  "    cat(sprintf('**(%s)** %s\\n\\n', fn_labels_chr[r_idx], desc_clean_1L))",
  "  }",
  "}",
  "```",
  "",
  "# Guide & Abbreviations",
  "",
  "## How to Read This Intervention Menu",
  "",
  "This menu integrates **`r unique_aus_n` Australian** and **`r unique_intl_n` International** **high-quality (`Quality = H`)** non-pharmacological, non-neuromodulation economic evaluation comparisons with **`r unique_eff_n` effectiveness evidence syntheses**, organised by **Chapter (PF Category) > Subsection (Intervention Type) > Category > Disorder > Severity > Population (Age Group)** (`r nrow(menu_tb)` chapter-stratum rows across `r dplyr::n_distinct(menu_tb[['PF_Category']])` Planning Framework categories). Cost-effectiveness cells report `n (%)` within each cohort and row; strata represented only in the effectiveness evidence base display `—` for cost-effectiveness results.",
  "",
  "**Grouping & Multi-Category Rules:**",
  "",
  "* **Multi-Category Assignment:** Comparisons spanning multiple Planning Framework categories appear under **every** applicable PF Category chapter so each service chapter captures all relevant evidence.",
  "* **Mixed Intervention Types:** Within each PF Category chapter, all multi-component `Mixed:` intervention combinations are consolidated into a single **Mixed** subsection.",
  "* **Effectiveness Synthesis:** Where 100% of effectiveness records for a stratum share a single outcome (`Yes`, `No`, or `Uncertain`), that value is shown in **Effective**; where outcomes differ within the stratum (`Varies by feature`), **Variation by Feature** identifies which delivery or population attributes account for the difference.",
  "* **Table Footnotes:** Each table row carries an alphabetical label `(a)`, `(b)`, … in the **Category** column keyed to the **Note — Included services and supports;** list directly beneath the table.",
  "",
  "```{r legend-table}",
  "legend_tb <- tibble::tibble(",
  "  `Visual Encoding` = c(",
  "    'White descriptor row (Unshaded)',",
  "    'Slate-grey descriptor row (Shaded)',",
  "    'Green result cell',",
  "    'Red result cell',",
  "    'Amber result cell',",
  "    'Indigo result cell'",
  "  ),",
  "  `Interpretation for EAG Assessment Priority` = c(",
  "    'Active candidate: 0 high-quality Australian economic evaluations identified for this stratum.',",
  "    'Already assessed in Australia: >= 1 high-quality Australian comparison exists (lower priority for de novo Australian assessment).',",
  "    'Positive finding: Cost-effective (CE / Marginally CE) or 100% clinically effective (Yes).',",
  "    'Negative finding: Not cost-effective (Not CE) or 100% not clinically effective (No).',",
  "    'Uncertain finding: Statistically uncertain ICER/net benefit or 100% uncertain clinical effectiveness.',",
  "    'Varies by feature: Clinical effectiveness varies across delivery modality, delivery arrangement, deliverer, or population subgroup.'",
  "  )",
  ")",
  "",
  "flextable::flextable(legend_tb) %>%",
  "  flextable::theme_box() %>%",
  "  flextable::bg(part = 'header', bg = '#1E293B') %>%",
  "  flextable::color(part = 'header', color = '#FFFFFF') %>%",
  "  flextable::bold(part = 'header') %>%",
  "  flextable::bg(i = 1, j = 1, bg = '#FFFFFF') %>%",
  "  flextable::bg(i = 2, j = 1, bg = '#E2E8F0') %>% flextable::color(i = 2, j = 1, color = '#475569') %>%",
  "  flextable::bg(i = 3, j = 1, bg = '#D1FAE5') %>% flextable::color(i = 3, j = 1, color = '#065F46') %>%",
  "  flextable::bg(i = 4, j = 1, bg = '#FEE2E2') %>% flextable::color(i = 4, j = 1, color = '#991B1B') %>%",
  "  flextable::bg(i = 5, j = 1, bg = '#FEF3C7') %>% flextable::color(i = 5, j = 1, color = '#92400E') %>%",
  "  flextable::bg(i = 6, j = 1, bg = '#E0E7FF') %>% flextable::color(i = 6, j = 1, color = '#3730A3') %>%",
  "  flextable::width(j = 1, width = 2.6) %>%",
  "  flextable::width(j = 2, width = 8.0)",
  "```",
  "",
  "\\newpage",
  "",
  "## Codebook & Abbreviations",
  "",
  "**Coding Conventions:**",
  "",
  "* **`+` suffix** *(e.g., `CBT+`, `MILD+`)*: Indicates the base intervention type or category combined with additional therapeutic components, clinical adjuncts, or broader symptom scope.",
  "* **`Mixed:` prefix** *(e.g., `Mixed: CBT, PE`)*: Indicates multiple intervention types, disorders, or severity levels evaluated together within a single study arm.",
  "",
  "```{r codebook-table}",
  "if (nrow(codebook_tb) > 0L) {",
  "  cb_disp_tb <- codebook_tb %>%",
  "    dplyr::arrange(.data[['Domain']], .data[['Code']]) %>%",
  "    dplyr::rename(`Classification Domain` = Domain, `Base Code` = Code, `Full Description` = Label)",
  "",
  "  flextable::flextable(cb_disp_tb) %>%",
  "    flextable::theme_box() %>%",
  "    flextable::bg(part = 'header', bg = '#1E293B') %>%",
  "    flextable::color(part = 'header', color = '#FFFFFF') %>%",
  "    flextable::bold(part = 'header') %>%",
  "    flextable::merge_v(j = 'Classification Domain') %>%",
  "    flextable::valign(j = 1, valign = 'top') %>%",
  "    flextable::width(j = 1, width = 1.8) %>%",
  "    flextable::width(j = 2, width = 1.6) %>%",
  "    flextable::width(j = 3, width = 7.2)",
  "}",
  "```",
  "",
  "```{r render-chapters, results='asis'}",
  "all_cats_chr  <- sort(unique(menu_tb[['PF_Category']]))",
  "tail_cats_chr <- intersect('Other', all_cats_chr)",
  "pf_cats_chr   <- c(setdiff(all_cats_chr, tail_cats_chr), tail_cats_chr)",
  "",
  "for (chap_idx in seq_along(pf_cats_chr)) {",
  "  pf_1L  <- pf_cats_chr[chap_idx]",
  "  cat_tb <- dplyr::filter(menu_tb, .data[['PF_Category']] == pf_1L)",
  "  n_aus  <- sum(cat_tb[['Aus_Total']])",
  "  n_intl <- sum(cat_tb[['Intl_Total']])",
  "  n_act  <- sum(!cat_tb[['Aus_Already_Assessed']])",
  "  n_eff  <- sum(cat_tb[['Eff_Total']] > 0L)",
  "",
  "  cat('\\n\\\\newpage\\n\\n')",
  "  cat(sprintf('# %d. %s\\n\\n', chap_idx, pf_1L))",
  "  cat(sprintf('**Chapter Summary:** %d unique strata (%d active candidates without HQ Australian evaluation; %d with effectiveness synthesis) | %d Australian and %d International high-quality CE comparisons.\\n\\n',",
  "              nrow(cat_tb), n_act, n_eff, n_aus, n_intl))",
  "",
  "  raw_itypes_chr  <- unique(cat_tb[['Intervention_Type']])",
  "  tail_itypes_chr <- intersect(c('Mixed', 'General / Unspecified', 'General / None', 'Unspecified'), raw_itypes_chr)",
  "  main_itypes_chr <- setdiff(raw_itypes_chr, tail_itypes_chr)",
  "  main_labels_chr <- vapply(main_itypes_chr, get_intv_type_heading_chr, character(1L), cb_tb = codebook_tb)",
  "  main_itypes_chr <- main_itypes_chr[order(stringr::str_to_lower(main_labels_chr))]",
  "  intv_types_chr  <- c(main_itypes_chr, tail_itypes_chr)",
  "",
  "  for (itype_1L in intv_types_chr) {",
  "    sub_tb         <- dplyr::filter(cat_tb, .data[['Intervention_Type']] == itype_1L)",
  "    sub_heading_1L <- get_intv_type_heading_chr(itype_1L, codebook_tb)",
  "    fn_labels_chr  <- make_alpha_footnote_labels_chr(nrow(sub_tb))",
  "",
  "    cat(sprintf('\\n## %s\\n\\n', sub_heading_1L))",
  "    cat(sprintf('*Strata: %d (%d active; %d with effectiveness data) | CE Comparisons: %d Australian, %d International*\\n\\n',",
  "                nrow(sub_tb), sum(!sub_tb[['Aus_Already_Assessed']]), sum(sub_tb[['Eff_Total']] > 0L), sum(sub_tb[['Aus_Total']]), sum(sub_tb[['Intl_Total']])))",
  "",
  "    ft <- make_intv_type_menu_ft(sub_tb, fn_labels_chr)",
  "    cat(knitr::knit_print(ft))",
  "    write_row_interventions_note(sub_tb, fn_labels_chr)",
  "  }",
  "}",
  "```"
)

writeLines(rmd_lines_chr, rmd_path_1L)

# write_rendered_interventions_menu("pdf_document",  "pdf",  rmd_path_1L, out_dir_1L, report_date_1L, font_1L)
write_rendered_interventions_menu("word_document", "docx", rmd_path_1L, out_dir_1L, report_date_1L, font_1L)
write_rendered_interventions_menu("html_document", "html", rmd_path_1L, out_dir_1L, report_date_1L, font_1L)