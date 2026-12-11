# Functions go here prior to export to libraries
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
get_assembly_strategy <- function(
    result_entity_grammar_chr
) {
  
  dplyr::case_when(
    
    result_entity_grammar_chr ==
      "Comparison" ~
      "Comparison_Driven",
    
    result_entity_grammar_chr ==
      "Intervention" ~
      "Intervention_Driven",
    
    TRUE ~
      "Metadata_Driven"
    
  )
  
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
    
    m_chr <- stringr::str_extract(
      lead_chr,
      "(?i)(?:icer|ce|cost-effectiveness)[^\\d+-−]*([+-−]?\\s*(?:A?\\$)?\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?)"
    )
    if (is.na(m_chr)) {
      m_chr <- stringr::str_extract(
        lead_chr,
        "(?i)(?:A?\\$)\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?"
      )
    }
    if (is.na(m_chr)) {
      return(list(value = NA_real_, status = "Other"))
    }
    
    mult_dbl <- dplyr::case_when(
      stringr::str_detect(stringr::str_to_lower(m_chr), "billion|\\bb\\b") ~ 1e9,
      stringr::str_detect(stringr::str_to_lower(m_chr), "million|\\bm\\b") ~ 1e6,
      stringr::str_detect(stringr::str_to_lower(m_chr), "\\bk\\b") ~ 1e3,
      TRUE ~ 1
    )
    
    clean_num_chr <- stringr::str_replace_all(
      m_chr,
      "(?i)[+-−]|A?\\$|,|\\s|billion|million|b|m|k",
      ""
    )
    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))
    if (is.na(val_dbl)) {
      return(list(value = NA_real_, status = "Other"))
    }
    
    sign_dbl <- if (stringr::str_detect(m_chr, "(?i)(?:^|[^a-z])[-−]")) -1 else 1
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
get_cost_value <- function(
    cost_text_chr
) {
  
  parsed_ls <-
    
    get_numeric_result(
      cost_text_chr
    )
  
  parsed_ls$value
  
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
get_dimension_clause <- function(
    text_chr,
    dimension_chr
) {
  
  parts_chr <-
    
    stringr::str_split(
      text_chr,
      "\\s+(?:and|&)\\s+"
    )[[1]]
  
  hit_chr <-
    
    parts_chr[
      stringr::str_detect(
        parts_chr,
        dimension_chr
      )
    ]
  
  if (length(hit_chr))
    hit_chr[1]
  else
    NA_character_
  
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
get_entity_short_label <- function(
    entity_label_chr,
    category_prefixes_chr = c(
      "Psychotherapy"
    )
) {
  
  if (is.na(entity_label_chr)) {
    return(NA_character_)
  }
  
  entity_label_chr <-
    stringr::str_squish(
      entity_label_chr
    )
  
  # Rule 1 ---------------------------------------------------------
  # Acronym in brackets
  # Family-based treatment (FBT)
  # --> FBT
  
  acronym_chr <-
    
    stringr::str_extract(
      entity_label_chr,
      "(?<=\\()[A-Z][A-Z0-9\\-+ ]{1,20}(?=\\))"
    )
  
  if (!is.na(acronym_chr)) {
    
    return(
      
      stringr::str_squish(
        acronym_chr
      )
      
    )
    
  }
  
  # Rule 2 ---------------------------------------------------------
  # Category-prefixed intervention labels
  #
  # Psychotherapy: TF-CBT (...)
  # --> TF-CBT
  
  if (
    stringr::str_detect(
      entity_label_chr,
      ":"
    )
  ) {
    
    prefix_chr <-
      
      stringr::str_extract(
        entity_label_chr,
        "^[^:]+"
      ) %>%
      
      stringr::str_squish()
    
    if (
      prefix_chr %in%
      category_prefixes_chr
    ) {
      
      after_colon_chr <-
        
        stringr::str_extract(
          entity_label_chr,
          "(?<=:\\s).*"
        ) %>%
        
        stringr::str_remove(
          "\\s*\\(.*$"
        ) %>%
        
        stringr::str_remove(
          "\\s*;.*$"
        ) %>%
        
        stringr::str_squish()
      
      if (
        !is.na(after_colon_chr) &&
        nzchar(after_colon_chr)
      ) {
        
        return(
          after_colon_chr
        )
        
      }
      
    }
    
  }
  
  # Rule 3 ---------------------------------------------------------
  # Non-category labels with colon
  #
  # HYPE + CAT: early specialist services...
  # --> HYPE + CAT
  
  if (
    stringr::str_detect(
      entity_label_chr,
      ":"
    )
  ) {
    
    before_colon_chr <-
      
      stringr::str_extract(
        entity_label_chr,
        "^[^:]+"
      ) %>%
      
      stringr::str_squish()
    
    if (
      !is.na(before_colon_chr) &&
      nzchar(before_colon_chr)
    ) {
      
      return(
        before_colon_chr
      )
      
    }
    
  }
  
  # Rule 4 ---------------------------------------------------------
  # Active intervention (details...)
  # --> Active intervention
  
  before_bracket_chr <-
    
    entity_label_chr %>%
    
    stringr::str_remove(
      "\\s*\\(.*$"
    ) %>%
    
    stringr::str_squish()
  
  if (
    !is.na(before_bracket_chr) &&
    nzchar(before_bracket_chr)
  ) {
    
    return(
      before_bracket_chr
    )
    
  }
  
  # Fallback -------------------------------------------------------
  
  entity_label_chr
  
}
get_evaluation_unit_coverage <- function(
    economic_evaluation_unit_tb
) {
  
  economic_evaluation_unit_tb %>%
    
    dplyr::group_by(
      Paper_id
    ) %>%
    
    dplyr::summarise(
      
      Extracted_Evaluation_Units =
        dplyr::n(),
      
      Distinct_Interventions =
        dplyr::n_distinct(
          Final_Intervention
        ),
      
      Distinct_Comparators =
        dplyr::n_distinct(
          Final_Comparator
        ),
      
      Distinct_Outcomes =
        dplyr::n_distinct(
          Outcome_Measure
        ),
      
      Distinct_Perspectives =
        dplyr::n_distinct(
          Perspective
        ),
      
      .groups = "drop"
      
    )
  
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
get_intervention_label <- function(intervention_text_chr) {
  
  label_chr <-
    
    intervention_text_chr %>%
    
    stringr::str_remove("^[^:]+:\\s*") %>%
    
    stringr::str_extract("^[^;]+")
  
  stringr::str_squish(label_chr)
  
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
get_nested_patterns <- function(
    patterns_chr
) {
  
  expand.grid(
    
    Parent = patterns_chr,
    Child = patterns_chr,
    
    stringsAsFactors = FALSE
    
  ) %>%
    
    dplyr::filter(
      Parent != Child
    ) %>%
    
    dplyr::filter(
      
      stringr::str_detect(
        
        string =
          stringr::str_to_lower(
            Parent
          ),
        
        pattern =
          stringr::fixed(
            stringr::str_to_lower(
              Child
            )
          )
        
      )
      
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
get_pipeline_row_counts <- function(
    tb,
    ids_chr = "432",
    stage_chr
) {
  
  tb %>%
    
    dplyr::filter(
      Paper_id %in% ids_chr
    ) %>%
    
    dplyr::summarise(
      Rows = dplyr::n()
    ) %>%
    
    dplyr::mutate(
      Stage = stage_chr
    ) %>%
    
    dplyr::select(
      Stage,
      Rows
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

get_result_entity_grammar <- function(
    final_result_text_chr
) {
  
  dplyr::case_when(
    
    validate_has_explicit_comparison(
      final_result_text_chr
    ) ~
      "Comparison",
    
    stringr::str_detect(
      final_result_text_chr,
      ":"
    ) ~
      "Intervention",
    
    TRUE ~
      "None"
    
  )
  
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


get_variant_segment <- function(
    text_chr,
    category_chr,
    variants_ls,
    delimiter_chr = ":",
    end_patterns_chr = NULL,
    continuation_patterns_chr = NULL,
    fallback_to_end_patterns_lgl = TRUE) {
  
  make_return_ls <- function(segment_chr,
                             remainder_chr = NA_character_,
                             matched_start_pattern_chr = NA_character_,
                             matched_terminal_pattern_chr = NA_character_,
                             used_fallback_lgl = FALSE) {
    
    list(
      segment_chr = segment_chr,
      remainder_chr = remainder_chr,
      matched_start_pattern_chr = matched_start_pattern_chr,
      matched_terminal_pattern_chr = matched_terminal_pattern_chr,
      used_fallback_lgl = used_fallback_lgl
    )
    
  }
  
  if (is.na(text_chr) ||
      is.na(category_chr) ||
      !category_chr %in% names(variants_ls)) {
    
    return(
      make_return_ls(
        segment_chr = text_chr
      )
    )
    
  }
  
  start_patterns_chr <- paste0(
    variants_ls[[category_chr]],
    delimiter_chr
  )
  
  start_positions_tb <- purrr::map_dfr(
    
    start_patterns_chr,
    
    function(pattern_chr) {
      
      loc_int <- stringr::str_locate(
        string = stringr::str_to_lower(text_chr),
        pattern = stringr::fixed(
          stringr::str_to_lower(pattern_chr)
        )
      )[1]
      
      tibble::tibble(
        pattern_chr = pattern_chr,
        start_int = loc_int
      )
      
    }
    
  ) %>%
    dplyr::filter(
      !is.na(start_int)
    )
  
  if (nrow(start_positions_tb) == 0) {
    
    if (isTRUE(
      fallback_to_end_patterns_lgl
    ) &&
    !is.null(
      end_patterns_chr
    )) {
      
      end_positions_tb <- purrr::map_dfr(
        
        end_patterns_chr,
        
        function(pattern_chr) {
          
          loc_int <- stringr::str_locate(
            string = stringr::str_to_lower(
              text_chr
            ),
            pattern = stringr::fixed(
              stringr::str_to_lower(
                pattern_chr
              )
            )
          )[1]
          
          tibble::tibble(
            pattern_chr = pattern_chr,
            start_int = loc_int
          )
          
        }
        
      ) %>%
        dplyr::filter(
          !is.na(start_int)
        )
      
      if (nrow(end_positions_tb) > 0) {
        
        first_end_tb <- end_positions_tb %>%
          dplyr::arrange(start_int) %>%
          dplyr::slice(1)
        
        segment_chr <- stringr::str_squish(
          substr(
            text_chr,
            1,
            first_end_tb$start_int - 1
          )
        )
        
        remainder_chr <- stringr::str_squish(
          substr(
            text_chr,
            first_end_tb$start_int,
            nchar(text_chr)
          )
        )
        
        return(
          
          make_return_ls(
            segment_chr = segment_chr,
            remainder_chr = dplyr::if_else(
              remainder_chr == "",
              NA_character_,
              remainder_chr
            ),
            matched_terminal_pattern_chr =
              first_end_tb$pattern_chr,
            used_fallback_lgl = TRUE
          )
          
        )
        
      }
      
    }
    
    return(
      make_return_ls(
        segment_chr = text_chr
      )
    )
    
  }
  
  first_start_tb <- start_positions_tb %>%
    dplyr::arrange(start_int) %>%
    dplyr::slice(1)
  
  working_chr <- substr(
    text_chr,
    first_start_tb$start_int +
      nchar(first_start_tb$pattern_chr),
    nchar(text_chr)
  )
  
  terminal_patterns_chr <- paste0(
    unlist(
      variants_ls[
        names(variants_ls) != category_chr
      ],
      use.names = FALSE
    ),
    delimiter_chr
  )
  
  if (!is.null(end_patterns_chr)) {
    
    terminal_patterns_chr <- c(
      terminal_patterns_chr,
      end_patterns_chr
    )
    
  }
  
  terminal_positions_tb <- purrr::map_dfr(
    
    terminal_patterns_chr,
    
    function(pattern_chr) {
      
      locs_mtx <- stringr::str_locate_all(
        string = stringr::str_to_lower(
          working_chr
        ),
        pattern = stringr::fixed(
          stringr::str_to_lower(
            pattern_chr
          )
        )
      )[[1]]
      
      if (nrow(locs_mtx) == 0) {
        
        return(
          tibble::tibble(
            pattern_chr = character(),
            start_int = integer()
          )
        )
        
      }
      
      valid_lgl <- rep(
        TRUE,
        nrow(locs_mtx)
      )
      
      if (!is.null(
        continuation_patterns_chr
      )) {
        
        for (i in seq_len(
          nrow(locs_mtx)
        )) {
          
          following_chr <- substr(
            working_chr,
            locs_mtx[i, 2] + 1,
            nchar(working_chr)
          )
          
          valid_lgl[i] <- !stringr::str_detect(
            following_chr,
            paste0(
              "^\\s*(",
              paste(
                continuation_patterns_chr,
                collapse = "|"
              ),
              ")"
            )
          )
          
        }
        
      }
      
      tibble::tibble(
        pattern_chr = pattern_chr,
        start_int = locs_mtx[
          valid_lgl,
          1
        ]
      )
      
    }
    
  ) %>%
    dplyr::filter(
      !is.na(start_int)
    )
  
  if (nrow(
    terminal_positions_tb
  ) == 0) {
    
    return(
      
      make_return_ls(
        segment_chr = stringr::str_squish(
          working_chr
        ),
        matched_start_pattern_chr =
          first_start_tb$pattern_chr
      )
      
    )
    
  }
  
  first_terminal_tb <- terminal_positions_tb %>%
    dplyr::arrange(start_int) %>%
    dplyr::slice(1)
  
  segment_chr <- stringr::str_squish(
    substr(
      working_chr,
      1,
      first_terminal_tb$start_int - 1
    )
  )
  
  remainder_chr <- stringr::str_squish(
    substr(
      working_chr,
      first_terminal_tb$start_int,
      nchar(working_chr)
    )
  )
  
  make_return_ls(
    segment_chr = segment_chr,
    remainder_chr = dplyr::if_else(
      remainder_chr == "",
      NA_character_,
      remainder_chr
    ),
    matched_start_pattern_chr =
      first_start_tb$pattern_chr,
    matched_terminal_pattern_chr =
      first_terminal_tb$pattern_chr
  )
  
}
make_batched_extraction_ls <- function(
    master_tb,
    extended_tb,
    summary_tb = NULL,
    ontology_ls = make_he_extraction_ontology_ls(),
    overrides_csv_chr = NULL,
    out_dir_chr = "he_qa_outputs",
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first")
) {
  if (is.null(ontology_ls)) {
    ontology_ls <- make_he_extraction_ontology_ls()
  }
  if (missing(cost_priority_chr) && !is.null(ontology_ls$cost_priority_chr)) {
    cost_priority_chr <- ontology_ls$cost_priority_chr
  }
  cost_priority_chr <- match.arg(
    cost_priority_chr,
    choices = c("total_first", "healthcare_first", "any")
  )
  tie_policy_chr <- match.arg(
    tie_policy_chr,
    choices = c("flag_and_leave_na", "flag_and_take_first")
  )
  ontology_ls$cost_priority_chr <- cost_priority_chr
  
  overrides_tb <- if (!is.null(overrides_csv_chr) && file.exists(overrides_csv_chr)) {
    readr::read_csv(
      overrides_csv_chr,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE
    )
  } else {
    NULL
  }
  
  pipe_ls <- make_extraction_results_ls(
    master_tb                    = master_tb,
    extended_tb                  = extended_tb,
    summary_tb                   = summary_tb,
    cost_priority_chr            = cost_priority_chr,
    backfill_point_estimates_lgl = backfill_point_estimates_lgl,
    tie_policy_chr               = tie_policy_chr,
    overrides_tb                 = overrides_tb,
    ontology_ls                  = ontology_ls
  )
  
  unmatched_ext_tb <- make_unmatched_ext_audit_tb(
    master_ci_tb    = pipe_ls$master_ci_tb,
    ext_cost_out_tb = pipe_ls$ext_cost_out_tb
  )
  
  flagged_qa_tb <- pipe_ls$qa_audit_tb %>%
    dplyr::filter(!is.na(.data$QA_Flags) & nzchar(.data$QA_Flags))
  
  if (!is.null(out_dir_chr)) {
    dir.create(out_dir_chr, recursive = TRUE, showWarnings = FALSE)
    readr::write_csv(flagged_qa_tb, file.path(out_dir_chr, "qa_flagged_rows.csv"))
    readr::write_csv(unmatched_ext_tb, file.path(out_dir_chr, "unmatched_extended_items.csv"))
    readr::write_csv(pipe_ls$master_ci_tb, file.path(out_dir_chr, "master_ci_enriched.csv"))
    readr::write_csv(pipe_ls$visual_review_tb, file.path(out_dir_chr, "visual_review.csv"))
  }
  
  m_tb <- pipe_ls$master_ci_tb
  has_ce_pt <- !is.na(m_tb$Cost_Effectiveness_Value) |
    dplyr::coalesce(m_tb$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated")
  ce_backfilled_n <- if ("CE_CI_Source" %in% names(m_tb)) {
    sum(dplyr::coalesce(m_tb$CE_CI_Source, "") == "Extended_Backfill", na.rm = TRUE)
  } else {
    0L
  }
  
  kpi_tb <- tibble::tibble(
    Total_Rows             = nrow(m_tb),
    Total_Papers           = dplyr::n_distinct(m_tb$Paper_id),
    Cost_Point_Coverage    = round(100 * mean(!is.na(m_tb$Incremental_Cost)), 1),
    Cost_CI_Coverage       = round(100 * mean(!is.na(m_tb$Cost_CI_Lower_Status)), 1),
    Outcome_Point_Coverage = round(100 * mean(!is.na(m_tb$Incremental_Outcome)), 1),
    Outcome_CI_Coverage    = round(100 * mean(!is.na(m_tb$Outcome_CI_Lower_Status)), 1),
    CE_Point_Coverage      = round(100 * mean(has_ce_pt), 1),
    CE_CI_Coverage         = round(100 * mean(!is.na(m_tb$CE_CI_Lower_Status)), 1),
    CE_CI_Backfilled_N     = ce_backfilled_n,
    Flagged_Rows           = nrow(flagged_qa_tb),
    Unmatched_Ext_Items    = nrow(unmatched_ext_tb)
  )
  
  pipe_ls$unmatched_ext_tb <- unmatched_ext_tb
  pipe_ls$kpi_tb           <- kpi_tb
  pipe_ls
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

make_ci_qa_audit_tb <- function(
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
  
  v_cost <- ontology_ls$valid_status_ls$cost
  v_out  <- ontology_ls$valid_status_ls$outcome
  v_ce   <- ontology_ls$valid_status_ls$ce
  
  master_ci_tb %>%
    dplyr::mutate(
      cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      ce_num   = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      
      f_cost_asym = dplyr::if_else(
        xor(is.na(.data$Cost_CI_Lower_Status), is.na(.data$Cost_CI_Upper_Status)),
        "COST_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_cost_inv = dplyr::if_else(
        !is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) & (.data$Cost_CI_Lower > .data$Cost_CI_Upper),
        "COST_LOWER_GT_UPPER", NA_character_
      ),
      f_cost_oob = dplyr::if_else(
        !is.na(.data$cost_num) & !is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) &
          (.data$cost_num < (.data$Cost_CI_Lower - 1e-6) | .data$cost_num > (.data$Cost_CI_Upper + 1e-6)),
        "COST_POINT_OUTSIDE_CI", NA_character_
      ),
      f_cost_disagree = dplyr::if_else(
        !is.na(.data$Master_Orig_Cost) & !is.na(.data$Ext_Matched_Cost) &
          abs(.data$Master_Orig_Cost - .data$Ext_Matched_Cost) > pmax(1, 0.02 * abs(.data$Master_Orig_Cost)),
        "COST_MASTER_EXT_DISAGREE", NA_character_
      ),
      f_cost_tie = dplyr::if_else(
        .data$Cost_Match_Confidence == "Ambiguous_Tie",
        "COST_AMBIGUOUS_TIE", NA_character_
      ),
      
      f_out_asym = dplyr::if_else(
        xor(is.na(.data$Outcome_CI_Lower_Status), is.na(.data$Outcome_CI_Upper_Status)),
        "OUTCOME_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_out_inv = dplyr::if_else(
        !is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) & (.data$Outcome_CI_Lower > .data$Outcome_CI_Upper),
        "OUTCOME_LOWER_GT_UPPER", NA_character_
      ),
      f_out_oob = dplyr::if_else(
        !is.na(.data$out_num) & !is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) &
          (.data$out_num < (.data$Outcome_CI_Lower - 1e-6) | .data$out_num > (.data$Outcome_CI_Upper + 1e-6)),
        "OUTCOME_POINT_OUTSIDE_CI", NA_character_
      ),
      f_out_disagree = dplyr::if_else(
        !is.na(.data$Master_Orig_Outcome) & !is.na(.data$Ext_Matched_Outcome) &
          abs(.data$Master_Orig_Outcome - .data$Ext_Matched_Outcome) > pmax(1e-3, 0.02 * abs(.data$Master_Orig_Outcome)),
        "OUTCOME_MASTER_EXT_DISAGREE", NA_character_
      ),
      f_out_tie = dplyr::if_else(
        .data$Outcome_Match_Confidence == "Ambiguous_Tie",
        "OUTCOME_AMBIGUOUS_TIE", NA_character_
      ),
      
      f_ce_asym = dplyr::if_else(
        xor(is.na(.data$CE_CI_Lower_Status), is.na(.data$CE_CI_Upper_Status)),
        "CE_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_ce_inv = dplyr::if_else(
        !is.na(.data$CE_CI_Lower) & !is.na(.data$CE_CI_Upper) & (.data$CE_CI_Lower > .data$CE_CI_Upper),
        "CE_LOWER_GT_UPPER", NA_character_
      ),
      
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
        .data$f_ce_asym,   .data$f_ce_inv,   .data$f_vocab
      )
    ) %>%
    dplyr::select(
      "Paper_id", "QA_Flags",
      dplyr::any_of(c("Perspective", "Time_Horizon", "Outcome_Measure", "Final_Intervention", "Final_Comparator")),
      "Incremental_Cost", "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source", "Cost_Match_Confidence", "Matched_Cost_Ext_Text",
      "Incremental_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source", "Outcome_Match_Confidence", "Matched_Outcome_Ext_Text",
      "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "CE_CI_Lower", "CE_CI_Upper", "Final_Result_Text"
    )
}
make_cpi_harmonised_ls <- function(
    he_pipe_ls,
    paper_cpi_tb = NULL,
    adjust_costs_lgl = TRUE,
    adjust_ce_ci_backfill_lgl = TRUE,
    min_cpi_dbl = 1.015,
    max_cpi_dbl = 1.80,
    max_paper_spread_dbl = 0.02,
    same_scale_tol_dbl = 0.03
) {
  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id)
    )
  
  # 1. Run inflation audit to obtain native Extended ratios per row
  infl_ls   <- make_inflation_audit_ls(he_pipe_ls, ratio_tol_dbl = same_scale_tol_dbl)
  detail_tb <- infl_ls$detail_tb
  
  res_col <- intersect(c("Final_Result_Text", "Result_Text", "CE_Result_Text"), names(m_tb))[1L]
  res_txt <- if (!is.na(res_col)) as.character(m_tb[[res_col]]) else rep(NA_character_, nrow(m_tb))
  
  is_dimensionless_ce <- function(x) {
    stringr::str_detect(
      stringr::str_to_lower(dplyr::coalesce(as.character(x), "")),
      "\\b(?:roi|bcr|return\\s+on\\s+investment|benefit[-\\s]?cost\\s+ratio|probability\\s+of\\s+cost)\\b"
    )
  }
  
  # 2. Derive safe paper-level empirical CPI factors from monetary AUD CE rows
  ce_emp_tb <- detail_tb %>%
    dplyr::filter(
      .data$Metric == "CE",
      !is.na(.data$Pt_Ratio),
      .data$Pt_Ratio >= min_cpi_dbl,
      .data$Pt_Ratio <= max_cpi_dbl,
      !is_dimensionless_ce(.data$Ext_Metric_Text),
      !validate_non_aud_currency(.data$Ext_Currency)
    ) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      N_CE_Pairs         = dplyr::n(),
      Emp_CPI_Factor     = stats::median(.data$Pt_Ratio, na.rm = TRUE),
      Emp_CPI_Spread     = max(.data$Pt_Ratio, na.rm = TRUE) - min(.data$Pt_Ratio, na.rm = TRUE),
      Any_CI_Disagrees   = any(.data$Inflation_Status %in% c("Point_Adjusted_CI_Unadjusted", "Adjusted_But_CI_Ratio_Differs")),
      Emp_Factor_Safe    = (.data$Emp_CPI_Spread <= max_paper_spread_dbl) & !.data$Any_CI_Disagrees,
      .groups            = "drop"
    )
  
  # Combine optional official price-year factors (Tier 1) with empirical factors (Tier 2)
  all_pids <- tibble::tibble(Paper_id = unique(m_tb$Paper_id))
  
  if (!is.null(paper_cpi_tb) && all(c("Paper_id", "CPI_Factor") %in% names(paper_cpi_tb))) {
    off_tb <- paper_cpi_tb %>%
      dplyr::transmute(
        Paper_id       = as.character(.data$Paper_id),
        Off_CPI_Factor = suppressWarnings(as.numeric(.data$CPI_Factor))
      ) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else {
    off_tb <- tibble::tibble(Paper_id = character(), Off_CPI_Factor = numeric())
  }
  
  paper_factors_tb <- all_pids %>%
    dplyr::left_join(off_tb, by = "Paper_id") %>%
    dplyr::left_join(ce_emp_tb, by = "Paper_id") %>%
    dplyr::mutate(
      CPI_Factor_Source = dplyr::case_when(
        !is.na(.data$Off_CPI_Factor) & .data$Off_CPI_Factor >= min_cpi_dbl & .data$Off_CPI_Factor <= max_cpi_dbl ~ "Official_Price_Year",
        !is.na(.data$Emp_CPI_Factor) & dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Empirical_Paper_CE_Ratio",
        !is.na(.data$Emp_CPI_Factor) & !dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Inconsistent_Skipped",
        TRUE ~ "None"
      ),
      Safe_CPI_Factor = dplyr::case_when(
        .data$CPI_Factor_Source == "Official_Price_Year"      ~ .data$Off_CPI_Factor,
        .data$CPI_Factor_Source == "Empirical_Paper_CE_Ratio" ~ .data$Emp_CPI_Factor,
        TRUE                                                  ~ NA_real_
      )
    )
  
  fac_map <- stats::setNames(paper_factors_tb$Safe_CPI_Factor, paper_factors_tb$Paper_id)
  src_map <- stats::setNames(paper_factors_tb$CPI_Factor_Source, paper_factors_tb$Paper_id)
  
  # 3. Snapshot pre-adjusted values BEFORE modifying any numeric columns
  n_rows <- nrow(m_tb)
  m_tb <- m_tb %>%
    dplyr::mutate(
      Cost_Pre_CPI          = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      Cost_CI_Lower_Pre_CPI = suppressWarnings(as.numeric(.data$Cost_CI_Lower)),
      Cost_CI_Upper_Pre_CPI = suppressWarnings(as.numeric(.data$Cost_CI_Upper)),
      CE_Pre_CPI            = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      CE_CI_Lower_Pre_CPI   = suppressWarnings(as.numeric(.data$CE_CI_Lower)),
      CE_CI_Upper_Pre_CPI   = suppressWarnings(as.numeric(.data$CE_CI_Upper)),
      CPI_Factor_Applied    = NA_real_,
      CPI_Factor_Source     = unname(src_map[.data$Paper_id]),
      Cost_CPI_Adjusted_Lgl = FALSE,
      CE_CI_CPI_Adjusted_Lgl = FALSE,
      CPI_Adjustment_Flag   = NA_character_
    )
  
  qa_vec <- if ("QA_Flags" %in% names(m_tb)) as.character(m_tb$QA_Flags) else rep(NA_character_, n_rows)
  skipped_ls <- list()
  
  append_flag <- function(existing, new_flag) {
    if (is.na(existing) || !nzchar(existing)) return(new_flag)
    parts <- unique(c(unlist(stringr::str_split(existing, ";\\s*")), new_flag))
    paste(parts[nzchar(parts)], collapse = "; ")
  }
  
  # 4. Apply safe CPI harmonisation row-by-row
  for (i in seq_len(n_rows)) {
    pid      <- m_tb$Paper_id[i]
    fac      <- unname(fac_map[[pid]])
    fac_src  <- unname(src_map[[pid]])
    row_qa   <- dplyr::coalesce(qa_vec[i], "")
    row_flgs <- character()
    
    ext_cost_txt <- if ("Matched_Cost_Ext_Text" %in% names(m_tb)) as.character(m_tb$Matched_Cost_Ext_Text[i]) else NA_character_
    ext_ce_txt   <- if ("Matched_CE_Ext_Text" %in% names(m_tb))   as.character(m_tb$Matched_CE_Ext_Text[i])   else NA_character_
    
    is_non_aud <- stringr::str_detect(row_qa, "NON_AUD_CURRENCY") ||
      validate_non_aud_currency(get_currency_code(ext_cost_txt)) ||
      validate_non_aud_currency(get_currency_code(ext_ce_txt)) ||
      validate_non_aud_currency(get_currency_code(res_txt[i]))
    
    if (is_non_aud) next
    
    # --- A. Adjust unadjusted Incremental_Cost & Cost CIs to common price year ---
    if (adjust_costs_lgl && !is.na(m_tb$Cost_Pre_CPI[i])) {
      cost_pt_src <- if ("Cost_Point_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$Cost_Point_Source[i]), "") else ""
      cost_ci_src <- if ("Cost_CI_Source" %in% names(m_tb))    dplyr::coalesce(as.character(m_tb$Cost_CI_Source[i]), "")    else ""
      ext_c_pt    <- if ("Ext_Matched_Cost" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i]))       else NA_real_
      
      # Check whether Cost is still on original study-year scale (not sign-flipped or already adjusted)
      cost_sign_ok <- is.na(ext_c_pt) || (m_tb$Cost_Pre_CPI[i] * ext_c_pt >= 0)
      cost_on_study_year <- (cost_pt_src == "Extended_Backfill") ||
        (!is.na(ext_c_pt) && abs(ext_c_pt) > 1e-6 &&
           abs((m_tb$Cost_Pre_CPI[i] / ext_c_pt) - 1) <= same_scale_tol_dbl) ||
        (fac_src == "Official_Price_Year" && !stringr::str_detect(row_qa, "COST_MASTER_EXT_DISAGREE"))
      
      cost_blocked <- stringr::str_detect(row_qa, "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI") || !cost_sign_ok
      
      if (!is.na(fac) && cost_on_study_year && !cost_blocked) {
        m_tb$Incremental_Cost[i]      <- round(m_tb$Cost_Pre_CPI[i] * fac, 2L)
        m_tb$Cost_CPI_Adjusted_Lgl[i] <- TRUE
        m_tb$CPI_Factor_Applied[i]    <- round(fac, 4L)
        row_flgs <- c(row_flgs, "COST_PT_CPI_ADJUSTED")
        
        if (identical(as.character(m_tb$Cost_CI_Lower_Status[i]), "Numeric") && !is.na(m_tb$Cost_CI_Lower_Pre_CPI[i])) {
          m_tb$Cost_CI_Lower[i] <- round(m_tb$Cost_CI_Lower_Pre_CPI[i] * fac, 2L)
        }
        if (identical(as.character(m_tb$Cost_CI_Upper_Status[i]), "Numeric") && !is.na(m_tb$Cost_CI_Upper_Pre_CPI[i])) {
          m_tb$Cost_CI_Upper[i] <- round(m_tb$Cost_CI_Upper_Pre_CPI[i] * fac, 2L)
        }
        if (identical(as.character(m_tb$Cost_CI_Lower_Status[i]), "Numeric") ||
            identical(as.character(m_tb$Cost_CI_Upper_Status[i]), "Numeric")) {
          row_flgs <- c(row_flgs, "COST_CI_CPI_ADJUSTED")
        }
      } else if (fac_src == "Inconsistent_Skipped" && cost_on_study_year && !cost_blocked) {
        skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
          Paper_id = pid, Metric = "Cost",
          Reason = "Inconsistent empirical CPI factor across paper CE rows",
          Pre_CPI_Pt = m_tb$Cost_Pre_CPI[i]
        )
      } else if (!is.na(fac) && !cost_sign_ok) {
        skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
          Paper_id = pid, Metric = "Cost",
          Reason = "Sign mismatch between Master and Extended cost",
          Pre_CPI_Pt = m_tb$Cost_Pre_CPI[i]
        )
      }
    }
    
    # --- B. Adjust numeric CE CI bounds backfilled from unadjusted Extended ---
    ce_ci_src <- if ("CE_CI_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$CE_CI_Source[i]), "") else ""
    ce_is_dimless <- is_dimensionless_ce(ext_ce_txt) || is_dimensionless_ce(res_txt[i])
    has_num_ce_ci <- identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") ||
      identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric")
    
    if (adjust_ce_ci_backfill_lgl && ce_ci_src == "Extended_Backfill" && has_num_ce_ci && !ce_is_dimless) {
      # Only scale when the backfilled text actually came from native Extended (not already-adjusted Summary)
      ext_ce_pt <- if ("Ext_Matched_CE" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_CE[i])) else NA_real_
      m_ce_pt   <- m_tb$CE_Pre_CPI[i]
      row_ce_ratio <- if (!is.na(m_ce_pt) && !is.na(ext_ce_pt) && abs(ext_ce_pt) > 1e-6) m_ce_pt / ext_ce_pt else NA_real_
      
      ce_needs_scaling <- !is.na(row_ce_ratio) && row_ce_ratio >= min_cpi_dbl && row_ce_ratio <= max_cpi_dbl
      
      if (ce_needs_scaling && !is.na(fac)) {
        new_lo <- if (identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Lower_Pre_CPI[i])) {
          round(m_tb$CE_CI_Lower_Pre_CPI[i] * fac, 2L)
        } else {
          m_tb$CE_CI_Lower[i]
        }
        new_hi <- if (identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Upper_Pre_CPI[i])) {
          round(m_tb$CE_CI_Upper_Pre_CPI[i] * fac, 2L)
        } else {
          m_tb$CE_CI_Upper[i]
        }
        
        # Verify scaled bounds still bracket the Master CE point estimate
        pt_brackets <- TRUE
        if (!is.na(m_ce_pt) && identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") && !is.na(new_lo)) {
          pt_brackets <- pt_brackets && (m_ce_pt >= new_lo - max(1, 0.01 * abs(m_ce_pt)))
        }
        if (!is.na(m_ce_pt) && identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric") && !is.na(new_hi)) {
          pt_brackets <- pt_brackets && (m_ce_pt <= new_hi + max(1, 0.01 * abs(m_ce_pt)))
        }
        
        if (pt_brackets) {
          m_tb$CE_CI_Lower[i]            <- new_lo
          m_tb$CE_CI_Upper[i]            <- new_hi
          m_tb$CE_CI_Source[i]           <- "Extended_Backfill_CPI_Adjusted"
          m_tb$CE_CI_CPI_Adjusted_Lgl[i] <- TRUE
          m_tb$CPI_Factor_Applied[i]     <- round(fac, 4L)
          row_flgs <- c(row_flgs, "CE_CI_CPI_ADJUSTED")
        } else {
          qa_vec[i] <- append_flag(qa_vec[i], "CE_CI_CPI_SCALING_FAILED_BRACKET")
          skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
            Paper_id = pid, Metric = "CE_CI",
            Reason = "Scaled CI failed point-inside-CI bracket test",
            Pre_CPI_Pt = m_ce_pt
          )
        }
      } else if (ce_needs_scaling && is.na(fac)) {
        qa_vec[i] <- append_flag(qa_vec[i], "CE_BACKFILL_CPI_SKIPPED_INCONSISTENT")
        skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
          Paper_id = pid, Metric = "CE_CI",
          Reason = "Backfilled CE CI appears unadjusted but paper CPI factor is inconsistent",
          Pre_CPI_Pt = m_ce_pt
        )
      }
    }
    
    if (length(row_flgs) > 0L) {
      m_tb$CPI_Adjustment_Flag[i] <- paste(unique(row_flgs), collapse = "; ")
    }
  }
  
  m_tb$QA_Flags <- qa_vec
  
  cpi_changes_tb <- m_tb %>%
    dplyr::filter(.data$Cost_CPI_Adjusted_Lgl | .data$CE_CI_CPI_Adjusted_Lgl) %>%
    dplyr::select(
      dplyr::any_of(c(
        "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
        "CPI_Factor_Applied", "CPI_Factor_Source", "CPI_Adjustment_Flag",
        "Cost_Pre_CPI", "Incremental_Cost",
        "Cost_CI_Lower_Pre_CPI", "Cost_CI_Upper_Pre_CPI", "Cost_CI_Lower", "Cost_CI_Upper",
        "CE_Pre_CPI", "CE_CI_Lower_Pre_CPI", "CE_CI_Upper_Pre_CPI", "CE_CI_Lower", "CE_CI_Upper"
      ))
    )
  
  cpi_skipped_tb <- if (length(skipped_ls) > 0L) {
    dplyr::bind_rows(skipped_ls)
  } else {
    tibble::tibble(Paper_id = character(), Metric = character(), Reason = character(), Pre_CPI_Pt = numeric())
  }
  
  out_ls <- he_pipe_ls
  out_ls$master_ci_tb         <- dplyr::select(m_tb, -".master_row_id")
  out_ls$cpi_paper_factors_tb <- paper_factors_tb
  out_ls$cpi_changes_tb       <- cpi_changes_tb
  out_ls$cpi_skipped_tb       <- cpi_skipped_tb
  out_ls
}
make_currency_audit_ls <- function(he_pipe_ls) {
  qa_vec <- if ("QA_Flags" %in% names(he_pipe_ls$master_ci_tb)) {
    as.character(he_pipe_ls$master_ci_tb$QA_Flags)
  } else if (!is.null(he_pipe_ls$qa_audit_tb) && "QA_Flags" %in% names(he_pipe_ls$qa_audit_tb)) {
    as.character(he_pipe_ls$qa_audit_tb$QA_Flags)
  } else {
    rep(NA_character_, nrow(he_pipe_ls$master_ci_tb))
  }
  
  master_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id),
      QA_Flags       = dplyr::coalesce(qa_vec, "")
    )
  
  vis_tb <- he_pipe_ls$visual_review_tb %>%
    dplyr::mutate(
      .master_row_id = ceiling(dplyr::row_number() / 3),
      Paper_id       = as.character(.data$Paper_id)
    )
  
  if (!"Raw_Summary_CE_Text" %in% names(vis_tb)) vis_tb$Raw_Summary_CE_Text <- NA_character_
  if (!"Raw_Extended_Text" %in% names(vis_tb))   vis_tb$Raw_Extended_Text   <- NA_character_
  
  # 1. Rows containing any genuine non-AUD currency token (USD, GBP, EUR, NZD, CAD, etc.)
  non_aud_tb <- vis_tb %>%
    dplyr::left_join(
      dplyr::select(master_tb, ".master_row_id", "QA_Flags"),
      by = ".master_row_id"
    ) %>%
    dplyr::mutate(
      Extracted_Curr = get_currency_code(.data$Source_Text),
      Summary_Curr   = get_currency_code(.data$Raw_Summary_CE_Text),
      Extended_Curr  = get_currency_code(.data$Raw_Extended_Text),
      Has_Non_AUD    = validate_non_aud_currency(.data$Extracted_Curr) |
        validate_non_aud_currency(.data$Summary_Curr) |
        validate_non_aud_currency(.data$Extended_Curr)
    ) %>%
    dplyr::filter(.data$Has_Non_AUD) %>%
    dplyr::select(
      "Paper_id",
      "Metric",
      "Context",
      "Extracted",
      "Extracted_Curr",
      "Summary_Curr",
      "Extended_Curr",
      "QA_Flags",
      "Source_Text"
    )
  
  # 2. Cost rows flagged for Master vs Extended disagreement or point outside CI
  cost_vis_tb <- vis_tb %>%
    dplyr::filter(.data$Metric == "1_Cost") %>%
    dplyr::select(".master_row_id", "Context", "Comparison", "Vis_Cost_Extracted" = "Extracted")
  
  cost_disagree_tb <- master_tb %>%
    dplyr::filter(
      stringr::str_detect(.data$QA_Flags, "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI")
    ) %>%
    dplyr::left_join(cost_vis_tb, by = ".master_row_id") %>%
    dplyr::mutate(
      Master_Cost = suppressWarnings(as.numeric(.data$Master_Orig_Cost)),
      Ext_Cost    = suppressWarnings(as.numeric(.data$Ext_Matched_Cost)),
      Ratio       = dplyr::if_else(
        !is.na(.data$Master_Cost) & !is.na(.data$Ext_Cost) & .data$Ext_Cost != 0,
        round(.data$Master_Cost / .data$Ext_Cost, 3L),
        NA_real_
      )
    ) %>%
    dplyr::select(
      "Paper_id",
      "Context",
      "Master_Cost",
      "Ext_Cost",
      "Ratio",
      "Ext_Cost_Extracted" = "Vis_Cost_Extracted",
      "QA_Flags",
      "Matched_Cost_Ext_Text"
    )
  
  list(
    non_aud_currency_tb = non_aud_tb,
    cost_disagree_tb    = cost_disagree_tb
  )
}
make_expected_class <- function(
    cost_value,
    outcome_value
) {
  
  dplyr::case_when(
    
    cost_value < 0 &
      outcome_value > 0 ~
      "Dominant",
    
    cost_value > 0 &
      outcome_value < 0 ~
      "Dominated",
    
    TRUE ~
      "Numeric"
    
  )
  
}

make_extraction_results_ls <- function(
    master_tb,
    extended_tb,
    summary_tb = NULL,
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
    overrides_tb = NULL,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  if (is.null(ontology_ls)) {
    ontology_ls <- make_he_extraction_ontology_ls()
  }
  cost_priority_chr <- match.arg(
    cost_priority_chr,
    choices = c("total_first", "healthcare_first", "any")
  )
  tie_policy_chr <- match.arg(
    tie_policy_chr,
    choices = c("flag_and_leave_na", "flag_and_take_first")
  )
  ontology_ls$cost_priority_chr <- cost_priority_chr
  
  call_with_opt_ontology <- function(fn, ..., ontology_ls) {
    fn_args <- names(formals(fn))
    if ("ontology_ls" %in% fn_args || "..." %in% fn_args) {
      fn(..., ontology_ls = ontology_ls)
    } else {
      fn(...)
    }
  }
  
  ensure_col <- function(df, col_nm, default_val) {
    if (!col_nm %in% names(df)) df[[col_nm]] <- rep(default_val, nrow(df))
    df
  }
  
  # 1. Ensure master_tb has parsed uncertainty columns (call upstream parser if needed)
  req_parsed_cols <- c("Cost_CI_Lower_Status", "Outcome_CI_Lower_Status", "CE_CI_Lower_Status")
  if (!all(req_parsed_cols %in% names(master_tb)) &&
      exists("transform_master_uncertainty_bounds", mode = "function")) {
    master_tb <- call_with_opt_ontology(
      transform_master_uncertainty_bounds,
      master_tb,
      ontology_ls = ontology_ls
    )
  }
  
  m_tb <- master_tb %>%
    dplyr::mutate(
      .row_id  = dplyr::row_number(),
      Paper_id = as.character(.data$Paper_id)
    ) %>%
    ensure_col("Perspective", NA_character_) %>%
    ensure_col("Time_Horizon", NA_character_) %>%
    ensure_col("Outcome_Measure", NA_character_) %>%
    ensure_col("Incremental_Cost", NA_real_) %>%
    ensure_col("Cost_CI_Lower", NA_real_) %>%
    ensure_col("Cost_CI_Upper", NA_real_) %>%
    ensure_col("Cost_CI_Lower_Status", NA_character_) %>%
    ensure_col("Cost_CI_Upper_Status", NA_character_) %>%
    ensure_col("Incremental_Outcome", NA_real_) %>%
    ensure_col("Outcome_CI_Lower", NA_real_) %>%
    ensure_col("Outcome_CI_Upper", NA_real_) %>%
    ensure_col("Outcome_CI_Lower_Status", NA_character_) %>%
    ensure_col("Outcome_CI_Upper_Status", NA_character_) %>%
    ensure_col("Cost_Effectiveness_Value", NA_real_) %>%
    ensure_col("Cost_Effectiveness_Status", NA_character_) %>%
    ensure_col("CE_CI_Lower", NA_real_) %>%
    ensure_col("CE_CI_Upper", NA_real_) %>%
    ensure_col("CE_CI_Lower_Status", NA_character_) %>%
    ensure_col("CE_CI_Upper_Status", NA_character_)
  
  # Snapshot Master originals before any Extended backfill or manual overrides
  m_tb <- m_tb %>%
    dplyr::mutate(
      Master_Orig_Cost        = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      Master_Orig_Outcome     = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      Master_Orig_CE          = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      Master_Orig_CE_Status   = as.character(.data$Cost_Effectiveness_Status),
      Cost_Point_Source       = dplyr::if_else(!is.na(.data$Master_Orig_Cost), "Master_Original", NA_character_),
      Cost_CI_Source          = dplyr::if_else(!is.na(.data$Cost_CI_Lower_Status), "Master_Original", NA_character_),
      Outcome_Point_Source    = dplyr::if_else(!is.na(.data$Master_Orig_Outcome), "Master_Original", NA_character_),
      Outcome_CI_Source       = dplyr::if_else(!is.na(.data$Outcome_CI_Lower_Status), "Master_Original", NA_character_),
      CE_Point_Source         = dplyr::if_else(
        !is.na(.data$Master_Orig_CE) | dplyr::coalesce(.data$Master_Orig_CE_Status, "") %in% c("Dominant", "Dominated"),
        "Master_Original",
        NA_character_
      ),
      CE_CI_Source            = dplyr::if_else(!is.na(.data$CE_CI_Lower_Status), "Master_Original", NA_character_)
    )
  
  # 2. Parse Extended (Cost/Outcome) and Extended + Summary (CE)
  ext_cost_out_tb <- call_with_opt_ontology(
    get_cost_outcome_results_from_extended_tb,
    extended_tb = extended_tb,
    ontology_ls = ontology_ls
  )
  ext_ce_tb <- call_with_opt_ontology(
    get_ce_bounds_from_extended_tb,
    extended_tb = extended_tb,
    summary_tb  = summary_tb,
    ontology_ls = ontology_ls
  )
  
  # Helpers for context matching
  norm_str <- function(x) {
    stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), "")))
  }
  
  token_jaccard_dbl <- function(a, b) {
    a_chr <- norm_str(a)
    b_chr <- norm_str(b)
    if (!nzchar(a_chr) || !nzchar(b_chr)) return(0)
    if (stringr::str_detect(a_chr, stringr::fixed(b_chr)) ||
        stringr::str_detect(b_chr, stringr::fixed(a_chr))) {
      return(1)
    }
    ta <- unique(unlist(stringr::str_extract_all(a_chr, "[a-z0-9]{2,}")))
    tb <- unique(unlist(stringr::str_extract_all(b_chr, "[a-z0-9]{2,}")))
    stop_w <- c("vs", "versus", "and", "the", "with", "for", "care", "usual", "standard", "treatment", "group", "control", "no", "intervention")
    ta <- setdiff(ta, stop_w)
    tb <- setdiff(tb, stop_w)
    if (length(ta) == 0L || length(tb) == 0L) return(0)
    length(intersect(ta, tb)) / length(union(ta, tb))
  }
  
  format_cand_label_chr <- function(int_val, txt_val) {
    if (!is.na(int_val) && nzchar(int_val)) {
      paste0("[", int_val, "] ", txt_val)
    } else {
      as.character(txt_val)
    }
  }
  
  # Match best candidate(s) for a single master row and metric type
  match_one_metric_ls <- function(row_df, cand_tb, metric_type, int_col, comp_col) {
    empty_res <- list(
      pt = NA_real_, pt_st = NA_character_,
      lo = NA_real_, hi = NA_real_, lo_st = NA_character_, hi_st = NA_character_,
      txt = NA_character_, conf = "Unmatched", is_tie = FALSE
    )
    
    pid <- row_df$Paper_id[1L]
    sub_tb <- cand_tb[cand_tb$Paper_id == pid & cand_tb$Metric_Type == metric_type, , drop = FALSE]
    if (nrow(sub_tb) == 0L) return(empty_res)
    
    # Prefer Base_Case over Sensitivity when both exist
    if (any(dplyr::coalesce(sub_tb$Ext_Analysis_Type, "Base_Case") == "Base_Case")) {
      sub_tb <- sub_tb[dplyr::coalesce(sub_tb$Ext_Analysis_Type, "Base_Case") == "Base_Case", , drop = FALSE]
    }
    
    m_persp <- as.character(row_df$Perspective[1L])
    m_horiz <- as.character(row_df$Time_Horizon[1L])
    m_meas  <- as.character(row_df$Outcome_Measure[1L])
    m_int   <- if (!is.na(int_col)) as.character(row_df[[int_col]][1L]) else NA_character_
    m_comp  <- if (!is.na(comp_col)) as.character(row_df[[comp_col]][1L]) else NA_character_
    
    # Hard context filters (drop explicit conflicts; keep NAs as wildcards)
    if (!is.na(m_persp) && nzchar(m_persp) && m_persp != "Unspecified_Multi_Perspective") {
      keep_p <- is.na(sub_tb$Ext_Perspective) | !nzchar(sub_tb$Ext_Perspective) |
        norm_str(sub_tb$Ext_Perspective) == norm_str(m_persp)
      sub_tb <- sub_tb[keep_p, , drop = FALSE]
      if (nrow(sub_tb) == 0L) return(empty_res)
    }
    
    if (!is.na(m_horiz) && nzchar(m_horiz)) {
      keep_h <- is.na(sub_tb$Ext_Time_Horizon) | !nzchar(sub_tb$Ext_Time_Horizon) |
        norm_str(sub_tb$Ext_Time_Horizon) == norm_str(m_horiz)
      sub_tb <- sub_tb[keep_h, , drop = FALSE]
      if (nrow(sub_tb) == 0L) return(empty_res)
    }
    
    if (metric_type %in% c("Incremental_Outcome", "Cost_Effectiveness") &&
        !is.na(m_meas) && nzchar(m_meas)) {
      keep_m <- is.na(sub_tb$Ext_Outcome_Measure) | !nzchar(sub_tb$Ext_Outcome_Measure) |
        norm_str(sub_tb$Ext_Outcome_Measure) == norm_str(m_meas)
      sub_tb <- sub_tb[keep_m, , drop = FALSE]
      if (nrow(sub_tb) == 0L) return(empty_res)
    }
    
    # Cost subtype priority filter
    if (metric_type == "Incremental_Cost" && cost_priority_chr != "any") {
      st_vec <- dplyr::coalesce(sub_tb$Cost_Subtype, "unspecified")
      if (cost_priority_chr == "total_first") {
        if (any(st_vec == "total")) {
          sub_tb <- sub_tb[st_vec == "total", , drop = FALSE]
        } else if (any(st_vec == "unspecified")) {
          sub_tb <- sub_tb[st_vec == "unspecified", , drop = FALSE]
        }
      } else if (cost_priority_chr == "healthcare_first") {
        if (any(st_vec == "healthcare_utilisation")) {
          sub_tb <- sub_tb[st_vec == "healthcare_utilisation", , drop = FALSE]
        } else if (any(st_vec == "total")) {
          sub_tb <- sub_tb[st_vec == "total", , drop = FALSE]
        }
      }
    }
    
    # Score remaining candidates
    n_c <- nrow(sub_tb)
    scores <- numeric(n_c)
    for (j in seq_len(n_c)) {
      sc <- 0
      if (!is.na(m_persp) && !is.na(sub_tb$Ext_Perspective[j]) &&
          norm_str(m_persp) == norm_str(sub_tb$Ext_Perspective[j])) sc <- sc + 3
      if (!is.na(m_horiz) && !is.na(sub_tb$Ext_Time_Horizon[j]) &&
          norm_str(m_horiz) == norm_str(sub_tb$Ext_Time_Horizon[j])) sc <- sc + 3
      if (!is.na(m_meas) && !is.na(sub_tb$Ext_Outcome_Measure[j]) &&
          norm_str(m_meas) == norm_str(sub_tb$Ext_Outcome_Measure[j])) sc <- sc + 4
      
      # Intervention / comparator similarity (for multi-arm papers)
      if (!is.na(m_int) && !is.na(sub_tb$Ext_Intervention[j])) {
        # Bundled '|' interventions should not arbitrarily pick one arm over another
        if (!stringr::str_detect(m_int, "\\|")) {
          sc <- sc + 4 * token_jaccard_dbl(m_int, sub_tb$Ext_Intervention[j])
        }
      }
      if (!is.na(m_comp) && !is.na(sub_tb$Ext_Comparator[j])) {
        sc <- sc + 2 * token_jaccard_dbl(m_comp, sub_tb$Ext_Comparator[j])
      }
      
      # Prefer candidates carrying CI bounds
      if (!is.na(sub_tb$Ext_CI_Lower_Status[j])) sc <- sc + 1
      
      # For CE, tie-break slightly toward matching point estimate if Master already has one
      if (metric_type == "Cost_Effectiveness") {
        m_ce <- row_df$Master_Orig_CE[1L]
        e_ce <- sub_tb$Ext_Point_Estimate[j]
        if (!is.na(m_ce) && !is.na(e_ce) &&
            abs(m_ce - e_ce) <= max(1, 0.05 * abs(m_ce))) {
          sc <- sc + 2
        }
      }
      scores[j] <- sc
    }
    
    best_idx <- which(abs(scores - max(scores)) < 1e-9)
    top_tb   <- sub_tb[best_idx, , drop = FALSE]
    
    # Deduplicate numerically/qualitatively identical candidates (e.g. Extended & Summary agree)
    dedup_key <- paste(
      round(dplyr::coalesce(top_tb$Ext_Point_Estimate, -999999999), 4),
      dplyr::coalesce(if ("Ext_Point_Status" %in% names(top_tb)) top_tb$Ext_Point_Status else NA_character_, ""),
      round(dplyr::coalesce(top_tb$Ext_CI_Lower, -999999999), 4),
      round(dplyr::coalesce(top_tb$Ext_CI_Upper, -999999999), 4),
      dplyr::coalesce(top_tb$Ext_CI_Lower_Status, ""),
      dplyr::coalesce(top_tb$Ext_CI_Upper_Status, ""),
      sep = "|"
    )
    top_tb <- top_tb[!duplicated(dedup_key), , drop = FALSE]
    
    if (nrow(top_tb) > 1L) {
      tie_txt <- paste0(
        "AMBIGUOUS_TIE: ",
        paste(
          mapply(format_cand_label_chr, top_tb$Ext_Intervention, top_tb$Ext_Metric_Text),
          collapse = " || "
        )
      )
      if (tie_policy_chr == "flag_and_leave_na") {
        return(list(
          pt = NA_real_, pt_st = NA_character_,
          lo = NA_real_, hi = NA_real_, lo_st = NA_character_, hi_st = NA_character_,
          txt = tie_txt, conf = "Ambiguous", is_tie = TRUE
        ))
      } else {
        pick <- top_tb[1L, , drop = FALSE]
        return(list(
          pt = pick$Ext_Point_Estimate[1L],
          pt_st = if ("Ext_Point_Status" %in% names(pick)) pick$Ext_Point_Status[1L] else NA_character_,
          lo = pick$Ext_CI_Lower[1L], hi = pick$Ext_CI_Upper[1L],
          lo_st = pick$Ext_CI_Lower_Status[1L], hi_st = pick$Ext_CI_Upper_Status[1L],
          txt = tie_txt, conf = "Ambiguous", is_tie = TRUE
        ))
      }
    }
    
    pick <- top_tb[1L, , drop = FALSE]
    conf_lbl <- if (max(scores) >= 4) "High" else "Moderate"
    list(
      pt = pick$Ext_Point_Estimate[1L],
      pt_st = if ("Ext_Point_Status" %in% names(pick)) pick$Ext_Point_Status[1L] else NA_character_,
      lo = pick$Ext_CI_Lower[1L], hi = pick$Ext_CI_Upper[1L],
      lo_st = pick$Ext_CI_Lower_Status[1L], hi_st = pick$Ext_CI_Upper_Status[1L],
      txt = format_cand_label_chr(pick$Ext_Intervention[1L], pick$Ext_Metric_Text[1L]),
      conf = conf_lbl,
      is_tie = FALSE
    )
  }
  
  int_col  <- intersect(c("Final_Intervention", "Intervention"), names(m_tb))[1L]
  comp_col <- intersect(c("Final_Comparator", "Comparator"), names(m_tb))[1L]
  res_col  <- intersect(c("Final_Result_Text", "Result_Text", "CE_Result_Text"), names(m_tb))[1L]
  ctry_col <- intersect(c("Country", "Study_Country", "Setting_Country"), names(m_tb))[1L]
  
  n_rows <- nrow(m_tb)
  
  # Pre-allocate matched vectors
  ext_cost_pt <- ext_cost_lo <- ext_cost_hi <- rep(NA_real_, n_rows)
  ext_cost_lo_st <- ext_cost_hi_st <- ext_cost_txt <- ext_cost_conf <- rep(NA_character_, n_rows)
  cost_tie <- rep(FALSE, n_rows)
  
  ext_out_pt <- ext_out_lo <- ext_out_hi <- rep(NA_real_, n_rows)
  ext_out_lo_st <- ext_out_hi_st <- ext_out_txt <- ext_out_conf <- rep(NA_character_, n_rows)
  out_tie <- rep(FALSE, n_rows)
  
  ext_ce_pt <- ext_ce_lo <- ext_ce_hi <- rep(NA_real_, n_rows)
  ext_ce_pt_st <- ext_ce_lo_st <- ext_ce_hi_st <- ext_ce_txt <- ext_ce_conf <- rep(NA_character_, n_rows)
  ce_tie <- rep(FALSE, n_rows)
  
  for (i in seq_len(n_rows)) {
    r_df <- m_tb[i, , drop = FALSE]
    
    mc <- match_one_metric_ls(r_df, ext_cost_out_tb, "Incremental_Cost", int_col, comp_col)
    ext_cost_pt[i]    <- mc$pt
    ext_cost_lo[i]    <- mc$lo
    ext_cost_hi[i]    <- mc$hi
    ext_cost_lo_st[i] <- mc$lo_st
    ext_cost_hi_st[i] <- mc$hi_st
    ext_cost_txt[i]   <- mc$txt
    ext_cost_conf[i]  <- mc$conf
    cost_tie[i]       <- mc$is_tie
    
    mo <- match_one_metric_ls(r_df, ext_cost_out_tb, "Incremental_Outcome", int_col, comp_col)
    ext_out_pt[i]    <- mo$pt
    ext_out_lo[i]    <- mo$lo
    ext_out_hi[i]    <- mo$hi
    ext_out_lo_st[i] <- mo$lo_st
    ext_out_hi_st[i] <- mo$hi_st
    ext_out_txt[i]   <- mo$txt
    ext_out_conf[i]  <- mo$conf
    out_tie[i]       <- mo$is_tie
    
    mce <- match_one_metric_ls(r_df, ext_ce_tb, "Cost_Effectiveness", int_col, comp_col)
    ext_ce_pt[i]    <- mce$pt
    ext_ce_pt_st[i] <- mce$pt_st
    ext_ce_lo[i]    <- mce$lo
    ext_ce_hi[i]    <- mce$hi
    ext_ce_lo_st[i] <- mce$lo_st
    ext_ce_hi_st[i] <- mce$hi_st
    ext_ce_txt[i]   <- mce$txt
    ext_ce_conf[i]  <- mce$conf
    ce_tie[i]       <- mce$is_tie
  }
  
  # 3. AUD-Default Currency Guard (treats $, A$, AU$, AUD as AUD; flags GBP, USD, EUR, etc.)
  master_res_chr <- if (!is.na(res_col)) as.character(m_tb[[res_col]]) else rep(NA_character_, n_rows)
  master_curr_chr   <- get_currency_code(master_res_chr)
  ext_cost_curr_chr <- get_currency_code(ext_cost_txt)
  ext_ce_curr_chr   <- get_currency_code(ext_ce_txt)
  
  non_aud_master_lgl <- validate_non_aud_currency(master_curr_chr)
  non_aud_cost_lgl   <- validate_non_aud_currency(ext_cost_curr_chr)
  non_aud_ce_lgl     <- validate_non_aud_currency(ext_ce_curr_chr)
  
  unverified_bare_dollar_lgl <- if (!is.na(ctry_col)) {
    ctry_low <- norm_str(m_tb[[ctry_col]])
    nzchar(ctry_low) & !stringr::str_detect(ctry_low, "\\baustralia\\b|\\bau\\b") &
      dplyr::coalesce(master_curr_chr, "") == "AUD_BARE_DOLLAR"
  } else {
    rep(FALSE, n_rows)
  }
  
  # 4. Apply Guarded Extended Backfill (Point-in-CI + Non-AUD Currency Blocks)
  cost_pt_outside_backfill <- rep(FALSE, n_rows)
  out_pt_outside_backfill  <- rep(FALSE, n_rows)
  ce_pt_outside_backfill   <- rep(FALSE, n_rows)
  
  for (i in seq_len(n_rows)) {
    # --- COST ---
    if (backfill_point_estimates_lgl && is.na(m_tb$Incremental_Cost[i]) &&
        !is.na(ext_cost_pt[i]) && !non_aud_cost_lgl[i]) {
      m_tb$Incremental_Cost[i]  <- ext_cost_pt[i]
      m_tb$Cost_Point_Source[i] <- "Extended_Backfill"
    }
    
    if (is.na(m_tb$Cost_CI_Lower_Status[i]) && !is.na(ext_cost_lo_st[i]) && !non_aud_cost_lgl[i]) {
      cur_pt <- m_tb$Incremental_Cost[i]
      pt_ok  <- TRUE
      if (!is.na(cur_pt) && identical(ext_cost_lo_st[i], "Numeric") && identical(ext_cost_hi_st[i], "Numeric")) {
        tol <- max(1e-6, 1e-4 * abs(cur_pt))
        pt_ok <- (cur_pt >= ext_cost_lo[i] - tol) && (cur_pt <= ext_cost_hi[i] + tol)
      }
      if (pt_ok) {
        m_tb$Cost_CI_Lower[i]        <- ext_cost_lo[i]
        m_tb$Cost_CI_Upper[i]        <- ext_cost_hi[i]
        m_tb$Cost_CI_Lower_Status[i] <- ext_cost_lo_st[i]
        m_tb$Cost_CI_Upper_Status[i] <- ext_cost_hi_st[i]
        m_tb$Cost_CI_Source[i]       <- "Extended_Backfill"
      } else {
        cost_pt_outside_backfill[i] <- TRUE
      }
    }
    
    # --- OUTCOME (currency-invariant) ---
    if (backfill_point_estimates_lgl && is.na(m_tb$Incremental_Outcome[i]) && !is.na(ext_out_pt[i])) {
      m_tb$Incremental_Outcome[i]  <- ext_out_pt[i]
      m_tb$Outcome_Point_Source[i] <- "Extended_Backfill"
    }
    
    if (is.na(m_tb$Outcome_CI_Lower_Status[i]) && !is.na(ext_out_lo_st[i])) {
      cur_pt <- m_tb$Incremental_Outcome[i]
      pt_ok  <- TRUE
      if (!is.na(cur_pt) && identical(ext_out_lo_st[i], "Numeric") && identical(ext_out_hi_st[i], "Numeric")) {
        tol <- max(1e-6, 1e-4 * abs(cur_pt))
        pt_ok <- (cur_pt >= ext_out_lo[i] - tol) && (cur_pt <= ext_out_hi[i] + tol)
      }
      if (pt_ok) {
        m_tb$Outcome_CI_Lower[i]        <- ext_out_lo[i]
        m_tb$Outcome_CI_Upper[i]        <- ext_out_hi[i]
        m_tb$Outcome_CI_Lower_Status[i] <- ext_out_lo_st[i]
        m_tb$Outcome_CI_Upper_Status[i] <- ext_out_hi_st[i]
        m_tb$Outcome_CI_Source[i]       <- "Extended_Backfill"
      } else {
        out_pt_outside_backfill[i] <- TRUE
      }
    }
    
    # --- CE (allow status-only Dominant/Dominated backfills even if non-AUD; block numeric non-AUD) ---
    ce_has_num_ci <- identical(ext_ce_lo_st[i], "Numeric") || identical(ext_ce_hi_st[i], "Numeric")
    ce_fx_blocked <- non_aud_ce_lgl[i] && ce_has_num_ci
    
    if (backfill_point_estimates_lgl && is.na(m_tb$CE_Point_Source[i]) &&
        (!is.na(ext_ce_pt[i]) || dplyr::coalesce(ext_ce_pt_st[i], "") %in% c("Dominant", "Dominated"))) {
      if (!(non_aud_ce_lgl[i] && !is.na(ext_ce_pt[i]))) {
        m_tb$Cost_Effectiveness_Value[i]  <- ext_ce_pt[i]
        m_tb$Cost_Effectiveness_Status[i] <- ext_ce_pt_st[i]
        m_tb$CE_Point_Source[i]           <- "Extended_Backfill"
      }
    }
    
    if (is.na(m_tb$CE_CI_Lower_Status[i]) && !is.na(ext_ce_lo_st[i]) && !ce_fx_blocked) {
      cur_pt <- m_tb$Cost_Effectiveness_Value[i]
      pt_ok  <- TRUE
      if (!is.na(cur_pt) && identical(ext_ce_lo_st[i], "Numeric") && identical(ext_ce_hi_st[i], "Numeric")) {
        tol <- max(1e-6, 1e-4 * abs(cur_pt))
        pt_ok <- (cur_pt >= ext_ce_lo[i] - tol) && (cur_pt <= ext_ce_hi[i] + tol)
      }
      if (pt_ok) {
        m_tb$CE_CI_Lower[i]        <- ext_ce_lo[i]
        m_tb$CE_CI_Upper[i]        <- ext_ce_hi[i]
        m_tb$CE_CI_Lower_Status[i] <- ext_ce_lo_st[i]
        m_tb$CE_CI_Upper_Status[i] <- ext_ce_hi_st[i]
        m_tb$CE_CI_Source[i]       <- "Extended_Backfill"
      } else {
        ce_pt_outside_backfill[i] <- TRUE
      }
    }
  }
  
  # 5. Apply Manual Overrides (if overrides_tb supplied)
  override_applied_lgl <- rep(FALSE, n_rows)
  if (!is.null(overrides_tb) && nrow(overrides_tb) > 0L && "Paper_id" %in% names(overrides_tb)) {
    num_ov_cols <- c(
      "Incremental_Cost", "Cost_CI_Lower", "Cost_CI_Upper",
      "Incremental_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper",
      "Cost_Effectiveness_Value", "CE_CI_Lower", "CE_CI_Upper"
    )
    chr_ov_cols <- c(
      "Cost_CI_Lower_Status", "Cost_CI_Upper_Status",
      "Outcome_CI_Lower_Status", "Outcome_CI_Upper_Status",
      "Cost_Effectiveness_Status", "CE_CI_Lower_Status", "CE_CI_Upper_Status"
    )
    key_candidates <- intersect(
      c("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure"),
      names(overrides_tb)
    )
    
    for (k in seq_len(nrow(overrides_tb))) {
      ov <- overrides_tb[k, , drop = FALSE]
      hit <- rep(TRUE, n_rows)
      for (kc in key_candidates) {
        ov_v <- as.character(ov[[kc]][1L])
        if (!is.na(ov_v) && nzchar(stringr::str_squish(ov_v))) {
          hit <- hit & (norm_str(m_tb[[kc]]) == norm_str(ov_v))
        }
      }
      hit_idx <- which(hit)
      if (length(hit_idx) == 0L) next
      
      override_applied_lgl[hit_idx] <- TRUE
      for (nc in intersect(num_ov_cols, names(ov))) {
        val <- suppressWarnings(as.numeric(ov[[nc]][1L]))
        if (!is.na(val)) {
          m_tb[[nc]][hit_idx] <- val
          if (nc == "Incremental_Cost")         m_tb$Cost_Point_Source[hit_idx]    <- "Manual_Override"
          if (nc %in% c("Cost_CI_Lower", "Cost_CI_Upper")) m_tb$Cost_CI_Source[hit_idx] <- "Manual_Override"
          if (nc == "Incremental_Outcome")      m_tb$Outcome_Point_Source[hit_idx] <- "Manual_Override"
          if (nc %in% c("Outcome_CI_Lower", "Outcome_CI_Upper")) m_tb$Outcome_CI_Source[hit_idx] <- "Manual_Override"
          if (nc == "Cost_Effectiveness_Value") m_tb$CE_Point_Source[hit_idx]      <- "Manual_Override"
          if (nc %in% c("CE_CI_Lower", "CE_CI_Upper")) m_tb$CE_CI_Source[hit_idx]  <- "Manual_Override"
        }
      }
      for (cc in intersect(chr_ov_cols, names(ov))) {
        val <- stringr::str_squish(as.character(ov[[cc]][1L]))
        if (!is.na(val) && nzchar(val)) {
          m_tb[[cc]][hit_idx] <- val
          if (cc %in% c("Cost_CI_Lower_Status", "Cost_CI_Upper_Status")) m_tb$Cost_CI_Source[hit_idx] <- "Manual_Override"
          if (cc %in% c("Outcome_CI_Lower_Status", "Outcome_CI_Upper_Status")) m_tb$Outcome_CI_Source[hit_idx] <- "Manual_Override"
          if (cc == "Cost_Effectiveness_Status") m_tb$CE_Point_Source[hit_idx] <- "Manual_Override"
          if (cc %in% c("CE_CI_Lower_Status", "CE_CI_Upper_Status")) m_tb$CE_CI_Source[hit_idx] <- "Manual_Override"
        }
      }
    }
  }
  
  # 6. Attach Matched Columns & Build QA Flags
  m_tb <- m_tb %>%
    dplyr::mutate(
      Ext_Matched_Cost         = ext_cost_pt,
      Matched_Cost_Ext_Text    = ext_cost_txt,
      Cost_Match_Confidence    = ext_cost_conf,
      Ext_Matched_Outcome      = ext_out_pt,
      Matched_Outcome_Ext_Text = ext_out_txt,
      Outcome_Match_Confidence = ext_out_conf,
      Ext_Matched_CE           = ext_ce_pt,
      Matched_CE_Ext_Text      = ext_ce_txt,
      CE_Match_Confidence      = ext_ce_conf,
      Master_Currency          = master_curr_chr,
      Ext_Cost_Currency        = ext_cost_curr_chr,
      Ext_CE_Currency          = ext_ce_curr_chr
    )
  
  is_disagree_lgl <- function(a, b, rel_tol = 0.10, abs_tol = 1e-4) {
    !is.na(a) & !is.na(b) &
      abs(a - b) > abs_tol &
      (abs(a - b) / pmax(abs(a), abs(b), 1e-9)) > rel_tol
  }
  
  is_outside_ci_lgl <- function(pt, lo, hi, lo_st, hi_st) {
    !is.na(pt) &
      dplyr::coalesce(lo_st, "") == "Numeric" &
      dplyr::coalesce(hi_st, "") == "Numeric" &
      !is.na(lo) & !is.na(hi) &
      (pt < lo - pmax(1e-6, 1e-4 * abs(pt)) | pt > hi + pmax(1e-6, 1e-4 * abs(pt)))
  }
  
  qa_flags_chr <- vapply(seq_len(n_rows), function(i) {
    fl <- character()
    
    if (cost_tie[i] && !override_applied_lgl[i]) fl <- c(fl, "COST_AMBIGUOUS_TIE")
    if (out_tie[i]  && !override_applied_lgl[i]) fl <- c(fl, "OUTCOME_AMBIGUOUS_TIE")
    if (ce_tie[i]   && !override_applied_lgl[i]) fl <- c(fl, "CE_AMBIGUOUS_TIE")
    
    if (is_outside_ci_lgl(
      m_tb$Incremental_Cost[i], m_tb$Cost_CI_Lower[i], m_tb$Cost_CI_Upper[i],
      m_tb$Cost_CI_Lower_Status[i], m_tb$Cost_CI_Upper_Status[i]
    )) {
      fl <- c(fl, "COST_POINT_OUTSIDE_CI")
    } else if (cost_pt_outside_backfill[i] && !override_applied_lgl[i]) {
      fl <- c(fl, "COST_BACKFILL_POINT_OUTSIDE_CI")
    }
    
    if (is_outside_ci_lgl(
      m_tb$Incremental_Outcome[i], m_tb$Outcome_CI_Lower[i], m_tb$Outcome_CI_Upper[i],
      m_tb$Outcome_CI_Lower_Status[i], m_tb$Outcome_CI_Upper_Status[i]
    )) {
      fl <- c(fl, "OUTCOME_POINT_OUTSIDE_CI")
    } else if (out_pt_outside_backfill[i] && !override_applied_lgl[i]) {
      fl <- c(fl, "OUTCOME_BACKFILL_POINT_OUTSIDE_CI")
    }
    
    if (is_outside_ci_lgl(
      m_tb$Cost_Effectiveness_Value[i], m_tb$CE_CI_Lower[i], m_tb$CE_CI_Upper[i],
      m_tb$CE_CI_Lower_Status[i], m_tb$CE_CI_Upper_Status[i]
    )) {
      fl <- c(fl, "CE_POINT_OUTSIDE_CI")
    } else if (ce_pt_outside_backfill[i] && !override_applied_lgl[i]) {
      fl <- c(fl, "CE_BACKFILL_POINT_OUTSIDE_CI")
    }
    
    if (!non_aud_cost_lgl[i] && !override_applied_lgl[i] &&
        is_disagree_lgl(m_tb$Master_Orig_Cost[i], m_tb$Ext_Matched_Cost[i])) {
      fl <- c(fl, "COST_MASTER_EXT_DISAGREE")
    }
    if (!override_applied_lgl[i] &&
        is_disagree_lgl(m_tb$Master_Orig_Outcome[i], m_tb$Ext_Matched_Outcome[i])) {
      fl <- c(fl, "OUTCOME_MASTER_EXT_DISAGREE")
    }
    if (!non_aud_ce_lgl[i] && !override_applied_lgl[i] &&
        is_disagree_lgl(m_tb$Master_Orig_CE[i], m_tb$Ext_Matched_CE[i])) {
      fl <- c(fl, "CE_MASTER_EXT_DISAGREE")
    }
    
    # AUD-default currency flags (bypassed only once manually overridden)
    if ((non_aud_master_lgl[i] || non_aud_cost_lgl[i] || non_aud_ce_lgl[i]) &&
        !override_applied_lgl[i]) {
      fl <- c(fl, "NON_AUD_CURRENCY")
    }
    if (unverified_bare_dollar_lgl[i] && !override_applied_lgl[i]) {
      fl <- c(fl, "UNVERIFIED_BARE_DOLLAR_NON_AU")
    }
    
    if (length(fl) == 0L) NA_character_ else paste(unique(fl), collapse = "; ")
  }, character(1L))
  
  m_tb$QA_Flags <- qa_flags_chr
  
  # 7. QA Audit & QA Summary Tables
  qa_audit_tb <- m_tb %>%
    dplyr::select(
      dplyr::any_of(c(
        "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
        "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
        "Cost_CI_Lower", "Cost_CI_Upper", "Cost_CI_Source",
        "Master_Orig_Outcome", "Ext_Matched_Outcome", "Incremental_Outcome",
        "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_CI_Source",
        "Master_Orig_CE", "Ext_Matched_CE", "Cost_Effectiveness_Value",
        "Cost_Effectiveness_Status", "CE_CI_Lower", "CE_CI_Upper", "CE_CI_Source",
        "Master_Currency", "Ext_Cost_Currency", "Ext_CE_Currency",
        "QA_Flags",
        "Matched_Cost_Ext_Text", "Matched_Outcome_Ext_Text", "Matched_CE_Ext_Text"
      ))
    )
  
  non_empty_flags <- qa_flags_chr[!is.na(qa_flags_chr) & nzchar(qa_flags_chr)]
  qa_summary_tb <- if (length(non_empty_flags) == 0L) {
    tibble::tibble(QA_Flags = character(), n = integer())
  } else {
    tibble::tibble(
      QA_Flags = unlist(stringr::str_split(non_empty_flags, ";\\s*"))
    ) %>%
      dplyr::count(.data$QA_Flags, sort = TRUE)
  }
  
  # 8. Visual Review Table (exactly 3 rows per master row: 1_Cost, 2_Outcome, 3_CE)
  raw_ext_map <- if (!is.null(extended_tb) && nrow(extended_tb) > 0L) {
    e_id <- intersect(c("Paper_id", "paper_id"), names(extended_tb))[1L]
    e_tx <- intersect(c("Results", "Result", "Text"), names(extended_tb))[1L]
    if (!is.na(e_id) && !is.na(e_tx)) {
      stats::setNames(
        vapply(split(as.character(extended_tb[[e_tx]]), as.character(extended_tb[[e_id]])),
               function(v) paste(unique(v[!is.na(v) & nzchar(v)]), collapse = " | "),
               character(1L)),
        names(split(as.character(extended_tb[[e_tx]]), as.character(extended_tb[[e_id]])))
      )
    } else character()
  } else character()
  
  raw_sum_map <- if (!is.null(summary_tb) && nrow(summary_tb) > 0L) {
    s_id <- intersect(c("Paper_id", "paper_id"), names(summary_tb))[1L]
    s_cols <- if (exists("get_summary_ce_result_cols", mode = "function")) {
      get_summary_ce_result_cols(summary_tb)
    } else {
      intersect(c("ICER", "Results", "Result", "Cost_Effectiveness", "Summary_Results"), names(summary_tb))
    }
    if (!is.na(s_id) && length(s_cols) > 0L) {
      sum_txt_vec <- apply(summary_tb[, s_cols, drop = FALSE], 1L, function(v) {
        v <- stringr::str_squish(as.character(v))
        paste(unique(v[!is.na(v) & nzchar(v)]), collapse = " | ")
      })
      sp <- split(sum_txt_vec, as.character(summary_tb[[s_id]]))
      stats::setNames(
        vapply(sp, function(v) paste(unique(v[nzchar(v)]), collapse = " | "), character(1L)),
        names(sp)
      )
    } else character()
  } else character()
  
  fmt_bound_chr <- function(val, st, digits = 2L) {
    if (!is.na(st) && st %in% c("Dominant", "Dominated", "Cost saving", "Cost increasing", "Superior", "Inferior")) {
      return(st)
    }
    if (!is.na(val)) {
      return(formatC(val, format = "f", digits = digits, big.mark = ","))
    }
    "NA"
  }
  
  fmt_extracted_chr <- function(pt, pt_st, lo, hi, lo_st, hi_st, digits = 2L) {
    p_s <- if (!is.na(pt_st) && pt_st %in% c("Dominant", "Dominated")) {
      pt_st
    } else if (!is.na(pt)) {
      formatC(pt, format = "f", digits = digits, big.mark = ",")
    } else {
      "NA"
    }
    sprintf("%s [%s, %s]", p_s, fmt_bound_chr(lo, lo_st, digits), fmt_bound_chr(hi, hi_st, digits))
  }
  
  vis_rows_ls <- vector("list", n_rows)
  for (i in seq_len(n_rows)) {
    pid <- m_tb$Paper_id[i]
    ctx <- paste(
      dplyr::coalesce(as.character(m_tb$Perspective[i]), "NA"),
      dplyr::coalesce(as.character(m_tb$Time_Horizon[i]), "NA"),
      dplyr::coalesce(as.character(m_tb$Outcome_Measure[i]), "NA"),
      sep = " | "
    )
    comp_str <- paste(
      dplyr::coalesce(if (!is.na(int_col)) as.character(m_tb[[int_col]][i]) else NA_character_, "NA"),
      "vs",
      dplyr::coalesce(if (!is.na(comp_col)) as.character(m_tb[[comp_col]][i]) else NA_character_, "NA")
    )
    r_ext <- if (pid %in% names(raw_ext_map)) unname(raw_ext_map[[pid]]) else NA_character_
    r_sum <- if (pid %in% names(raw_sum_map)) unname(raw_sum_map[[pid]]) else NA_character_
    
    vis_rows_ls[[i]] <- tibble::tibble(
      Paper_id   = rep(pid, 3L),
      Context    = rep(ctx, 3L),
      Comparison = rep(comp_str, 3L),
      Metric     = c("1_Cost", "2_Outcome", "3_CE"),
      Extracted  = c(
        fmt_extracted_chr(m_tb$Incremental_Cost[i], NA_character_, m_tb$Cost_CI_Lower[i], m_tb$Cost_CI_Upper[i], m_tb$Cost_CI_Lower_Status[i], m_tb$Cost_CI_Upper_Status[i], 2L),
        fmt_extracted_chr(m_tb$Incremental_Outcome[i], NA_character_, m_tb$Outcome_CI_Lower[i], m_tb$Outcome_CI_Upper[i], m_tb$Outcome_CI_Lower_Status[i], m_tb$Outcome_CI_Upper_Status[i], 3L),
        fmt_extracted_chr(m_tb$Cost_Effectiveness_Value[i], m_tb$Cost_Effectiveness_Status[i], m_tb$CE_CI_Lower[i], m_tb$CE_CI_Upper[i], m_tb$CE_CI_Lower_Status[i], m_tb$CE_CI_Upper_Status[i], 2L)
      ),
      Source_Text = c(
        m_tb$Matched_Cost_Ext_Text[i],
        m_tb$Matched_Outcome_Ext_Text[i],
        dplyr::coalesce(m_tb$Matched_CE_Ext_Text[i], master_res_chr[i])
      ),
      Provenance = c(
        sprintf("Pt:%s | CI:%s", dplyr::coalesce(m_tb$Cost_Point_Source[i], "NA"), dplyr::coalesce(m_tb$Cost_CI_Source[i], "NA")),
        sprintf("Pt:%s | CI:%s", dplyr::coalesce(m_tb$Outcome_Point_Source[i], "NA"), dplyr::coalesce(m_tb$Outcome_CI_Source[i], "NA")),
        sprintf("Pt:%s | CI:%s", dplyr::coalesce(m_tb$CE_Point_Source[i], "NA"), dplyr::coalesce(m_tb$CE_CI_Source[i], "NA"))
      ),
      Match_Confidence = c(
        m_tb$Cost_Match_Confidence[i],
        m_tb$Outcome_Match_Confidence[i],
        m_tb$CE_Match_Confidence[i]
      ),
      Raw_Extended_Text   = rep(r_ext, 3L),
      Raw_Summary_CE_Text = rep(r_sum, 3L)
    )
  }
  
  visual_review_tb <- dplyr::bind_rows(vis_rows_ls)
  master_ci_tb     <- dplyr::select(m_tb, -".row_id")
  
  list(
    master_ci_tb     = master_ci_tb,
    ext_cost_out_tb  = ext_cost_out_tb,
    ext_ce_tb        = ext_ce_tb,
    qa_audit_tb      = qa_audit_tb,
    qa_summary_tb    = qa_summary_tb,
    visual_review_tb = visual_review_tb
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



make_grain_conflict_audit <- function(
    evaluation_unit_tb,
    grain_cols_chr
) {
  evaluation_unit_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grain_cols_chr))) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::ungroup()
}
make_he_input_contract_ls <- function() {
  list(
    extended = tibble::tribble(
      ~canonical,               ~required, ~aliases,
      "Paper_id",               TRUE,      c("Paper_id", "paper_id", "PAPER_ID", "Study_ID"),
      "Results",                TRUE,      c("Results", "Result", "Text", "Results_Text"),
      "Author_Year",            TRUE,      c("Author_Year", "Citation", "Study_Label", "Author"),
      "Country",                TRUE,      c("Country", "Study_Country", "Setting_Country"),
      "Year_of_Pricing",        FALSE,     c("Year_of_Pricing", "Price_Year", "Costing_Year", "Year of pricing & Discounting"),
      "ICER_Text",              FALSE,     c("ICER_Text", "ICER", "ICER_ROI_BCR", "Cost_Effectiveness"),
      "Population extract",     FALSE,     c("Population extract", "Population_Extract", "Population"),
      "Diagnosis",              FALSE,     c("Diagnosis", "Condition"),
      "Setting_Category",       FALSE,     c("Setting_Category", "Setting"),
      "Study design (Cleaned)", FALSE,     c("Study design (Cleaned)", "Study_Design", "Study design"),
      "Intervention_Category",  FALSE,     c("Intervention_Category", "Intervention Category")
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
      ce      = c("Numeric", "Dominant", "Dominated")
    )
  )
}
make_he_pipeline_config_ls <- function(
    target_country_chr          = "Australia",
    target_currency_chr         = "AUD",
    target_price_year_int       = 2024L,
    cost_priority_chr           = "total_first",
    tie_policy_chr              = "flag_and_leave_na",
    ccemg_order_chr             = "inflate_then_ppp",
    missing_recent_index_chr    = "extrapolate_cagr",
    macro_cache_path_chr        = "data/cache/macro_index_tb.rds",
    refresh_macro_cache_lgl     = FALSE,
    grain_cols_chr              = c(
      "Paper_id", "Final_Intervention", "Final_Comparator",
      "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type"
    ),
    ontology_ls                 = make_he_extraction_ontology_ls(cost_priority_chr),
    ce_source_overrides_tb      = NULL, # Gate 1: Paper_id, [Perspective, Time_Horizon, Final_Intervention, Final_Comparator], Chosen_Source
    qa_overrides_tb             = NULL, # Gate 2: Paper_id, [context cols], Field_Name, Override_Value, Reason
    study_meta_overrides_tb     = NULL, # Gate 3: Paper_id, Country, Source_Currency, Source_Price_Year, Reason
    custom_health_overrides_tb  = NULL, # Gate 3 (optional): ISO3, Year, Health_Price_Index, Health_Price_Source
    custom_input_renames_ls     = list() # Stage 0 (optional): per-sheet c(Canonical = "Raw_Col") for new data cuts
) {
  list(
    target_country_chr         = target_country_chr,
    target_currency_chr        = target_currency_chr,
    target_price_year_int      = as.integer(target_price_year_int),
    cost_priority_chr          = cost_priority_chr,
    tie_policy_chr             = tie_policy_chr,
    ccemg_order_chr            = ccemg_order_chr,
    missing_recent_index_chr   = missing_recent_index_chr,
    macro_cache_path_chr       = macro_cache_path_chr,
    refresh_macro_cache_lgl    = refresh_macro_cache_lgl,
    grain_cols_chr             = grain_cols_chr,
    ontology_ls                = ontology_ls,
    ce_source_overrides_tb     = ce_source_overrides_tb,
    qa_overrides_tb            = qa_overrides_tb,
    study_meta_overrides_tb    = study_meta_overrides_tb,
    custom_health_overrides_tb = custom_health_overrides_tb,
    custom_input_renames_ls    = custom_input_renames_ls
  )
}
make_he_pipeline_results_ls <- function(
    raw_data_ls,
    assemble_master_fn, # Wraps your Stage 1 master-assembly steps: fn(adapted_inputs_ls, config_ls) -> list(master_tb, ce_comparison_tb, ...)
    config_ls = make_he_pipeline_config_ls(),
    stop_after_stage_chr = c("stage5_export", "stage0_schema", "stage1_master", "stage2_extract", "stage3_pricing", "stage4_harmonise"),
    html_out_path_chr = NULL,
    open_browser_lgl = FALSE
) {
  stop_after_stage_chr <- match.arg(stop_after_stage_chr)
  res_ls <- list(config_ls = config_ls, review_gates = list())
  
  # --- STAGE 0: Schema Validation & Input Adaptation ---
  res_ls$schema_report_tb <- validate_input_schema(raw_data_ls, strict_lgl = TRUE)
  res_ls$adapted_inputs_ls <- adapt_input_data_ls(
    raw_data_ls       = raw_data_ls,
    schema_report_tb  = res_ls$schema_report_tb,
    custom_renames_ls = config_ls$custom_input_renames_ls
  )
  if (stop_after_stage_chr == "stage0_schema") return(res_ls)
  
  # --- STAGE 1: Master Table Assembly & Gate 1 Review ---
  s1_ls <- assemble_master_fn(res_ls$adapted_inputs_ls, config_ls)
  master_tb <- s1_ls$master_tb
  
  if (!is.null(s1_ls$ce_comparison_tb)) {
    master_tb <- transform_to_chosen_ce_source(
      master_tb           = master_tb,
      ce_comparison_tb    = s1_ls$ce_comparison_tb,
      default_source_chr  = "summary",
      source_overrides_tb = config_ls$ce_source_overrides_tb
    )
  }
  
  validation_tb <- validate_master_table(master_tb, config_ls$grain_cols_chr)
  res_ls$stage1_ls <- list(
    master_tb        = master_tb,
    validation_tb    = validation_tb,
    grain_audit_tb   = make_grain_conflict_audit(master_tb, config_ls$grain_cols_chr),
    ce_comparison_tb = s1_ls$ce_comparison_tb
  )
  res_ls$review_gates$gate1_ontology_and_grain <- list(
    validation_tb     = validation_tb,
    warning_queue_tb  = make_warning_flagged_candidates_tb(master_tb, validation_tb, s1_ls$ce_comparison_tb)
  )
  if (stop_after_stage_chr == "stage1_master") return(res_ls)
  
  # --- STAGE 2: Uncertainty Extraction, Backfill & Gate 2 Review ---
  he_pipe_ls <- make_extraction_results_ls(
    master_tb                    = master_tb,
    extended_tb                  = res_ls$adapted_inputs_ls$extended,
    summary_tb                   = res_ls$adapted_inputs_ls$summary,
    cost_priority_chr            = config_ls$cost_priority_chr,
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr               = config_ls$tie_policy_chr,
    overrides_tb                 = NULL, # Apply standardized long-format overrides below
    ontology_ls                  = config_ls$ontology_ls
  )
  
  if (!is.null(config_ls$qa_overrides_tb) && nrow(config_ls$qa_overrides_tb) > 0L) {
    he_pipe_ls$master_ci_tb <- transform_with_he_qa_overrides(
      master_ci_tb = he_pipe_ls$master_ci_tb,
      overrides_tb = config_ls$qa_overrides_tb
    )
    he_pipe_ls$qa_audit_tb <- make_he_qa_audit_tb(he_pipe_ls$master_ci_tb, config_ls$ontology_ls)
  }
  
  he_pipe_ls$unmatched_ext_tb <- make_unmatched_ext_audit_tb(
    master_ci_tb    = he_pipe_ls$master_ci_tb,
    ext_cost_out_tb = he_pipe_ls$ext_cost_out_tb
  )
  he_pipe_ls$visual_review_tb <- make_extracted_vs_source_tb(
    master_ci_tb = he_pipe_ls$master_ci_tb,
    extended_tb  = res_ls$adapted_inputs_ls$extended,
    summary_tb   = res_ls$adapted_inputs_ls$summary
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
    raw_data_ls           = res_ls$adapted_inputs_ls,
    manual_overrides_tb   = config_ls$study_meta_overrides_tb,
    target_price_year_int = config_ls$target_price_year_int
  )
  
  macro_index_tb <- make_macro_index_tb(
    cache_path_chr             = config_ls$macro_cache_path_chr,
    refresh_cache_lgl          = config_ls$refresh_macro_cache_lgl,
    custom_health_overrides_tb = config_ls$custom_health_overrides_tb
  )
  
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
  res_ls$inflation_audit_ls <- make_inflation_audit_ls(he_pipe_ls)
  res_ls$stage4_ls <- make_ppp_cpi_harmonised_ls(
    he_pipe_ls            = he_pipe_ls,
    paper_conversion_tb   = paper_conversion_tb,
    target_currency_chr   = config_ls$target_currency_chr,
    target_price_year_int = config_ls$target_price_year_int
  )
  if (stop_after_stage_chr == "stage4_harmonise") return(res_ls)
  
  # --- STAGE 5: Visual QA Report & Export ---
  res_ls$visual_compare_tb <- make_visual_compare_tb(
    harm_ls           = res_ls$stage4_ls,
    study_meta_tb     = study_meta_tb,
    adapted_inputs_ls = res_ls$adapted_inputs_ls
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

make_inflation_audit_ls <- function(
    he_pipe_ls,
    ratio_tol_dbl = 0.03,
    infl_thresh_dbl = 0.015
) {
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
      has_master_pt <- !is.na(m_pt) || (!is_cost && dplyr::coalesce(m_pt_st, "") %in% c("Dominant", "Dominated"))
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
make_ppp_cpi_harmonised_ls <- function(
    he_pipe_ls,
    paper_conversion_tb = NULL,
    target_currency_chr = "AUD",
    target_price_year_int = 2024L,
    preserve_reviewer_conversions_lgl = TRUE,
    adjust_unconverted_costs_lgl = TRUE,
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
  
  # Estimate relative rounding uncertainty from significant digits (e.g., 0.001 -> 50%, 90 -> 5.6%, 0.87M -> 0.57%)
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
  
  # Audit a reviewer-implied factor against official Health/General benchmark(s)
  # Bidirectional: catches accidental deflation of older studies and inflation of 2025/2026 studies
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
  
  # 2. Recover reviewer-implied CE ratios (Direct CE + guarded Derived ICER fallback)
  ext_ce_native_tb <- he_pipe_ls$ext_ce_tb %>%
    dplyr::mutate(
      Paper_id  = as.character(.data$Paper_id),
      .clean_tx = stringr::str_squish(as.character(.data$Ext_Metric_Text))
    )
  if ("Ext_Source" %in% names(ext_ce_native_tb)) {
    ext_ce_native_tb <- dplyr::filter(ext_ce_native_tb, .data$Ext_Source == "Extended")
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
    
    # B. Derived ICER fallback: skip if row has upstream Cost/Outcome disagreement or ambiguous outcome tie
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
        # Always retain sign flips (catches Dominant vs positive ICER errors like Paper 431)
        if (r_der <= 0) {
          return(tibble::tibble(
            .master_row_id = i, Paper_id = pid, Perspective = persp,
            Method = "Derived_ICER_Ratio", Emp_Ratio = r_der, Extra_Tol = 0
          ))
        }
        # For positive magnitude checks, skip unstable near-zero QALY/DALY denominators or >10% rounding uncertainty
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
      Emp_Rel_Spread  = (max(.data$Emp_Ratio, na.rm = TRUE) / min(.data$Emp_Ratio, na.rm = TRUE)) - 1,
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
  
  ext_cost_lookup_tb <- he_pipe_ls$ext_cost_out_tb %>%
    dplyr::filter(.data$Metric_Type == "Incremental_Cost") %>%
    dplyr::mutate(
      Paper_id  = as.character(.data$Paper_id),
      .clean_tx = stringr::str_squish(as.character(.data$Ext_Metric_Text))
    )
  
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
      CE_CI_Harmonised_Lgl              = FALSE,
      Harmonisation_Flag                = NA_character_
    )
  
  qa_vec     <- qa_orig_vec
  skipped_ls <- list()
  audit_ls   <- list()
  
  # 5. Row-by-row: Audit reviewer conversions (preserve!) + Harmonise unconverted rows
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
    
    # --- A. Audit reviewer-converted CE point estimate (NEVER overwritten) ---
    row_ce_ratio <- unname(row_ce_emp_map[as.character(i)])
    row_ce_mth   <- unname(row_ce_mth_map[as.character(i)])
    row_ce_tol   <- dplyr::coalesce(unname(row_ce_tol_map[as.character(i)]), 0)
    if (!is.na(row_ce_ratio) && abs(row_ce_ratio - 1) > same_scale_tol_dbl) {
      aud_ce <- audit_reviewer_factor(row_ce_ratio, row_off_trk, row_off_alt, same_cur, extra_tol = row_ce_tol)
      m_tb$Reviewer_Conversion_Status[i] <- aud_ce$status
      if (!is.na(aud_ce$flag)) qa_vec[i] <- append_flag(qa_vec[i], aud_ce$flag)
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
    }
    
    # --- B. Cost: Preserve if reviewer-converted (audit only); convert if unconverted ---
    cost_pt_src <- if ("Cost_Point_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$Cost_Point_Source[i]), "") else ""
    m_orig_cost <- if ("Master_Orig_Cost" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Master_Orig_Cost[i]))       else NA_real_
    ext_c_pt    <- if ("Ext_Matched_Cost" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i]))       else NA_real_
    
    has_cost_disagree <- stringr::str_detect(row_qa, "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI")
    cost_rev_ratio    <- if (!is.na(m_orig_cost) && !is.na(ext_c_pt) && abs(ext_c_pt) > 1e-6) m_orig_cost / ext_c_pt else NA_real_
    cost_already_converted <- !has_cost_disagree &&
      !is.na(cost_rev_ratio) && cost_rev_ratio > 0 &&
      abs(cost_rev_ratio - 1) > same_scale_tol_dbl
    
    if (cost_already_converted && isTRUE(preserve_reviewer_conversions_lgl)) {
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
      
      if (can_unlock_blocked) {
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
    
    # --- C. Backfilled CE CI: align to preserved reviewer CE scale when plausible ---
    ce_ci_src     <- if ("CE_CI_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$CE_CI_Source[i]), "") else ""
    ce_is_dimless <- is_dimensionless_ce(ext_ce_txt_vec[i]) || is_dimensionless_ce(res_txt[i])
    has_num_ce_ci <- identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") ||
      identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric")
    
    if (isTRUE(adjust_ce_ci_backfill_lgl) && ce_ci_src == "Extended_Backfill" && has_num_ce_ci && !ce_is_dimless) {
      m_ce_pt <- m_tb$CE_Pre_Conversion[i]
      ce_needs_scaling <- !is.na(row_ce_ratio) && row_ce_ratio > 0 && abs(row_ce_ratio - 1) > same_scale_tol_dbl
      
      rev_status  <- dplyr::coalesce(m_tb$Reviewer_Conversion_Status[i], "")
      use_rev_fac <- isTRUE(preserve_reviewer_conversions_lgl) &&
        isTRUE(unname(emp_safe_map[pid])) &&
        rev_status != "Implausible_Conversion"
      ce_ci_fac   <- if (use_rev_fac) unname(emp_fac_map[pid]) else row_fac
      
      if (ce_needs_scaling && !is.na(ce_ci_fac)) {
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
          m_tb$CE_CI_Source[i]         <- if (use_rev_fac) "Extended_Backfill_Reviewer_Scale" else paste0("Extended_Backfill_", conv_typ)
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
  
  # 6. Build conversion_audit_tb & refresh QA/KPI summaries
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
    Total_Rows             = n_rows,
    Total_Papers           = dplyr::n_distinct(m_tb$Paper_id),
    Cost_Point_Coverage    = round(100 * mean(!is.na(m_tb$Incremental_Cost)), 1L),
    Cost_CI_Coverage       = round(100 * mean(!is.na(m_tb$Cost_CI_Lower_Status)), 1L),
    Outcome_Point_Coverage = round(100 * mean(!is.na(m_tb$Incremental_Outcome)), 1L),
    Outcome_CI_Coverage    = round(100 * mean(!is.na(m_tb$Outcome_CI_Lower_Status)), 1L),
    CE_Point_Coverage      = round(100 * mean(!is.na(m_tb$Cost_Effectiveness_Value) |
                                                dplyr::coalesce(m_tb$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated")), 1L),
    CE_CI_Coverage         = round(100 * mean(!is.na(m_tb$CE_CI_Lower_Status)), 1L),
    CE_CI_Backfilled_N     = sum(stringr::str_starts(dplyr::coalesce(m_tb$CE_CI_Source, ""), "Extended_Backfill")),
    Flagged_Rows           = length(non_empty_flags),
    Unmatched_Ext_Items    = if (!is.null(he_pipe_ls$unmatched_ext_tb)) nrow(he_pipe_ls$unmatched_ext_tb) else NA_integer_
  )
  
  harmonised_changes_tb <- m_tb %>%
    dplyr::filter(.data$Cost_Harmonised_Lgl | .data$CE_CI_Harmonised_Lgl) %>%
    dplyr::select(
      dplyr::any_of(c(
        "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
        "Source_Currency", "Target_Currency", "Conversion_Index_Track",
        "Societal_Decomposition_Method", "Societal_HC_Component_Pre_Conv", "Societal_NonHC_Component_Pre_Conv",
        "Conversion_Factor_Applied", "Conversion_Factor_Source", "Harmonisation_Flag",
        "Cost_Pre_Conversion", "Incremental_Cost",
        "Cost_CI_Lower_Pre_Conversion", "Cost_CI_Upper_Pre_Conversion", "Cost_CI_Lower", "Cost_CI_Upper",
        "CE_Pre_Conversion", "CE_CI_Lower_Pre_Conversion", "CE_CI_Upper_Pre_Conversion", "CE_CI_Lower", "CE_CI_Upper"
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
                <tr><td><span class='he-code'>Cost_Effectiveness_Status</span></td><td>Qualitative quadrant outcome (<span class='he-code'>Dominant</span>, <span class='he-code'>Dominated</span>).</td><td>Parsed from Master/Summary CE text when non-numeric.</td></tr>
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
make_source_conflict_audit_tb <- function(
    source_candidates_tb,
    id_col_chr = "Paper_id",
    source_col_chr = "Source_Type",
    metric_col_chr = "Metric_Name",
    value_col_chr = "Extracted_Value",
    text_col_chr = "Extracted_Text",
    rel_tol_dbl = 0.01
) {
  id_sym     <- rlang::sym(id_col_chr)
  src_sym    <- rlang::sym(source_col_chr)
  metric_sym <- rlang::sym(metric_col_chr)
  val_sym    <- rlang::sym(value_col_chr)
  txt_sym    <- rlang::sym(text_col_chr)
  
  paired_tb <- source_candidates_tb %>%
    dplyr::filter(!!src_sym %in% c("summary", "extended")) %>%
    dplyr::group_by(!!id_sym, !!metric_sym, !!src_sym) %>%
    dplyr::summarise(
      n_records_int = dplyr::n(),
      val_summary_chr = paste(sort(unique(stats::na.omit(round(!!val_sym, 6)))), collapse = " | "),
      txt_summary_chr = paste(sort(unique(stats::na.omit(stringr::str_squish(!!txt_sym)))), collapse = " | "),
      first_val_dbl = dplyr::first(stats::na.omit(!!val_sym), default = NA_real_),
      .groups = "drop"
    )
  
  summary_tb <- paired_tb %>%
    dplyr::filter(!!src_sym == "summary") %>%
    dplyr::select(
      !!id_sym,
      !!metric_sym,
      summary_val_dbl = first_val_dbl,
      summary_vals_chr = val_summary_chr,
      summary_txt_chr = txt_summary_chr,
      summary_n_int = n_records_int
    )
  
  extended_tb <- paired_tb %>%
    dplyr::filter(!!src_sym == "extended") %>%
    dplyr::select(
      !!id_sym,
      !!metric_sym,
      extended_val_dbl = first_val_dbl,
      extended_vals_chr = val_summary_chr,
      extended_txt_chr = txt_summary_chr,
      extended_n_int = n_records_int
    )
  
  dplyr::full_join(summary_tb, extended_tb, by = c(id_col_chr, metric_col_chr)) %>%
    dplyr::mutate(
      both_sources_lgl = !is.na(summary_n_int) & !is.na(extended_n_int),
      rel_diff_dbl = dplyr::if_else(
        !is.na(summary_val_dbl) & !is.na(extended_val_dbl) &
          pmax(abs(summary_val_dbl), abs(extended_val_dbl), na.rm = TRUE) > 0,
        abs(summary_val_dbl - extended_val_dbl) /
          pmax(abs(summary_val_dbl), abs(extended_val_dbl), na.rm = TRUE),
        NA_real_
      ),
      conflict_status_chr = dplyr::case_when(
        !both_sources_lgl ~ "Single_Source_Only",
        summary_vals_chr != extended_vals_chr &
          (is.na(rel_diff_dbl) | rel_diff_dbl > rel_tol_dbl) ~ "Numeric_Conflict",
        summary_txt_chr != extended_txt_chr ~ "Text_Discrepancy",
        TRUE ~ "Aligned"
      )
    ) %>%
    dplyr::arrange(
      dplyr::desc(conflict_status_chr == "Numeric_Conflict"),
      dplyr::desc(conflict_status_chr == "Text_Discrepancy"),
      !!id_sym,
      !!metric_sym
    )
}

make_split_cases <- function(x) {
  
  if (length(x) == 0L ||
      is.na(x) ||
      !nzchar(trimws(x))) {
    return(
      tibble::tibble(
        value_chr = character(0),
        split_pattern_chr = character(0)
      )
    )
  }
  
  marker_pattern <- "\\([0-9]+\\)"
  
  markers <- gregexpr(
    marker_pattern,
    x,
    perl = TRUE
  )[[1]]
  
  # No numbered items
  if (markers[1] == -1) {
    
    return(
      tibble::tibble(
        value_chr = x,
        split_pattern_chr = NA_character_
      )
    )
    
  }
  
  marker_lengths <- attr(
    markers,
    "match.length"
  )
  
  split_patterns_chr <- regmatches(
    x,
    gregexpr(
      marker_pattern,
      x,
      perl = TRUE
    )
  )[[1]]
  
  prefix <- trimws(
    substr(
      x,
      1,
      markers[1] - 1
    )
  )
  
  items_chr <- vapply(
    seq_along(markers),
    function(i) {
      
      start <- markers[i] + marker_lengths[i]
      
      end <- if (i < length(markers)) {
        markers[i + 1] - 1
      } else {
        nchar(x)
      }
      
      trimws(
        substr(
          x,
          start,
          end
        )
      )
      
    },
    FUN.VALUE = character(1)
  )
  
  tibble::tibble(
    value_chr = paste(
      prefix,
      items_chr
    ),
    split_pattern_chr = split_patterns_chr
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
# install.packages("DT")  # run once if not installed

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
    adapted_inputs_ls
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
  
  sum_df <- adapted_inputs_ls$summary
  ext_df <- adapted_inputs_ls$extended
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
    queue_tb <- queue_tb %>%
      dplyr::left_join(
        ce_comparison_tb %>%
          dplyr::select(
            dplyr::any_of(c(
              "Paper_id",
              "Perspective",
              "Time_Horizon",
              "Final_Intervention",
              "Final_Comparator",
              "Source_Comparison_Status",
              "Ext_CE_Value",
              "Ext_CE_Status",
              "Ext_CE_Text"
            ))
          ) %>%
          dplyr::distinct(),
        by = intersect(
          names(queue_tb),
          c("Paper_id", "Perspective", "Time_Horizon", "Final_Intervention", "Final_Comparator")
        )
      )
  }
  
  queue_tb
}


make_warning_guided_overrides_tb <- function(
    master_tb,
    validation_tb,
    source_overrides_tb = NULL,
    default_override_source_chr = "extended"
) {
  active_warnings_tb <- validation_tb %>%
    dplyr::filter(.data$Severity == "Warning", .data$Count > 0L)
  
  if (is.null(source_overrides_tb) || nrow(source_overrides_tb) == 0L) {
    return(
      tibble::tibble(
        Paper_id           = character(),
        Perspective        = character(),
        Time_Horizon       = character(),
        Final_Intervention = character(),
        Final_Comparator   = character(),
        Chosen_Source      = character(),
        Warning_Triggers   = character()
      )
    )
  }
  
  flagged_rows_ls <- list()
  
  if ("Identical CE Value Across Perspectives" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Identical CE Value Across Perspectives"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Cost_Effectiveness_Value)) %>%
      dplyr::group_by(.data$Paper_id, .data$Statistic_Type, .data$Cost_Effectiveness_Value) %>%
      dplyr::filter(dplyr::n_distinct(.data$Perspective) > 1L) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id           = .data$Paper_id,
        Perspective        = .data$Perspective,
        Time_Horizon       = .data$Time_Horizon,
        Final_Intervention = .data$Final_Intervention,
        Final_Comparator   = .data$Final_Comparator,
        Warning_Check      = "Identical CE Value Across Perspectives"
      )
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
      dplyr::transmute(
        Paper_id           = .data$Paper_id,
        Perspective        = .data$Perspective,
        Time_Horizon       = .data$Time_Horizon,
        Final_Intervention = .data$Final_Intervention,
        Final_Comparator   = .data$Final_Comparator,
        Warning_Check      = "Shared Cost Across Perspective/Horizon"
      )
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
      dplyr::transmute(
        Paper_id           = .data$Paper_id,
        Perspective        = .data$Perspective,
        Time_Horizon       = .data$Time_Horizon,
        Final_Intervention = .data$Final_Intervention,
        Final_Comparator   = .data$Final_Comparator,
        Warning_Check      = "Shared Outcome Across Comparison/Horizon"
      )
  }
  
  if (length(flagged_rows_ls) == 0L) {
    return(
      source_overrides_tb %>%
        dplyr::slice(0L) %>%
        dplyr::mutate(Warning_Triggers = character())
    )
  }
  
  flagged_master_tb <- dplyr::bind_rows(flagged_rows_ls) %>%
    dplyr::group_by(
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon,
      .data$Final_Intervention,
      .data$Final_Comparator
    ) %>%
    dplyr::summarise(
      Warning_Triggers = paste(unique(.data$Warning_Check), collapse = "; "),
      .groups = "drop"
    )
  
  ov_norm_tb <- source_overrides_tb %>%
    dplyr::mutate(
      ov_persp      = if ("Perspective" %in% names(.)) .data$Perspective else NA_character_,
      ov_horiz      = if ("Time_Horizon" %in% names(.)) .data$Time_Horizon else NA_character_,
      ov_int        = if ("Final_Intervention" %in% names(.)) .data$Final_Intervention else NA_character_,
      ov_comp       = if ("Final_Comparator" %in% names(.)) .data$Final_Comparator else NA_character_,
      Chosen_Source = dplyr::coalesce(.data$Chosen_Source, default_override_source_chr)
    ) %>%
    dplyr::select(
      "Paper_id",
      "ov_persp",
      "ov_horiz",
      "ov_int",
      "ov_comp",
      "Chosen_Source"
    )
  
  ov_norm_tb %>%
    dplyr::inner_join(flagged_master_tb, by = "Paper_id", relationship = "many-to-many") %>%
    dplyr::filter(
      (is.na(.data$ov_persp) | dplyr::coalesce(.data$Perspective, "") == dplyr::coalesce(.data$ov_persp, "")) &
        (is.na(.data$ov_horiz) | dplyr::coalesce(.data$Time_Horizon, "") == dplyr::coalesce(.data$ov_horiz, "")) &
        (is.na(.data$ov_int)   | dplyr::coalesce(.data$Final_Intervention, "") == dplyr::coalesce(.data$ov_int, "")) &
        (is.na(.data$ov_comp)  | dplyr::coalesce(.data$Final_Comparator, "") == dplyr::coalesce(.data$ov_comp, ""))
    ) %>%
    dplyr::group_by(
      .data$Paper_id,
      .data$ov_persp,
      .data$ov_horiz,
      .data$ov_int,
      .data$ov_comp,
      .data$Chosen_Source
    ) %>%
    dplyr::summarise(
      Warning_Triggers = paste(unique(.data$Warning_Triggers), collapse = "; "),
      .groups = "drop"
    ) %>%
    dplyr::transmute(
      Paper_id           = .data$Paper_id,
      Perspective        = .data$ov_persp,
      Time_Horizon       = .data$ov_horiz,
      Final_Intervention = .data$ov_int,
      Final_Comparator   = .data$ov_comp,
      Chosen_Source      = .data$Chosen_Source,
      Warning_Triggers   = .data$Warning_Triggers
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
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first")
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)
  
  work_tb <- master_tb %>%
    dplyr::mutate(.master_row_id = dplyr::row_number())
  
  for (num_col in c("Cost_CI_Lower", "Cost_CI_Upper", "Outcome_CI_Lower", "Outcome_CI_Upper", "CE_CI_Lower", "CE_CI_Upper")) {
    if (!num_col %in% names(work_tb)) work_tb[[num_col]] <- NA_real_
  }
  for (chr_col in c("Cost_CI_Lower_Status", "Cost_CI_Upper_Status", "Outcome_CI_Lower_Status", "Outcome_CI_Upper_Status", "CE_CI_Lower_Status", "CE_CI_Upper_Status")) {
    if (!chr_col %in% names(work_tb)) work_tb[[chr_col]] <- NA_character_
  }
  
  # 1. Outcome
  out_m <- make_match_to_ext_bounds(
    m_tb = work_tb,
    ext_sub_tb = dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Outcome"),
    metric_role_chr = "outcome",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr = tie_policy_chr
  )
  
  work_for_cost_tb <- work_tb %>%
    dplyr::mutate(
      Incremental_Outcome = dplyr::coalesce(
        suppressWarnings(as.numeric(.data$Incremental_Outcome)),
        out_m$Matched_Ext_Point_Estimate
      ),
      Target_Ext_Intervention = out_m$Matched_Ext_Intervention
    )
  
  # 2. Cost
  cost_m <- make_match_to_ext_bounds(
    m_tb = work_for_cost_tb,
    ext_sub_tb = dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Cost"),
    metric_role_chr = "cost",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr = tie_policy_chr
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
  
  # 3. Cost-Effectiveness (ICER / INMB / ROI)
  ce_m <- make_match_to_ext_bounds(
    m_tb = work_for_ce_tb,
    ext_sub_tb = dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Cost_Effectiveness"),
    metric_role_chr = "ce",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr = tie_policy_chr
  )
  
  orig_cost_num <- suppressWarnings(as.numeric(work_tb$Incremental_Cost))
  orig_out_num  <- suppressWarnings(as.numeric(work_tb$Incremental_Outcome))
  orig_ce_num   <- suppressWarnings(as.numeric(work_tb$Cost_Effectiveness_Value))
  
  out_tb <- work_tb %>%
    dplyr::mutate(
      Cost_Point_Source = dplyr::case_when(
        !is.na(orig_cost_num) ~ "Master_Original",
        backfill_point_estimates_lgl & !is.na(cost_m$Matched_Ext_Point_Estimate) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Outcome_Point_Source = dplyr::case_when(
        !is.na(orig_out_num) ~ "Master_Original",
        backfill_point_estimates_lgl & !is.na(out_m$Matched_Ext_Point_Estimate) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      CE_Point_Source = dplyr::case_when(
        !is.na(orig_ce_num) | dplyr::coalesce(.data$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated") ~ "Master_Original",
        backfill_point_estimates_lgl & (!is.na(ce_m$Matched_Ext_Point_Estimate) | !is.na(ce_m$Matched_Ext_Point_Status)) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Cost_CI_Source = dplyr::case_when(
        !is.na(.data$Cost_CI_Lower_Status) | !is.na(.data$Cost_CI_Upper_Status) ~ "Master_Original",
        !is.na(cost_m$Matched_CI_Lower_Status) | !is.na(cost_m$Matched_CI_Upper_Status) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Outcome_CI_Source = dplyr::case_when(
        !is.na(.data$Outcome_CI_Lower_Status) | !is.na(.data$Outcome_CI_Upper_Status) ~ "Master_Original",
        !is.na(out_m$Matched_CI_Lower_Status) | !is.na(out_m$Matched_CI_Upper_Status) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      CE_CI_Source = dplyr::case_when(
        !is.na(.data$CE_CI_Lower_Status) | !is.na(.data$CE_CI_Upper_Status) ~ "Master_Original",
        !is.na(ce_m$Matched_CI_Lower_Status) | !is.na(ce_m$Matched_CI_Upper_Status) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Master_Orig_Cost    = orig_cost_num,
      Ext_Matched_Cost    = cost_m$Matched_Ext_Point_Estimate,
      Master_Orig_Outcome = orig_out_num,
      Ext_Matched_Outcome = out_m$Matched_Ext_Point_Estimate,
      Master_Orig_CE      = orig_ce_num,
      Ext_Matched_CE      = ce_m$Matched_Ext_Point_Estimate,
      
      Incremental_Cost = if (backfill_point_estimates_lgl) {
        dplyr::coalesce(orig_cost_num, cost_m$Matched_Ext_Point_Estimate)
      } else {
        orig_cost_num
      },
      Incremental_Outcome = if (backfill_point_estimates_lgl) {
        dplyr::coalesce(orig_out_num, out_m$Matched_Ext_Point_Estimate)
      } else {
        orig_out_num
      },
      Cost_Effectiveness_Value = if (backfill_point_estimates_lgl) {
        dplyr::coalesce(orig_ce_num, ce_m$Matched_Ext_Point_Estimate)
      } else {
        orig_ce_num
      },
      
      Cost_CI_Lower = dplyr::coalesce(.data$Cost_CI_Lower, cost_m$Matched_CI_Lower),
      Cost_CI_Upper = dplyr::coalesce(.data$Cost_CI_Upper, cost_m$Matched_CI_Upper),
      Cost_CI_Lower_Status = dplyr::coalesce(.data$Cost_CI_Lower_Status, cost_m$Matched_CI_Lower_Status),
      Cost_CI_Upper_Status = dplyr::coalesce(.data$Cost_CI_Upper_Status, cost_m$Matched_CI_Upper_Status),
      
      Outcome_CI_Lower = dplyr::coalesce(.data$Outcome_CI_Lower, out_m$Matched_CI_Lower),
      Outcome_CI_Upper = dplyr::coalesce(.data$Outcome_CI_Upper, out_m$Matched_CI_Upper),
      Outcome_CI_Lower_Status = dplyr::coalesce(.data$Outcome_CI_Lower_Status, out_m$Matched_CI_Lower_Status),
      Outcome_CI_Upper_Status = dplyr::coalesce(.data$Outcome_CI_Upper_Status, out_m$Matched_CI_Upper_Status),
      
      CE_CI_Lower = dplyr::coalesce(.data$CE_CI_Lower, ce_m$Matched_CI_Lower),
      CE_CI_Upper = dplyr::coalesce(.data$CE_CI_Upper, ce_m$Matched_CI_Upper),
      CE_CI_Lower_Status = dplyr::coalesce(.data$CE_CI_Lower_Status, ce_m$Matched_CI_Lower_Status),
      CE_CI_Upper_Status = dplyr::coalesce(.data$CE_CI_Upper_Status, ce_m$Matched_CI_Upper_Status),
      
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
transform_to_attached_outcomes <- function(
    .data,
    outcome_final_tb,
    outcome_unit_cols_chr
) {
  eval_outcome_counts_tb <- .data %>%
    dplyr::group_by(Paper_id, Outcome_Measure) %>%
    dplyr::summarise(
      .n_eval_units_int = dplyr::n_distinct(
        dplyr::pick(dplyr::all_of(outcome_unit_cols_chr))
      ),
      .groups = "drop"
    )
  
  unique_outcomes_tb <- outcome_final_tb %>%
    dplyr::rename(
      Outcome_Measure     = Outcome_Dimension,
      Incremental_Outcome = Outcome_Value
    ) %>%
    dplyr::group_by(Paper_id, Outcome_Measure) %>%
    dplyr::summarise(
      .n_outcome_rows_int = dplyr::n(),
      .outcome_val_dbl    = dplyr::if_else(
        dplyr::n() == 1L,
        dplyr::first(Incremental_Outcome),
        NA_real_
      ),
      .groups = "drop"
    )
  
  .data %>%
    dplyr::left_join(eval_outcome_counts_tb, by = c("Paper_id", "Outcome_Measure")) %>%
    dplyr::left_join(unique_outcomes_tb,     by = c("Paper_id", "Outcome_Measure")) %>%
    dplyr::mutate(
      .is_1to1_lgl = .n_eval_units_int == 1L & .n_outcome_rows_int == 1L,
      Incremental_Outcome = dplyr::if_else(
        .is_1to1_lgl,
        .outcome_val_dbl,
        NA_real_
      ),
      Outcome_Attachment_Method = dplyr::case_when(
        is.na(Outcome_Measure)      ~ "Not_Applicable",
        .is_1to1_lgl                ~ "Direct_1to1",
        !is.na(.n_outcome_rows_int) ~ "Unresolved_Multi_Unit",
        TRUE                        ~ "Outcome_Not_Extracted"
      )
    ) %>%
    dplyr::select(
      -.n_eval_units_int,
      -.n_outcome_rows_int,
      -.outcome_val_dbl,
      -.is_1to1_lgl
    )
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
transform_to_clean_text <- function(
    .data,
    source_col,
    original_value_col = NULL,
    keep_after_patterns_chr = NULL,
    except_if_contains_patterns_chr = NULL,
    remove_trailing_patterns_chr = NULL,
    remove_keep_after_pattern_lgl = TRUE) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  if (!is.null(
    original_value_col
  )) {
    
    original_value_col <- rlang::ensym(
      original_value_col
    )
    
  }
  
  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .cleaned_chr =
        as.character(
          !!source_col
        )
      
    )
  
  if (!is.null(
    original_value_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_value_col :=
          .cleaned_chr
        
      )
    
  }
  
  if (!is.null(
    keep_after_patterns_chr
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::rowwise() %>%
      
      dplyr::mutate(
        
        .cleaned_chr = {
          
          x_chr <- .cleaned_chr
          
          exception_found_lgl <- FALSE
          
          if (!is.null(
            except_if_contains_patterns_chr
          )) {
            
            exception_found_lgl <- any(
              
              purrr::map_lgl(
                
                except_if_contains_patterns_chr,
                
                function(pattern_chr) {
                  
                  stringr::str_detect(
                    
                    string =
                      stringr::str_to_lower(
                        x_chr
                      ),
                    
                    pattern =
                      stringr::fixed(
                        stringr::str_to_lower(
                          pattern_chr
                        )
                      )
                    
                  )
                  
                }
                
              )
              
            )
            
          }
          
          if (!exception_found_lgl) {
            
            positions_tb <- purrr::map_dfr(
              
              keep_after_patterns_chr,
              
              function(pattern_chr) {
                
                loc_mtx <- stringr::str_locate(
                  
                  string =
                    stringr::str_to_lower(
                      x_chr
                    ),
                  
                  pattern =
                    stringr::fixed(
                      stringr::str_to_lower(
                        pattern_chr
                      )
                    )
                  
                )
                
                tibble::tibble(
                  
                  pattern_chr =
                    pattern_chr,
                  
                  start_int =
                    loc_mtx[1],
                  
                  end_int =
                    loc_mtx[2]
                  
                )
                
              }
              
            ) %>%
              
              dplyr::filter(
                !is.na(start_int)
              )
            
            if (nrow(
              positions_tb
            ) > 0) {
              
              first_match_tb <-
                positions_tb %>%
                dplyr::arrange(
                  start_int
                ) %>%
                dplyr::slice(1)
              
              if (isTRUE(
                remove_keep_after_pattern_lgl
              )) {
                
                x_chr <- substr(
                  
                  x_chr,
                  
                  first_match_tb$end_int + 1,
                  
                  nchar(x_chr)
                  
                )
                
              } else {
                
                x_chr <- substr(
                  
                  x_chr,
                  
                  first_match_tb$start_int,
                  
                  nchar(x_chr)
                  
                )
                
              }
              
            }
            
          }
          
          stringr::str_squish(
            x_chr
          )
          
        }
        
      ) %>%
      
      dplyr::ungroup()
    
  }
  
  if (!is.null(
    remove_trailing_patterns_chr
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        .cleaned_chr = purrr::map_chr(
          
          .cleaned_chr,
          
          function(x_chr) {
            
            if (is.na(x_chr))
              return(
                NA_character_
              )
            
            for (pattern_chr in
                 remove_trailing_patterns_chr) {
              
              if (stringr::str_ends(
                
                string = x_chr,
                
                pattern =
                stringr::fixed(
                  pattern_chr
                )
                
              )) {
                
                x_chr <- substr(
                  
                  x_chr,
                  
                  1,
                  
                  nchar(x_chr) -
                    nchar(
                      pattern_chr
                    )
                  
                )
                
              }
              
            }
            
            stringr::str_squish(
              x_chr
            )
            
          }
          
        )
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::mutate(
      
      !!source_col :=
        .cleaned_chr
      
    ) %>%
    
    dplyr::select(
      -.cleaned_chr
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
transform_to_expand_distress_subgroups <- function(
    .data,
    source_col,
    subgroup_col = "Subgroup",
    patterns_chr = c(
      "high distress",
      "low distress"
    )) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  subgroup_col <- rlang::sym(
    subgroup_col
  )
  
  expand_subgroups <- function(
    text_chr,
    patterns_chr) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          Subgroup = NA_character_,
          
          Expanded_Text = text_chr
          
        )
        
      )
      
    }
    
    if (
      
      !stringr::str_detect(
        
        text_chr,
        
        stringr::regex(
          "high distress.*low distress|low distress.*high distress",
          ignore_case = TRUE
        )
        
      )
      
    ) {
      
      return(
        
        tibble::tibble(
          
          Subgroup = NA_character_,
          
          Expanded_Text = text_chr
          
        )
        
      )
      
    }
    
    high_hit_chr <-
      
      stringr::str_extract(
        
        text_chr,
        
        stringr::regex(
          "Dominant\\s*\\(high distress\\)",
          ignore_case = TRUE
        )
        
      )
    
    low_hit_chr <-
      
      stringr::str_extract(
        
        text_chr,
        
        stringr::regex(
          "\\$[0-9,]+(?:\\.[0-9]+)?\\s*\\(low distress\\)",
          ignore_case = TRUE
        )
        
      )
    
    dplyr::bind_rows(
      
      tibble::tibble(
        
        Subgroup =
          "High distress",
        
        Expanded_Text =
          
          ifelse(
            
            is.na(high_hit_chr),
            
            text_chr,
            
            "Dominant"
            
          )
        
      ),
      
      tibble::tibble(
        
        Subgroup =
          "Low distress",
        
        Expanded_Text =
          
          ifelse(
            
            is.na(low_hit_chr),
            
            text_chr,
            
            stringr::str_remove(
              low_hit_chr,
              "\\s*\\(low distress\\)"
            )
            
          )
        
      )
      
    )
    
  }
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .subgroup_ls = list(
        
        expand_subgroups(
          
          text_chr =
            
            as.character(
              !!source_col
            ),
          
          patterns_chr =
            patterns_chr
          
        )
        
      )
      
    ) %>%
    
    tidyr::unnest(
      .subgroup_ls
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::rename(
      
      !!subgroup_col :=
        Subgroup
      
    )
  
}
transform_to_expand_horizons <- function(
    .data,
    source_col,
    horizon_patterns_chr = c(
      "1-year",
      "31-year",
      "1 year",
      "3-month",
      "6mth",
      "1yr"
    ),
    horizon_col = "Horizon_Label",
    horizon_text_col = "Horizon_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  horizon_col <- rlang::sym(
    horizon_col
  )
  
  horizon_text_col <- rlang::sym(
    horizon_text_col
  )
  
  extract_horizons <- function(
    text_chr,
    horizon_patterns_chr) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          Horizon_Label =
            NA_character_,
          
          Horizon_Text =
            text_chr
          
        )
        
      )
      
    }
    
    detected_chr <-
      
      horizon_patterns_chr[
        
        purrr::map_lgl(
          
          horizon_patterns_chr,
          
          ~ stringr::str_detect(
            
            text_chr,
            
            stringr::fixed(
              .x,
              ignore_case = TRUE
            )
            
          )
          
        )
        
      ]
    
    if (
      length(
        detected_chr
      ) <= 1
    ) {
      
      return(
        
        tibble::tibble(
          
          Horizon_Label =
            detected_chr %||%
            NA_character_,
          
          Horizon_Text =
            text_chr
          
        )
        
      )
      
    }
    
    starts_int <-
      
      purrr::map_int(
        
        detected_chr,
        
        function(pattern_chr) {
          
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
          
        }
        
      )
    
    ord_int <-
      
      order(
        starts_int
      )
    
    detected_chr <-
      
      detected_chr[
        ord_int
      ]
    
    starts_int <-
      
      starts_int[
        ord_int
      ]
    
    out_ls <- vector(
      "list",
      length(
        detected_chr
      )
    )
    
    for (
      i in seq_along(
        detected_chr
      )
    ) {
      
      start_pos <-
        
        starts_int[i]
      
      end_pos <-
        
        if (
          i <
          length(
            starts_int
          )
        ) {
          
          starts_int[
            i + 1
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
      
      prefix_chr <-
        
        stringr::str_extract(
          
          text_chr,
          
          "^[^:]+:"
          
        )
      
      if (
        
        !is.na(
          prefix_chr
        ) &&
        
        !stringr::str_starts(
          
          stringr::str_trim(
            segment_chr
          ),
          
          stringr::fixed(
            prefix_chr
          )
          
        )
        
      ) {
        
        segment_chr <-
          
          paste(
            
            prefix_chr,
            
            stringr::str_trim(
              segment_chr
            )
            
          )
        
      }
      
      out_ls[[i]] <-
        
        tibble::tibble(
          
          Horizon_Label =
            detected_chr[i],
          
          Horizon_Text =
            
            stringr::str_squish(
              segment_chr
            )
          
        )
      
    }
    
    dplyr::bind_rows(
      out_ls
    )
    
  }
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .horizon_ls = list(
        
        extract_horizons(
          
          text_chr =
            as.character(
              !!source_col
            ),
          
          horizon_patterns_chr =
            horizon_patterns_chr
          
        )
        
      )
      
    ) %>%
    
    tidyr::unnest(
      .horizon_ls
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::rename(
      
      !!horizon_col :=
        Horizon_Label,
      
      !!horizon_text_col :=
        Horizon_Text
      
    )
  
}
transform_to_expand_multiple_matches <- function(
    .data,
    source_col,
    multiple_matches_col,
    separator_chr = ";") {
  
  source_col <- rlang::ensym(source_col)
  multiple_matches_col <- rlang::ensym(
    multiple_matches_col
  )
  
  source_col_nm_chr <- rlang::as_name(
    source_col
  )
  
  multiple_matches_col_nm_chr <- rlang::as_name(
    multiple_matches_col
  )
  
  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      
      .expanded_values_chr = list(
        
        if (is.na(
          .data[[multiple_matches_col_nm_chr]]
        )) {
          
          as.character(
            .data[[source_col_nm_chr]]
          )
          
        } else {
          
          trimws(
            unlist(
              strsplit(
                .data[[multiple_matches_col_nm_chr]],
                separator_chr,
                fixed = TRUE
              )
            )
          )
          
        }
        
      )
      
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest_longer(
      .expanded_values_chr
    ) %>%
    dplyr::mutate(
      !!source_col := .expanded_values_chr
    ) %>%
    dplyr::select(
      -.expanded_values_chr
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

transform_to_expand_study_perspectives <- function(
    .data,
    perspective_col = "Result_Perspective",
    source_perspective_col =
      "Study_Perspective",
    perspective_normalization_ls
) {
  
  perspective_col <-
    rlang::ensym(
      perspective_col
    )
  
  source_perspective_col <-
    rlang::ensym(
      source_perspective_col
    )
  
  rows_to_expand_tb <-
    
    .data %>%
    
    dplyr::filter(
      
      is.na(
        !!perspective_col
      )
      
    ) %>%
    
    dplyr::filter(
      
      !is.na(
        !!source_perspective_col
      )
      
    ) %>%
    
    dplyr::filter(
      
      stringr::str_detect(
        
        as.character(
          !!source_perspective_col
        ),
        
        "\\r\\n|\\n|;"
        
      )
      
    )
  
  rows_not_to_expand_tb <-
    
    dplyr::anti_join(
      
      .data,
      
      rows_to_expand_tb,
      
      by = names(.data)
      
    )
  
  rows_to_expand_tb <-
    
    rows_to_expand_tb %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .expanded_perspectives =
        
        list(
          
          get_study_perspective_blocks(
            
            perspective_chr =
              
              as.character(
                !!source_perspective_col
              ),
            
            perspective_normalization_ls =
              
              perspective_normalization_ls
            
          )
          
        )
      
    ) %>%
    
    tidyr::unnest(
      .expanded_perspectives
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::mutate(
      
      !!perspective_col :=
        
        Expanded_Perspective
      
    ) %>%
    
    dplyr::select(
      -Expanded_Perspective
    )
  
  dplyr::bind_rows(
    
    rows_not_to_expand_tb,
    
    rows_to_expand_tb
    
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

transform_to_extract_split_segment <- function(
    .data,
    split_pattern_col,
    target_col,
    end_patterns_chr = NULL,
    remainder_col = NULL) {
  
  split_pattern_col <- rlang::ensym(
    split_pattern_col
  )
  
  target_col <- rlang::ensym(
    target_col
  )
  
  if (!is.null(remainder_col)) {
    remainder_col <- rlang::ensym(
      remainder_col
    )
  }
  
  target_col_nm_chr <- rlang::as_name(
    target_col
  )
  
  outp_tb <- .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      
      .segment_chr = {
        
        text_chr <- as.character(
          !!target_col
        )
        
        split_pattern_chr <- as.character(
          !!split_pattern_col
        )
        
        if (is.na(split_pattern_chr)) {
          
          text_chr
          
        } else {
          
          split_num_int <- as.integer(
            gsub(
              "[()]",
              "",
              split_pattern_chr
            )
          )
          
          next_pattern_chr <- paste0(
            "\\(",
            split_num_int + 1,
            "\\)"
          )
          
          start_loc_int <- stringr::str_locate(
            text_chr,
            stringr::fixed(
              split_pattern_chr
            )
          )[2]
          
          if (is.na(start_loc_int)) {
            
            text_chr
            
          } else {
            
            remaining_chr <- trimws(
              substr(
                text_chr,
                start_loc_int + 1,
                nchar(text_chr)
              )
            )
            
            next_loc_mtx <- stringr::str_locate(
              remaining_chr,
              next_pattern_chr
            )
            
            if (!is.na(next_loc_mtx[1])) {
              
              trimws(
                substr(
                  remaining_chr,
                  1,
                  next_loc_mtx[1] - 1
                )
              )
              
            } else {
              
              remaining_chr
              
            }
            
          }
          
        }
        
      },
      
      .remainder_chr = {
        
        if (is.null(end_patterns_chr)) {
          
          NA_character_
          
        } else {
          
          terminal_pattern_chr <- end_patterns_chr[
            purrr::detect_index(
              end_patterns_chr,
              ~ stringr::str_detect(
                .segment_chr,
                stringr::fixed(.x)
              )
            )
          ]
          
          if (length(terminal_pattern_chr) == 0 ||
              identical(
                terminal_pattern_chr,
                character(0)
              )) {
            
            NA_character_
            
          } else {
            
            split_mtx <- stringr::str_split_fixed(
              .segment_chr,
              stringr::fixed(
                terminal_pattern_chr
              ),
              n = 2
            )
            
            trimws(
              split_mtx[1, 2]
            )
            
          }
          
        }
        
      },
      
      .segment_chr = {
        
        if (is.null(end_patterns_chr)) {
          
          .segment_chr
          
        } else {
          
          terminal_pattern_chr <- end_patterns_chr[
            purrr::detect_index(
              end_patterns_chr,
              ~ stringr::str_detect(
                .segment_chr,
                stringr::fixed(.x)
              )
            )
          ]
          
          if (length(terminal_pattern_chr) == 0 ||
              identical(
                terminal_pattern_chr,
                character(0)
              )) {
            
            .segment_chr
            
          } else {
            
            trimws(
              stringr::str_split_fixed(
                .segment_chr,
                stringr::fixed(
                  terminal_pattern_chr
                ),
                n = 2
              )[1, 1]
            )
            
          }
          
        }
        
      }
      
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      !!target_col := .segment_chr
    ) %>%
    dplyr::select(
      -.segment_chr
    )
  
  if (!is.null(remainder_col)) {
    
    outp_tb <- outp_tb %>%
      dplyr::mutate(
        !!remainder_col := .remainder_chr
      )
    
  }
  
  outp_tb %>%
    dplyr::select(
      -dplyr::any_of(".remainder_chr")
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
transform_to_extract_variant_segment <- function(
    .data,
    source_col,
    text_col,
    multiple_matches_col,
    variants_ls,
    delimiter_chr = ":",
    end_patterns_chr = NULL,
    continuation_patterns_chr = NULL,
    fallback_to_end_patterns_lgl = TRUE,
    remainder_col = NULL,
    original_text_col = NULL,
    debug_lgl = FALSE) {
  
  source_col <- rlang::ensym(source_col)
  
  text_col <- rlang::ensym(text_col)
  
  multiple_matches_col <- rlang::ensym(
    multiple_matches_col
  )
  
  if (!is.null(remainder_col)) {
    
    remainder_col <- rlang::ensym(
      remainder_col
    )
    
  }
  
  if (!is.null(original_text_col)) {
    
    original_text_col <- rlang::ensym(
      original_text_col
    )
    
  }
  
  outp_tb <- .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .original_text_chr =
        as.character(
          !!text_col
        ),
      
      .result_ls = list(
        
        if (is.na(
          !!multiple_matches_col
        )) {
          
          list(
            segment_chr = as.character(
              !!text_col
            ),
            remainder_chr = NA_character_,
            matched_start_pattern_chr = NA_character_,
            matched_terminal_pattern_chr = NA_character_,
            used_fallback_lgl = FALSE
          )
          
        } else {
          
          get_variant_segment(
            
            text_chr = as.character(
              !!text_col
            ),
            
            category_chr = as.character(
              !!source_col
            ),
            
            variants_ls = variants_ls,
            
            delimiter_chr = delimiter_chr,
            
            end_patterns_chr =
              end_patterns_chr,
            
            continuation_patterns_chr =
              continuation_patterns_chr,
            
            fallback_to_end_patterns_lgl =
              fallback_to_end_patterns_lgl
            
          )
          
        }
        
      )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::mutate(
      
      !!text_col := purrr::map_chr(
        .result_ls,
        "segment_chr"
      )
      
    )
  
  if (!is.null(remainder_col)) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!remainder_col :=
          purrr::map_chr(
            .result_ls,
            "remainder_chr"
          )
        
      )
    
  }
  
  if (!is.null(original_text_col)) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          .original_text_chr
        
      )
    
  }
  
  if (isTRUE(debug_lgl)) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        matched_start_pattern_chr =
          purrr::map_chr(
            .result_ls,
            "matched_start_pattern_chr"
          ),
        
        matched_terminal_pattern_chr =
          purrr::map_chr(
            .result_ls,
            "matched_terminal_pattern_chr"
          ),
        
        used_fallback_lgl =
          purrr::map_lgl(
            .result_ls,
            "used_fallback_lgl"
          )
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      -.result_ls,
      -.original_text_chr
    )
  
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
transform_to_filtered_patterns <- function(
    .data,
    col,
    allowable_patterns_chr = NULL,
    banned_patterns_chr = NULL) {
  
  col <- rlang::ensym(col)
  
  .data %>%
    dplyr::filter(
      
      purrr::map_lgl(
        
        as.character(!!col),
        
        function(x) {
          
          if (is.na(x))
            return(FALSE)
          
          x_lower_chr <- stringr::str_to_lower(x)
          
          allowable_lgl <- if (is.null(
            allowable_patterns_chr
          )) {
            
            TRUE
            
          } else {
            
            any(
              stringr::str_detect(
                string = x_lower_chr,
                pattern = stringr::fixed(
                  stringr::str_to_lower(
                    allowable_patterns_chr
                  )
                )
              )
            )
            
          }
          
          banned_lgl <- if (is.null(
            banned_patterns_chr
          )) {
            
            FALSE
            
          } else {
            
            any(
              stringr::str_detect(
                string = x_lower_chr,
                pattern = stringr::fixed(
                  stringr::str_to_lower(
                    banned_patterns_chr
                  )
                )
              )
            )
            
          }
          
          allowable_lgl & !banned_lgl
          
        }
        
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
transform_to_permissible_values <- function(.data,
                                            source_col,
                                            permissible_values_chr,
                                            original_value_col,
                                            multiple_matches_col,
                                            residual_value_col = NULL,
                                            unmatched_action_chr = c(
                                              "error",
                                              "leave",
                                              "set_na"
                                            )) {
  
  unmatched_action_chr <- match.arg(
    unmatched_action_chr
  )
  
  source_col <- rlang::ensym(source_col)
  original_value_col <- rlang::ensym(original_value_col)
  multiple_matches_col <- rlang::ensym(multiple_matches_col)
  
  if (!is.null(residual_value_col)) {
    residual_value_col <- rlang::ensym(
      residual_value_col
    )
  }
  
  source_col_nm_chr <- rlang::as_name(
    source_col
  )
  
  outp_tb <- .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      
      .matches_chr = list({
        
        value_chr <- as.character(
          !!source_col
        )
        
        exact_idx <- match(
          tolower(value_chr),
          tolower(permissible_values_chr)
        )
        
        if (!is.na(exact_idx)) {
          
          permissible_values_chr[
            exact_idx
          ]
          
        } else {
          
          permissible_values_chr[
            stringr::str_detect(
              string = stringr::str_to_lower(
                value_chr
              ),
              pattern = stringr::fixed(
                stringr::str_to_lower(
                  permissible_values_chr
                )
              )
            )
          ]
          
        }
        
      }),
      
      .n_matches_int = length(
        .matches_chr
      ),
      
      .replacement_chr = {
        
        if (.n_matches_int == 1) {
          .matches_chr[[1]]
        } else {
          NA_character_
        }
        
      },
      
      !!original_value_col := dplyr::case_when(
        !is.na(.replacement_chr) &
          .replacement_chr != as.character(
            !!source_col
          ) ~ as.character(
            !!source_col
          ),
        TRUE ~ NA_character_
      ),
      
      !!multiple_matches_col := dplyr::case_when(
        .n_matches_int > 1 ~ paste(
          sort(.matches_chr),
          collapse = "; "
        ),
        TRUE ~ NA_character_
      ),
      
      !!source_col := dplyr::coalesce(
        .replacement_chr,
        as.character(
          !!source_col
        )
      )
      
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -.matches_chr,
      -.n_matches_int,
      -.replacement_chr
    )
  
  original_col_nm_chr <- rlang::as_name(
    original_value_col
  )
  
  multiple_matches_col_nm_chr <- rlang::as_name(
    multiple_matches_col
  )
  
  unmatched_lgl <- is.na(
    outp_tb[[original_col_nm_chr]]
  ) &
    is.na(
      outp_tb[[multiple_matches_col_nm_chr]]
    ) &
    !(
      tolower(
        outp_tb[[source_col_nm_chr]]
      ) %in%
        tolower(
          permissible_values_chr
        )
    )
  
  if (unmatched_action_chr == "error") {
    
    unmatched_chr <- unique(
      outp_tb[[source_col_nm_chr]][
        unmatched_lgl
      ]
    )
    
    if (length(unmatched_chr) > 0) {
      
      stop(
        paste0(
          "No permissible value found for: ",
          paste(
            unmatched_chr,
            collapse = "; "
          )
        ),
        call. = FALSE
      )
      
    }
    
  }
  
  if (unmatched_action_chr == "set_na") {
    
    outp_tb <- outp_tb %>%
      dplyr::mutate(
        
        !!original_value_col := dplyr::if_else(
          unmatched_lgl &
            is.na(.data[[original_col_nm_chr]]),
          as.character(.data[[source_col_nm_chr]]),
          .data[[original_col_nm_chr]]
        ),
        
        !!source_col := dplyr::if_else(
          unmatched_lgl,
          NA_character_,
          as.character(.data[[source_col_nm_chr]])
        )
        
      )
    
  }
  
  if (!is.null(
    residual_value_col
  )) {
    
    outp_tb <- outp_tb %>%
      dplyr::mutate(
        
        !!residual_value_col := dplyr::if_else(
          
          !is.na(
            .data[[original_col_nm_chr]]
          ),
          
          {
            residual_chr <- stringr::str_remove_all(
              string = .data[[
                original_col_nm_chr
              ]],
              pattern = stringr::regex(
                .data[[
                  source_col_nm_chr
                ]],
                ignore_case = TRUE
              )
            )
            
            residual_chr <- stringr::str_squish(
              residual_chr
            )
            
            dplyr::if_else(
              residual_chr == "",
              NA_character_,
              residual_chr
            )
            
          },
          
          NA_character_
          
        )
        
      )
    
  }
  
  outp_tb
  
}
transform_to_resolved_source_conflicts <- function(
    .data,
    source_preference_chr = c("extended", "summary"),
    source_overrides_tb = NULL,
    id_col_chr = "Paper_id",
    source_col_chr = "Source_Type",
    metric_col_chr = "Metric_Name",
    conflict_audit_tb = NULL
) {
  id_sym     <- rlang::sym(id_col_chr)
  src_sym    <- rlang::sym(source_col_chr)
  metric_sym <- rlang::sym(metric_col_chr)
  
  pref_rank_int <- seq_along(source_preference_chr)
  names(pref_rank_int) <- source_preference_chr
  
  out_tb <- .data %>%
    dplyr::mutate(
      .pref_rank_int = dplyr::coalesce(pref_rank_int[as.character(!!src_sym)], length(pref_rank_int) + 1L)
    )
  
  if (!is.null(source_overrides_tb) && nrow(source_overrides_tb) > 0L) {
    join_cols_chr <- intersect(names(source_overrides_tb), c(id_col_chr, metric_col_chr))
    out_tb <- out_tb %>%
      dplyr::left_join(
        source_overrides_tb %>%
          dplyr::select(dplyr::all_of(c(join_cols_chr, "Preferred_Source"))),
        by = join_cols_chr
      ) %>%
      dplyr::mutate(
        .chosen_source_chr = dplyr::coalesce(Preferred_Source, source_preference_chr[1L]),
        .override_match_lgl = !is.na(Preferred_Source) & as.character(!!src_sym) == Preferred_Source
      )
  } else {
    out_tb <- out_tb %>%
      dplyr::mutate(
        .chosen_source_chr = source_preference_chr[1L],
        .override_match_lgl = FALSE
      )
  }
  
  if (!is.null(conflict_audit_tb) && nrow(conflict_audit_tb) > 0L) {
    conflict_keys_tb <- conflict_audit_tb %>%
      dplyr::select(dplyr::all_of(c(id_col_chr, metric_col_chr, "conflict_status_chr"))) %>%
      dplyr::distinct()
    
    out_tb <- out_tb %>%
      dplyr::left_join(conflict_keys_tb, by = c(id_col_chr, metric_col_chr)) %>%
      dplyr::mutate(
        Source_Conflict_Flag = dplyr::coalesce(conflict_status_chr, "Unchecked")
      ) %>%
      dplyr::select(-conflict_status_chr)
  } else {
    out_tb <- out_tb %>%
      dplyr::mutate(Source_Conflict_Flag = "Unchecked")
  }
  
  out_tb %>%
    dplyr::group_by(!!id_sym, !!metric_sym) %>%
    dplyr::mutate(
      .has_chosen_lgl = any(as.character(!!src_sym) == .chosen_source_chr)
    ) %>%
    dplyr::filter(
      dplyr::n() == 1L |
        (.has_chosen_lgl & as.character(!!src_sym) == .chosen_source_chr) |
        (!.has_chosen_lgl & .pref_rank_int == min(.pref_rank_int))
    ) %>%
    dplyr::slice(1L) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      Resolved_Source = as.character(!!src_sym),
      Source_Resolution_Rule = dplyr::case_when(
        .override_match_lgl ~ "Manual_Override",
        dplyr::n() == 0L ~ "Fallback",
        TRUE ~ "Priority_Order"
      )
    ) %>%
    dplyr::select(
      -.pref_rank_int,
      -dplyr::any_of(c("Preferred_Source", ".chosen_source_chr", ".override_match_lgl", ".has_chosen_lgl"))
    )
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
      CI_Lower_Value_Adjusted = make_scaled_numeric_values(
        values_dbl = CI_Lower_Value,
        scales_chr = CI_Lower_Value_Scale,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      CI_Upper_Value_Adjusted = make_scaled_numeric_values(
        values_dbl = CI_Upper_Value,
        scales_chr = CI_Upper_Value_Scale,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      Final_Result_Text = dplyr::coalesce(
        Expanded_Dimension_Text,
        Categorical_Result_Text,
        Point_Estimate_Text
      )
    )
}
transform_to_split_cases <- function(.data,
                                     col,
                                     split_pattern_col = NULL) {
  
  col <- rlang::ensym(col)
  
  if (!is.null(split_pattern_col)) {
    split_pattern_col <- rlang::ensym(
      split_pattern_col
    )
  }
  
  outp_tb <- .data %>%
    dplyr::mutate(
      .split = purrr::map(
        !!col,
        make_split_cases
      )
    ) %>%
    tidyr::unnest(
      .split
    ) %>%
    dplyr::mutate(
      !!col := value_chr
    ) %>%
    dplyr::select(
      -value_chr
    )
  
  if (!is.null(split_pattern_col)) {
    
    outp_tb <- outp_tb %>%
      dplyr::rename(
        !!split_pattern_col :=
          split_pattern_chr
      )
    
  } else {
    
    outp_tb <- outp_tb %>%
      dplyr::select(
        -split_pattern_chr
      )
    
  }
  
  outp_tb
  
}
transform_to_split_cols <- function(.data,
                                    source_col,
                                    before_col,
                                    after_col,
                                    split_pattern_chr = ":") {
  
  source_col <- rlang::ensym(source_col)
  before_col <- rlang::ensym(before_col)
  after_col <- rlang::ensym(after_col)
  
  .data %>%
    dplyr::mutate(
      .split = stringr::str_split_fixed(
        string = as.character(!!source_col),
        pattern = stringr::fixed(split_pattern_chr),
        n = 2
      ),
      !!before_col := trimws(
        dplyr::if_else(
          .split[, 2] == "",
          as.character(!!source_col),
          .split[, 1]
        )
      ),
      !!after_col := trimws(
        dplyr::if_else(
          .split[, 2] == "",
          as.character(!!source_col),
          .split[, 2]
        )
      )
    ) %>%
    dplyr::select(-.split)
  
}
transform_with_he_qa_overrides <- function(master_ci_tb, overrides_tb) {
  if (is.null(overrides_tb) || nrow(overrides_tb) == 0L) return(master_ci_tb)
  
  out_tb <- master_ci_tb
  has_comp_col <- "Final_Comparator" %in% names(overrides_tb)
  
  for (i in seq_len(nrow(overrides_tb))) {
    ov <- overrides_tb[i, ]
    
    int_match_lgl <- if (is.na(ov$Final_Intervention)) {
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
      out_tb$Paper_id == as.character(ov$Paper_id) &
        (is.na(ov$Perspective) | dplyr::coalesce(out_tb$Perspective, "") == ov$Perspective) &
        (is.na(ov$Time_Horizon) | dplyr::coalesce(out_tb$Time_Horizon, "") == ov$Time_Horizon) &
        (is.na(ov$Outcome_Measure) | dplyr::coalesce(out_tb$Outcome_Measure, "") == ov$Outcome_Measure) &
        int_match_lgl &
        comp_match_lgl
    )
    
    if (length(idx) == 0L) next
    fld <- as.character(ov$Field_Name)
    if (!fld %in% names(out_tb)) next
    
    if (is.numeric(out_tb[[fld]])) {
      out_tb[[fld]][idx] <- as.numeric(ov$Override_Value)
    } else {
      out_tb[[fld]][idx] <- as.character(ov$Override_Value)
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
    
    # Apply explicit user overrides for a new data cut first
    if (!is.null(custom_renames_ls[[sheet_nm]])) {
      ren_map <- custom_renames_ls[[sheet_nm]] # named vec: c(Canonical = "New_Raw_Col")
      ren_map <- ren_map[ren_map %in% names(df)]
      if (length(ren_map) > 0L) df <- dplyr::rename(df, !!!ren_map)
    }
    
    # Apply contract alias mappings where canonical name doesn't already exist
    sub_rep <- schema_report_tb %>%
      dplyr::filter(.data$Sheet == sheet_nm, .data$Status == "Mapped_Alias")
    for (k in seq_len(nrow(sub_rep))) {
      old_nm <- sub_rep$Matched_Col[k]
      new_nm <- sub_rep$Canonical[k]
      if (old_nm %in% names(df) && !(new_nm %in% names(df))) {
        df[[new_nm]] <- df[[old_nm]]
      }
    }
    
    # Standardize Paper_id type immediately
    if ("Paper_id" %in% names(df)) {
      df$Paper_id <- stringr::str_squish(as.character(df$Paper_id))
    }
    if (sheet_nm == "extended" && "Paper_id" %in% names(df) && !"paper_id" %in% names(df)) {
      df$paper_id <- df$Paper_id # backwards compatibility for make_paper_metadata_tb()
    }
    
    out_ls[[sheet_nm]] <- df
  }
  
  out_ls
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
validate_assembly_strategy <- function(
    comparison_result_candidate_tb
) {
  
  expected_strategy_chr <-
    
    dplyr::case_when(
      
      comparison_result_candidate_tb$
        Result_Entity_Grammar ==
        "Comparison" ~
        "Comparison_Driven",
      
      comparison_result_candidate_tb$
        Result_Entity_Grammar ==
        "Intervention" ~
        "Intervention_Driven",
      
      TRUE ~
        "Metadata_Driven"
      
    )
  
  stopifnot(
    
    all(
      
      comparison_result_candidate_tb$
        Assembly_Strategy ==
        expected_strategy_chr
      
    )
    
  )
  
}
validate_has_explicit_comparison <- function(
    text_chr,
    comparison_pattern_chr = "\\b(vs|versus)\\b"
) {
  
  stringr::str_detect(
    stringr::str_to_lower(
      text_chr
    ),
    comparison_pattern_chr
  )
  
}
validate_input_schema <- function(
    raw_data_ls,
    contract_ls = make_he_input_contract_ls(),
    strict_lgl = TRUE
) {
  norm_nm <- function(x) stringr::str_squish(stringr::str_to_lower(x))
  
  report_ls <- purrr::imap(contract_ls, function(spec_tb, sheet_nm) {
    df <- raw_data_ls[[sheet_nm]]
    if (is.null(df)) {
      return(dplyr::mutate(spec_tb, Sheet = sheet_nm, Matched_Col = NA_character_, Status = "Missing_Sheet"))
    }
    raw_cols  <- names(df)
    raw_norm  <- norm_nm(raw_cols)
    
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
  
  # Also check that summary has at least one detectable CE result column
  if (!is.null(raw_data_ls$summary) && exists("get_summary_ce_result_cols", mode = "function")) {
    ce_cols <- get_summary_ce_result_cols(raw_data_ls$summary)
    report_tb <- dplyr::bind_rows(
      report_tb,
      tibble::tibble(
        Sheet       = "summary",
        Canonical   = "<CE_Result_Cols>",
        Required    = TRUE,
        Matched_Col = if (length(ce_cols) > 0L) paste(ce_cols, collapse = "; ") else NA_character_,
        Status      = if (length(ce_cols) > 0L) "Detected" else "MISSING_REQUIRED"
      )
    )
  }
  
  n_missing_req <- sum(report_tb$Status %in% c("MISSING_REQUIRED", "Missing_Sheet"))
  if (isTRUE(strict_lgl) && n_missing_req > 0L) {
    print(dplyr::filter(report_tb, .data$Status %in% c("MISSING_REQUIRED", "Missing_Sheet")))
    stop(sprintf("Input schema check failed: %d required field(s) missing.", n_missing_req), call. = FALSE)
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
validate_no_self_loop_comparisons <- function(
    comparison_network_enriched_tb
) {
  
  stopifnot(
    
    nrow(
      
      comparison_network_enriched_tb %>%
        
        dplyr::filter(
          Final_Intervention ==
            Final_Comparator
        )
      
    ) == 0
    
  )
  
}

# Backwards-compatible wrapper for existing AUD-pilot code
validate_non_aud_currency <- function(curr_code_chr) {
  validate_non_target_currency(curr_code_chr, target_currency_chr = "AUD")
}

validate_non_target_currency <- function(curr_code_chr, target_currency_chr = "AUD") {
  canon <- get_canonical_currency_chr(curr_code_chr)
  !is.na(canon) & canon != target_currency_chr
}




validate_paper_statistic_blocks <- function(
    final_normalized_tb,
    target_values_chr = c(
      "QALY",
      "MADRS"),
    target_papers_chr = c("432")
) {
  
  paper_tb <-
    
    final_normalized_tb %>%
    
    dplyr::filter(
      Paper_id %in% target_papers_chr
    )
  
  stopifnot(
    
    all(
      
      target_values_chr %in%
        
        unique(
          paper_tb$Result_Dimension
        )
      
    )
    
  )
  
}
validate_pattern_list <- function(
    patterns_ls
) {
  
  purrr::imap_dfr(
    
    patterns_ls,
    
    function(
    patterns_chr,
    group_chr
    ) {
      
      get_nested_patterns(
        patterns_chr
      ) %>%
        
        dplyr::mutate(
          
          Pattern_Group =
            group_chr,
          
          .before = 1
          
        )
      
    }
    
  )
  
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
validate_result_entity_grammar <- function(
    comparison_result_candidate_tb
) {
  
  allowed_values_chr <- c(
    "Comparison",
    "Intervention",
    "None"
  )
  
  stopifnot(
    
    all(
      
      comparison_result_candidate_tb$
        Result_Entity_Grammar %in%
        
        allowed_values_chr
      
    )
    
  )
  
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