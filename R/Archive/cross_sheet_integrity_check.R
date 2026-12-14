# 1. Inspect the full extended row for 431 (is only Results mis-pasted, or the whole row?)
raw_data_ls$extended %>%
  dplyr::filter(as.character(.data$paper_id) == "431") %>%
  dplyr::select(dplyr::any_of(c(
    "paper_id", "Author_Year", "Country", "Diagnosis",
    "Comparator", "Type_of_EE", "ICER/ROI/BCR"
  ))) %>%
  print(width = Inf)

# 2. Check Author/Year alignment across ALL papers between summary and extended
author_cross_check_tb <- raw_data_ls$summary %>%
  dplyr::transmute(
    Paper_id    = as.character(.data$Paper_id),
    Sum_Author  = stringr::str_squish(as.character(.data$`Lead author (Year)`)),
    Sum_Surname = stringr::str_to_lower(stringr::str_extract(.data$Sum_Author, "^[A-Za-z'\\-]+")),
    Sum_Year    = stringr::str_extract(.data$Sum_Author, "(19|20)\\d{2}")
  ) %>%
  dplyr::full_join(
    raw_data_ls$extended %>%
      dplyr::transmute(
        Paper_id    = as.character(.data$paper_id),
        Ext_Author  = stringr::str_squish(as.character(.data$Author_Year)),
        Ext_Surname = stringr::str_to_lower(stringr::str_extract(.data$Ext_Author, "^[A-Za-z'\\-]+")),
        Ext_Year    = stringr::str_extract(.data$Ext_Author, "(19|20)\\d{2}")
      ),
    by = "Paper_id"
  ) %>%
  dplyr::mutate(
    Mismatch = is.na(.data$Sum_Surname) | is.na(.data$Ext_Surname) |
      .data$Sum_Surname != .data$Ext_Surname | .data$Sum_Year != .data$Ext_Year
  )

print(dplyr::filter(author_cross_check_tb, .data$Mismatch), n = Inf, width = Inf)

# 3. Also check if MoodSwings / Chatterton appears under another Paper_id in summary
raw_data_ls$summary %>%
  dplyr::filter(stringr::str_detect(
    paste(`Lead author (Year)`, `Intervention description`, `Target population`),
    "(?i)chatterton|moodswings|bipolar|psychoeducation"
  )) %>%
  dplyr::select("Paper_id", "Lead author (Year)", "Target population") %>%
  print(width = Inf)

# 1. Check if any Results text is duplicated across papers in extended
raw_data_ls$extended %>%
  dplyr::mutate(
    paper_id     = as.character(.data$paper_id),
    Results_Norm = stringr::str_squish(as.character(.data$Results))
  ) %>%
  dplyr::filter(!is.na(.data$Results_Norm), nzchar(.data$Results_Norm)) %>%
  dplyr::group_by(.data$Results_Norm) %>%
  dplyr::filter(dplyr::n() > 1L) %>%
  dplyr::summarise(
    Papers = paste(.data$paper_id, collapse = ", "),
    Authors = paste(.data$Author_Year, collapse = " | "),
    Snippet = stringr::str_sub(dplyr::first(.data$Results_Norm), 1L, 120L),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# 2. Check Paper 431's remaining text columns in summary & extended (confirm where contamination starts/ends)
raw_data_ls$summary %>%
  dplyr::filter(as.character(.data$Paper_id) == "431") %>%
  dplyr::select("Paper_id", "Costs", "Outcomes") %>%
  as.list() %>%
  print()

ext_res_cols <- grep("icer|roi|bcr|result|cost", names(raw_data_ls$extended), ignore.case = TRUE, value = TRUE)
raw_data_ls$extended %>%
  dplyr::filter(as.character(.data$paper_id) == "431") %>%
  dplyr::select(dplyr::all_of(c("paper_id", "Author_Year", ext_res_cols))) %>%
  as.list() %>%
  print()

# 3. Inspect Paper 554 (Author year mismatch) + Stage 4 Implausible_Conversion papers (436, 438, 549)
inspect_ids <- c("554", "436", "438", "549")
sum_ce_col  <- grep("cost[- ]effectiveness|icer", names(raw_data_ls$summary), ignore.case = TRUE, value = TRUE)[1L]

for (pid in inspect_ids) {
  cat("\n============================================================\n")
  cat("PAPER:", pid, "\n")
  s_row <- dplyr::filter(raw_data_ls$summary, as.character(.data$Paper_id) == pid)
  e_row <- dplyr::filter(raw_data_ls$extended, as.character(.data$paper_id) == pid)
  cat("[SUMMARY]", s_row$`Lead author (Year)`, "|", s_row$`Year of pricing & Discounting`, "\n")
  cat("  Costs:    ", s_row$Costs, "\n")
  cat("  Outcomes: ", s_row$Outcomes, "\n")
  cat("  CE:       ", s_row[[sum_ce_col]], "\n")
  cat("[EXTENDED]", e_row$Author_Year, "| Price Yr:", e_row$Year_of_Pricing, "\n")
  cat("  Results:  ", e_row$Results, "\n")
}

# 1. Inspect column order in extended (to see which block of columns may have shifted)
cat("Extended columns (in order):\n")
print(tibble::tibble(Col_Idx = seq_along(raw_data_ls$extended), Col_Name = names(raw_data_ls$extended)), n = Inf)

# 2. Collapse multi-row summary papers into one searchable text fingerprint per Paper_id
sum_ce_col <- grep("cost[- ]effectiveness|icer", names(raw_data_ls$summary), ignore.case = TRUE, value = TRUE)[1L]

sum_fp_tb <- raw_data_ls$summary %>%
  dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
  dplyr::group_by(.data$Paper_id) %>%
  dplyr::summarise(
    Sum_Author = dplyr::first(stats::na.omit(as.character(.data$`Lead author (Year)`))),
    Sum_Text   = paste(
      stats::na.omit(c(
        as.character(.data$`Intervention description`),
        as.character(.data$Comparator),
        as.character(.data$Outcomes),
        as.character(.data[[sum_ce_col]])
      )),
      collapse = " "
    ),
    Sum_CE_Snip = stringr::str_sub(
      stringr::str_squish(paste(stats::na.omit(as.character(.data[[sum_ce_col]])), collapse = " | ")),
      1L, 75L
    ),
    .groups = "drop"
  )

# Helper: extract distinctive tokens (words >= 4 chars + multi-digit numbers, minus generic HE stopwords)
stop_toks <- c(
  "cost", "costs", "qaly", "qalys", "daly", "dalys", "icer", "dominant", "dominated",
  "incremental", "perspective", "health", "healthcare", "sector", "societal", "total",
  "intervention", "control", "usual", "care", "year", "years", "month", "months",
  "point", "gained", "averted", "lower", "higher", "from", "with", "that", "this",
  "were", "mean", "differences", "statistically", "significant", "probability", "effective"
)

tokenize_he <- function(txt) {
  txt <- stringr::str_to_lower(dplyr::coalesce(as.character(txt), ""))
  # Keep words (len >= 4) and numbers (len >= 2, stripping commas)
  nums  <- stringr::str_extract_all(stringr::str_remove_all(txt, ","), "\\b\\d{2,}(?:\\.\\d+)?\\b")[[1L]]
  words <- stringr::str_extract_all(txt, "\\b[a-z]{4,}\\b")[[1L]]
  setdiff(unique(c(words, nums)), stop_toks)
}

sum_toks_ls <- stats::setNames(lapply(sum_fp_tb$Sum_Text, tokenize_he), sum_fp_tb$Paper_id)

# 3. Audit every row of extended in original spreadsheet row order
ext_audit_tb <- raw_data_ls$extended %>%
  dplyr::mutate(
    Ext_Row_Idx  = dplyr::row_number(),
    Paper_id     = as.character(.data$paper_id),
    Results_Snip = stringr::str_sub(stringr::str_squish(as.character(.data$Results)), 1L, 85L)
  ) %>%
  dplyr::left_join(dplyr::select(sum_fp_tb, "Paper_id", "Sum_Author", "Sum_CE_Snip"), by = "Paper_id") %>%
  dplyr::rowwise() %>%
  dplyr::mutate(
    .res_toks = list(tokenize_he(.data$Results)),
    .scores   = list(vapply(sum_toks_ls, function(st) length(intersect(.data$.res_toks, st)), integer(1L))),
    Self_Overlap      = if (.data$Paper_id %in% names(.data$.scores)) .data$.scores[[.data$Paper_id]] else NA_integer_,
    Best_Match_Paper  = if (length(.data$.scores) > 0L && max(.data$.scores) > 0L) names(.data$.scores)[which.max(.data$.scores)] else NA_character_,
    Best_Overlap      = if (length(.data$.scores) > 0L) max(.data$.scores) else 0L,
    Likely_Misaligned = !is.na(.data$Best_Match_Paper) &
      .data$Best_Match_Paper != .data$Paper_id &
      .data$Best_Overlap > .data$Self_Overlap
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(
    "Ext_Row_Idx", "Paper_id", "Author_Year", "Likely_Misaligned",
    "Best_Match_Paper", "Self_Overlap", "Best_Overlap",
    "Sum_CE_Snip", "Results_Snip"
  )

cat("\nAlignment summary across all extended rows:\n")
print(dplyr::count(ext_audit_tb, .data$Likely_Misaligned))
print(ext_audit_tb, n = Inf, width = Inf)

######

# 1. Check group sizes for candidate sorting columns (look for 13 / 13 / 11)
for (col_nm in c("reviewer", "access_type", "extraction_status", "qa_status", "status")) {
  if (col_nm %in% names(raw_data_ls$extended)) {
    cat("\nCounts by", col_nm, ":\n")
    print(dplyr::count(raw_data_ls$extended, .data[[col_nm]], sort = FALSE))
  }
}

# 2. Test whether sorting paper_id by (reviewer, paper_id) predicts the exact Results order
pred_order_tb <- raw_data_ls$extended %>%
  dplyr::transmute(
    Pred_Paper_id = as.character(.data$paper_id),
    Pred_Author   = as.character(.data$Author_Year),
    Pred_Reviewer = as.character(.data$reviewer)
  ) %>%
  dplyr::arrange(.data$Pred_Reviewer, as.integer(.data$Pred_Paper_id)) %>%
  dplyr::mutate(Ext_Row_Idx = dplyr::row_number())

verify_tb <- ext_audit_tb %>%
  dplyr::left_join(pred_order_tb, by = "Ext_Row_Idx") %>%
  dplyr::mutate(
    Matches_Best_Token = .data$Pred_Paper_id == .data$Best_Match_Paper
  ) %>%
  dplyr::select(
    "Ext_Row_Idx", "Paper_id", "Pred_Reviewer", "Pred_Paper_id",
    "Best_Match_Paper", "Matches_Best_Token", "Results_Snip"
  )

cat("\nPredicted (reviewer, paper_id) order vs Best_Match_Paper:\n")
print(dplyr::count(verify_tb, .data$Matches_Best_Token))
print(verify_tb, n = Inf, width = Inf)

# 3. Check if cols 20:26 (Flags, note, reviewer) align with Paper_id or with Results
raw_data_ls$extended %>%
  dplyr::mutate(Ext_Row_Idx = dplyr::row_number()) %>%
  dplyr::select("Ext_Row_Idx", "paper_id", "Author_Year", "reviewer", "Flags", "flag_for_discussion", "note") %>%
  dplyr::filter(!is.na(.data$Flags) | !is.na(.data$note) | !is.na(.data$flag_for_discussion)) %>%
  print(n = Inf, width = Inf)

# 4. Also check Paper 431's real Results text (Row 27) and the 37th paper difference vs summary
cat("\n--- Row 27 Results (suspected real Paper 431: Lee et al., 2022) ---\n")
cat(raw_data_ls$extended$Results[[27]], "\n")

cat("\nPapers in extended but not summary:\n")
print(setdiff(as.character(raw_data_ls$extended$paper_id), as.character(raw_data_ls$summary$Paper_id)))
cat("Papers in summary but not extended:\n")
print(setdiff(as.character(raw_data_ls$summary$Paper_id), as.character(raw_data_ls$extended$paper_id)))


#### Pinpoint errors
# 1. Check whether `Flags` (col 20) aligns with `Study_Design_n` (col 11) on the same row
#    If "no sample size" flags match rows where Study_Design_n lacks "n =", col 20 moved with col 1-18;
#    if they contradict Study_Design_n, col 20 stayed with col 19 (Results) & cols 21-26.
raw_data_ls$extended %>%
  dplyr::mutate(
    Ext_Row_Idx    = dplyr::row_number(),
    Flag_No_N      = stringr::str_detect(dplyr::coalesce(.data$Flags, ""), "no sample size"),
    Has_N_In_Col11 = stringr::str_detect(dplyr::coalesce(as.character(.data$Study_Design_n), ""), "(?i)\\bn\\s*=|\\d{2,}")
  ) %>%
  dplyr::filter(.data$Flag_No_N) %>%
  dplyr::select("Ext_Row_Idx", "paper_id", "Author_Year", "Study_Design_n", "Has_N_In_Col11") %>%
  print(n = Inf, width = Inf)

# 2. Check Year_of_Pricing (col 12) & Type_of_EE (col 8) against summary to confirm cols 1-18 are intact
raw_data_ls$summary %>%
  dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
  dplyr::group_by(.data$Paper_id) %>%
  dplyr::summarise(
    Sum_Year = paste(unique(stringr::str_extract(as.character(.data$`Year of pricing & Discounting`), "(19|20)\\d{2}")), collapse = ","),
    Sum_EE   = paste(unique(as.character(.data$`Evaluation methods`)), collapse = ","),
    .groups  = "drop"
  ) %>%
  dplyr::inner_join(
    raw_data_ls$extended %>%
      dplyr::transmute(
        Paper_id = as.character(.data$paper_id),
        Ext_Year = stringr::str_extract(as.character(.data$Year_of_Pricing), "(19|20)\\d{2}"),
        Ext_EE   = as.character(.data$Type_of_EE)
      ),
    by = "Paper_id"
  ) %>%
  dplyr::filter(.data$Sum_Year != .data$Ext_Year) %>%
  print(n = Inf, width = Inf)

# 3. Identify the 1 paper present in both raw tables (37) that dropped out of Stage 1 (36)
dropped_id <- setdiff(
  unique(as.character(raw_data_ls$summary$Paper_id)),
  unique(as.character(pipe_ls$stage1_ls$master_tb$Paper_id))
)
cat("\nSilently dropped Paper_id in Stage 1:", paste(dropped_id, collapse = ", "), "\n")
raw_data_ls$summary %>%
  dplyr::filter(as.character(.data$Paper_id) %in% dropped_id) %>%
  dplyr::select("Paper_id", "Lead author (Year)", "Evaluation methods", dplyr::matches("cost[- ]effectiveness|icer", ignore.case = TRUE)) %>%
  print(width = Inf)

####
raw_data_ls$summary %>%
  dplyr::transmute(Paper_id = as.character(.data$Paper_id), Sum_Setting = .data$`Delivery settings`) %>%
  dplyr::distinct() %>%
  dplyr::inner_join(
    dplyr::transmute(raw_data_ls$extended, Paper_id = as.character(.data$paper_id), Ext_Setting = .data$Setting),
    by = "Paper_id"
  ) %>%
  dplyr::slice(1:10) %>%
  print(width = Inf)

####
check_extended_column_boundary <- function(summary_tb, extended_tb) {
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

print(check_extended_column_boundary(raw_data_ls$summary, raw_data_ls$extended))

repair_shifted_extended_tb <- function(
    summary_tb,
    extended_tb,
    first_shifted_col_chr = "Setting",
    block_col_chr         = "reviewer",
    manual_row_map_chr    = NULL # optional named chr vector: c("row_idx" = "paper_id")
) {
  stopifnot(
    first_shifted_col_chr %in% names(extended_tb),
    block_col_chr %in% names(extended_tb)
  )
  
  split_idx    <- match(first_shifted_col_chr, names(extended_tb))
  stay_cols    <- names(extended_tb)[seq_len(split_idx - 1L)]
  shifted_cols <- names(extended_tb)[split_idx:ncol(extended_tb)]
  
  # 1. Verify contiguous reviewer blocks
  blk_rle <- rle(as.character(extended_tb[[block_col_chr]]))
  if (length(blk_rle$lengths) != 3L) {
    stop("Expected 3 contiguous reviewer blocks in `", block_col_chr, "`, found ", length(blk_rle$lengths), ".", call. = FALSE)
  }
  n1 <- blk_rle$lengths[[1L]]; off1 <- 0L
  n2 <- blk_rle$lengths[[2L]]; off2 <- n1
  n3 <- blk_rle$lengths[[3L]]; off3 <- n1 + n2
  n_tot <- nrow(extended_tb)
  
  # 2. Sorted target paper_ids (numeric order)
  pids_raw    <- as.character(extended_tb$paper_id)
  pids_sorted <- pids_raw[order(suppressWarnings(as.integer(pids_raw)), pids_raw)]
  
  # 3. Build rich reference fingerprints per paper (summary + intact extended cols)
  sum_ce_col <- grep("cost[- ]effectiveness|icer", names(summary_tb), ignore.case = TRUE, value = TRUE)[1L]
  sum_agg <- summary_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      Sum_Author  = dplyr::first(stats::na.omit(as.character(.data$`Lead author (Year)`))),
      Sum_Setting = paste(unique(stats::na.omit(as.character(.data$`Delivery settings`))), collapse = " "),
      Sum_Price   = paste(unique(stats::na.omit(as.character(.data$`Year of pricing & Discounting`))), collapse = " "),
      Sum_CE_Snip = stringr::str_sub(stringr::str_squish(paste(stats::na.omit(as.character(.data[[sum_ce_col]])), collapse = " | ")), 1L, 70L),
      Sum_Text    = paste(stats::na.omit(c(
        as.character(.data$`Target population`),
        as.character(.data$`Intervention description`),
        as.character(.data$Comparator),
        as.character(.data$Outcomes),
        as.character(.data$Costs),
        as.character(.data[[sum_ce_col]])
      )), collapse = " "),
      .groups = "drop"
    )
  
  stay_text_cols <- intersect(
    c("Author_Year", "Country", "Population", "Diagnosis", "Time_Horizon", "Perspective",
      "Cost_Components", "Consequence_Measures", "Intervention_Type", "Comparator"),
    stay_cols
  )
  
  ref_tb <- extended_tb %>%
    dplyr::transmute(
      Paper_id       = as.character(.data$paper_id),
      Country        = as.character(.data$Country),
      Study_Design_n = as.character(.data$Study_Design_n),
      Stay_Text      = apply(dplyr::pick(dplyr::all_of(stay_text_cols)), 1L, function(r) paste(stats::na.omit(r), collapse = " "))
    ) %>%
    dplyr::left_join(sum_agg, by = "Paper_id") %>%
    dplyr::mutate(
      Full_Ref_Text = paste(.data$Sum_Text, .data$Stay_Text),
      Ref_Has_No_N  = stringr::str_detect(dplyr::coalesce(.data$Study_Design_n, ""), "(?i)n\\s*=\\s*na\\b") |
        !stringr::str_detect(dplyr::coalesce(.data$Study_Design_n, ""), "(?i)\\bn\\s*=\\s*\\d")
    ) %>%
    dplyr::slice(match(pids_sorted, .data$Paper_id))
  
  # 4. IDF-weighted tokenization (rare numbers & acronyms carry highest weight)
  stop_toks <- c(
    "cost", "costs", "qaly", "qalys", "daly", "dalys", "icer", "dominant", "dominated",
    "incremental", "perspective", "health", "healthcare", "sector", "societal", "total",
    "intervention", "control", "usual", "care", "year", "years", "month", "months",
    "point", "gained", "averted", "lower", "higher", "from", "with", "that", "this",
    "were", "mean", "differences", "statistically", "significant", "probability", "effective",
    "model", "based", "analysis", "study", "group", "patients", "adults", "people"
  )
  
  tok_he <- function(txt) {
    txt   <- stringr::str_to_lower(dplyr::coalesce(as.character(txt), ""))
    nums  <- stringr::str_extract_all(stringr::str_remove_all(txt, ","), "\\b\\d{2,}(?:\\.\\d+)?\\b")[[1L]]
    words <- stringr::str_extract_all(txt, "\\b[a-z]{3,}\\b")[[1L]]
    setdiff(unique(c(words, nums)), stop_toks)
  }
  
  ref_toks_ls <- lapply(ref_tb$Full_Ref_Text, tok_he)
  set_ref_ls  <- lapply(ref_tb$Sum_Setting, tok_he)
  
  # Inverse document frequency across the 37 reference papers
  doc_freq <- table(unlist(ref_toks_ls, use.names = FALSE))
  idf_wt   <- function(toks) {
    if (length(toks) == 0L) return(0)
    df_vals <- as.numeric(doc_freq[toks])
    df_vals[is.na(df_vals)] <- 1
    sum(log((n_tot + 1) / df_vals))
  }
  
  # 5. Build 37 x 37 similarity matrix S[shifted_row_i, sorted_paper_j]
  S <- matrix(0, nrow = n_tot, ncol = n_tot)
  for (i in seq_len(n_tot)) {
    res_txt  <- dplyr::coalesce(as.character(extended_tb$Results[[i]]), "")
    set_txt  <- dplyr::coalesce(as.character(extended_tb$Setting[[i]]), "")
    flg_txt  <- dplyr::coalesce(as.character(extended_tb$Flags[[i]]), "")
    res_toks <- tok_he(res_txt)
    set_toks <- tok_he(set_txt)
    has_gbp  <- stringr::str_detect(res_txt, "£|\\bGBP\\b")
    flag_no_n <- stringr::str_detect(flg_txt, "(?i)no sample size")
    
    for (j in seq_len(n_tot)) {
      ov_main <- intersect(res_toks, ref_toks_ls[[j]])
      ov_set  <- intersect(set_toks, set_ref_ls[[j]])
      sc      <- idf_wt(ov_main) + 0.6 * length(ov_set)
      
      # Currency match (GBP / UK)
      if (has_gbp && stringr::str_detect(paste(ref_tb$Country[[j]], ref_tb$Sum_Price[[j]]), "(?i)uk|united kingdom|gbp|£")) {
        sc <- sc + 12
      }
      # Flags ("no sample size") consistency with Study_Design_n
      if (flag_no_n) {
        sc <- sc + if (isTRUE(ref_tb$Ref_Has_No_N[[j]])) 6 else -4
      }
      S[i, j] <- sc
    }
  }
  
  # Optional manual row locks
  if (!is.null(manual_row_map_chr)) {
    for (r_chr in names(manual_row_map_chr)) {
      r_idx <- as.integer(r_chr)
      p_idx <- match(as.character(manual_row_map_chr[[r_chr]]), pids_sorted)
      if (!is.na(r_idx) && !is.na(p_idx)) S[r_idx, p_idx] <- S[r_idx, p_idx] + 1e5
    }
  }
  
  # 6. Exact 3-block strictly-monotone DP
  dp     <- array(-Inf, dim = c(n1 + 1L, n2 + 1L, n3 + 1L))
  choice <- array(0L,   dim = c(n1 + 1L, n2 + 1L, n3 + 1L))
  dp[1L, 1L, 1L] <- 0
  
  for (c1 in 0:n1) {
    for (c2 in 0:n2) {
      for (c3 in 0:n3) {
        cur <- dp[c1 + 1L, c2 + 1L, c3 + 1L]
        if (!is.finite(cur)) next
        p_idx <- c1 + c2 + c3 + 1L
        if (p_idx > n_tot) next
        
        if (c1 < n1) {
          val <- cur + S[off1 + c1 + 1L, p_idx]
          if (val > dp[c1 + 2L, c2 + 1L, c3 + 1L]) {
            dp[c1 + 2L, c2 + 1L, c3 + 1L]     <- val
            choice[c1 + 2L, c2 + 1L, c3 + 1L] <- 1L
          }
        }
        if (c2 < n2) {
          val <- cur + S[off2 + c2 + 1L, p_idx]
          if (val > dp[c1 + 1L, c2 + 2L, c3 + 1L]) {
            dp[c1 + 1L, c2 + 2L, c3 + 1L]     <- val
            choice[c1 + 1L, c2 + 2L, c3 + 1L] <- 2L
          }
        }
        if (c3 < n3) {
          val <- cur + S[off3 + c3 + 1L, p_idx]
          if (val > dp[c1 + 1L, c2 + 1L, c3 + 2L]) {
            dp[c1 + 1L, c2 + 1L, c3 + 2L]     <- val
            choice[c1 + 1L, c2 + 1L, c3 + 2L] <- 3L
          }
        }
      }
    }
  }
  
  # Backtrack optimal assignment
  assigned_pid <- rep(NA_character_, n_tot)
  c1 <- n1; c2 <- n2; c3 <- n3
  while ((c1 + c2 + c3) > 0L) {
    p_idx <- c1 + c2 + c3
    b     <- choice[c1 + 1L, c2 + 1L, c3 + 1L]
    if (b == 1L) { assigned_pid[off1 + c1] <- pids_sorted[[p_idx]]; c1 <- c1 - 1L }
    else if (b == 2L) { assigned_pid[off2 + c2] <- pids_sorted[[p_idx]]; c2 <- c2 - 1L }
    else if (b == 3L) { assigned_pid[off3 + c3] <- pids_sorted[[p_idx]]; c3 <- c3 - 1L }
    else stop("DP backtrack failed.", call. = FALSE)
  }
  
  # 7. Build human-auditable verification table
  audit_tb <- tibble::tibble(
    Shifted_Row      = seq_len(n_tot),
    Reviewer         = as.character(extended_tb[[block_col_chr]]),
    Old_Paper_id     = pids_raw,
    Assigned_Paper_id = assigned_pid,
    Row_Score        = round(vapply(seq_len(n_tot), function(i) S[i, match(assigned_pid[[i]], pids_sorted)], numeric(1L)), 1),
    Best_Free_Paper  = pids_sorted[apply(S, 1L, which.max)],
    Matches_Free_Top = assigned_pid == pids_sorted[apply(S, 1L, which.max)],
    Results_Snip     = stringr::str_sub(stringr::str_squish(as.character(extended_tb$Results)), 1L, 70L)
  ) %>%
    dplyr::left_join(
      dplyr::select(ref_tb, Assigned_Paper_id = "Paper_id", "Sum_Author", "Sum_CE_Snip", "Sum_Setting"),
      by = "Assigned_Paper_id"
    ) %>%
    dplyr::mutate(
      Ext_Setting = stringr::str_sub(stringr::str_squish(as.character(extended_tb$Setting)), 1L, 45L),
      Sum_Setting = stringr::str_sub(stringr::str_squish(as.character(.data$Sum_Setting)), 1L, 45L)
    )
  
  # 8. Reassemble repaired extended table (original column order preserved)
  stay_part    <- extended_tb[, stay_cols, drop = FALSE] %>%
    dplyr::mutate(.join_pid = as.character(.data$paper_id))
  shifted_part <- extended_tb[, shifted_cols, drop = FALSE] %>%
    dplyr::mutate(.join_pid = assigned_pid)
  
  repaired_tb <- dplyr::left_join(stay_part, shifted_part, by = ".join_pid") %>%
    dplyr::select(dplyr::all_of(names(extended_tb)))
  
  list(
    extended_repaired_tb = repaired_tb,
    audit_tb             = audit_tb,
    split_col_chr        = first_shifted_col_chr,
    shifted_cols_chr     = shifted_cols
  )
}
repair_ls <- repair_shifted_extended_tb(
  summary_tb            = raw_data_ls$summary,
  extended_tb           = raw_data_ls$extended,
  first_shifted_col_chr = "Setting" # adjust if check_extended_column_boundary() shows an earlier split
)

# Inspect all 37 assignments (check any rows where Matches_Free_Top == FALSE first)
print(dplyr::count(repair_ls$audit_tb, .data$Matches_Free_Top))
print(repair_ls$audit_tb, n = Inf, width = Inf)

for (r in c(7L, 23L)) {
  cat(sprintf("\n=== Shifted Row %d -> Assigned %s ===\n", r, repair_ls$audit_tb$Assigned_Paper_id[[r]]))
  cat(raw_data_ls$extended$Results[[r]], "\n")
}

##
# Save auditable temporary copy + mapping table (do NOT overwrite original Excel file)
saveRDS(
  repair_ls$extended_repaired_tb,
  file.path(path_to_output_1L_chr, "DE_extended_TEMP_realigned.rds")
)
readr::write_csv(
  repair_ls$audit_tb,
  file.path(path_to_output_1L_chr, "DE_extended_TEMP_realignment_audit.csv")
)

# Swap into in-memory raw_data_ls for testing
raw_data_repaired_ls <- raw_data_ls
raw_data_repaired_ls$extended <- repair_ls$extended_repaired_tb


