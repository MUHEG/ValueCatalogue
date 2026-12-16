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
