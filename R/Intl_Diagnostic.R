list(
  classified_37_cols = names(classified_37_tb),
  intl_summary_cols  = names(intl_summary_tb),
  intl_extended_cols = names(intl_extended_tb)
)

cat(
  "Summary rows:", nrow(intl_summary_tb),
  "| Unique paper_id:", dplyr::n_distinct(intl_summary_tb$paper_id), "\n",
  "Extended rows:", nrow(intl_extended_tb),
  "| Unique paper_id:", dplyr::n_distinct(intl_extended_tb$paper_id), "\n",
  "Summary IDs missing from Extended:",
  length(setdiff(intl_summary_tb$paper_id, intl_extended_tb$paper_id)), "\n"
)
# 1. Check fill rates in intl_summary_tb Costs, Outcomes, and 2024 AUD CE columns
vapply(
  intl_summary_tb[c("Costs", "Outcomes", "Cost-effectiveness outcomes (in 2024 AUD)", "Cost-effective", "CE Code")],
  function(x) sum(!is.na(x) & nzchar(trimws(as.character(x)))),
  integer(1L)
)

# 2. Check the 1 duplicate paper_id in intl_extended_tb
dup_ext_ids <- intl_extended_tb$paper_id[duplicated(intl_extended_tb$paper_id)]
print(intl_extended_tb[intl_extended_tb$paper_id %in% dup_ext_ids, ])

# 3. Inspect PF classification table columns & key cardinality (replace int_classifications_tb if named differently)
if (exists("int_classifications_tb")) {
  cat("PF rows:", nrow(int_classifications_tb), "| Unique IDs:", dplyr::n_distinct(int_classifications_tb[[1L]]), "\n")
  print(names(int_classifications_tb))
}

# 4. List the top-level pipeline orchestration functions in functions.R
fn_path_1L_chr <- paste0(
  "C:/Users/mham0053/Documents/Development/ready4/",
  "Code/Reporting/Programs/ValueCatalogue/R/functions.R"
)
fn_lines_chr <- readLines(fn_path_1L_chr, warn = FALSE)
grep("^[A-Za-z0-9_.]+\\s*<-\\s*function\\s*\\(", fn_lines_chr, value = TRUE)

# 1. Sample the 2024 AUD CE outcomes & check int_classifications_tb paper_id overlap
print(intl_summary_tb$`Cost-effectiveness outcomes (in 2024 AUD)`[1:15])
cat(
  "Summary IDs in int_classifications_tb:",
  length(intersect(intl_summary_tb$paper_id, int_classifications_tb$paper_id)),
  "of", dplyr::n_distinct(intl_summary_tb$paper_id), "\n"
)

# 2. Print existing international & orchestration functions in functions.R
for (fn_nm in c(
  "make_non_aus_intl_tb",
  "make_he_pipeline_config_ls",
  "make_he_pipeline_results_ls",
  "make_joined_catalogue_tb",
  "add_study_classifications",
  "add_ce_classifications"
)) {
  cat("\n==================== ", fn_nm, " ====================\n", sep = "")
  print(get(fn_nm))
}

# 1. Inspect the 8 summary paper_ids not matched in int_classifications_tb
missing_cls_ids <- setdiff(
  stringr::str_trim(as.character(intl_summary_tb$paper_id)),
  stringr::str_trim(as.character(int_classifications_tb$paper_id))
)
print(
  intl_summary_tb %>%
    dplyr::filter(stringr::str_trim(as.character(paper_id)) %in% missing_cls_ids) %>%
    dplyr::select(paper_id, `Lead author (Year)`, Country, `Intervention description`, `EAG Planning Framework category`)
)

# 2. Print the remaining Stage 0 / Stage 1 / CE-prep functions in functions.R
for (fn_nm in c(
  "validate_input_schema",
  "update_input_data_ls",
  "make_stage1_master_ls",
  "make_ce_ready_input_tb"
)) {
  cat("\n==================== ", fn_nm, " ====================\n", sep = "")
  print(get(fn_nm))
}

##############
# 1. Print the remaining contract, assembly, harmonisation, and CE-prep functions
for (fn_nm in c(
  "make_he_input_contract_ls",
  "make_reporting_master_tb",
  "make_ppp_cpi_harmonised_ls",
  "make_ce_ready_input_tb"
)) {
  cat("\n==================== ", fn_nm, " ====================\n", sep = "")
  print(get(fn_nm))
}

# 2. Check how classified_37_tb flags already-harmonised vs converted rows
classified_37_tb %>%
  dplyr::count(
    Is_International, Source_Currency, Target_Currency, Target_Price_Year,
    CE_Harmonised_Lgl, Harmonisation_Flag
  ) %>%
  print(n = 30)
#######
# 1. Print make_ce_ready_input_tb and update_to_clean_filtered_catalogue_tb
for (fn_nm in c("make_ce_ready_input_tb", "update_to_clean_filtered_catalogue_tb")) {
  cat("\n==================== ", fn_nm, " ====================\n", sep = "")
  print(get(fn_nm))
}

# 2. List scripts in the ValueCatalogue program folder to see your batch-37 entry script
vc_dir_1L_chr <- "C:/Users/mham0053/Documents/Development/ready4/Code/Reporting/Programs/ValueCatalogue"
print(list.files(vc_dir_1L_chr, recursive = TRUE, pattern = "\\.[Rr]$"))
################
vc_r_dir <- "C:/Users/mham0053/Documents/Development/ready4/Code/Reporting/Programs/ValueCatalogue/R"

for (f_nm in c("Aus_37.R", "Aus_37_Classified.R", "Intl.R")) {
  cat("\n==================== ", f_nm, " ====================\n", sep = "")
  cat(readLines(file.path(vc_r_dir, f_nm), warn = FALSE), sep = "\n")
}
print(make_vc_pipeline_config_ls)

list(
  perspective_counts = table(intl_summary_tb$Perspective, useNA = "ifany"),
  ce_flag_counts     = table(intl_summary_tb$`Cost-effective`, useNA = "ifany"),
  ce_code_counts     = table(intl_summary_tb$`CE Code`, useNA = "ifany")
)