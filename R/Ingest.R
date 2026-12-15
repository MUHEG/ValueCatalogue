# library(ready4)
# source("R/functions.R")
aus_classifications_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","CostEffectiveness_FINAL.xlsx"), sheet = "Australian")
int_classifications_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","CostEffectiveness_FINAL.xlsx"), sheet = "International")  
intl_summary_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","ALL_DE_QA_Intl.xlsx"), sheet = "ALL (BI)")
intl_studies_ls <- list.files(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","Original data extraction")) %>%
  purrr::map(~readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","Original data extraction/",.x)))
intl_extended_tb <- intl_studies_ls %>% purrr::map_dfr(~{
  data_tb <- .x
  if(!"Results" %in% names(data_tb )){
    data_tb <- data_tb %>% dplyr::rename(Results = `Cost-effectiveness outcomes (original currency; not yet converted to 2024 AUD)`)
  }
  data_tb %>% dplyr::select(c("paper_id", "Results")) %>% dplyr::mutate(paper_id = as.character(paper_id))
})
effectiveness_1_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/Effectiveness/Effectiveness_Evidence_FINAL.xlsx"), sheet ="Cochrane + Orygen Evidence")
effectiveness_2_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/Effectiveness/Effectiveness_Evidence_FINAL.xlsx"), sheet ="APS Review (2024)")
effectiveness_2_tb <- effectiveness_2_tb %>%
  dplyr::rename(`PF category` = `PF Category:\r\nStructured Psychological Therapies (SPT)`)
effectiveness_1_tb <- effectiveness_1_tb %>% dplyr::select(-c("Lead author, Year", "paper_id", "Number of studies (+ types)", "Any from Australia?", "Key findings",  "Quality", "Setting or context"))
effectiveness_2_tb <- effectiveness_2_tb %>% dplyr::select(-c(`Level of evidence`, Notes))
effectiveness_tb <- dplyr::bind_rows(effectiveness_1_tb, effectiveness_2_tb)
nominations_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/Nominations/Survey_2_FINAL_CL.xlsx"))
nominations_tb <- nominations_tb %>% dplyr::filter(`Candidate code`!="NO")
nominations_tb <- nominations_tb %>% dplyr::select(-c("In CE file?"  , "Is it CE?",  "In Effectiveness file?", "Other Effectiveness Evidence? (eg grey lit)", "My thoughts", "Notes"))
# raw_data_ls <- file_names_ls %>%
#   purrr::map2(sheet_names_ls,
#               ~{
#                 path_1L_chr <- paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/",.x)
#                 if(stringr::str_sub(.x, start=-4) == ".rds"){
#                   readRDS(path_1L_chr)
#                 }else{
#                   readxl::read_xlsx(path_1L_chr, sheet = .y)
#                 }
#               }
#   )

# ==============================================================================
# 1. Scan Workspace & Project Folders for the Codebook Spreadsheet
# ==============================================================================
candidate_files_chr <- list.files(
  path       = path_to_input_1L_chr,
  pattern    = "\\.(xlsx|xls|csv)$",
  recursive  = TRUE,
  full.names = TRUE
)

cat("=== Candidate Spreadsheet Files in Project Folder ===\n")
print(basename(candidate_files_chr))

# Inspect sheet names of any Excel workbooks found
xlsx_files_chr <- grep("\\.xlsx$", candidate_files_chr, ignore.case = TRUE, value = TRUE)
if (length(xlsx_files_chr) > 0L && requireNamespace("readxl", quietly = TRUE)) {
  cat("\n=== Excel Sheet Names ===\n")
  for (f_1L in xlsx_files_chr) {
    cat("File:", basename(f_1L), "\n")
    print(readxl::excel_sheets(f_1L))
  }
}



# ==============================================================================
# 2. Extract Unique Active Codes Currently Used in eag_menu_tb
# ==============================================================================


active_codes_ls <- list(
  PF_Subcategory = get_active_tokens_chr(eag_menu_tb[["PF_Subcategory"]]),
  Disorder       = get_active_tokens_chr(eag_menu_tb[["Disorder"]]),
  Severity       = get_active_tokens_chr(eag_menu_tb[["Severity"]]),
  Population     = get_active_tokens_chr(eag_menu_tb[["Population"]])
)

cat("\n=== Active Codes Appearing in eag_menu_tb ===\n")
print(active_codes_ls)