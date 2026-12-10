testthat::test_that("Extended parser handles currencies, multipliers, cost savings, and clinical scale names", {
  ext_mock_tb <- tibble::tibble(
    paper_id = c("p_scale", "p_sav", "p_k10", "p_inline"),
    Results = c(
      # Multipliers + currency prefixes (Papers 433, 449, 636)
      "Healthcare sector perspective\nTF-CBT (adults) vs current practice\nIncremental costs (total): +A$81M (44–140M)\nIncremental DALYs averted: 5,100 (2,700–8,600)",
      # Cost savings sign & CI bound reversal (Paper 660)
      "Societal perspective\nCBT vs No intervention\nCost savings: A$46.0M (UI −223.7M to 73.3M)\nIncremental QALYs: +515 (−466 to 1,697)",
      # Clinical scale name K10 not parsed as 10M (Paper 435)
      "Healthcare perspective\n6 months follow-up\nIncremental costs (total): 6 months A$24 (95% CI 9 to 44)\nIncremental outcomes: K10 mean difference -0.88 at 6 months (95% CI -1.66 to -0.11)",
      # Inline multi-metric line with thousands comma (Paper 551)
      "Healthcare perspective\n1-year\nNon-directive counselling: +A$2,074, +0.06 QALYs, ICER A$34,567/QALY"
    )
  )
  
  parsed_tb <- get_cost_outcome_results_from_extended_tb(ext_mock_tb)
  
  # 1. +A$81M (44-140M)
  p1_cost <- dplyr::filter(parsed_tb, .data$Paper_id == "p_scale", .data$Metric_Type == "Incremental_Cost")
  testthat::expect_equal(p1_cost$Ext_Point_Estimate, 8.1e7)
  testthat::expect_equal(p1_cost$Ext_CI_Lower, 4.4e7)
  testthat::expect_equal(p1_cost$Ext_CI_Upper, 1.4e8)
  
  # 2. Cost savings: A$46.0M (UI -223.7M to 73.3M) -> -46M [-73.3M, +223.7M]
  p2_cost <- dplyr::filter(parsed_tb, .data$Paper_id == "p_sav", .data$Metric_Type == "Incremental_Cost")
  testthat::expect_equal(p2_cost$Ext_Point_Estimate, -4.6e7)
  testthat::expect_equal(p2_cost$Ext_CI_Lower, -7.33e7)
  testthat::expect_equal(p2_cost$Ext_CI_Upper, 2.237e8)
  
  # 3. K10 mean difference -0.88 -> -0.88 (not 10,000,000)
  p3_out <- dplyr::filter(parsed_tb, .data$Paper_id == "p_k10", .data$Metric_Type == "Incremental_Outcome")
  testthat::expect_equal(p3_out$Ext_Point_Estimate, -0.88)
  testthat::expect_equal(p3_out$Ext_Outcome_Measure, "K10")
  
  # 4. Inline +A$2,074 preserves thousands comma
  p4_cost <- dplyr::filter(parsed_tb, .data$Paper_id == "p_inline", .data$Metric_Type == "Incremental_Cost")
  testthat::expect_equal(p4_cost$Ext_Point_Estimate, 2074)
})

testthat::test_that("Perspective headers are not misclassified as standalone interventions", {
  ext_mock_tb <- tibble::tibble(
    paper_id = "p_persp",
    Results = paste(
      "Health-care sector",
      "Incremental costs (total): −£381.60 (95% CI −8,346.56 to 7,583.39)",
      "Societal perspective",
      "Incremental costs (total): −£500.00 (95% CI −9,000.00 to 8,000.00)",
      sep = "\n"
    )
  )
  
  parsed_tb <- get_cost_outcome_results_from_extended_tb(ext_mock_tb)
  testthat::expect_equal(parsed_tb$Ext_Perspective, c("Healthcare", "Societal"))
  testthat::expect_true(all(is.na(parsed_tb$Ext_Intervention)))
})

testthat::test_that("Ambiguous multi-arm ties are flagged and suppressed when tie_policy_chr = 'flag_and_leave_na'", {
  master_mock_tb <- tibble::tibble(
    Paper_id = "p_tie",
    Perspective = "Healthcare",
    Time_Horizon = NA_character_,
    Outcome_Measure = "QALY",
    Final_Intervention = "Arm A | Arm B",
    Final_Comparator = "TAU",
    Incremental_Cost = NA_real_,
    Incremental_Outcome = NA_real_,
    Cost_Effectiveness_Value = NA_real_,
    Cost_Effectiveness_Status = "Dominant",
    Final_Result_Text = "Dominant."
  )
  
  ext_mock_tb <- tibble::tibble(
    paper_id = "p_tie",
    Results = paste(
      "Healthcare perspective",
      "Arm A vs TAU",
      "Incremental costs (total): -A$1,000 (95% CI -2,000 to -100)",
      "Arm B vs TAU",
      "Incremental costs (total): -A$3,500 (95% CI -5,000 to -1,500)",
      sep = "\n"
    )
  )
  
  res_ls <- make_extraction_results_ls(
    master_tb = master_mock_tb,
    extended_tb = ext_mock_tb,
    tie_policy_chr = "flag_and_leave_na"
  )
  
  testthat::expect_true(is.na(res_ls$master_ci_tb$Incremental_Cost))
  testthat::expect_equal(res_ls$master_ci_tb$Cost_Match_Confidence, "Ambiguous_Tie")
  testthat::expect_match(res_ls$qa_audit_tb$QA_Flags, "COST_AMBIGUOUS_TIE")
})