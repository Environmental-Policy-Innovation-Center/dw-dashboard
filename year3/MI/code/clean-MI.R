clean_mi_y3 <- function() {
  
  mi_raw <- fread("year3/MI/data/MI-FY2025-DWSRF-Final-IUP.csv",
                  colClasses = "character", na.strings = "") %>%
    clean_names()
  
  mi_intermediate <- mi_raw |>
    filter(!is.na(project_number)) |>
    dplyr::mutate(
      community_served = stringr::str_squish(project_county),
      borrower = stringr::str_squish(applicant),
      pwsid = as.character(NA),
      project_id = stringr::str_squish(project_number),
      project_name = as.character(NA),
      project_description = stringr::str_squish(project_scope),
      project_type =  case_when(
        (grepl("lsl|lead", project_description, ignore.case=TRUE) | convert_to_numeric(bil_lslr_eligible_costs, TRUE) > 0) &
        (grepl(ec_str, project_description, ignore.case=TRUE) | convert_to_numeric(emerging_contaminant_costs, TRUE) > 0) ~ "Both Lead and EC",
        
        grepl("lsl|lead", project_description, ignore.case=TRUE) | convert_to_numeric(bil_lslr_eligible_costs, TRUE) > 0  ~ "Lead",
        grepl(ec_str, project_description, ignore.case=TRUE) | convert_to_numeric(emerging_contaminant_costs, TRUE) > 0 ~ "Emerging Contaminants",
        TRUE ~ "General"),
      project_cost = as.character(NA),
      requested_amount = clean_numeric_string(total_loan_amount_requested),
      funding_amount = convert_to_numeric(dwsrf_loan, TRUE) + 
        convert_to_numeric(dwsrf_pf, TRUE) +
        convert_to_numeric(bil_emerging_contaminant_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_supplemental_loan, TRUE) +
        convert_to_numeric(bil_dwsrf_supplemental_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_lslr_loan, TRUE) +
        convert_to_numeric(bil_dwsrf_lslr_pf, TRUE),
      funding_amount = clean_numeric_string(funding_amount), 
      principal_forgiveness = convert_to_numeric(dwsrf_pf, TRUE) +
        convert_to_numeric(bil_emerging_contaminant_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_supplemental_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_lslr_pf, TRUE),
      principal_forgiveness = clean_numeric_string(principal_forgiveness),
      population = as.character(NA),
      disadvantaged = dplyr::case_when(
        is.na(overburdened_determination) ~ "No",
        .default = "Yes"
      ),
      project_rank = as.character(NA),
      project_score = stringr::str_squish(total_priority_points),
      expecting_funding = dplyr::case_when(funding_amount != "0" ~ "Yes",
           TRUE ~ "No"),
      state = "Michigan",
      state_fiscal_year = "2025",
      list = "SFY25 Comprehensive IUP",
      funding_amount = ifelse(funding_amount == "0", "No Information", funding_amount),
      principal_forgiveness = ifelse(expecting_funding == "No", "No Information", principal_forgiveness)
    ) 
  
  mi_clean <- mi_intermediate|>
    ## keep relevant columns
    select(community_served, borrower, pwsid, project_id, project_name, project_type, project_cost,
           requested_amount, funding_amount, principal_forgiveness, population, project_description,
           disadvantaged, project_rank, project_score, expecting_funding, state, state_fiscal_year, list)
  
  ####### SANITY CHECKS START #######
  
  # Hone in on project id duplication
  
  # mi_clean |> dplyr::group_by(project_id) |> dplyr::summarise(counts = n()) |> dplyr::arrange(dplyr::desc(counts))
  ####### Decision: No duplicates
  
  # Check for disinfection byproduct in description
  # mi_clean |> dplyr::filter(grepl("disinfection byproduct", tolower(project_description)))
  ####### Decision: No disinfection byproduct string

  
  # Check for lead subtypes: Both
  # mi_clean |>
  #     dplyr::filter(project_type=="Lead") |>
  #     dplyr::mutate(
  #       lead_type = dplyr::case_when(
  #         stringr::str_detect(tolower(project_description), lsli_str) & stringr::str_detect(tolower(project_description), lslr_str) ~ "both",
  #         stringr::str_detect(tolower(project_description), lsli_str) ~ "lsli",
  #         stringr::str_detect(tolower(project_description), lslr_str) ~ "lslr",
  #         # catch weird exceptions where replacement/inventory doesn't appear next to LSL but should still be marked lslr/i
  #         stringr::str_detect(tolower(project_description), "replacement") & stringr::str_detect(tolower(project_description), lead_str) ~ "lslr",
  #         stringr::str_detect(tolower(project_description), "inventory") & stringr::str_detect(tolower(project_description), lead_str) ~ "lsli",
  #         TRUE ~ "unknown"
  #       )
  #     ) |>
  #     dplyr::filter(lead_type == "both")

  ####### Decision: no projects classified as both
  
  # Check for lead subtypes: Unknown
  # mi_clean |>
  #   dplyr::filter(project_type=="Lead") |>
  #   dplyr::mutate(
  #     lead_type = dplyr::case_when(
  #       stringr::str_detect(tolower(project_description), lsli_str) & stringr::str_detect(tolower(project_description), lslr_str) ~ "both",
  #       stringr::str_detect(tolower(project_description), lsli_str) ~ "lsli",
  #       stringr::str_detect(tolower(project_description), lslr_str) ~ "lslr",
  #       # catch weird exceptions where replacement/inventory doesn't appear next to LSL but should still be marked lslr/i
  #       stringr::str_detect(tolower(project_description), "replacement") & stringr::str_detect(tolower(project_description), lead_str) ~ "lslr",
  #       stringr::str_detect(tolower(project_description), "inventory") & stringr::str_detect(tolower(project_description), lead_str) ~ "lsli",
  #       TRUE ~ "unknown"
  #     )
  #   ) |>
  #   dplyr::filter(lead_type == "unknown") 

  # Decision: 7816-01 --> LSLR

   mi_clean <- mi_clean |>
    dplyr::mutate(
      project_description = dplyr::case_when(
        project_type == "Lead" & project_id == "7816-01" ~ paste0(project_description, " | FT: LSLR"),
        .default = project_description
      )
    )
  ####### SANITY CHECKS END #######
  
  # Produce Other Federal and State Funds dataset
  mi_ofsf <- mi_intermediate |>
    dplyr::mutate(
      project_cost_ofsf = as.character(NA),
      requested_amount_ofsf = as.character(NA),
      funding_amount_ofsf = clean_numeric_string(state_lslr_wm_grant),
      expecting_funding_ofsf = dplyr::case_when(
        convert_to_numeric(funding_amount_ofsf) > 0  ~ "Yes",
        .default = "No"
      ) 
    ) |>
    dplyr::mutate(
      dplyr::across(dplyr::everything(), as.character)
      ) |>
    dplyr::select(community_served, borrower, pwsid, project_id, project_name, project_type, project_cost, project_cost_ofsf,
           requested_amount, requested_amount_ofsf, funding_amount, funding_amount_ofsf, principal_forgiveness, population, project_description,
           disadvantaged, project_rank, project_score, expecting_funding, expecting_funding_ofsf, state, state_fiscal_year, list)
  
  save_update_ofsf(mi_ofsf)
  
  run_tests(mi_clean)
  rm(list=setdiff(ls(), "mi_clean"))
  
  return(mi_clean)
}