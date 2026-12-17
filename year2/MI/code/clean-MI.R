clean_mi_y2 <- function() {

  mi_raw <- fread("year2/MI/data/mi-sfy24-iup.csv",
                  colClasses = "character", na.strings = "") %>%
    clean_names()

  mi_intermediate <- mi_raw |>
    dplyr::mutate(
      community_served = stringr::str_squish(county),
      borrower = stringr::str_squish(applicant),
      pwsid = as.character(NA),
      project_id = dplyr::case_when(
        is.na(project_number) ~ "No Information",
        .default = stringr::str_squish(project_number)
      ),
      project_name = as.character(NA),
      project_description = stringr::str_squish(project_components),
      project_type =  case_when(
        (grepl("lsl|lead", project_description, ignore.case=TRUE) | !is.na(lead_service_line_costs)) &
        (grepl(ec_str, project_description, ignore.case=TRUE) | !is.na(ec_related_costs)) ~ "Both Lead and EC",
        
        grepl("lsl|lead", project_description, ignore.case=TRUE) | !is.na(lead_service_line_costs)  ~ "Lead",
        grepl(ec_str, project_description, ignore.case=TRUE) | !is.na(ec_related_costs) ~ "Emerging Contaminants",
        TRUE ~ "General"),
      project_cost = clean_numeric_string(total_project_costs),
      requested_amount = as.character(NA),
      funding_amount = convert_to_numeric(dwsrf_traditional_loan, TRUE) + 
        convert_to_numeric(dwsrf_traditional_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_supplemental_loan, TRUE) +
        convert_to_numeric(bil_dwsrf_supplemental_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_emerging_contaminants_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_lslr_loan, TRUE) +
        convert_to_numeric(bil_dwsrf_lslr_pf, TRUE),
      funding_amount = clean_numeric_string(funding_amount), 
      principal_forgiveness = convert_to_numeric(dwsrf_traditional_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_supplemental_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_emerging_contaminants_pf, TRUE) +
        convert_to_numeric(bil_dwsrf_lslr_pf, TRUE),
      principal_forgiveness = clean_numeric_string(principal_forgiveness),
      population = as.character(NA),
      disadvantaged = dplyr::case_when(
        is.na(disadvantaged_status) ~ "No",
        .default = "Yes"
      ),
      project_rank = as.character(NA),
      project_score = stringr::str_squish(total_priority_points),
      expecting_funding = dplyr::case_when(
        funding_amount != "0" ~ "Yes",
        TRUE ~ "No"),
      state = "Michigan",
      state_fiscal_year = "2024",
      list = "SFY24 Comprehensive List",
      funding_amount = ifelse(funding_amount == "0", "No Information", funding_amount),
      principal_forgiveness = ifelse(expecting_funding == "No", "No Information", principal_forgiveness)
    )
  
  mi_clean <- mi_intermediate |>   
    ## keep relevant columns
    select(community_served, borrower, pwsid, project_id, project_name, project_type, project_cost,
           requested_amount, funding_amount, principal_forgiveness, population, project_description,
           disadvantaged, project_rank, project_score, expecting_funding, state, state_fiscal_year, list)
  
  ####### SANITY CHECKS START #######
  
  # Hone in on project id duplication
  # mi_clean |> dplyr::group_by(project_id) |> dplyr::summarise(counts = n()) |> dplyr::arrange(dplyr::desc(counts))
  # mi_clean |> dplyr::filter(project_id == "7588-01")
  ####### Decision: Keep as two separate projects, one gets funding from Gen and the other from Lead
 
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

  # Decision: c("7859-01", "7798-01", "7835-01") --> LSLR

   mi_clean <- mi_clean |>
    dplyr::mutate(
      project_description = dplyr::case_when(
        project_type == "Lead" & project_id %in% c("7859-01", "7798-01", "7835-01") ~ paste0(project_description, " | FT: LSLR"),
        .default = project_description
      )
    )
  ####### SANITY CHECKS END #######

  # Produce Other Federal and State Funds dataset
  mi_ofsf <- mi_intermediate |>
    dplyr::mutate(
      project_cost_ofsf = as.character(NA),
      requested_amount_ofsf = as.character(NA),
      funding_amount_ofsf = convert_to_numeric(arpa_grant, TRUE) + convert_to_numeric(dwi_grant, TRUE) + convert_to_numeric(lslr_wm_arpa_new, TRUE), 
      funding_amount_ofsf = clean_numeric_string(funding_amount_ofsf),
      funding_amount_ofsf = ifelse(funding_amount_ofsf == "0", "No Information", funding_amount_ofsf),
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