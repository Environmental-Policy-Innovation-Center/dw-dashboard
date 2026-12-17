clean_mi_y0 <- function() {
  
  mi_iup <- read.csv("year0/MI/data/mi-fy22-iup-final.csv") %>%
    clean_names()
  
   mi_intermediate <- mi_iup %>%
    filter(!is.na(rank)) %>%
    mutate(
      community_served = str_squish(county),
      borrower = str_squish(project_name),
      project_id = str_squish(project),
      project_description = str_squish(project_description),
      project_type =  case_when(
        grepl("lead|lsl", project_description, ignore.case=TRUE) | water_infrastructure_fund_transfer_act_wifta_amount != ""  ~ "Lead",
        grepl(ec_str, project_description, ignore.case=TRUE)  ~ "Emerging Contaminants",
        TRUE ~ "General"),
      requested_amount = clean_numeric_string(project_amount),
      funding_amount = clean_numeric_string(dwsrf_loan_amount),         
      principal_forgiveness = clean_numeric_string(total_principal_forgiveness_non_wifta),
      population = as.character(NA),  
      disadvantaged = str_squish(disadvantaged_community),
      disadvantaged = ifelse(disadvantaged=="", "No", "Yes"),
      project_rank = str_squish(rank),
      project_score = str_squish(total_points),
      expecting_funding = ifelse((funding_amount != "0" & funding_amount != "No Information"),
                                    "Yes", "No"),
      project_name = as.character(NA),
      project_cost = as.character(NA),
      pwsid = as.character(NA),
      state = "Michigan",
      state_fiscal_year = "2022",
      list = "SFY22 Base PPL"
    ) 
  
  mi_clean <- mi_intermediate %>%
    select(community_served, borrower, pwsid, project_id, project_name, project_type,
           project_cost, requested_amount, funding_amount, principal_forgiveness,
           project_description, population, disadvantaged, project_rank, project_score,
           expecting_funding, state, state_fiscal_year, list)
  
  ####### SANITY CHECKS START #######
  
  # Hone in on project id duplication
  # mi_clean |> dplyr::group_by(project_id) |> dplyr::summarise(counts = n()) |> dplyr::arrange(dplyr::desc(counts))
  ####### Decision: No duplicates
  
  # Check for disinfection byproduct in description
  # mi_clean |> dplyr::filter(grepl("disinfection byproduct", tolower(project_description)))
  ####### Decision: No disinfection byproduct string
  
    # Check for lead subtypes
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
  #   dplyr::filter(lead_type == "both")
  ### Decision: No lead projects classified as both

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

  ### Decision: No lead projects classified as unknown
  ####### SANITY CHECKS END #######
  
  
  # Produce Other Federal and State Funds dataset
  mi_ofsf <- mi_intermediate |>
    dplyr::mutate(
      project_cost_ofsf = as.character(NA),
      requested_amount_ofsf = as.character(NA),
      funding_amount_ofsf = convert_to_numeric(drinking_water_infrastructure_dwi_grant_amount), 
      funding_amount_ofsf = clean_numeric_string(funding_amount_ofsf),
      expecting_funding_ofsf = dplyr::case_when(
        convert_to_numeric(drinking_water_infrastructure_dwi_grant_amount) > 0  ~ "Yes",
        .default = "No"
      ) 
    ) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    dplyr::select(community_served, borrower, pwsid, project_id, project_name, project_type, project_cost, project_cost_ofsf,
           requested_amount, requested_amount_ofsf, funding_amount, funding_amount_ofsf, principal_forgiveness, population, project_description,
           disadvantaged, project_rank, project_score, expecting_funding, expecting_funding_ofsf, state, state_fiscal_year, list)
  
  save_update_ofsf(mi_ofsf)

  run_tests(mi_clean)
  rm(list=setdiff(ls(), "mi_clean"))
  
  return(mi_clean)
}
