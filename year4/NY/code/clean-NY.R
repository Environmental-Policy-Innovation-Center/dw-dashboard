clean_ny_y4 <- function() {
  base_path <- file.path("year4", "NY", "data")
  
  # NOTE - maria scraped the latest list on Oct 15th 2025. 
  
  ny_annual <- data.table::fread(file.path(base_path, "Annual.csv"),
                     colClass="character", na.strings="") |>
    janitor::clean_names()  |>
    dplyr::mutate(
      cumulative_total = as.numeric(clean_numeric_string(cumulative_total)),
      hardship = dplyr::case_when(
        cumulative_total <= 718076036 ~ "Yes", #cummulative total amount in annual list for which hardship eligibility was evaluated
        .default = "No"
      ),
      expecting_funding = dplyr::case_when(
        cumulative_total <= 1885161283 ~ "Yes", #expanded subsidized interest rate funding line
        # if one of the BEC/BLSLR/BGS codes are present, expecting_funding
        !is.na(codes) & !(codes %in% c("FMP", "EQ")) ~ "Yes",
        .default = "No"
      ),
      description = stringr::str_squish(description), 
      list = "SFY26 Annual"  
    )

  # Lead PPL: Lead service line projects
  ny_lead <- data.table::fread(file.path(base_path, "LSLR.csv"),
                   colClasses="character", na.strings=c("", "NA")) |>
    janitor::clean_names() |>
    dplyr::mutate(
      project_type = "Lead",
      list = "SFY26 LSLR"
      ) |>
    dplyr::select(project_number, project_type, list, codes)

  # all lead iup projects in annual
  # sum(ny_lead$project_number %in% ny_annual$project_number)
  # nrow(ny_lead)

  ny_lead_awards <- data.table::fread(file.path(base_path, "LSLR_fundable.csv"),
                     colClass="character", na.strings="") |>
    janitor::clean_names() |>
    dplyr::mutate(
      expecting_funding = "Yes",
      funding_amount =  clean_numeric_string(total_iija_lslr_funding_award), 
      principal_forgiveness = clean_numeric_string(iija_lslr_grant_award),
      list = "SFY26 LSLR Fundable"
    ) |>
    dplyr::rename(project_number = "dwsrf_number" ) %>%
    dplyr::select(project_number, expecting_funding, funding_amount, principal_forgiveness, list)
  
  # all lead awards in lead iup
  # sum(ny_lead_awards$project_number %in% ny_lead$project_number)
  # nrow(ny_lead_awards)
 
  ny_lead_combined <- ny_lead |>
    dplyr::left_join(ny_lead_awards, by = "project_number") |>
    dplyr::mutate(
      list = dplyr::coalesce(list.y, list.x)
    )|>
    dplyr::select(
      -c(list.y, list.x)
    )
  
  # EC PPL: Projects addressing emerging contaminants (e.g., PFAS)
  ny_ec <- data.table::fread(file.path(base_path, "EC.csv"),
                 colClass="character", na.strings="") %>%
    janitor::clean_names() %>%
    dplyr::mutate(
      project_type = "Emerging Contaminants",
      list = "SFY26 EC"
      ) |>
    dplyr::select(project_number, project_type, list, codes)

  # all ec iup projects in annual
  # sum(ny_ec$project_number %in% ny_annual$project_number)
  # nrow(ny_ec)

  ny_ec_awards <-  data.table::fread(file.path(base_path, "EC_fundable.csv"),
                 colClass="character", na.strings="") %>%
    janitor::clean_names() |>
    dplyr::mutate(
      expecting_funding = "Yes",
      funding_amount = clean_numeric_string(iija_ec_grant_award), 
      principal_forgiveness = clean_numeric_string(iija_ec_grant_award) ,
      list = "SFY26 EC Fundable"
    ) |>
    dplyr::rename(project_number = "dwsrf_number" ) |>
    dplyr::select(project_number, expecting_funding, funding_amount, principal_forgiveness, list)

  #one ec award not in annual, but in multiyear
  # sum(ny_ec_awards$project_number %in% ny_ec$project_number)
  # nrow(ny_ec_awards)

  ny_ec_combined <- ny_ec |>
    dplyr::left_join(ny_ec_awards, by = "project_number") |>
    dplyr::mutate(
      list = dplyr::coalesce(list.y, list.x)
    )|>
    dplyr::select(
      -c(list.y, list.x)
    ) 
  
  ny_ec_fundable_multi <- ny_ec_awards |>
    dplyr::filter(!project_number %in% ny_annual$project_number)
  
  # IIJA Gen Supp PPL
  ny_gs <- data.table::fread(file.path(base_path, "gs.csv"),
                 colClass="character", na.strings="") |>
    janitor::clean_names() |>
    dplyr::mutate(
      disadvantaged = "Yes",
      list = "SFY26 IIJA Gen Supp"
    )
  
  #all gen supp in annual
  # sum(ny_gs$project_number %in% ny_annual$project_number)
  # nrow(ny_gs)
  ny_gs_awards <- data.table::fread(file.path(base_path, "IIJA_GS_fundable.csv"),
                 colClass="character", na.strings="") %>%
    janitor::clean_names() |>
    dplyr::mutate(
      expecting_funding = "Yes",
      funding_amount = convert_to_numeric(iija_gs_grant_award, TRUE) + convert_to_numeric(iija_gs_0_percent_award, TRUE) , 
      funding_amount = clean_numeric_string(funding_amount),
      principal_forgiveness = clean_numeric_string(iija_gs_grant_award),
      list = "SFY26 IIJA Gen Supp Fundable"
    ) |>
    dplyr::rename(project_number = "dwsrf_number" )

  # all gs awards in gen supp iup
  # sum(ny_gs_awards$project_number %in% ny_gs$project_number)
  # nrow(ny_gs_awards)


  ny_gs_combined <- ny_gs |>
    dplyr::left_join(ny_gs_awards, by="project_number") |>
    dplyr::mutate(list = dplyr::coalesce(list.y, list.x)) |>
    dplyr::select(-c(list.y, list.x)) |>
    dplyr::select(project_number, disadvantaged, expecting_funding, funding_amount, principal_forgiveness, list)

  # No overlap in ec and lead list
  # sum(ny_ec_combined$project_number %in% ny_lead_combined$project_number)
  # 3 EC projects in gen supp list
  # sum(ny_gs$project_number %in% ny_ec_combined$project_number)
  

  ny_gs_ec_lead <- dplyr::bind_rows(
    ny_gs_combined,
    ny_ec_combined, 
    ny_lead_combined
  )
  
  dup_gs_ec <- ny_gs_ec_lead |>
    dplyr::group_by(project_number) |>
    dplyr::tally() |>
    dplyr::filter(n>1) |>
    dplyr::pull(project_number)


  resolved_duplicates_gs_ec <- ny_gs_ec_lead |>
    dplyr::filter(project_number %in% dup_gs_ec) |> 
    dplyr::arrange(list) |> #prioritize EC list 
    dplyr::mutate(
      principal_forgiveness = ifelse(principal_forgiveness == "No Information", NA_character_, principal_forgiveness),
      funding_amount = ifelse(funding_amount == "No Information", NA_character_, funding_amount)
    ) |>
    dplyr::group_by(project_number) |>
    dplyr::summarise(
      dplyr::across(c(funding_amount, principal_forgiveness), ~ clean_numeric_string(sum(as.numeric(.x), na.rm = TRUE))),
      dplyr::across(c(disadvantaged, expecting_funding, list, project_type, codes), ~ first(na.omit(.x))),
      .groups = "drop"
  )

  ny_gs_ec_lead_resolved <- ny_gs_ec_lead |>
    dplyr::filter(!project_number %in% dup_gs_ec) |> 
    dplyr::bind_rows(resolved_duplicates_gs_ec)

  ny_annual_ <- ny_annual |>
    dplyr::left_join(ny_gs_ec_lead_resolved, by="project_number") |>
    dplyr::mutate(
      expecting_funding = dplyr::coalesce(expecting_funding.y, expecting_funding.x),
      codes = dplyr::case_when(
        is.na(codes.x) ~ codes.y,
        is.na(codes.y) ~ codes.x,
        .default = paste(codes.x, codes.y)
      ),
      list = dplyr::coalesce(list.y, list.x)
      ) %>%
    dplyr::select(-dplyr::ends_with(".x"), -dplyr::ends_with(".y"))
  
  # Process Annual List
  ny_annual <- ny_annual_ |>
    dplyr::mutate(
      project_type = dplyr::case_when(
        !is.na(project_type) ~ project_type,
        grepl("lead|lsl|grr|galvanized", description, ignore.case=TRUE)  ~ "Lead",
        grepl(ec_str, description, ignore.case=TRUE)  ~ "Emerging Contaminants",
        TRUE ~ "General"
      )
    )
  
  # Multi-year list: Contains all eligible projects submitted for SRF assistance
  ny_multi_year <- data.table::fread(file.path(base_path, "MY.csv"),
                         colClass="character", na.strings="") |>
    janitor::clean_names() |>
    dplyr::mutate(
      description = stringr::str_squish(description),
      list = "SFY26 Multiyear"
    )
  
  ny_multi_year <- ny_multi_year |>
    # all projects not on annual, ec, or lead by project_number
    dplyr::filter(!project_number %in% ny_annual$project_number) |>
    mutate(
      # For remaining projects, check descriptions
      project_type = dplyr::case_when(
        grepl("lead|lsl|grr|galvanized", description, ignore.case=TRUE)  ~ "Lead",
        grepl(ec_str, description, ignore.case=TRUE) ~ "Emerging Contaminants",
        TRUE ~ "General"),
      expecting_funding = "No",  # Not on any funding list
      cumulative_total = as.numeric(clean_numeric_string(cumulative_total))
    ) |>
    dplyr::left_join(ny_ec_fundable_multi, by = "project_number") |>
    dplyr::mutate(  
      list = dplyr::coalesce(list.y, list.x),
      expecting_funding = dplyr::coalesce(expecting_funding.y, expecting_funding.x),
    ) |>
    dplyr::select(-c(list.y, list.x))

  # Step 5: Combine all projects and check distributions
  ny_all <- bind_rows(
    ny_annual,
    ny_multi_year,
  )
  
  # Step 6: Clean and standardize columns
  ny_clean <- ny_all |>
    dplyr::mutate(
      community_served = str_squish(county),
      borrower = str_squish(system_name_borrower),
      pwsid = as.character(NA),
      project_id = str_squish(project_number),
      project_name = as.character(NA),
      project_type = project_type, #already processed
      project_cost = clean_numeric_string(project_cost), #drop project cost =0 downstream
      requested_amount = as.character(NA),
      funding_amount = ifelse(is.na(funding_amount), "No Information", funding_amount),
      principal_forgiveness = ifelse(is.na(principal_forgiveness), "No Information", principal_forgiveness),
      project_description = str_squish(description),
      population = clean_numeric_string(pop),
      disadvantaged = dplyr::case_when(
        score == "H" ~ "Yes",
        project_number %in% ny_gs$project_number ~ "Yes",
        grepl("Annual", list) & hardship == "Yes" & score != "H" ~ "No", 
        grepl("LSLR", list) & grepl("DAC", codes) ~ "Yes",
        grepl("LSLR", list) & !grepl("DAC", codes) ~ "No",
        grepl("EC", list) & grepl("DAC", codes) ~ "Yes",
        grepl("EC", list) & !grepl("DAC", codes) ~ "No",
        TRUE ~ "No Information"
      ), 
      project_rank = as.character(NA),
      project_score = str_squish(score),
      project_score = dplyr::case_when(
        project_score == "H" ~ "No Information",
        .default = project_score
      ),
      expecting_funding = expecting_funding, #already processed
      state_fiscal_year = "2026",
      state = "New York"
    )

  # Step 7: Final column selection and validation
  ny_clean <- ny_clean |>
    select(community_served, borrower, pwsid, project_id, project_name,
           project_type, project_cost, requested_amount, funding_amount,
           principal_forgiveness, population, project_description,
           disadvantaged, project_rank, project_score, expecting_funding,
           state, state_fiscal_year, list)
  

  
  ####### SANITY CHECKS START #######
  
  # Hone in on project id duplication
  #ny_clean |> dplyr::group_by(project_id) |> dplyr::summarise(counts = n()) |> dplyr::arrange(dplyr::desc(counts))
  ####### Decision: No duplicates
  
  # Check for disinfection byproduct in description
  #ny_clean |> dplyr::filter(grepl("disinfection byproduct", tolower(project_description)))
  ####### Decision: No change, classified as expected
  
  # Check for lead subtypes
  # ny_clean |>
  #   dplyr::filter(project_type=="Lead") |>
  # dplyr::mutate(
  #   lead_type = dplyr::case_when(
  #   stringr::str_detect(tolower(project_description), lsli_str) & stringr::str_detect(tolower(project_description), lslr_str) ~ "both",
  #   stringr::str_detect(tolower(project_description), lsli_str) ~ "lsli",
  #   stringr::str_detect(tolower(project_description), lslr_str) ~ "lslr",
  #  # catch weird exceptions where replacement/inventory doesn't appear next to LSL but should still be marked lslr/i
  #  stringr::str_detect(tolower(project_description), "replacement") & stringr::str_detect(tolower(project_description), lead_str) ~ "lslr",
  #  stringr::str_detect(tolower(project_description), "inventory") & stringr::str_detect(tolower(project_description), lead_str) ~ "lsli",
  #   TRUE ~ "unknown"
  # )) |>
  #   dplyr::filter(lead_type == "both")
  # ####### Decision: No lead projects classified as both

    # Check for lead subtypes: Unknown
  # ny_clean |>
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
  ####### Decision: No lead projects classified as unknown
  
  ####### SANITY CHECKS END #######

  # Final Amendment #1: December 17, 2025
  # FFY 2026 DWSRF Intended Use Plan Amendment
  # DWSRF No. 19988: Town of Kendall, Orleans County. The project score is increased to 70 points and the project has been added to the Infrastructure Improvement and Jobs Act General Supplemental (IIJA-GS) project list.
  # DWSRF No. 19962: Graymoor Village Corporation, Putnam County. The project score is increased to 55 points and the project has been added to the Infrastructure Improvement and Jobs Act Emerging Contaminants (IIJA-EC) project list.
  # DWSRF No. 19554: Albany Municipal Water Finance Authority, Albany County. The project cost as listed in the DWSRF IUP is increased to a total project cost of $8,500,000.

   ny_clean <- ny_clean |> 
    dplyr::mutate(
      project_score = ifelse(project_id == "19988", "70", project_score),
      disadvantaged = ifelse(project_id == "19988", "Yes", disadvantaged),
      list = ifelse(project_id == "19988", "SFY26 IIJA Gen Supp", list),
      project_score = ifelse(project_id == "19962", "55", project_score),
      project_cost = ifelse(project_id == "19554", "8500000", project_cost)
      )
  
  
  # Final Amendment #2: February 4, 2026 
  ny_clean <- ny_clean |> 
    dplyr::mutate(
      project_cost = ifelse(project_id == "17629", "650000", project_cost), #dropped
      project_cost = ifelse(project_id == "18768", "175000", project_cost), #dropped
      project_cost = ifelse(project_id == "18328", "500000", project_cost), #dropped
      project_cost = ifelse(project_id == "18127", "2500000", project_cost), #dropped
      project_score = ifelse(project_id == "19861", "40", project_score)
      ) 

  # DWSRF No. 19093: City of Plattsburgh, Clinton County. The Department mistakenly removed the
  # project from the IUP. The project has been added back to the Annual List and the Infrastructure
  # Improvement and Jobs Act General Supplemental (IIJA-GS) list.

  all_projects <- aws.s3::s3read_using(read.csv, object="s3://water-team-data/clean_data/srf_project_priority_lists/dwsrf-funding-tracker-all-projects.csv") |>
    janitor::clean_names() |>
    dplyr::mutate(state_fiscal_year = as.character(state_fiscal_year))

  ny_clean <- ny_clean |>
    dplyr::bind_rows(
      all_projects |> 
        dplyr::filter(project_id == "19093" & state_fiscal_year == "2025") |> 
        dplyr::mutate(
          state_fiscal_year = "2026", 
          principal_forgiveness = "No Information", 
          funding_amount = "No Information", 
          disadvantaged = "Yes",
          list = "SFY26 IIJA Gen Supp"
          )
    )
  
  # Final Amendment #3: No changes to IUP
  
  # Final Amendment #4: Filed March 18, 2026
  
  ny_clean <- ny_clean |>
    dplyr::mutate(
      project_cost = ifelse(project_id == "19036", "7000000", project_cost),
      project_score = ifelse(project_id == "19862", "40", project_score),
      project_cost = ifelse(project_id == "15616", "1400000", project_cost),
      project_cost = ifelse(project_id == "18764", "1500000", project_cost),
      project_cost = ifelse(project_id == "18715", "3400000", project_cost),
      project_cost = ifelse(project_id == "18423", "1100000", project_cost),
    )
  
  # Final Amendment #5: Filed June 3, 2026
  
  ny_clean <- ny_clean |>
    dplyr::mutate(
      project_cost = ifelse(project_id == "19537", "6600000", project_cost),
      project_cost = ifelse(project_id == "19203", "50000", project_cost),
      project_cost = ifelse(project_id == "18458", "6691234", project_cost),
      project_cost = ifelse(project_id == "19051", "50000", project_cost),
    )

  # Remove zero-cost projects per Janet's instructions in data dictionary
  ny_clean <- ny_clean |>
    filter(project_cost != "0")
  
  run_tests(ny_clean)
  rm(list=setdiff(ls(), "ny_clean"))
  
  return(ny_clean)
}