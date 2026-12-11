###___________________________________________________________________________
# Fulfill legislative data request by Gov. Traffic Safety Bureau Chief
# Brett Tjepkes, approved by BEMTS Bureau Chief Brad Vande Lune
# Dec 7, 2026
###___________________________________________________________________________

# must follow all setup and data load first ----

## e-scooter and e-bike injuries ----

### identify errors in injury coding ----
escooter_ebike_errors <- trauma_data_clean |>
  dplyr::mutate(
    dplyr::across(
      tidyselect::matches("escooter|ebike|^tbi$"),
      ~ as.logical(max(., na.rm = TRUE))
    ),
    .by = c(Year, Incident_Date, Unique_Patient_ID)
  ) |>
  dplyr::distinct(Year, Incident_Date, Unique_Patient_ID, .keep_all = TRUE) |>
  dplyr::filter(All_EScooter & All_EBike) |>
  dplyr::select(Unique_Incident_ID, tidyselect::matches("escooter|ebike")) |>
  dplyr::distinct() |>
  dplyr::pull(Unique_Incident_ID)

### data prep for escooter, ebike, and TBI analyses ----
# correct one record that had an e-bike and e-scooter code
# the record was clearly an e-scooter injury, keep as e-scooter
escooter_ebike_data <- trauma_data_clean |>
  dplyr::mutate(
    dplyr::across(
      tidyselect::matches("escooter|ebike|^tbi$"),
      ~ as.logical(max(., na.rm = TRUE))
    ),
    .by = c(Year, Incident_Date, Unique_Patient_ID)
  ) |>
  dplyr::distinct(Year, Incident_Date, Unique_Patient_ID, .keep_all = TRUE) |>
  dplyr::mutate(
    All_EBike = ifelse(
      Unique_Incident_ID == escooter_ebike_errors,
      FALSE,
      All_EBike
    )
  ) |>
  dplyr::mutate(
    Age_Group = factor(
      dplyr::case_when(
        is.na(Patient_Age_Years) ~ "Missing",
        Patient_Age_Years < 10 ~ "0-9",
        Patient_Age_Years < 20 ~ "10-19",
        Patient_Age_Years < 30 ~ "20-29",
        Patient_Age_Years < 40 ~ "30-39",
        Patient_Age_Years < 50 ~ "40-49",
        Patient_Age_Years < 60 ~ "50-59",
        TRUE ~ "60+"
      ),
      levels = c(
        "0-9",
        "10-19",
        "20-29",
        "30-39",
        "40-49",
        "50-59",
        "60+",
        "Missing"
      )
    ),
    ICD_10_Location_Detail = dplyr::case_when(
      grepl("^Y92\\.0", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Residence",

      grepl("^Y92\\.1", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Residential Institution",

      grepl("^Y92\\.2", ICD_10_Location_Code, ignore.case = TRUE) ~
        "School / Public Administration",

      grepl("^Y92\\.3", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Sports & Athletics",

      grepl("^Y92\\.4", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Street / Highway / Roadway",

      grepl("^Y92\\.5", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Trade & Service Area",

      grepl("^Y92\\.6", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Industrial & Construction",

      grepl("^Y92\\.7", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Farm",

      grepl("^Y92\\.81", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Transport Vehicle",

      grepl("^Y92\\.82", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Wilderness",

      grepl("^Y92\\.83", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Recreation Area",

      grepl("^Y92\\.84", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Military Training Ground",

      grepl("^Y92\\.85", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Railroad Track",

      grepl("^Y92\\.86", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Slaughter House",

      grepl("^Y92\\.89", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Other Specified Place",

      ICD_10_Location_Code %in% c("Y92.8", "y92.8") ~
        "Other Place",

      grepl("^Y92\\.9", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Unspecified",

      TRUE ~ NA_character_
    ),
    ICD_10_Location_Category = dplyr::case_when(
      grepl("^Y92\\.0", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Residence",

      grepl("^Y92\\.1", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Residential Institution",

      grepl("^Y92\\.2", ICD_10_Location_Code, ignore.case = TRUE) ~
        "School / Public Administration",

      grepl("^Y92\\.3", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Sports & Athletics",

      grepl("^Y92\\.4", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Street / Highway / Roadway",

      grepl("^Y92\\.5", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Trade & Service Area",

      grepl("^Y92\\.6", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Industrial & Construction",

      grepl("^Y92\\.7", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Farm",

      grepl("^Y92\\.8", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Other Specified Location",

      grepl("^Y92\\.9", ICD_10_Location_Code, ignore.case = TRUE) ~
        "Unspecified",

      TRUE ~ NA_character_
    )
  )

### GTSB estimate total counts and percentages by age group ----
escooter_ebike_statistics_age <- escooter_ebike_data |>
  dplyr::summarize(
    dplyr::across(
      tidyselect::matches("all_(escooter$|ebike$)"),
      ~ sum(., na.rm = TRUE)
    ),
    .by = Age_Group
  ) |>
  dplyr::arrange(Age_Group) |>
  janitor::adorn_totals(where = "both")

#### save age breakdown by micromobility type to disk ----
readr::write_csv(
  x = escooter_ebike_statistics_age,
  file = paste0(output_folder, "/GTSB_escooter_ebike_statistics_age.csv")
)

### GTSB estimate total counts and percentages by injury location ----
escooter_ebike_statistics_location <- escooter_ebike_data |>
  dplyr::summarize(
    dplyr::across(
      tidyselect::matches("all_(escooter$|ebike$)"),
      ~ sum(., na.rm = TRUE)
    ),
    .by = ICD_10_Location_Category
  ) |>
  dplyr::arrange(ICD_10_Location_Category) |>
  janitor::adorn_totals(where = "both")

#### save age breakdown by micromobility type to disk ----
readr::write_csv(
  x = escooter_ebike_statistics_location,
  file = paste0(output_folder, "/GTSB_escooter_ebike_statistics_location.csv")
)

### GTSB estimate total counts and percentages by patient sex ----
escooter_ebike_statistics_sex <- escooter_ebike_data |>
  dplyr::summarize(
    dplyr::across(
      tidyselect::matches("all_(escooter$|ebike$)"),
      ~ sum(., na.rm = TRUE)
    ),
    .by = Patient_Sex
  ) |>
  dplyr::arrange(Patient_Sex) |>
  janitor::adorn_totals(where = "both")

#### save age breakdown by micromobility type to disk ----
readr::write_csv(
  x = escooter_ebike_statistics_sex,
  file = paste0(output_folder, "/GTSB_escooter_ebike_statistics_sex.csv")
)
