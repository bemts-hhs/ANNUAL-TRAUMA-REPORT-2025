###_____________________________________________________________________________
### Load data for the 2025 Annual Trauma report project ----
### For any analyses, these data must be loaded for the applicable section
### You must run setup.R first before utilizing this script
###_____________________________________________________________________________

### trauma data ----
trauma_data_2018 <- readr::read_csv(file = trauma_data_path_2018)
trauma_data_2019 <- readr::read_csv(file = trauma_data_path_2019)
trauma_data_2020 <- readr::read_csv(file = trauma_data_path_2020)
trauma_data_2021 <- readr::read_csv(file = trauma_data_path_2021)
trauma_data_2022 <- readr::read_csv(file = trauma_data_path_2022)
trauma_data_2023 <- readr::read_csv(file = trauma_data_path_2023)
trauma_data_2024 <- readr::read_csv(file = trauma_data_path_2024)
trauma_data_2025 <- readr::read_csv(file = trauma_data_path_2025)

### trauma location data ----

#### 2021 ----
trauma_location_data_2021 <- readr::read_csv(
  file = trauma_location_data_path_2021
) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s*\\([^)]*\\)$", "")
  ) |> # clean the column names to be more manageable
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s\\((?:\\w*\\s)*\\w/\\w\\)$", "")
  ) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s-\\s|\\s/\\s", " ")
  ) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "\\(\\w\\)\\s", "")) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "[?]$", "")) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., pattern = "[-]|/|\\s", replacement = "_")
  ) |>
  dplyr::mutate(
    Facility_State_ID = ifelse(
      grepl(pattern = "9700005", x = Facility_State_ID),
      "9990411",
      Facility_State_ID
    )
  )

#### 2022 ----
trauma_location_data_2022 <- readr::read_csv(
  file = trauma_location_data_path_2022
) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s*\\([^)]*\\)$", "")
  ) |> # clean the column names to be more manageable
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s\\((?:\\w*\\s)*\\w/\\w\\)$", "")
  ) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s-\\s|\\s/\\s", " ")
  ) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "\\(\\w\\)\\s", "")) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "[?]$", "")) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., pattern = "[-]|/|\\s", replacement = "_")
  ) |>
  dplyr::mutate(
    Facility_State_ID = ifelse(
      grepl(pattern = "9700005", x = Facility_State_ID),
      "9990411",
      Facility_State_ID
    )
  )

#### 2023 ----
trauma_location_data_2023 <- readr::read_csv(
  file = trauma_location_data_path_2023
) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s*\\([^)]*\\)$", "")
  ) |> # clean the column names to be more manageable
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s\\((?:\\w*\\s)*\\w/\\w\\)$", "")
  ) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s-\\s|\\s/\\s", " ")
  ) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "\\(\\w\\)\\s", "")) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "[?]$", "")) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., pattern = "[-]|/|\\s", replacement = "_")
  ) |>
  dplyr::mutate(
    Facility_State_ID = ifelse(
      grepl(pattern = "9700005", x = Facility_State_ID),
      "9990411",
      Facility_State_ID
    )
  )

#### 2024 ----
trauma_location_data_2024 <- readr::read_csv(
  file = trauma_location_data_path_2024
) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s*\\([^)]*\\)$", "")
  ) |> # clean the column names to be more manageable
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s\\((?:\\w*\\s)*\\w/\\w\\)$", "")
  ) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s-\\s|\\s/\\s", " ")
  ) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "\\(\\w\\)\\s", "")) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "[?]$", "")) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., pattern = "[-]|/|\\s", replacement = "_")
  ) |>
  dplyr::mutate(
    Facility_State_ID = ifelse(
      grepl(pattern = "9700005", x = Facility_State_ID),
      "9990411",
      Facility_State_ID
    )
  )

#### 2025 ----
trauma_location_data_2025 <- readr::read_csv(
  file = trauma_location_data_path_2025
) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s*\\([^)]*\\)$", "")
  ) |> # clean the column names to be more manageable
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s\\((?:\\w*\\s)*\\w/\\w\\)$", "")
  ) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., "\\s-\\s|\\s/\\s", " ")
  ) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "\\(\\w\\)\\s", "")) |>
  dplyr::rename_all(~ stringr::str_replace_all(., "[?]$", "")) |>
  dplyr::rename_all(
    ~ stringr::str_replace_all(., pattern = "[-]|/|\\s", replacement = "_")
  ) |>
  dplyr::mutate(
    Facility_State_ID = ifelse(
      grepl(pattern = "9700005", x = Facility_State_ID),
      "9990411",
      Facility_State_ID
    )
  )

## union the trauma data ----
trauma_data <- dplyr::bind_rows(
  trauma_data_2018 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_data_2019 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_data_2020 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_data_2021 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_data_2022 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_data_2023 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_data_2024 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_data_2025 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    ))
)

## deal with missing values in cause of injury categories ----
trauma_data_prep <- trauma_data |>
  dplyr::mutate(
    Age_Group = dplyr::case_when(
      Patient_Age_Years < 5 ~ "0-4",
      Patient_Age_Years >= 5 & Patient_Age_Years < 10 ~ "5-9",
      Patient_Age_Years >= 10 & Patient_Age_Years < 15 ~ "10-14",
      Patient_Age_Years >= 15 & Patient_Age_Years < 20 ~ "15-19",
      Patient_Age_Years >= 20 & Patient_Age_Years < 25 ~ "20-24",
      Patient_Age_Years >= 25 & Patient_Age_Years < 30 ~ "25-29",
      Patient_Age_Years >= 30 & Patient_Age_Years < 35 ~ "30-34",
      Patient_Age_Years >= 35 & Patient_Age_Years < 40 ~ "35-39",
      Patient_Age_Years >= 40 & Patient_Age_Years < 45 ~ "40-44",
      Patient_Age_Years >= 45 & Patient_Age_Years < 50 ~ "45-49",
      Patient_Age_Years >= 50 & Patient_Age_Years < 55 ~ "50-54",
      Patient_Age_Years >= 55 & Patient_Age_Years < 60 ~ "55-59",
      Patient_Age_Years >= 60 & Patient_Age_Years < 65 ~ "60-64",
      Patient_Age_Years >= 65 & Patient_Age_Years < 70 ~ "65-69",
      Patient_Age_Years >= 70 & Patient_Age_Years < 75 ~ "70-74",
      Patient_Age_Years >= 75 & Patient_Age_Years < 80 ~ "75-79",
      Patient_Age_Years >= 80 & Patient_Age_Years < 85 ~ "80-84",
      Patient_Age_Years >= 85 ~ "85+",
      TRUE ~ "Missing",
      .default = "Missing"
    ),
    Age_Group = factor(
      Age_Group,
      levels = c(
        "0-4",
        "5-9",
        "10-14",
        "15-19",
        "20-24",
        "25-29",
        "30-34",
        "35-39",
        "40-44",
        "45-49",
        "50-54",
        "55-59",
        "60-64",
        "65-69",
        "70-74",
        "75-79",
        "80-84",
        "85+",
        "Missing"
      )
    ),
    .after = Age_Range
  ) |>
  dplyr::mutate(
    Admission_Month = lubridate::floor_date(
      ED_Acute_Care_Admission_Date,
      unit = "month"
    ),
    Admission_Quarter = lubridate::floor_date(
      ED_Acute_Care_Admission_Date,
      unit = "quarter"
    ),
    .after = Year
  ) |>
  dplyr::mutate(
    Injury_County = stringr::str_to_title(Injury_County),
    Injury_County = dplyr::if_else(
      grepl(pattern = "o'b", x = Injury_County, ignore.case = TRUE),
      "O'Brien",
      Injury_County
    ),
    NATURE_OF_INJURY_DESCRIPTOR_1 = dplyr::if_else(
      is.na(NATURE_OF_INJURY_DESCRIPTOR_1),
      NATURE_OF_INJURY_DESCRIPTOR_2,
      NATURE_OF_INJURY_DESCRIPTOR_1
    ),
    BODY_REGION_CATEGORY_LEVEL_1_1 = dplyr::if_else(
      is.na(BODY_REGION_CATEGORY_LEVEL_1_1),
      BODY_REGION_CATEGORY_LEVEL_1_2,
      BODY_REGION_CATEGORY_LEVEL_1_1
    ),
    BODY_REGION_CATEGORY_LEVEL_2_1 = dplyr::if_else(
      is.na(BODY_REGION_CATEGORY_LEVEL_2_1),
      BODY_REGION_CATEGORY_LEVEL_2_2,
      BODY_REGION_CATEGORY_LEVEL_2_1
    ),
    BODY_REGION_CATEGORY_LEVEL_3_1 = dplyr::if_else(
      is.na(BODY_REGION_CATEGORY_LEVEL_3_1),
      BODY_REGION_CATEGORY_LEVEL_3_2,
      BODY_REGION_CATEGORY_LEVEL_3_1
    ),
    INTENTIONALITY_1 = dplyr::if_else(
      is.na(INTENTIONALITY_1),
      INTENTIONALITY_2,
      INTENTIONALITY_1
    ),
    MECHANISM_1 = dplyr::if_else(is.na(MECHANISM_1), MECHANISM_2, MECHANISM_1),
    LEVEL_FALL1_1 = dplyr::if_else(
      is.na(LEVEL_FALL1_1),
      LEVEL_FALL1_2,
      LEVEL_FALL1_1
    ),
    CAUSE_OF_INJURY_AR_1 = dplyr::if_else(
      is.na(CAUSE_OF_INJURY_AR_1),
      CAUSE_OF_INJURY_AR_2,
      CAUSE_OF_INJURY_AR_1
    )
  ) |>
  dplyr::mutate(
    TBI = grepl(
      pattern = tbi_codes_pattern,
      x = ICD_10_Diagnosis_Codes_List,
      ignore.case = TRUE
    ) |
      grepl(
        pattern = tbi_codes_pattern,
        x = ICD_10_Injury_Codes_List,
        ignore.case = TRUE
      ),
    All_EScooter = grepl(
      pattern = all_escooter_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    EScooter_MVC = grepl(
      pattern = escooter_mvc_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    EScooter_Non_MVC = grepl(
      pattern = escooter_non_mvc_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    EScooter_Strike_Fall = grepl(
      pattern = escooter_strike_fall_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    All_EBike = grepl(
      pattern = all_ebike_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    EBike_MVC = grepl(
      pattern = ebike_mvc_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    All_EScooter_EBike = grepl(
      pattern = escooter_ebike_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    EScooter_EBike_MVC = grepl(
      pattern = escooter_ebike_mvc_pattern,
      x = ICD_10_Injury_Codes_List,
      ignore.case = TRUE
    ),
    .after = ICD_10_Injury_Codes_List
  ) |>
  dplyr::mutate(
    Ever_Death = any(Death, na.rm = T),
    .by = Unique_Patient_ID,
    .after = Death
  ) |>
  dplyr::left_join(location_data, by = c("Patient_County" = "County")) |>
  dplyr::rename(
    Designation_Patient = Designation,
    Urbanicity_Patient = Urbanicity
  ) |>
  dplyr::relocate(
    tidyselect::all_of(c("Designation_Patient", "Urbanicity_Patient")),
    .after = Patient_County
  ) |>
  dplyr::left_join(location_data, by = c("Injury_County" = "County")) |>
  dplyr::rename(
    Designation_Injury = Designation,
    Urbanicity_Injury = Urbanicity
  ) |>
  dplyr::relocate(
    tidyselect::all_of(c("Designation_Injury", "Urbanicity_Injury")),
    .after = Injury_County
  ) |>
  dplyr::left_join(location_data, by = "County") |>
  dplyr::relocate(
    tidyselect::all_of(c("Designation", "Urbanicity")),
    .after = County
  ) |>
  dplyr::mutate(
    Level = ifelse(
      `Current Facility Name` ==
        "Southeast Iowa Regional Medical Center, West Burlington",
      "IV",
      Level
    )
  ) |>
  dplyr::mutate(
    Level = ifelse(
      `Current Facility Name` ==
        "UnityPoint Health - Trinity Regional Medical Center" &
        ED_Acute_Care_Admission_Date < as.Date("2018-04-01"),
      "III",
      ifelse(
        `Current Facility Name` == "Mahaska Health" &
          ED_Acute_Care_Admission_Date < as.Date("2018-07-01"),
        "III",
        ifelse(
          `Current Facility Name` == "CHI Health Mercy Council Bluffs" &
            ED_Acute_Care_Admission_Date < as.Date("2018-10-01"),
          "IV",
          ifelse(
            `Current Facility Name` ==
              "UnityPoint Health - Marshalltown Hospital" &
              ED_Acute_Care_Admission_Date < as.Date("2018-12-01"),
            "III",
            ifelse(
              `Current Facility Name` ==
                "UnityPoint Health - Grinnell Regional Medical Center" &
                ED_Acute_Care_Admission_Date < as.Date("2019-01-01"),
              "III",
              ifelse(
                `Current Facility Name` ==
                  "MercyOne North Iowa Medical Center" &
                  ED_Acute_Care_Admission_Date < as.Date("2020-07-01"),
                "II",
                ifelse(
                  `Current Facility Name` == "Pella Regional Health Center" &
                    ED_Acute_Care_Admission_Date < as.Date("2020-08-01"),
                  "III",
                  ifelse(
                    `Current Facility Name` ==
                      "Genesis Medical Center, Davenport" &
                      ED_Acute_Care_Admission_Date < as.Date("2021-10-01"),
                    "II",
                    ifelse(
                      `Current Facility Name` ==
                        "Southeast Iowa Regional Medical Center, West Burlington" &
                        ED_Acute_Care_Admission_Date < as.Date("2021-12-01"),
                      "III",
                      ifelse(
                        `Current Facility Name` ==
                          "Southeast Iowa Regional Medical Center, West Burlington" &
                          ED_Acute_Care_Admission_Date >=
                            as.Date("2021-12-01") &
                          ED_Acute_Care_Admission_Date < as.Date("2024-12-01"),
                        "IV",
                        ifelse(
                          `Current Facility Name` ==
                            "Southeast Iowa Regional Medical Center, West Burlington" &
                            ED_Acute_Care_Admission_Date >=
                              as.Date("2024-12-01"),
                          "III",
                          ifelse(
                            `Current Facility Name` ==
                              "Southeast Iowa Regional Medical Center, West Burlington" &
                              ED_Acute_Care_Admission_Date >=
                                as.Date("2021-12-01") &
                              ED_Acute_Care_Admission_Date <
                                as.Date("2024-12-01"),
                            "IV",
                            ifelse(
                              `Current Facility Name` ==
                                "UnityPoint Health - St. Luke's Hospital, Sioux CIty" &
                                ED_Acute_Care_Admission_Date <
                                  as.Date("2024-10-01"),
                              "II",
                              Level
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )

## union the trauma data location tables ----
trauma_location_data <- dplyr::bind_rows(
  trauma_location_data_2021 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_location_data_2022 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_location_data_2023 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_location_data_2024 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    )),
  trauma_location_data_2025 |>
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::matches("_zip$|_fips$"),
      ~ as.character(.)
    ))
)

## clean up the trauma location data ----
trauma_location_data_clean <- trauma_location_data |>
  dplyr::mutate(
    # Remove time portions from date columns and convert to Date format
    dplyr::across(
      c(
        Incident_Date,
        ED_Acute_Care_Admission_Date,
        Patient_DOB
      ),
      ~ lubridate::mdy(stringr::str_remove_all(
        .,
        pattern = "\\s\\d+:\\d+:\\d+(?:\\s[AP]M)?" # Removes time portion
      ))
    ),

    # Clean datetime columns and convert to Date-Time format
    dplyr::across(
      tidyselect::contains(
        c("date_time", "datetime")
      ),
      ~ lubridate::mdy_hms(.) # Keeps AM/PM
    ),

    # Handle columns with time information (e.g., admission, discharge times)
    dplyr::across(
      tidyselect::contains(
        c(
          "incident_time"
        )
      ),
      ~ dplyr::if_else(
        grepl(pattern = "\\d+/\\d+/\\d+\\s", x = .),
        lubridate::hms(stringr::str_extract(
          string = .,
          pattern = "\\d+:\\d+:\\d+"
        )),
        lubridate::hms(.)
      )
    )
  ) |>

  # Create a new 'Year' column based on 'ED_Acute_Care_Admission_Date'
  dplyr::mutate(
    Year = lubridate::year(ED_Acute_Care_Admission_Date),
    .before = ED_Acute_Care_Admission_Date # Place 'Year' column before the admission date column
  ) |>

  # Generate a unique identifier for each incident by concatenating facility state ID, incident number, and admission date.
  # This helps to uniquely identify each incident in the dataset.
  dplyr::mutate(
    Unique_Incident_ID = stringr::str_c(
      Facility_State_ID, # Facility state identifier
      Incident_Number, # Incident number
      ED_Acute_Care_Admission_Date, # Emergency department admission date
      sep = "-" # Separate the components with a hyphen
    ),
    .after = Incident_Number # Place the 'Unique_Incident_ID' column after 'Incident_Number'
  ) |>

  dplyr::mutate(
    # Normalize whitespace and convert selection placeholders to NA
    # This normalization occurs on temporary copies so PG & SAB stay untouched
    Patient_Gender_cleaned = {
      x <- stringr::str_squish(Patient_Gender)
      # Intersex handling
      x <- dplyr::if_else(
        grepl(
          "intersex",
          x,
          ignore.case = TRUE
        ),
        "Intersex",
        x
      )
      # Non-binary handling (legacy cases)
      x <- dplyr::if_else(
        grepl("non[- ]?binary", x, ignore.case = TRUE),
        "Non-binary (Intersex or Indeterminate)",
        x
      )

      # Invalid/unrecognized → unknown
      x <- dplyr::if_else(
        !grepl(
          "^(?:male|female|intersex|non[- ]?binary)",
          x,
          ignore.case = TRUE
        ),
        "Not Known/Not Recorded",
        x
      )

      # finish by handling -Select- and not values
      dplyr::if_else(
        grepl("select|not\\s.+", x, ignore.case = TRUE),
        NA_character_,
        x
      )
    },
    Sex_Assigned_at_Birth_cleaned = {
      x <- stringr::str_squish(Sex_Assigned_at_Birth)
      dplyr::if_else(
        grepl("select|not\\s.+", x, ignore.case = TRUE),
        NA_character_,
        x
      )
    },

    # Create unified Patient_Sex using robust matching rules
    Patient_Sex = dplyr::case_when(
      # If both fields are missing → unknown
      is.na(Patient_Gender_cleaned) &
        is.na(Sex_Assigned_at_Birth_cleaned) ~ "Not Known/Not Recorded",

      # If PG missing but SAB available → use SAB
      is.na(Patient_Gender_cleaned) &
        !is.na(Sex_Assigned_at_Birth_cleaned) ~ Sex_Assigned_at_Birth_cleaned,

      # If PG present but SAB missing → use PG
      !is.na(Patient_Gender_cleaned) &
        is.na(Sex_Assigned_at_Birth_cleaned) ~ Patient_Gender_cleaned,

      # Otherwise, keep the cleaned gender
      TRUE ~ Sex_Assigned_at_Birth_cleaned
    ),
    .after = Sex_Assigned_at_Birth
  ) |>
  # drop the temporary *_cleaned fields
  dplyr::select(
    -c(Patient_Gender_cleaned, Sex_Assigned_at_Birth_cleaned)
  ) |>
  # Create a unique patient ID by concatenating patient full name, date of birth, and gender.
  # This will allow for easy identification of individual patients in the dataset.
  dplyr::mutate(
    Unique_Patient_ID = stringr::str_to_title(stringr::str_c(
      Patient_Full_Name, # Patient full name
      Patient_DOB, # Patient date of birth
      Patient_Sex, # Patient gender
      sep = "-" # Separate the components with a hyphen
    )),
    .after = Unique_Incident_ID # Place the 'Unique_Patient_ID' column after 'Unique_Incident_ID'
  ) |>
  dplyr::select(Unique_Incident_ID, tidyselect::matches("icd_10"))

## main file for analyses ----
trauma_data_clean <- trauma_data_prep |>
  dplyr::filter(Year >= 2021) |> 
  dplyr::left_join(trauma_location_data_clean, by = dplyr::join_by(Unique_Incident_ID))

## get the trauma data for the year of interest ----
trauma_2025 <- trauma_data_prep |> dplyr::filter(Year == 2025)

## check the trauma data ----
dplyr::glimpse(trauma_2025)

## ems data ----
ems_data <- readr::read_csv(file = ems_data_path)

## deal with missing injury categories ----
ems_data_clean <- ems_data |>
  dplyr::mutate(Injury_1 = dplyr::if_else(is.na(Injury_1), Injury_2, Injury_1))

## check the ems data ----
dplyr::glimpse(ems_data_clean)
