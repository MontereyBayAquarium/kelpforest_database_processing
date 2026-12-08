

################################################################################
# jossmith@mbayaq.org

#About
#This is the processing script used to clean raw entered dissection data. 
#The output is a cleaned data table


################################################################################

rm(list=ls())

librarian::shelf(tidyverse, here, janitor, googlesheets4, lubridate, sf)
gs4_auth()

#set paths
datadir <- "/Volumes/enhydra/data/kelp_recovery/MBA_kelp_forest_database"

#read urchin data
#urch_dat_orig <- read_sheet("https://docs.google.com/spreadsheets/d/1Ih-hBXRtfXVMdxw5ibZnXy_dZErdcx5FfeKMSc0HEc4/edit?gid=0#gid=0") %>%
 # clean_names() #original entry

urch_dat_orig <- read_sheet("https://docs.google.com/spreadsheets/d/1qbFjGnOgWMeWUTJqBor0xeP0z-RHo6LiFzybS7DLcF4/edit?gid=0#gid=0") %>%
 clean_names() #QA/QC data


#Redirect to reconciled data after it has been processed

#load site tables
margin_meta <- read_csv(file.path(datadir, "processed/margin_site_table.csv"))
recovery_meta <- read_csv(file.path(datadir, "processed/recovery_site_table.csv")) 
margin_lookup_raw <- read_sheet(
  "https://docs.google.com/spreadsheets/d/1EnLOhGma-IBsMr4nLl159BfLarCeHO25k2yhLnDsTow/edit?gid=634855602#gid=634855602",
  sheet = 5) %>%
  clean_names()

################################################################################

################################################################################
#Step 1 - process dissection data 

#This is the full cleaned dissection data table. However, the site names are
#uncorrected. This database is useful for general sea urchin morphometrics
#and date*site is the unique identifier. For pairing data with field survey 
#data (e.g., margin surveys or recovery surveys), the parsed datasets in the
#next chunk should be used. 

gonad_dat_full <- urch_dat_orig %>%
  data.frame()%>%
  # Replace missing values and clean up variables
  mutate(
    institution = as.factor(institution),
    name_of_data_enterer = as.character(name_of_data_enterer),
    date_collected = ymd(date_collected),
    date_fixed = ymd(date_fixed),
    date_processed = ymd(date_processed),
    site_number = as.factor(site_number),
    transect = as.factor(as.character(transect)),
    treatment = as.factor(treatment),
    sex = as.factor(sex),
    test_height_mm = as.numeric(test_height_mm),
    test_diameter_mm = as.numeric(test_diameter_mm),
    animal_wet_mass_g = as.numeric(animal_wet_mass_g),
    animal_24hr_mass_g = as.numeric(animal_24hr_mass_g),
    gonad_mass_g = as.numeric(gonad_mass_g),
    soft_tissue_mass_g = as.numeric(soft_tissue_mass_g),
    notes = as.character(notes),
    date_entered = ymd_hms(date_entered)
  ) %>%
  # Select focal variables
  select(date_collected, date_fixed, site_number, transect, treatment, species, 
         sample_number, sex, test_height_mm, test_diameter_mm, animal_wet_mass_g,
         animal_24hr_mass_g, gonad_mass_g, soft_tissue_mass_g) %>%
  ###################
  # Clean up site name
  ###################
  mutate(
    site_number = gsub("-", "_", site_number),
    site_number = gsub("REC_", "REC", site_number),
    site_number = gsub("MAR_", "MAR", site_number)
  ) %>%
  # Do some initial site name cleaning
  mutate(site_number = case_when(
    site_number == "REC 012" ~ "REC10_FOR", #site name listed under transect
    site_number == "012" ~ "REC10_FOR", #site name listed under transect
    site_number == "REC 11_BAR" ~ "REC11_BAR",
    site_number == "DEEP" ~ "REC10_INCIP", #only site we did on this day
    site_number == ",AR06" ~ "MAR06",
    site_number == ",AR09" ~ "MAR06",
    site_number == "REC04" ~ "REC04_BAR",
    site_number == "REC06" ~ "MAR06",
    site_number == "REC3_BAR" ~ "REC03_BAR",
    site_number == "REC03INCIP" ~ "REC03_INCIP",
    site_number == "REC03_INCIIP" ~ "REC03_INCIP",
    site_number == "040" ~ "MAR08",
    site_number == "REC04_INCEP" ~ "REC04_INCIP",
    site_number == "REC4=FOR" ~ "REC04_FOR",
    site_number == "RED05_BAR" ~ "REC05_BAR",
    site_number == "RED05_INCID" ~ "REC05_INCIP",
    site_number == "004" ~ "REC02_INCIP",
    site_number == "RECD12_BAR" ~ "REC12_BAR",
    site_number == "RED12_BAR" ~ "REC12_BAR",
    site_number == "RED0_INCIP" ~ "REC01_INCIP",
    site_number == "REC1_BAR" ~ "REC01_BAR",
    site_number == "REC05=BAR" ~ "REC05_BAR",
    site_number == "REC05_INCID" ~ "REC05_INCIP",
    site_number == "REC0_INCIP" ~ "REC01_INCIP",
    site_number == "RECO5_FOR" ~ "REC05_FOR",
    site_number == "REC_11FOR" ~ "REC11_FOR",
    site_number == "REC_11FOR" ~ "REC11_FOR",
    site_number == "REC02BAR" ~ "REC02_BAR",
    site_number == "REC5=BAR" ~ "REC05_BAR",
    site_number == "REC02INCIP" ~ "REC02_INCIP",
    site_number == "REC11FOR" ~ "REC11_FOR",
    site_number == "REC01BAR" ~ "REC01_BAR",
    site_number == "REC02FOR" ~ "REC02_FOR",
    site_number == "REC01INCIP" ~ "REC01_INCIP",
    TRUE ~ site_number  # Keep the original value if no condition matches
  )) %>%
  # Separate site_number into two parts and clean remaining underscores
  separate(site_number, into = c("site_number", "site_type"), sep = "_", remove = FALSE) %>%
  mutate(site_number = gsub("_.*", "", site_number)) %>%
  # Apply standard site naming
  mutate(
    # Use a function within str_replace to process each match
    site_number = str_replace(site_number, "([A-Za-z]+)([0-9]+)", function(x) {
      # Extract letters and numbers
      parts <- str_match(x, "([A-Za-z]+)([0-9]+)")
      letters <- toupper(parts[, 2])   # Convert to uppercase if needed
      numbers <- parts[, 3]
      # Pad numbers with leading zero
      numbers_padded <- str_pad(numbers, width = 2, side = "left", pad = "0")
      # Combine parts with underscore
      paste0(letters, "_", numbers_padded)
    })
  ) %>%
  # Create survey_type column before site_number based on site_number prefix
  mutate(
    survey_type = case_when(
      startsWith(site_number, "MAR") ~ "Margin",
      startsWith(site_number, "REC") ~ "Recovery",
      TRUE ~ "Other"
    )
  ) %>%
  # Reorder to place survey_type before site_number
  relocate(survey_type, .before = site_number) %>%
  ###################
  #clean transect
  ###################
  mutate(transect = toupper(transect),
         transect = case_when(
           transect == "01" ~ "1", 
           transect == "03" ~ "3", 
           transect == "02" ~ "2", 
           TRUE ~ transect  
         )) %>%
  # Create zone column based on transect and place after site_type
  mutate(
    zone = case_when(
      transect == "SHALLOW" ~ "SHALLOW",
      transect == "DEEP" ~ "DEEP",
      TRUE ~ NA_character_
    ),
    transect = ifelse(transect %in% c("SHALLOW", "DEEP"), NA, transect) 
  ) %>%
  relocate(zone, .after = site_type) %>%
  #drop unknown entries
  filter(!transect %in% c("D", "REC10_FOR", "REC11-FOR","029")) %>%
  ###################
  #clean species
  ###################
  mutate(species = ifelse(species == "PUR","purple_urchin",species)) %>%
  #drop rows where all data are NA
  filter(!if_all(c(sex, test_height_mm, test_diameter_mm, animal_wet_mass_g,
                   animal_24hr_mass_g, gonad_mass_g, soft_tissue_mass_g), is.na)) %>%
  ###################
  # clean sample number
  ###################
  mutate(
    sample_number = ifelse(sample_number %in% c("NULL"), NA, sample_number),              # Replace "NULL" with NA
    sample_number = gsub("^0+", "", sample_number),        # Remove leading and trailing zeros
    sample_number = as.numeric(na_if(sample_number, "NA"))) %>%
  #assign new sample numbers for all surveys that are not margin surveys. Sample
  #numbers were originally created by dissection volunteers but are irrelevant
  #EXCEPT for margin surveys, where the sample number is the tag number of a sea
  #urchin collected as a specific location on transect. 
  group_by(date_collected, date_fixed, survey_type, zone, transect, treatment, species) %>%
  mutate(
    sample_number_renumbered = if_else(
      survey_type == "Margin",
      sample_number,
      row_number()
    )
  ) %>%
  ungroup() %>%
  #drop old sample numbers
  select(-sample_number)%>%
  rename(sample_number = sample_number_renumbered) %>%
  ###################
  #remove outliers that were clearly entered wrong 
  ###################
  filter(test_height_mm < 100 | is.na(test_height_mm),
         test_diameter_mm < 100| is.na(test_diameter_mm),
         soft_tissue_mass_g < 80| is.na(soft_tissue_mass_g)) %>%
  #drop columns
  select(-animal_wet_mass_g) %>%
  ###################
  #remove outliers that were clearly entered wrong 
  ###################
  # Add small constant to gonad data
  mutate(gonad_mass_g = gonad_mass_g + 0.000001) %>%
  # Calculate gonad index
  mutate(gonad_index = (gonad_mass_g / animal_24hr_mass_g) * 100) %>%
  filter(gonad_index < 40)%>% #gonad index should never exceed 40, so these values are incorrect
                          #filtering below 40 results in max GI of 25% which is much more realistic
  #tidy up
  mutate(
    #apply standard site naming convention
    site_number = str_replace(site_number, "^([A-Za-z]{3})([0-9]+)$", "\\1_\\2"),
    zone = as.factor(str_to_sentence(zone))
  ) 

##Warnings ok
  

# Attach site waypoint metadata by survey year and site keys. Collection dates can
# differ from the official site-table survey dates, so date is not a location key.
gonad_dat_full_keyed <- gonad_dat_full %>%
  mutate(
    .sample_row_id = row_number(),
    .survey_year = as.integer(year(date_collected)),
    .transect_key = suppressWarnings(as.numeric(transect))
  )

margin_location_lookup <- bind_rows(
  margin_meta %>%
    transmute(
      survey_year = 2024L,
      site_key = site_name_2024,
      transect_key = transect,
      latitude = latitude_2024,
      longitude = longitude_2024,
      mpa_name,
      mpa_type,
      heading_out,
      key_priority = 1L
    ),
  margin_meta %>%
    transmute(
      survey_year = 2025L,
      site_key = site_name_2025,
      transect_key = transect,
      latitude = latitude_2025,
      longitude = longitude_2025,
      mpa_name,
      mpa_type,
      heading_out,
      key_priority = 1L
    ),
  # Some 2025 dissection records still use the 2024 site identifier.
  margin_meta %>%
    transmute(
      survey_year = 2025L,
      site_key = site_name_2024,
      transect_key = transect,
      latitude = latitude_2025,
      longitude = longitude_2025,
      mpa_name,
      mpa_type,
      heading_out,
      key_priority = 2L
    )
) %>%
  arrange(survey_year, site_key, transect_key, key_priority) %>%
  distinct(survey_year, site_key, transect_key, .keep_all = TRUE) %>%
  select(-key_priority)

margin_fallback_raw <- margin_lookup_raw %>%
  filter(!is.na(site_name_2024), !is.na(transect)) %>%
  mutate(
    transect_key = as.numeric(transect),
    latitude = coalesce(as.numeric(actual_latitude), as.numeric(target_latitude)),
    longitude = coalesce(as.numeric(actual_longitude), as.numeric(target_longitude)),
    heading_out = as.numeric(heading_out)
  ) %>%
  transmute(
    survey_year = 2024L,
    site_key = site_name_2024,
    transect_key,
    latitude,
    longitude,
    heading_out
  ) %>%
  anti_join(
    margin_location_lookup %>%
      filter(survey_year == 2024) %>%
      select(survey_year, site_key, transect_key),
    by = c("survey_year", "site_key", "transect_key")
  ) %>%
  semi_join(
    gonad_dat_full_keyed %>%
      filter(survey_type == "Margin", .survey_year == 2024) %>%
      distinct(site_number, .transect_key) %>%
      transmute(survey_year = 2024L, site_key = site_number, transect_key = .transect_key),
    by = c("survey_year", "site_key", "transect_key")
  )

if (nrow(margin_fallback_raw) > 0) {
  mpa_polygons_fallback <- sf::st_read(
    "/Volumes/enhydra/data/ca_mpa/spatial/mpa_polygons/raw/ca_mpa_polygons.geojson",
    quiet = TRUE
  ) %>%
    select(mpa_name = FULLNAME, mpa_type = Type)

  margin_fallback_points <- margin_fallback_raw %>%
    filter(!is.na(latitude), !is.na(longitude)) %>%
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = sf::st_crs(mpa_polygons_fallback), remove = FALSE)

  fallback_matches <- sf::st_intersects(margin_fallback_points, mpa_polygons_fallback)
  fallback_mpa_attributes <- purrr::map(fallback_matches, function(hit) {
    if (length(hit) == 0) {
      return(tibble(mpa_name = NA_character_, mpa_type = NA_character_))
    }

    mpa_polygons_fallback[hit, c("mpa_name", "mpa_type")] %>%
      sf::st_drop_geometry() %>%
      distinct() %>%
      arrange(mpa_name) %>%
      summarise(across(everything(), ~ paste(.x, collapse = "; ")))
  })

  margin_fallback_lookup <- margin_fallback_points %>%
    sf::st_drop_geometry() %>%
    select(survey_year, site_key, transect_key, latitude, longitude, heading_out) %>%
    bind_cols(bind_rows(fallback_mpa_attributes))

  margin_location_lookup <- bind_rows(margin_location_lookup, margin_fallback_lookup)
}

recovery_location_lookup <- bind_rows(
  recovery_meta %>%
    transmute(
      survey_year = 2024L,
      site_key = site_name_2024,
      site_type_key = site_type_2024,
      zone_key = zone,
      latitude,
      longitude,
      mpa_name,
      mpa_type
    ),
  recovery_meta %>%
    transmute(
      survey_year = 2025L,
      site_key = site_name_2025,
      site_type_key = site_type_2025,
      zone_key = zone,
      latitude,
      longitude,
      mpa_name,
      mpa_type
    )
)

stopifnot(
  !anyDuplicated(margin_location_lookup[c("survey_year", "site_key", "transect_key")]),
  !anyDuplicated(recovery_location_lookup[c("survey_year", "site_key", "site_type_key", "zone_key")])
)

gonad_dat_margin_location <- gonad_dat_full_keyed %>%
  filter(survey_type == "Margin") %>%
  left_join(
    margin_location_lookup,
    by = c(".survey_year" = "survey_year", "site_number" = "site_key", ".transect_key" = "transect_key")
  )

gonad_dat_recovery_location <- gonad_dat_full_keyed %>%
  filter(survey_type == "Recovery") %>%
  left_join(
    recovery_location_lookup,
    by = c(".survey_year" = "survey_year", "site_number" = "site_key", "site_type" = "site_type_key", "zone" = "zone_key")
  )

sample_location_metadata <- bind_rows(
  gonad_dat_margin_location %>%
    select(.sample_row_id, latitude, longitude, mpa_name, mpa_type),
  gonad_dat_recovery_location %>%
    select(.sample_row_id, latitude, longitude, mpa_name, mpa_type)
)

stopifnot(!anyDuplicated(sample_location_metadata$.sample_row_id))

gonad_dat_full <- gonad_dat_full_keyed %>%
  left_join(sample_location_metadata, by = ".sample_row_id") %>%
  select(-.sample_row_id, -.survey_year, -.transect_key)

################################################################################
#Step 2 - parse data for recovery surveys -- correct site names and filter 
#for join

#Create year-specific site crosswalks. Collection dates are not site-location keys.
reco_meta_2024 <- recovery_meta %>%
  select(site_name_2024, site_type_2024, site_name_2025, site_type_2025, zone, region) %>%
  distinct()

reco_meta_2025 <- recovery_meta %>%
  select(site_name_2025, site_type_2025, zone, region) %>%
  distinct()

gonad_dat_recovery_2024 <- gonad_dat_full %>%
  filter(survey_type == "Recovery") %>%
  filter(year(date_collected) == 2024) %>%
  left_join(., reco_meta_2024, by = c("site_number" = "site_name_2024",
                                     "site_type" = "site_type_2024",
                                     "zone"))%>%
  #now we must be very careful to adopt the new site names and types
  dplyr::select(survey_type, region, latitude, longitude, mpa_name, mpa_type,
         site_official = site_name_2025, site_type_official = site_type_2025,
         survey_date = date_collected, zone, transect, everything()) %>%
  #Note: NA in site_official can get dropped because the site was resampled
  filter(!is.na(site_official))%>%
  select(-transect, -soft_tissue_mass_g, -site_type, -site_number) %>%
  # Group and keep only the latest survey per site/year (some sites were resampled)
  group_by(
    site_official, site_type_official, zone
  ) %>%
  filter(survey_date == max(survey_date, na.rm=TRUE)) %>%
  ungroup() 


gonad_dat_recovery_2025 <- gonad_dat_full %>%
  filter(survey_type == "Recovery") %>%
  filter(year(date_collected) == 2025) %>%
  left_join(., reco_meta_2025, by = c("site_number" = "site_name_2025",
                                     "site_type" = "site_type_2025",
                                     "zone"))%>%
  #now we must be very careful to adopt the new site names and types
  dplyr::select(survey_type, region, latitude, longitude, mpa_name, mpa_type,
                site_official = site_number, site_type_official = site_type,
                survey_date = date_collected, zone, transect, everything()) %>%
  #Note: NA in site_official can get dropped because the site was resampled
  filter(!is.na(site_official))%>%
  select(-transect, -soft_tissue_mass_g) %>%
  # Group and keep only the latest survey per site/year (some sites were resampled)
  group_by(
    site_official, site_type_official, zone
  ) %>%
  filter(survey_date == max(survey_date, na.rm=TRUE)) %>%
  ungroup() 

gonad_recovery_join <- rbind(gonad_dat_recovery_2024, gonad_dat_recovery_2025) %>%
                        #tidy
                        #fix species names
                        mutate(
                          species = str_to_lower(str_trim(species)),
                          species = case_when(
                            str_detect(species, "red") ~ "red_urchin",
                            str_detect(species, "pur") ~ "purple_urchin",
                            TRUE ~ species
                          )) %>%
                        #fix missing species (confirmed from raw data)
                        mutate(
                          species = case_when(
                            site_official == "REC_04" &
                              zone == "Shallow" &
                              year(survey_date) == 2024 ~ "purple_urchin",
                            TRUE ~ species
                          )
                        )


#check 
nrow(gonad_recovery_join)
hist(gonad_recovery_join$test_height_mm)
hist(gonad_recovery_join$test_diameter_mm)
hist(gonad_recovery_join$animal_24hr_mass_g)
hist(gonad_recovery_join$gonad_mass_g)
hist(gonad_recovery_join$gonad_index)


################################################################################
#Step 3 - parse data for margin surveys -- correct site names and filter 
#for join

gonad_dat_margin <- gonad_dat_margin_location %>%
  mutate(transect = as.numeric(transect)) %>%
  filter(!(is.na(site_number))) %>%
  select(survey_type, date_collected, date_fixed, site = site_number,
         transect, heading_out, latitude, longitude, mpa_name, mpa_type,
         species, sample_number, sex, test_height_mm,
         test_diameter_mm, animal_24hr_mass_g, gonad_mass_g, gonad_index)


################################################################################
#export

write_csv(gonad_dat_full, file.path(datadir, "/processed/dissection/dissection_data_cleanedv3.csv")) #last write 08 Dec 2026
write_csv(gonad_recovery_join, file.path(datadir, "/processed/dissection/dissection_data_recoveryv2.csv")) #last write 08 Dec 2026
write_csv(gonad_dat_margin, file.path(datadir, "/processed/dissection/dissection_data_marginv2.csv")) #last write 08 Dec 2026


#export filtered data for Gabi
gonad_dat_margin_2025 <- gonad_dat_margin |>
  dplyr::filter(
    date_collected >= as.Date("2025-01-01"),
    date_collected <  as.Date("2026-01-01")
  ) %>%
  dplyr::select(-heading_out)


readr::write_csv(
  gonad_dat_margin_2025,
  here::here("dissection_data", "gonad_dat_margin_2025.csv")
)




