pacman::p_load("tidyverse", 
               "here", 
               "sf",
               "gtsummary")

# clean data ------------------------------------------

# open data philly schools ----
schools_opd_geo <- sf::read_sf(here("data_raw", "schools_parcels_20240202.geojson"))
schools_opd_geo <- janitor::clean_names(schools_opd_geo)
schools_opd_geo <- schools_opd_geo |> 
  mutate(phone_number = str_replace(phone_number, "\\) ", "-"),
         phone_number = str_remove(phone_number, "\\(")) |> 
  select(school_name, school_name_label, 
         street_address, zip_code, phone_number,
         grade_level, grade_org, type_specific) |> 
  # clean grade levels
  mutate(
    school_level = factor(
      grade_level,
      levels = c("ELEMENTARY/MIDDLE", "ELEMENTARY/MIDDLE/HIGH",
                 "ELEMENTARY SCHOOL", "HIGH SCHOOL",
                 "MIDDLE SCHOOL", "MIDDLE/HIGH",
                 "PRE-K/KINDERGARTEN", "UNGRADED",        
                 "SPECIAL CENTER", "PRE-K/ELEMENTARY",    
                 "ELEMENTARY"),
      labels = c("Elementary-Middle", "Elementary-Middle-High",
                 "Elementary", "High", "Middle", "Middle-High",
                 "Pre-K/Kindergarten", "Ungraded", "Special Center",
                 "Pre-K/Elementary", "Elementary")
    ),
    school_level = fct_expand(school_level, "Transition/Overage School"),
    school_level = if_else(
      school_name_label %in% c(
        "OLNEY HIGH SCHOOL CONTINUATION ACADEMY",
        "ONE BRIGHT RAY - SIMPSON EVENING",
        "JOHN B STETSON MIDDLE SCHOOL CONTINUATION ACADEMY",
        "PHILADELPHIA CONTINUATION ACADEMY",
        "STUDENT TRANSITION CENTER"),
      "Transition/Overage School",
      school_level)
  )|> 
  mutate(governance = str_to_sentence(type_specific)) |> 
  mutate(street_address = dht::clean_address(street_address)) |> 
  select(-c(grade_level, type_specific)) |> 
  rename(grades = grade_org) |> 
  relocate(geometry, .after = everything()) |> 
  sf::st_as_sf()


# private schools -------------------------------------

schools_private <- schools_opd_geo |> 
  filter(governance %in% c("Private", "Archdiocese")) |>
  select(publication_name = school_name_label, 
         street_address, zip_code, phone_number, 
         school_level, grades, governance)

# philadelphia school district ----
schools_psd <- read_csv(here("data_raw", "master_school_list_2025_2026.csv"))
schools_psd <- janitor::clean_names(schools_psd)

schools_psd_trim <- schools_psd |>
# test <- schools_psd |> 
  select(school_name_ulcs, publication_name, year_opened, 
         school_level, admission_type, 
         grades = current_grade_span_served, governance, 
         gps_location, street_address, city, state, 
         zip_code, phone_number, website, school_leader_name, 
         face_liaison_name, face_liaison_email, 
         face_liaison_phone_number) |>
  mutate(street_address = dht::clean_address(street_address)) |>
  # change class for matching
  mutate(zip_code = as.character(zip_code))

# manually edit outlier
schools_psd_trim[schools_psd_trim$publication_name == "MaST Community Charter School II", "school_level"] <- "Elementary-Middle-High"
schools_psd_trim[schools_psd_trim$publication_name == "MaST Community Charter School II", "phone_number"] <- "267-526-0005"

# schools_psd_geo <- schools_psd_trim |>
#   separate_wider_delim(gps_location, delim = ",", names = c("y", "x")) |> 
#   st_as_sf(coords = c("x", "y"), crs = "EPSG:4326", remove = FALSE)

# joining schools to polygon geometry ----

vars <- c("publication_name", "school_level", "governance", "street_address", "zip_code", "phone_number")

schools_joined <- schools_psd_trim |> 
  select(all_of(vars)) |> 
  left_join(schools_opd_geo,
            by = c("street_address", "zip_code", "phone_number")) |> 
  sf::st_as_sf()

matches <- schools_joined %>% filter(!st_is_empty(.)) |> 
  rename("school_level" = "school_level.x",
         "governance" = "governance.x") |> 
  select(-c(school_level.y, governance.y))
misses <- schools_joined %>% filter(st_is_empty(.))

match_attempt_2 <- schools_psd_trim |> 
  select(all_of(vars)) |>
  filter(publication_name %in% misses$publication_name) |> 
  left_join(schools_opd_geo, 
            by = c("street_address", "zip_code", "school_level")) |> 
  sf::st_as_sf()

matches_2 <- match_attempt_2 %>% filter(!st_is_empty(.)) |> 
  rename("governance" = "governance.x", 
         "phone_number" = "phone_number.x") |> 
  select(-c(governance.y, phone_number.y))
misses_2 <- match_attempt_2 %>% filter(st_is_empty(.))

match_attempt_3 <- schools_psd_trim |>
  select(all_of(vars)) |>
  filter(publication_name %in% misses_2$publication_name) |> 
  left_join(schools_opd_geo,
            by = c("phone_number", "school_level")) |> 
  sf::st_as_sf()

matches_3 <- match_attempt_3 %>% filter(!st_is_empty(.)) |> 
  rename("governance" = "governance.x", 
         "street_address" = "street_address.x",
         "zip_code" = "zip_code.x") |> 
  select(-c(governance.y, street_address.y, zip_code.y))
misses_3 <- match_attempt_3 %>% filter(st_is_empty(.))

schools_poly <- bind_rows(matches, matches_2, matches_3) |> 
  select(-c(school_name)) |> 
  unique()

# resolving duplicates --------------------------------

dupes <- count(schools_poly, publication_name, school_level) |> filter(n > 1)

no_dupes <- schools_poly |> filter(!(publication_name %in% dupes$publication_name))

dedupe_attempt_1 <- schools_poly |> 
  filter(publication_name %in% dupes$publication_name) |> 
  mutate(pub_name_upper = str_to_upper(publication_name)) |> 
  group_by(publication_name) |> 
  mutate(match = if_else(pub_name_upper == school_name_label, 1, 0)) |> 
  group_by(publication_name) |> 
  filter(match == 1) |> 
  ungroup()

dupes_1 <- schools_poly |> 
  filter(publication_name %in% dupes$publication_name,
         !(publication_name %in% dedupe_attempt_1$publication_name))

# sacrifice some duplicates because they are middle/high schools
schools_psd_clean <- bind_rows(no_dupes, dedupe_attempt_1, dupes_1) |> 
  select(-c(pub_name_upper, match))

# summarize data --------------------------------------

schools_clean <- 
  schools_psd_clean |> 
  # add private schools
  bind_rows(schools_private |> select(all_of(vars))) |> 
  mutate(address = paste0(street_address, ", PHILADELPHIA, PA ", zip_code),
         .after = phone_number) |> 
  select(-c(street_address, zip_code))

tbl_summary(schools_clean |> st_drop_geometry(),
            include = c(school_level,
                        governance),
            by = governance)

schools_k <- schools_clean |>
  filter(school_level %in% c("Elementary",
                             "Elementary-Middle",
                             "Elementary-Middle-High",
                             "Pre-K/Elementary",
                             "Pre-K/Kindergarten",
                             "Special Center",
                             # "Transition/Overage School",
                             "Ungraded",
                             "Other"))


# make names user-friendly ----------------------------

schools_k_renamed <-
  schools_k |> 
  rename(school_name = publication_name,
         school_classification = governance)

# export to google sheets -----------------------------

library(googlesheets4)

schools_k_flat <- schools_k_renamed |> st_drop_geometry() |> select(-school_name_label)
  
# exporting to new Google Sheet
gs4_create(
  "philly_schools_20251126",
  sheets = list(philly = schools_k_flat)
)

# exporting to Rds
write_rds(x = schools_k_renamed, file = here::here("data", "schools_k.Rds"))
