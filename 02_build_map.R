pacman::p_load("tidyverse", 
               "here", 
               "sf",
               "mapgl")

# import data
schools_philly_sf <- read_rds(file = here("data", "schools_k.Rds"))

sheet_url <- "https://docs.google.com/spreadsheets/d/1GBjzFMm2KQ4_dH35uIwbsco4_jfY4LUuAbZgmOuDWIE/edit?gid=26441334#gid=26441334"
schools_philly <- googlesheets4::read_sheet(sheet_url, sheet = "philly")

schools_pretty <- 
  left_join(schools_philly, schools_philly_sf) |> 
  st_as_sf() |>
  select(-school_name_label) |> 
  janitor::clean_names(case = "sentence")

map <-
  maplibre_view(schools_pretty, column = "School classification") #|> 
  # add_layers_control(collapsible = TRUE)

# schools_seen <- schools_pretty |> filter(Checklist == TRUE)
# schools_unseen <- schools_pretty |> filter(Checklist == FALSE)

# maplibre_view() |> 
#   add_fill_layer(id = "Seen", source = schools_seen)


# save map --------------------------------------------

htmlwidgets::saveWidget(
  widget = map,
  title = "Philadelphia Schools",
  file = "index.html",
  selfcontained = TRUE
) 
