# sar_pipeline.R

# extracts the full NS species at risk dataset, transforms raw data, 
# and loads clean data to data/processed folder


# ---- setup ----
pkgs <- c("tidyverse", "here", "sf", "janitor")

missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)

library(tidyverse)
library(here)
library(sf)
library(janitor)


# ---- extract ----

sar_file <- here("data", "ns_species_at_risk")

if(!file.exists(sar_file)) {
  
  sar_url <- "https://nsgi.novascotia.ca/WSF_DDS/DDS.svc/DownloadFile?tkey=kNNpTdP4QuNRSYtt&id=113219"
  
  sar_zip <- here("data", "ns_species_at_risk.zip")
  sar_dir <- here("data", "ns_species_at_risk")
  
  download.file(sar_url, destfile = sar_zip, mode = "wb")
  
  unzip(sar_zip, exdir = sar_dir)
  
  sar_gdb <- list.files(sar_dir, pattern = "\\.gdb$", full.names = TRUE)
  
  st_layers(sar_gdb)
  
  sar_point_raw = st_read(sar_gdb, layer = "NS_CoreHabitat_Point")
  sar_poly_raw = st_read(sar_gdb, layer = "NS_CoreHabitat_Poly")
}


# ---- transform point data ----

sar_point_clean <- sar_point_raw %>%
  # rename columns
  clean_names() %>%
  rename(year_posted = year) %>%
  # drop unnecessary columns
  select(-c(sub_species, synonym, r_doc, status, easting, northing)) %>%
  #recode source values
  mutate(
    source = case_when(
      source %in% c("Adapted from Federal Critical Habitat", "Adopted from Federal Critical Habitat" ) ~ "Federal",
      source == "Created by Wildlife Division, NS Department of Natural Resources" ~ "Provincial"
    )
  ) %>%
  # update data types
  mutate(
    taxon = as.factor(taxon),
    source = as.factor(source)
  ) %>%
  # add columns for join
  mutate(
    spatial_rep = "Point",
    hectares = as.numeric(NA),
    shape_area = as.numeric(NA),
    shape_length = as.numeric(NA),
    management_unit = comm_name,
    id = as.character(row_number())
  ) %>%
  # rearrange columns
  relocate(id) %>%
  relocate(management_unit, .after = population)

stopifnot(
  nrow(sar_point_clean) == 99
)


# ---- transform poly data ----

sar_poly_clean <- sar_poly_raw %>%
  # rename columns
  clean_names() %>%
  rename(year_posted = year, hectares = ha) %>%
  # drop unnecessary columns
  select(-c(sub_species, synonym, r_doc, status)) %>%
  # recode source values
  mutate(
    source = case_when(
      source %in% c("Adapted from Federal Critical Habitat", "Adopted from Federal Critical Habitat" ) ~ "Federal",
      source == "Created by Wildlife Division, NS Department of Natural Resources" ~ "Provincial"
    )
  ) %>%
  # update data types
  mutate(
      taxon = as.factor(taxon),
      source = as.factor(source)
  ) %>%
  # add columns for join
  mutate(
    spatial_rep = if_else(str_detect(sci_name, "Myotis|Perimyotis") == TRUE, 
                          "Polygon-generalized grid square", "Polygon-exact"),
    comm_name = if_else(comm_name == "Moose (Mainland Population)", 
                        "Moose", comm_name),
    id = as.character(row_number() + 99),
    management_unit = if_else(is.na(population) == FALSE, paste(comm_name, population, sep = ", "), comm_name)
  ) 

stopifnot(
  nrow(sar_poly_clean) == 3660
)
  
# ---- split attribute and spatial tables ----
  
sar_point_geometry <- sar_point_clean %>%
  select(c(id, Shape))
  
sar_poly_geometry <- sar_poly_clean %>%
  select(c(id, Shape)) %>%
  st_cast("MULTIPOLYGON") %>%
  st_make_valid()

sar_attribute_table <- bind_rows(st_drop_geometry(sar_point_clean), 
                             st_drop_geometry(sar_poly_clean))

stopifnot(
  nrow(sar_attribute_table) == nrow(sar_point_clean) + nrow(sar_poly_clean),
  all(st_is_valid(sar_point_geometry)),
  all(st_is_valid(sar_poly_geometry))
)


# ---- load to RDS ----

# make output folder
if(!dir.exists(here("data", "processed"))) {
  dir.create(here("data", "processed"), showWarnings = FALSE)
}

# save as rds
saveRDS(sar_attribute_table, here("data", "processed", "sar_attribute_table.rds"))
saveRDS(sar_point_geometry, here("data", "processed", "sar_point_geometry.rds"))
saveRDS(sar_poly_geometry, here("data", "processed", "sar_poly_geometry.rds"))


# ---- tidy up ----

message("Built sar_attribute_table.rds (", nrow(sar_attribute_table), " rows), ",
        "sar_point_geometry.rds (", nrow(sar_point_geometry), " rows), ",
        "sar_poly_geometry.rds (", nrow(sar_poly_geometry), " rows), ",
        "and saved to data/processed")

rm(sar_file, sar_url, sar_zip, sar_dir, sar_gdb, sar_point_raw, sar_poly_raw,
   sar_point_clean, sar_poly_clean, sar_point_geometry, sar_poly_geometry,
   sar_attribute_table)