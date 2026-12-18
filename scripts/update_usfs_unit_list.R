# Update USFS forest and grassland selection list
#
# Purpose:
#   Add missing individual National Grasslands while preserving
#   existing administrative units, individual forests, and
#   intentional combined forest names.
#
# Sources:
#   USFS Enterprise Data Warehouse (EDW)
#   - Administrative Forest Boundaries
#   - Original Proclaimed National Forests and National Grasslands
#   - National Grassland Units
#
# Validation:
#   Administrative region assignments verified using spatial
#   overlap between official grassland and administrative
#   forest boundaries in EPSG:5070.
#
# Last verified: 2026-12-18
#
# Run manually from the smokeR_shiny_dev project root.
# This script is not sourced by the Shiny application.


# 1. Libraries ----

library(dplyr)
library(tibble)


# 2. Load existing unit list ----

unit_path <- "data/usfs_unit_list.RDS"

nfs_current <- readRDS(unit_path)

stopifnot(
  identical(names(nfs_current), c("forests", "region")),
  all(vapply(nfs_current, is.character, logical(1))),
  !anyNA(nfs_current),
  all(nzchar(nfs_current$forests)),
  all(grepl("^[0-9]{2}$", nfs_current$region)),
  anyDuplicated(nfs_current) == 0
)


# 3. Verified grassland crosswalk ----

grassland_crosswalk <- tribble(
  ~grassland,          ~region, ~forestorgcode,
  "Cedar River",       "01",    "0118",
  "Grand River",       "01",    "0118",
  "Little Missouri",   "01",    "0118",
  "Sheyenne",          "01",    "0118",
  "Buffalo Gap",       "02",    "0207",
  "Cimarron",          "02",    "0212",
  "Comanche",          "02",    "0212",
  "Fort Pierre",       "02",    "0207",
  "Oglala",            "02",    "0207",
  "Pawnee",            "02",    "0210",
  "Thunder Basin",     "02",    "0206",
  "Black Kettle",      "03",    "0303",
  "Kiowa",             "03",    "0303",
  "McClellan Creek",   "03",    "0303",
  "Rita Blanca",       "03",    "0303",
  "Curlew",            "04",    "0415",
  "Butte Valley",      "05",    "0505",
  "Crooked River",     "06",    "0607",
  "Caddo",             "08",    "0813",
  "Lyndon B. Johnson", "08",    "0813"
)

grassland_units <- grassland_crosswalk |>
  transmute(
    forests = paste(grassland, "National Grassland"),
    region
  )


# 4. Update unit list ----

grassland_additions <- grassland_units |>
  anti_join(
    nfs_current,
    by = c("forests", "region")
  )

nfs_updated <- bind_rows(
  nfs_current,
  grassland_additions
) |>
  arrange(forests)


# 5. Validate updated list ----

stopifnot(
  nrow(grassland_units) == 20,
  anyDuplicated(nfs_updated) == 0,
  identical(names(nfs_updated), names(nfs_current)),
  all(vapply(nfs_updated, is.character, logical(1))),
  nrow(nfs_updated) ==
    nrow(nfs_current) + nrow(grassland_additions),
  nrow(anti_join(
    nfs_current,
    nfs_updated,
    by = c("forests", "region")
  )) == 0,
  nrow(anti_join(
    grassland_units,
    nfs_updated,
    by = c("forests", "region")
  )) == 0
)

# Confirm each grassland has exactly one correct region
grassland_check <- nfs_updated |>
  semi_join(grassland_units, by = "forests")

stopifnot(
  nrow(grassland_check) == 20,
  nrow(anti_join(
    grassland_check,
    grassland_units,
    by = c("forests", "region")
  )) == 0
)


# 6. Save updated unit list ----

if (nrow(grassland_additions) > 0) {
  
  saveRDS(nfs_updated, unit_path)
  
  stopifnot(
    identical(readRDS(unit_path), nfs_updated)
  )
  
  message("USFS unit list updated successfully.")
  
} else {
  
  message("USFS unit list is already up to date.")
  
}

message("Original units: ", nrow(nfs_current))
message("Grasslands added: ", nrow(grassland_additions))
message("Total units: ", nrow(nfs_updated))