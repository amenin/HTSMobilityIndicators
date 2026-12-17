library(sf)
library(dplyr)


deriveSpatialCorrespondence <- function(small_sf, large_sf, small_code, large_code, crs_area = 2154) {
  # Repair invalid source polygons before overlay; GEOS otherwise fails with
  # topology errors such as "side location conflict" during intersection.
  small_sf <- small_sf %>%
    st_transform(crs_area) %>%
    st_make_valid()
  large_sf <- large_sf %>%
    st_transform(crs_area) %>%
    st_make_valid()

  st_intersection(
    small_sf %>% select(all_of(small_code)) %>% rename(small_id = all_of(small_code)),
    large_sf %>% select(all_of(large_code)) %>% rename(large_id = all_of(large_code))
  ) %>%
    st_drop_geometry() %>%
    distinct() %>%
    mutate(
      small_id = as.character(small_id),
      large_id = as.character(large_id)
    )
}

# Build the Grenoble 2010 space reference from the spatial layers.
createGrenoble2010SpaceReference <- function() {
  od_sf <- st_read("data/map/grenoble/OD_sectors.shp", quiet = TRUE)
  dtir_sf <- st_read("data/map/grenoble/DTIR_sectors.shp", quiet = TRUE)
  d30_sf <- st_read("data/map/grenoble/D30_sectors.shp", quiet = TRUE)
  d10_sf <- st_read("data/map/grenoble/D10_sectors.shp", quiet = TRUE)

  # Grenoble OD codes contain the DTIR prefix followed by the local OD code.
  # Resolve that hierarchy once here so cleaning can use the reference lookup.
  od_dtir <- od_sf %>%
    st_drop_geometry() %>%
    transmute(
      small_id = as.character(code),
      large_id = stringr::str_sub(as.character(code), 1, 3)
    ) %>%
    distinct()
  dtir_d30 <- deriveSpatialCorrespondence(dtir_sf, d30_sf, "code", "code")
  d30_d10 <- deriveSpatialCorrespondence(d30_sf, d10_sf, "code", "code")
  space_ref <- od_dtir %>%
    rename(OD = small_id, DTIR = large_id) %>%
    inner_join(dtir_d30 %>% rename(DTIR = small_id, D30 = large_id), by = "DTIR") %>%
    inner_join(d30_d10 %>% rename(D30 = small_id, D10 = large_id), by = "D30") %>%
    select(OD, DTIR, D30, D10)

  readr::write_csv(space_ref, "data/config/grenoble/space_ref.csv")
  invisible(space_ref)
}

createGrenoble2010SpaceReference()

# Prepare Lyon 2015 OD sectors and its space reference from the original fine zones.
createLyon2015SpaceReference <- function() {
  od_sf <- st_read("data/map/lyon/original/ESGT_AML2015_ZF_GT.shp", quiet = TRUE)
  dtir_sf <- st_read("data/map/lyon/original/ESGT_AML2015_DTIR.shp", quiet = TRUE)
  d30_sf <- st_read("data/map/lyon/original/ESGT_AML2015_D58.shp", quiet = TRUE)
  d10_sf <- st_read("data/map/lyon/original/ESGT_AML2015_D12.shp", quiet = TRUE)

  sf_new <- od_sf %>%
    mutate(code = as.numeric(ZF2015_Nou)) %>%
    rename(name = Lib_Zone_f) %>%
    select(code, name) %>%
    arrange(code)
  st_write(sf_new, "data/map/lyon/OD_sectors.shp", delete_dsn = TRUE)

  od_dtir <- deriveSpatialCorrespondence(od_sf, dtir_sf, "ZF2015_Nou", "DTIR")
  dtir_d30 <- deriveSpatialCorrespondence(dtir_sf, d30_sf, "DTIR", "D58")
  d30_d10 <- deriveSpatialCorrespondence(d30_sf, d10_sf, "D58", "D12")
  space_ref <- od_dtir %>%
    rename(OD = small_id, DTIR = large_id) %>%
    inner_join(dtir_d30 %>% rename(DTIR = small_id, D30 = large_id), by = "DTIR") %>%
    inner_join(d30_d10 %>% rename(D30 = small_id, D10 = large_id), by = "D30") %>%
    transmute(OD, DTIR, D30 = substr(D30, 5, 6), D10 = substr(D10, 5, 6)) %>%
    arrange(OD, DTIR, D30, D10)

  readr::write_csv(space_ref, "data/config/lyon/space_ref.csv")
  invisible(space_ref)
}


# Build the Grenoble 2020 space reference from its spatial hierarchy.
createGrenoble2020SpaceReference <- function() {
  od_sf <- st_read("data/map/grenoble_2020/od_fines_2020_merged_colored.shp", stringsAsFactors = FALSE) %>%
    st_transform("+proj=longlat +ellps=GRS80")
  d30_sf <- st_read("data/map/grenoble_2020/d30.shp") %>%
    st_transform("+proj=longlat +ellps=GRS80")

  dtir_sf <- st_read("data/map/grenoble_2020/dtir_2020_emc2.shp", quiet = TRUE)
  d10_sf <- st_read("data/map/grenoble_2020/d10.shp", quiet = TRUE)

  od_dtir <- deriveSpatialCorrespondence(od_sf, dtir_sf, "zf", "dtir")
  dtir_d30 <- deriveSpatialCorrespondence(dtir_sf, d30_sf, "dtir", "D30")
  d30_d10 <- deriveSpatialCorrespondence(d30_sf, d10_sf, "D30", "D10")
  space_ref <- od_dtir %>%
    rename(OD = small_id, DTIR = large_id) %>%
    inner_join(dtir_d30 %>% rename(DTIR = small_id, D30 = large_id), by = "DTIR") %>%
    inner_join(d30_d10 %>% rename(D30 = small_id, D10 = large_id), by = "D30") %>%
    transmute(OD, DTIR, D30 = stringr::str_sub(D30, -2), D10 = stringr::str_sub(D10, -2))

  readr::write_csv(space_ref, "data/config/grenoble_2020/space_ref_2020.csv")
  invisible(space_ref)
}
