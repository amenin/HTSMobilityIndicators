test_that("spatial processing saves references, areas, and GeoJSON", {
    config <- make_toy_pipeline_config()

    run_toy_spatial_processing(config)

    space_ref <- expect_intermediate_pair(config, "space_ref")
    expect_setequal(space_ref$residential_zones, c("1", "2"))
    expect_equal(unique(space_ref$pulling_sectors), "S1")

    surface <- expect_intermediate_pair(config, "pulling_sectors_surface")
    expect_named(surface, c("code", "name", "sqm", "sqkm"))
    expect_equal(surface$code, "S1")
    expect_true(all(surface$sqm > 0))
    expect_equal(surface$sqkm, surface$sqm / 1e6)

    geojson_path <- HTSMobilityIndicators:::getOutputFilePath(
        config,
        "pulling_sectors_territorial_partition.geojson",
        "output"
    )
    expect_true(file.exists(geojson_path))
    geojson <- sf::st_read(geojson_path, quiet = TRUE)
    expect_equal(nrow(geojson), 1L)
    expect_true(all(sf::st_is_valid(geojson)))
    expect_true(sf::st_is_longlat(geojson))
})
