write_fixture_csv <- function(data, path) {
    utils::write.csv(data, path, row.names = FALSE, na = "")
    path
}

make_toy_pipeline_config <- function() {
    root <- tempfile("hts-pipeline-")
    dir.create(root, recursive = TRUE)
    input_dir <- file.path(root, "input")
    reference_dir <- file.path(root, "reference")
    layer_dir <- file.path(root, "layers")
    dir.create(input_dir)
    dir.create(reference_dir)
    dir.create(layer_dir)

    input_files <- list(
        households = write_fixture_csv(
            data.frame(zone = 1, sample = 1, weight = 100),
            file.path(input_dir, "households.csv")
        ),
        persons = write_fixture_csv(
            data.frame(
                zone = c(1, 1),
                sample = c(1, 1),
                person = c(1, 2),
                moving_state = c(1, 2),
                sex = c(1, 2),
                age = c(35, 20)
            ),
            file.path(input_dir, "persons.csv")
        ),
        trips = write_fixture_csv(
            data.frame(
                zone = c(1, 1, 1, 1),
                sample = c(1, 1, 1, 1),
                person = c(1, 1, 1, 1),
                trip_nb = c(1, 2, 3, 4),
                origin = c(1, 2, 1, 2),
                destination = c(2, 1, 2, 1),
                depart_hour = c(7, 17, 3, 28),
                depart_min = c(0, 0, 0, 0),
                arrival_hour = c(8, 18, 3, 28),
                arrival_min = c(0, 0, 30, 30),
                depart_purpose = c(1, 11, 1, 11),
                arrival_purpose = c(11, 1, 11, 1)
            ),
            file.path(input_dir, "trips.csv")
        ),
        legs = write_fixture_csv(
            data.frame(
                zone = c(1, 1),
                sample = c(1, 1),
                person = c(1, 1),
                trip_nb = c(1, 2),
                leg_nb = c(1, 1),
                transport_mode = c(10, 21)
            ),
            file.path(input_dir, "legs.csv")
        )
    )

    activity_reference <- write_fixture_csv(
        data.frame(
            code = c(0, 1, 11),
            value = c("travel", "home", "work"),
            activity_group = c("Travel", "Home", "Work")
        ),
        file.path(reference_dir, "activities.csv")
    )
    mode_reference <- write_fixture_csv(
        data.frame(
            code = c(0, 10, 21),
            value = c("walk", "bike", "car"),
            mode_group = c("Walk", "Cycle", "Car")
        ),
        file.path(reference_dir, "modes.csv")
    )
    socio_reference <- write_fixture_csv(
        data.frame(
            variable = "sex",
            original_value = c(1, 2),
            mapped_value = c("female", "male"),
            sex_group = c("Woman", "Man")
        ),
        file.path(reference_dir, "socio_demographics.csv")
    )

    make_polygon <- function(x_min, x_max) {
        sf::st_polygon(list(rbind(
            c(x_min, 6600000),
            c(x_max, 6600000),
            c(x_max, 6601000),
            c(x_min, 6601000),
            c(x_min, 6600000)
        )))
    }

    residential_zones <- sf::st_sf(
        zone_code = c("1", "2"),
        zone_name = c("Zone 1", "Zone 2"),
        geometry = sf::st_sfc(
            make_polygon(700000, 701000),
            make_polygon(701000, 702000),
            crs = 2154
        )
    )
    pulling_sectors <- sf::st_sf(
        sec_code = "S1",
        sec_name = "Sector 1",
        geometry = sf::st_sfc(make_polygon(700000, 702000), crs = 2154)
    )
    residential_path <- file.path(layer_dir, "residential_zones.shp")
    pulling_path <- file.path(layer_dir, "pulling_sectors.shp")
    sf::st_write(residential_zones, residential_path, quiet = TRUE)
    sf::st_write(pulling_sectors, pulling_path, quiet = TRUE)

    list(
        dataset = list(name = "Fixture HTS", year = 2020),
        data_path = file.path(root, "generated"),
        input_files = input_files,
        reference_files = list(
            socio_demographics = list(path = socio_reference, column = "sex_group"),
            activities = list(path = activity_reference, column = "activity_group"),
            transport_modes = list(path = mode_reference, column = "mode_group")
        ),
        variables_mapping = list(
            households = list(
                residential_zone = "zone",
                sample = "sample",
                household_weight = "weight"
            ),
            persons = list(
                residential_zone = "zone",
                sample = "sample",
                person = "person",
                moving_state = "moving_state"
            ),
            trips = list(
                residential_zone = "zone",
                sample = "sample",
                person = "person",
                trip_nb = "trip_nb",
                origin = "origin",
                destination = "destination",
                depart_hour = "depart_hour",
                depart_min = "depart_min",
                arrival_hour = "arrival_hour",
                arrival_min = "arrival_min",
                depart_purpose = "depart_purpose",
                arrival_purpose = "arrival_purpose"
            ),
            legs = list(
                residential_zone = "zone",
                sample = "sample",
                person = "person",
                trip_nb = "trip_nb",
                leg_nb = "leg_nb",
                transport_mode = "transport_mode"
            ),
            socio_demographics = list(sex = "sex", age = "age")
        ),
        spatial_layers = list(
            residential_zones = list(
                path = residential_path,
                code_column = "zone_code",
                name_column = "zone_name"
            ),
            pulling_sectors = list(
                path = pulling_path,
                code_column = "sec_code",
                name_column = "sec_name"
            )
        ),
        spatial_hierarchy = c("residential_zones", "pulling_sectors"),
        indicators_spatial_partitions = "pulling_sectors"
    )
}

intermediate_path <- function(config, name, extension) {
    HTSMobilityIndicators:::getOutputFilePath(
        config,
        paste0(name, extension),
        "intermediate"
    )
}

expect_intermediate_pair <- function(config, name) {
    rds_path <- intermediate_path(config, name, ".rds")
    csv_path <- intermediate_path(config, name, ".csv")
    testthat::expect_true(file.exists(rds_path), info = paste("Missing", rds_path))
    testthat::expect_true(file.exists(csv_path), info = paste("Missing", csv_path))

    rds_data <- readRDS(rds_path)
    csv_data <- readr::read_csv(csv_path, show_col_types = FALSE)
    testthat::expect_identical(names(csv_data), names(rds_data))
    for (column in names(rds_data)) {
        if (is.numeric(rds_data[[column]])) {
            testthat::expect_equal(
                as.numeric(csv_data[[column]]),
                as.numeric(rds_data[[column]]),
                info = paste("CSV/RDS mismatch in", name, column)
            )
        } else {
            testthat::expect_equal(
                as.character(csv_data[[column]]),
                as.character(rds_data[[column]]),
                info = paste("CSV/RDS mismatch in", name, column)
            )
        }
    }

    rds_data
}

prepare_toy_spatial_and_clean_data <- function(config) {
    run_toy_spatial_processing(config)
    HTSMobilityIndicators::cleanHTSFiles(config)
}

run_toy_spatial_processing <- function(config) {
    withCallingHandlers(
        HTSMobilityIndicators::processSpatialPartitions(config),
        warning = function(warning) {
            if (grepl(
                "attribute variables are assumed to be spatially constant",
                conditionMessage(warning),
                fixed = TRUE
            )) {
                invokeRestart("muffleWarning")
            }
        }
    )
}
