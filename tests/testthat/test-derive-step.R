test_that("derivation saves population, interval, and category outputs", {
    config <- make_toy_pipeline_config()
    prepare_toy_spatial_and_clean_data(config)

    HTSMobilityIndicators::prepareDerivedDatasets(config)

    population <- expect_intermediate_pair(config, "pulling_sectors_population")
    expect_true(all(c("sector", "moving", "stationary", "population") %in% names(population)))
    expect_equal(population$population, 200)
    expect_equal(population$moving, 100)
    expect_equal(population$stationary, 100)

    home_activities <- expect_intermediate_pair(config, "trips_with_home_activity")
    expect_equal(nrow(home_activities), 4L)

    activity_intervals <- expect_intermediate_pair(
        config,
        "pulling_sectors_hourly_activity_intervals"
    )
    trip_intervals <- expect_intermediate_pair(
        config,
        "pulling_sectors_hourly_trip_intervals"
    )
    od_flows <- expect_intermediate_pair(config, "pulling_sectors_hourly_od_flows")
    category_sequences <- expect_intermediate_pair(config, "category_sequences")

    expect_gt(nrow(activity_intervals), 0L)
    expect_equal(nrow(trip_intervals), 2L)
    expect_equal(nrow(od_flows), 2L)
    expect_true(all(activity_intervals$start >= 4 & activity_intervals$end <= 28))
    expect_true(all(trip_intervals$start >= 4 & trip_intervals$end <= 28))
    expect_equal(nrow(category_sequences), 5L)
    expect_true(all(category_sequences$start <= category_sequences$end))
    expect_true(all(category_sequences$start >= 240 & category_sequences$end <= 1680))
    expect_equal(max(category_sequences$end), 1680)
    expect_setequal(unique(category_sequences$pcode), as.character(home_activities$pcode[1]))
    expect_equal(sum(category_sequences$transport_mode == "stay"), 3L)
    expect_equal(sum(category_sequences$activity == "moving"), 2L)

    activity_mode_sequences <- expect_intermediate_pair(
        config,
        "activity_mode_sequences"
    )
    expect_equal(nrow(activity_mode_sequences), 5L)
    expect_equal(
        activity_mode_sequences$sequence_type,
        c("activity", "trip", "activity", "trip", "activity")
    )
    expect_equal(sum(activity_mode_sequences$duration), 1440)
    expect_equal(
        activity_mode_sequences$transport_mode[activity_mode_sequences$sequence_type == "trip"],
        c("Cycle", "Car")
    )
})

test_that("activity mode sequences use the last leg and retain leg counts", {
    config <- make_toy_pipeline_config()
    legs <- utils::read.csv(config$input_files$legs)
    legs <- rbind(
        legs,
        data.frame(
            zone = 1,
            sample = 1,
            person = 1,
            trip_nb = 1,
            leg_nb = 2,
            transport_mode = 21
        )
    )
    legs <- legs[legs$trip_nb == 1, ]
    write_fixture_csv(legs, config$input_files$legs)

    prepare_toy_spatial_and_clean_data(config)
    HTSMobilityIndicators:::completeTripsWithHomeActivities(config)
    sequences <- HTSMobilityIndicators:::deriveActivityModeSequences(config)
    trips <- sequences[sequences$sequence_type == "trip", ]

    expect_equal(trips$transport_mode, c("Car", "Walk"))
    expect_equal(trips$leg_count, c(2L, 0L))
})
