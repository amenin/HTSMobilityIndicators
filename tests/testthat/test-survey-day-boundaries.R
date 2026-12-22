test_that("survey-day times are capped to the 04:00 to 28:00 window", {
    minutes <- HTSMobilityIndicators:::convertToMinutes(
        hour = c(3, 4, 28, 29),
        minute = c(30, 0, 0, 30)
    )

    expect_equal(minutes, c(240, 240, 1680, 1680))
    expect_equal(diff(range(minutes)), 1440)
})

test_that("presence completion creates 24 hourly intervals ending at 28:00", {
    presence <- data.frame(
        destination = "S1",
        start = 4,
        end = 5,
        presence = 1
    )

    completed <- HTSMobilityIndicators:::completeHourlyData(
        presence,
        value_col = "presence"
    )

    expect_equal(nrow(completed), 24L)
    expect_equal(range(completed$start), c(4, 27))
    expect_true(all(completed$end == completed$start + 1))
    expect_equal(max(completed$end), 28)
    expect_true(HTSMobilityIndicators:::checkTemporalCompleteness(completed))
})

test_that("trips overlapping the day boundary are retained and clipped", {
    config <- make_toy_pipeline_config()
    trips <- utils::read.csv(config$input_files$trips)
    boundary_trips <- data.frame(
        zone = c(1, 1),
        sample = c(1, 1),
        person = c(1, 1),
        trip_nb = c(5, 6),
        origin = c(1, 2),
        destination = c(2, 1),
        depart_hour = c(3, 27),
        depart_min = c(30, 30),
        arrival_hour = c(4, 28),
        arrival_min = c(30, 30),
        depart_purpose = c(1, 11),
        arrival_purpose = c(11, 1)
    )
    write_fixture_csv(
        rbind(trips, boundary_trips),
        config$input_files$trips
    )

    legs <- utils::read.csv(config$input_files$legs)
    boundary_legs <- data.frame(
        zone = c(1, 1),
        sample = c(1, 1),
        person = c(1, 1),
        trip_nb = c(5, 6),
        leg_nb = c(1, 1),
        transport_mode = c(10, 21)
    )
    write_fixture_csv(
        rbind(legs, boundary_legs),
        config$input_files$legs
    )

    prepare_toy_spatial_and_clean_data(config)
    cleaned_trips <- expect_intermediate_pair(config, "trips")
    expect_equal(nrow(cleaned_trips), 4L)

    mode_sequences <- HTSMobilityIndicators:::deriveTransportModeSequences(config)
    expect_true(any(mode_sequences$start == 240 & mode_sequences$end == 270))
    expect_true(any(mode_sequences$start == 1650 & mode_sequences$end == 1680))

    HTSMobilityIndicators:::expandTripsToHourlyIntervals(config)
    hourly_trips <- expect_intermediate_pair(
        config,
        "pulling_sectors_hourly_trip_intervals"
    )
    expect_true(all(hourly_trips$start >= 4 & hourly_trips$end <= 28))
})
