test_that("cleaning saves standardized and joined datasets", {
    config <- make_toy_pipeline_config()
    prepare_toy_spatial_and_clean_data(config)

    trips <- expect_intermediate_pair(config, "trips")
    persons <- expect_intermediate_pair(config, "persons")
    legs <- expect_intermediate_pair(config, "legs")
    trips_with_legs <- expect_intermediate_pair(config, "trips_with_legs")

    expect_equal(nrow(trips), 2L)
    expect_equal(nrow(persons), 2L)
    expect_equal(nrow(legs), 2L)
    expect_equal(nrow(trips_with_legs), 2L)

    expect_true(all(c("hcode", "pcode", "pulling_zone", "activity_before", "activity") %in% names(trips)))
    expect_equal(as.character(trips$activity_before), c("Home", "Work"))
    expect_equal(as.character(trips$activity), c("Work", "Home"))
    expect_equal(as.character(trips_with_legs$transport_mode), c("Cycle", "Car"))
    expect_equal(as.character(persons$moving_state), c("moving", "stationary"))
    expect_equal(as.character(persons$sex), c("Woman", "Man"))
    expect_equal(persons$household_weight, c(100, 100))
})
