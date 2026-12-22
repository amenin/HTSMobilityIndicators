make_reference_file <- function(file, data) {
    utils::write.csv(data, file, row.names = FALSE, na = "")
    file
}

make_activity_reference <- function(file) {
    make_reference_file(
        file,
        data.frame(
            code = c(1, 11, 0),
            value = c("home", "work", "travel"),
            broad_group = c("Home", "Work", "Travel"),
            stringsAsFactors = FALSE
        )
    )
}

make_mode_reference <- function(file) {
    make_reference_file(
        file,
        data.frame(
            code = c(0, 10, 21),
            value = c("walk", "bike", "car"),
            broad_group = c("Walk", "Cycle", "Car"),
            stringsAsFactors = FALSE
        )
    )
}

test_that("reference entries select their configured value column", {
    config <- list(
        reference_files = list(
            activities = list(path = "activities.csv", column = "broad_group"),
            transport_modes = list(path = "modes.csv", column = "broad_group"),
            socio_demographics = list(path = "persons.csv", column = "classification")
        )
    )

    expect_equal(
        HTSMobilityIndicators:::getReferenceValueColumn(config, "activities"),
        "broad_group"
    )
    expect_equal(
        HTSMobilityIndicators:::getReferenceValueColumn(config, "transport_modes"),
        "broad_group"
    )
    expect_equal(
        HTSMobilityIndicators:::getReferenceValueColumn(config, "socio_demographics"),
        "classification"
    )
})

test_that("reference entries require the path and column structure", {
    expect_error(
        HTSMobilityIndicators:::getReferenceFilePath(
            list(reference_files = list(activities = "activities.csv")),
            "activities"
        ),
        "must include 'path' and 'column'"
    )
    expect_error(
        HTSMobilityIndicators:::getReferenceValueColumn(
            list(reference_files = list(activities = "activities.csv")),
            "activities"
        ),
        "must include 'path' and 'column'"
    )
})

test_that("activity and transport-mode mapping use the selected columns", {
    activity_path <- make_activity_reference(tempfile(fileext = ".csv"))
    mode_path <- make_mode_reference(tempfile(fileext = ".csv"))
    config <- list(
        reference_files = list(
            activities = list(path = activity_path, column = "broad_group"),
            transport_modes = list(path = mode_path, column = "broad_group")
        )
    )

    activities <- HTSMobilityIndicators:::mapActivitiesValues(
        data.frame(
            arrival_purpose = c(1, 11, 0),
            depart_purpose = c(11, 1, 0)
        ),
        config
    )

    expect_equal(as.character(activities$activity), c("Home", "Work", "Travel"))
    expect_equal(as.character(activities$activity_before), c("Work", "Home", "Travel"))

    modes <- HTSMobilityIndicators:::mapTransportModesValues(
        data.frame(transport_mode = c(0, 10, 21)),
        config
    )

    expect_equal(as.character(modes$transport_mode), c("Walk", "Cycle", "Car"))

    person_reference <- data.frame(
        variable = "sex",
        original_value = 1,
        mapped_value = "male",
        broad_group = "Man",
        stringsAsFactors = FALSE
    )
    persons <- HTSMobilityIndicators:::mapReferenceValues(
        data.frame(sex = 1),
        person_reference,
        value_column = "broad_group"
    )

    expect_equal(as.character(persons$sex), "Man")
})

test_that("reference validation checks the selected column", {
    reference_dir <- tempfile("reference-files-")
    dir.create(reference_dir)

    activity_path <- make_activity_reference(file.path(reference_dir, "activities.csv"))
    mode_path <- make_mode_reference(file.path(reference_dir, "modes.csv"))
    socio_path <- make_reference_file(
        file.path(reference_dir, "socio_demographics.csv"),
        data.frame(
            variable = "sex",
            original_value = 1,
            mapped_value = "male",
            classification = "Man",
            stringsAsFactors = FALSE
        )
    )

    config <- list(
        reference_files = list(
            activities = list(path = activity_path, column = "broad_group"),
            transport_modes = list(path = mode_path, column = "broad_group"),
            socio_demographics = list(path = socio_path, column = "classification")
        )
    )

    expect_invisible(HTSMobilityIndicators:::validateReferenceFiles(config))

    config$reference_files$activities$column <- "missing_group"
    expect_error(
        HTSMobilityIndicators:::validateReferenceFiles(config),
        "missing expected columns: missing_group"
    )
})
