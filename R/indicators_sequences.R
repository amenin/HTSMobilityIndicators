#' Perform Sequence Clustering
#'
#' Converts individual activity or transport-mode intervals into sequences,
#' calculates dissimilarities using the DHD method, and performs hierarchical
#' clustering using Ward's method.
#'
#' @param sequences_df Data frame containing individual sequence intervals.
#'   Must include `pcode`, `start`, `end`, and the categorical variable
#'   to be used for sequence construction.
#' @param sequence_column Character string specifying the name of the column
#'   containing the sequence categories (e.g. `"activity"` or
#'   `"transport_mode"`).
#'
#' @return A list containing:
#'   \describe{
#'     \item{sequences}{TraMineR sequence object, with one sequence per
#'       individual.}
#'     \item{distance}{DHD dissimilarity matrix between individual sequences.}
#'     \item{clustering}{Hierarchical clustering result produced by
#'       `cluster::agnes()` using Ward's method.}
#'   }
#'
#' @details
#' Intervals where `start` is greater than `end` are excluded.
#' The unique category values are used to define the sequence alphabet.
#' Sequences are converted from SPELL to STS format before being processed
#' by TraMineR.
#'
#' @seealso [extractSequenceClasses()], [extractRepresentativeTrajectories()]
#' @export 
performSequenceClustering <- function(
    sequences_df,
    sequence_column
) {

    if (!sequence_column %in% names(sequences_df)) {
        stop("Column not found: ", sequence_column)
    }

    n_individuals <- dplyr::n_distinct(sequences_df$pcode)

    message(
        "\nSequence clustering: ",
        n_individuals, " individuals, ",
        nrow(sequences_df), " intervals."
    )

    # Prepare sequences
    seq_spell <- timed_step(
        "Preparing sequence intervals",
        sequences_df %>%
            dplyr::filter(start <= end) %>%
            dplyr::transmute(
                pcode,
                category = .data[[sequence_column]],
                start,
                end
            )
    )

    # Define sequence states
    seq_labels <- sort(unique(seq_spell$category))
    seq_scodes <- seq_along(seq_labels)

    # Convert SPELL to STS
    seq_sts <- timed_step(
        "Converting SPELL sequences to STS",
        TraMineR::seqformat(
            seq_spell,
            from = "SPELL",
            to = "STS",
            id = "pcode",
            begin = "start",
            end = "end",
            status = "category",
            process = FALSE
        )
    )

    # Create sequence object
    seq_obj <- timed_step(
        "Creating TraMineR sequence object",
        TraMineR::seqdef(
            seq_sts,
            alphabet = seq_labels,
            states = seq_scodes,
            labels = seq_labels,
            xtstep = 10
        )
    )

    # Calculate pairwise dissimilarities
    estimated_matrix_gb <- 8 * n_individuals^2 / 1024^3

    message(
        "Estimated memory for a full double distance matrix: ",
        round(estimated_matrix_gb, 2), " GB."
    )

    seq_dhd <- timed_step(
        "Calculating DHD sequence distances",
        TraMineR::seqdist(seq_obj, method = "DHD")
    )

    # Hierarchical clustering
    seq_agnes <- timed_step(
        "Performing hierarchical clustering (Ward)",
        cluster::agnes(
            as.dist(seq_dhd),
            method = "ward",
            keep.diss = FALSE
        )
    )

    return(list(
        sequences = seq_obj,
        distance = seq_dhd,
        clustering = seq_agnes
    ))
}

#' Extract Sequence Classes
#'
#' Assigns individuals to clusters by cutting a previously computed
#' hierarchical clustering tree into a specified number of classes.
#'
#' @param seq TraMineR sequence object. Row names must correspond to
#'   individual identifiers (`pcode`).
#' @param clustering Hierarchical clustering object produced by
#'   `cluster::agnes()`.
#' @param nb_classes Integer specifying the number of classes to extract.
#'
#' @return A tibble containing:
#'   \describe{
#'     \item{pcode}{Identifier of the individual.}
#'     \item{class}{Assigned class, labelled as `classe.1`, `classe.2`, etc.}
#'   }
#'
#' @details
#' Class assignments are obtained using `stats::cutree()`.
#' Individuals are returned in dendrogram order, which can be useful
#' when displaying or exploring the clustering results.
#'
#' @seealso [performSequenceClustering()], [extractRepresentativeTrajectories()]
#' @export 
extractSequenceClasses <- function(seq, clustering, nb_classes) {

    # Assign individuals to clusters
    class_assignments <- cutree(clustering, k = nb_classes)

    # Convert cluster IDs into class labels
    classes <- factor(
        class_assignments,
        labels = paste0("classe.", seq_len(nb_classes))
    )

    # Retrieve individual identifiers and dendrogram order
    pcodes <- rownames(seq)
    order <- clustering$order

    # Associate each individual with their class, preserving dendrogram order
    class_ref <- tibble(
        pcode = pcodes[order],
        class = as.character(classes[order])
    )

    return(class_ref)
}

#' Summarise Individual Socio-Demographic Profiles
#'
#' Computes weighted socio-demographic profiles for all individuals or
#' for a specific sequence class. The profiles describe the distribution
#' of socio-demographic characteristics using the survey expansion weights.
#'
#' @param enriched_sequences_df Data frame containing individual sequence
#'   information, class assignments, socio-demographic variables, and
#'   expansion weights.
#' @param socio_demographic_vars Character vector containing the names of
#'   the socio-demographic columns to summarise.
#' @param class Optional character string specifying the class to summarise.
#'   If `NULL`, all individuals are included.
#'
#' @return A tibble containing:
#'   \describe{
#'     \item{aspect}{Name of the socio-demographic variable.}
#'     \item{description}{Category or value of the socio-demographic variable.}
#'     \item{count}{Weighted count, calculated as the sum of `household_weight` for
#'       individuals belonging to the corresponding category.}
#'     \item{value}{Weighted proportion of the category within its
#'       socio-demographic variable.}
#'     \item{class}{Class used for the summarisation, or `NULL` when
#'       all individuals are included.}
#'   }
#'
#' @details
#' The input data are reshaped into a long format, grouped by
#' socio-demographic variable and category, and summarised using the
#' expansion weights. Proportions are calculated independently for
#' each socio-demographic variable.
#'
#' Missing expansion weights are excluded from weighted counts.
#'
#' @seealso [classifySequences()]
#' @export 
summariseIndividualsProfiles <- function(
    enriched_sequences_df, 
    socio_demographic_vars,
    class = NULL 
) {
    enriched_sequences_df %>%
        filter(if (is.null(class)) TRUE else class == class) %>%
        select(pcode, household_weight, socio_demographic_vars) %>%
        pivot_longer(
            cols = socio_demographic_vars,
            names_to = "aspect",
            values_to = "description"
        ) %>%
        group_by(aspect, description) %>%
        summarise(count = sum(household_weight, na.rm = TRUE), .groups = "drop") %>%
        group_by(aspect) %>%
        mutate(value = count / sum(count)) %>%
        ungroup() %>%
        mutate(
            description = as.character(description),
            class = class
        )
}

#' Extract Representative Trajectories
#'
#' Identifies representative sequences for each previously defined class
#' using different selection criteria from TraMineRextras.
#'
#' Representative trajectories are selected based on their ability to
#' represent the sequences within each class, subject to a minimum
#' coverage requirement.
#'
#' @param sequences TraMineR sequence object containing one sequence per
#'   individual. Row names must correspond to individual identifiers
#'   (`pcode`).
#' @param dhd Dissimilarity matrix between sequences, calculated using
#'   the DHD method.
#' @param class_ref Data frame associating each individual (`pcode`) with
#'   their previously assigned class (`class`).
#' @param criteria Character vector specifying the criteria used to select
#'   representative sequences. Supported values are `"freq"`, `"density"`,
#'   `"dist"` and `"prob"`.
#' @param coverage Minimum coverage required when selecting representative
#'   sequences within each class. Defaults to 0.25 (25%).
#' @param pradius Proximity radius used to determine whether sequences
#'   belong to a representative's neighbourhood. Defaults to 0.10.
#'
#' @return A tibble containing one row per selected representative trajectory
#'   and selection criterion, with the following columns:
#'   \describe{
#'     \item{class}{Class to which the representative trajectory belongs.}
#'     \item{pcode}{Identifier of the individual whose sequence was selected
#'       as representative.}
#'     \item{criterion}{Criterion used to select the representative.}
#'     \item{n_assigned}{Number of sequences assigned to the representative.}
#'     \item{representation_pct}{Percentage of individuals in the class
#'       represented by this trajectory (`n_assigned / n_class * 100`).}
#'     \item{n_neighbourhood}{Number of sequences within the representative's
#'       proximity neighbourhood, as defined by `pradius`.}
#'     \item{mean_distance}{Mean dissimilarity associated with the
#'       representative, according to TraMineR's statistics.}
#'   }
#'
#' @details
#' The coverage parameter controls the minimum overall coverage targeted
#' when selecting a set of representatives within a class. It should not
#' be interpreted as a confidence score for an individual representative.
#'
#' The `representation_pct` column measures the proportion of individuals
#' assigned to a representative. It is distinct from `n_neighbourhood`,
#' which measures the size of its proximity neighbourhood.
#' @export 
extractRepresentativeTrajectories <- function(
    sequences,
    dhd,
    class_ref,
    criteria = c("freq", "density", "dist", "prob"),
    coverage = 0.25,
    pradius = 0.10
) {

    # Match class assignments to sequence order
    class_assignments <- class_ref$class[
        match(rownames(sequences), class_ref$pcode)
    ]

    if (anyNA(class_assignments)) {
        stop("Some sequences have no associated class.")
    }

    class_assignments <- factor(class_assignments)

    rep_trajs <- tibble()

    for (criterion in criteria) {

        message("Finding representatives using criterion: ", criterion)

        rep_list <- TraMineRextras::seqrep.grp(
                sequences,
                diss = dhd,
                criterion = criterion,
                ret = "rep",
                group = class_assignments,
                coverage = coverage,
                pradius = pradius
            )


        for (cls in names(rep_list)) {

            representatives <- as.data.frame(rep_list[[cls]])
            rep_stats <- attr(rep_list[[cls]], "Statistics")

            n_class <- sum(class_assignments == cls)

            for (i in seq_len(nrow(representatives))) {

                representative <- representatives[i, , drop = FALSE]

                matched_sequence <- suppressMessages(match_df(sequences, representative))

                n_assigned <- rep_stats$na[i]

                rep_trajs <- bind_rows(
                    rep_trajs,
                    tibble(
                        class = cls,
                        pcode = rownames(matched_sequence),
                        criterion = criterion,
                        n_assigned = n_assigned,
                        representation_pct = 100 * n_assigned / n_class,
                        n_neighbourhood = rep_stats$nb[i],
                        mean_distance = rep_stats$MD[i]
                    )
                )
            }
        }
    }

    return(rep_trajs)
}

#' Classify Individual Sequences
#'
#' Executes the complete sequence classification workflow, including
#' sequence clustering, class assignment, enrichment with individual
#' socio-demographic information, computation of class profiles, and
#' extraction of representative trajectories.
#'
#' @param sequences_df Data frame containing individual activity or
#'   transport-mode intervals. Must include the columns required by
#'   [performSequenceClustering()].
#' @param persons_df Data frame containing individual-level information,
#'   including socio-demographic variables and expansion weights.
#' @param socio_demographic_vars Character vector containing the names of
#'   the socio-demographic variables to include in class profiles.
#'
#' @return A list containing:
#'   \describe{
#'     \item{sequences}{Enriched sequence interval data frame, including
#'       individual class assignments and socio-demographic information.}
#'     \item{class_profiles}{Weighted socio-demographic profiles for the
#'       entire population and for each identified class.}
#'     \item{representative}{Representative trajectories extracted for
#'       each class and selection criterion.}
#'   }
#'
#' @details
#' The function currently performs clustering based on the `activity`
#' variable and extracts six classes.
#'
#' Individual sequences are enriched by joining class assignments and
#' person-level information using `pcode`. The columns `TIRA`,
#' `moving_state`, and `hcode` are excluded from the enriched output.
#'
#' Class profiles are computed using expansion weights.
#' Representative trajectories are extracted using the default criteria
#' and coverage settings of [extractRepresentativeTrajectories()].
#'
#' @seealso [performSequenceClustering()], [extractSequenceClasses()],
#'   [summariseIndividualsProfiles()],
#'   [extractRepresentativeTrajectories()]
#'
#' @export
classifySequences <- function(
    sequences_df,
    persons_df,
    socio_demographic_vars
) {

    n_individuals <- dplyr::n_distinct(sequences_df$pcode)

	estimates <- estimateClassificationTime(n_individuals)

	for (i in seq_len(nrow(estimates) - 1)) {
		message(
			estimates$stage[i], ": ",
			formatDuration(estimates$estimated_seconds[i])
		)
	}

	message(
		"Estimated total: ",
		formatDuration(estimates$estimated_seconds[nrow(estimates)]),
		"\n"
	)

    classification <- timed_step(
        "Sequence clustering",
        performSequenceClustering(sequences_df, "activity")
    )

    person_class_ref <- timed_step(
        "Assigning sequence classes",
        extractSequenceClasses(
            seq = classification$sequences,
            clustering = classification$clustering,
            nb_classes = 6
        )
    )

    enriched_sequences_df <- timed_step(
        "Enriching sequences with individual information",
        sequences_df %>%
            dplyr::left_join(person_class_ref, by = "pcode") %>%
            dplyr::left_join(persons_df, by = "pcode") %>%
            dplyr::select(-pulling_zone, -moving_state, -hcode)
    )

    individuals_summarised <- timed_step(
        "Calculating socio-demographic profiles",
        c(
            list(NULL),
            as.list(unique(person_class_ref$class))
        ) %>%
            purrr::map_dfr(
                ~ summariseIndividualsProfiles(
                    enriched_sequences_df,
                    socio_demographic_vars,
                    class = .x
                )
            )
    )

    representative_trajectories <- timed_step(
        "Extracting representative trajectories",
        extractRepresentativeTrajectories(
            sequences = classification$sequences,
            dhd = classification$distance,
            class_ref = person_class_ref
        )
    )

    list(
        sequences = enriched_sequences_df,
        class_profiles = individuals_summarised,
        representative = representative_trajectories
    )
}

#' Execute and time a pipeline step
#'
#' @param label Description of the operation.
#' @param expr Expression to execute.
#'
#' @return Result of the expression.
#'
#' @keywords internal
timed_step <- function(label, expr) {

    message("\n▶ ", label, " ...")
    start_time <- Sys.time()

    result <- force(expr)

    elapsed <- difftime(Sys.time(), start_time, units = "secs")

    message(
        "✓ ", label, " completed in ",
        format(round(as.numeric(elapsed), 1), nsmall = 1),
        " seconds."
    )

    return(result)
}

#' Estimate Sequence Classification Runtime
#'
#' Estimates the execution time of the different stages of sequence
#' classification based on the number of individuals to process.
#'
#' The estimation relies on an empirical power-law model calibrated
#' using the Grenoble Household Travel Survey dataset (14,356 individuals).
#' Separate scaling exponents are used for each classification stage.
#'
#' @param n_individuals Integer. Number of individuals to include in
#'   the sequence classification.
#'
#' @return A tibble containing the estimated execution time, in seconds,
#'   for each classification stage:
#'   \describe{
#'     \item{stage}{Classification stage (DHD, hierarchical clustering,
#'       representative trajectories, or total).}
#'     \item{reference_time}{Measured execution time for the reference
#'       dataset, in seconds.}
#'     \item{exponent}{Empirical scaling exponent used for estimation.}
#'     \item{estimated_seconds}{Estimated execution time, in seconds.}
#'   }
#'
#' @details
#' The estimation uses the following model:
#'
#' \deqn{T(N) = T_{ref} \times (N / N_{ref})^b}
#'
#' where \eqn{N} is the number of individuals to process,
#' \eqn{N_{ref}} is the reference dataset size (14,356 individuals),
#' \eqn{T_{ref}} is the measured execution time, and \eqn{b}
#' is the empirical scaling exponent.
#'
#' These estimates are indicative and may vary depending on dataset
#' characteristics and available computing resources. The model is
#' currently calibrated using the Grenoble dataset.
#'
#' @examples
#' estimateClassificationTime(14356)
#' estimateClassificationTime(5000)
#'
#' @export
estimateClassificationTime <- function(n_individuals) {

    reference_n <- 14356

    calibration <- tibble::tibble(
        stage = c(
            "DHD",
            "Hierarchical clustering (Agnes)",
            "Representative trajectories"
        ),
        reference_time = c(317.6, 4894.2, 1602.6),
        exponent = c(1.60, 2.85, 2.07)
    )

    estimates <- calibration %>%
        dplyr::mutate(
            estimated_seconds = reference_time *
                (n_individuals / reference_n)^exponent
        )

    estimates %>%
        dplyr::bind_rows(
            tibble::tibble(
                stage = "Total",
                reference_time = NA_real_,
                exponent = NA_real_,
                estimated_seconds = sum(estimates$estimated_seconds)
            )
        )
}

#' Format Duration in Seconds
#'
#' Converts a duration expressed in seconds into a human-readable
#' representation using minutes or hours and minutes.
#'
#' @param seconds Numeric duration expressed in seconds.
#'
#' @return A character string representing the duration.
#'
#' @keywords internal
#'
#' @examples
#' formatDuration(180)
#' formatDuration(3600)
formatDuration <- function(seconds) {
    minutes <- round(seconds / 60)

    if (minutes < 60) {
        return(paste(minutes, "min"))
    }

    hours <- floor(minutes / 60)
    remaining_minutes <- minutes %% 60

    paste(hours, "h", remaining_minutes, "min")
}
