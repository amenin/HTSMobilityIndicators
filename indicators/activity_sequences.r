loadPackages(c("TraMineR", "cluster"))

performSequenceClustering <- function(
    sequences_df,
    sequence_column
) {
    # Validate column
    if (!sequence_column %in% names(sequences_df)) {
        stop("Column not found: ", sequence_column)
    }

    # Prepare data for TraMineR
    seq_spell <- sequences_df %>%
        filter(start <= end) %>%
        transmute(
            pcode,
            category = .data[[sequence_column]],
            start,
            end
        )

    # Define sequence states from unique values
    seq_labels <- sort(unique(seq_spell$category))
    seq_scodes <- seq_along(seq_labels)

    # Convert SPELL to STS format
    seq_sts <- seqformat(
        seq_spell,
        from = "SPELL",
        to = "STS",
        id = "pcode",
        begin = "start",
        end = "end",
        status = "category",
        process = FALSE
    )

    # Create TraMineR sequences
    seq_obj <- seqdef(
        seq_sts,
        alphabet = seq_labels,
        states = seq_scodes,
        labels = seq_labels,
        xtstep = 10
    )

    # Calculate distance matrix
    seq_dhd <- seqdist(seq_obj, method = "DHD")

    # Hierarchical clustering
    seq_agnes <- agnes(
        as.dist(seq_dhd),
        method = "ward",
        keep.diss = FALSE
    )

    return(list(
        sequences = seq_obj,
        distance = seq_dhd,
        clustering = seq_agnes
    ))
}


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

classifySequences <- function(sequences_df, persons_df) {

    classification <- performSequenceClustering(
		sequences_df,
		"activity" # or transport_mode
	)

	person_class_ref <- extractSequenceClasses(
		seq = classification$sequences,
		clustering = classification$clustering,
		nb_classes = 6
	)

    enriched_sequences_df <- sequences_df %>% 
        left_join(person_class_ref, by = c('pcode'='pcode')) %>%
        left_join(persons_df, by = c("pcode"="pcode")) %>%
        select(-TIRA, -moving_state, -hcode)

    individuals_summarised <- c(
        list(NULL),
        as.list(unique(person_class_ref$class))
    ) %>%
    purrr::map_dfr(
        ~ summariseIndividualsProfiles(enriched_sequences_df, class = .x)
    )

    list(
        sequences = enriched_sequences_df, 
        class_profiles = individuals_summarised
    )
}

summariseIndividualsProfiles <- function(
    enriched_sequences_df, 
    class = NULL 
) {
    individuals <- enriched_sequences_df %>%
        ungroup() %>%
        distinct(pcode, .keep_all = TRUE) %>%
        mutate(
            agegroup = cut(
                age,
                breaks = c(18, 25, 35, 50, 65, Inf),
                labels = c("18-24", "25-34", "35-49", "50-64", "65+"),
                right = FALSE
            )
        )

    if (is.null(class)) {
        individuals <- individuals %>%
            filter(class == class)
    }


    individuals %>%
        select(pcode, coem, occupation, agegroup, sex) %>%
        pivot_longer(
            cols = c(occupation, agegroup, sex),
            names_to = "aspect",
            values_to = "description"
        ) %>%
        group_by(aspect, description) %>%
        summarise(count = sum(coem, na.rm = TRUE), .groups = "drop") %>%
        group_by(aspect) %>%
        mutate(value = count / sum(count)) %>%
        ungroup() %>%
        mutate(
            description = as.character(description),
            class = class
        )
}