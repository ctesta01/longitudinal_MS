
climbqol_ids <- climbqol$id

climbbio_ids <- climbbio$id

systems_ids <- systems$id

ids_in_climbqol_and_climbbio <-
  climbqol_ids[which(climbqol_ids %in% climbbio_ids)]

ids_in_climbbio_and_systems <-
  climbbio_ids[which(climbbio_ids %in% systems_ids)]

ids_in_climbqol_and_systems <-
  climbqol_ids[which(climbqol_ids %in% systems_ids)]

ids_in_all_three <-
  ids_in_climbqol_and_climbbio[
    which(ids_in_climbqol_and_climbbio %in% ids_in_climbbio_and_systems)]

length(unique(ids_in_climbqol_and_climbbio)) # 147
length(unique(ids_in_climbbio_and_systems))  # 199
length(unique(ids_in_climbqol_and_systems))  # 181

length(unique(ids_in_all_three))             # 74

# n of people who have more data considering multiple studies
# rather than just one:
length(unique(c(ids_in_climbqol_and_systems, ids_in_climbbio_and_systems,
                ids_in_climbbio_and_systems)))  # 306

# big caveat:
# can promise that some fraction of these people have NA in the instrument
# columns
