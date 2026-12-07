#### Lake Mendota: prepare microbial and metabolism data ######################

# Prepare microbial data for random forest models and additional analyses
# The random forest and figure scripts use the saved RDS files

DATA_DIR <- "Data"
OUTPUT_DIR <- "Output"
FIGURE_DIR <- "Figures"
PROCESSED_DIR <- here::here(OUTPUT_DIR, "processed")
dir.create(PROCESSED_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(here::here(FIGURE_DIR), recursive = TRUE, showWarnings = FALSE)

SEED <- 123
TOP_N_OTUS <- 50
EXPECTED_NPP_DATES <- 321
REL_ABUND_UNITS <- "auto"
RUN_ALL_OTU_PREP <- TRUE
RUN_NMDS <- TRUE
N_PERMUTATIONS <- 999

OTU_RELABUND_FILE <- "OTU_relabund.csv"
OTU_DATA_LONG_FILE <- "OTU_data_long.csv"
METABOLISM_FILE <- "SimResultsMatrix_MetabData_run05oct23.csv"
DOY_SEASON_FILE <- "dates_seasons.csv"

#### Import microbial OTU relative abundance and taxonomy data #################

# Load microbial relative abundance file (large file, ~874 MB)
OTU_relabund <- read.csv(
  file = here::here(DATA_DIR, OTU_RELABUND_FILE),
  row.names = 1,
  check.names = FALSE
)

# Change date format and ensure relative abundances are numeric
OTU_relabund <- OTU_relabund |>
  dplyr::mutate(
    sampledate = as.Date(sampledate),
    date = as.character(date),
    seqID = as.character(seqID),
    abund = as.numeric(abund)
  )

if (any(!is.finite(OTU_relabund$abund)) || any(OTU_relabund$abund < 0)) {
  stop("OTU abundances must be finite and non-negative.")
}

# Each OTU must have at most one abundance value per sample
# Missing OTU/date combinations are treated as zeros when the abundance matrix is constructed
if (anyDuplicated(OTU_relabund[c("date", "seqID")]) > 0) {
  stop("More than one abundance value exists for a date/seqID combination.")
}

date_lookup <- OTU_relabund |>
  dplyr::distinct(date, sampledate)

if (anyDuplicated(date_lookup$date) > 0 ||
    anyDuplicated(date_lookup$sampledate) > 0) {
  stop("Dates do not map one-to-one to sampling dates. Check replicate samples.")
}

# Load long format OTU file containing taxonomic information
OTU_data_long <- read.csv(
  file = here::here(DATA_DIR, OTU_DATA_LONG_FILE),
  row.names = 1,
  check.names = FALSE
)

#### Import and clean metabolism (net primary productivity / NPP and respiration) data ################################################

# Import Lake Mendota metabolism data
metabolism <- read.csv(
  file = here::here(DATA_DIR, METABOLISM_FILE),
  check.names = FALSE
)

# Rename columns and ensure dates and metabolism values are formatted correctly
metabolism <- metabolism |>
  dplyr::rename(
    sampledate = SimDate,
    EpiResp_mgC_L = EpiR_mgC_L
  ) |>
  dplyr::mutate(
    sampledate = as.Date(sampledate),
    EpiNPP_mgC_L = as.numeric(EpiNPP_mgC_L),
    EpiResp_mgC_L = as.numeric(EpiResp_mgC_L)
  )

# Check for invalid or duplicated sampling dates
if (anyNA(metabolism$sampledate) || anyDuplicated(metabolism$sampledate) > 0) {
  stop("Metabolism dates are invalid or duplicated. Check the input file.")
}

# Identify and remove 4-standard deviation upper outliers in epilimnetic NPP
outlier_cutoff <- mean(metabolism$EpiNPP_mgC_L, na.rm = TRUE) +
  4 * stats::sd(metabolism$EpiNPP_mgC_L, na.rm = TRUE)

metabolism <- metabolism |>
  dplyr::mutate(
    npp_outlier = !is.na(EpiNPP_mgC_L) & EpiNPP_mgC_L >= outlier_cutoff,
    EpiNPP_mgC_L = dplyr::if_else(npp_outlier, NA_real_, EpiNPP_mgC_L)
  )

# Respiration outliers are not removed automatically
cat("Number of NPP outliers excluded from NPP models:",
    sum(metabolism$npp_outlier), "\n")


#### Import DOY (day of year) and season data ########################

# Import day of year + Lake Mendota seasons file
doy_season <- read.csv(
  file = here::here(DATA_DIR, DOY_SEASON_FILE),
  check.names = FALSE
)

# Rename date column and format dates, seasons, and years
doy_season <- doy_season |>
  dplyr::rename(sampledate = date) |>
  dplyr::mutate(
    sampledate = as.Date(sampledate),
    season = dplyr::na_if(trimws(as.character(season)), ""),
    year = dplyr::na_if(trimws(as.character(year)), "")
  )

# Check for invalid or missing dates
if (anyNA(doy_season$sampledate)) {
  stop("Missing or invalid dates in dates_seasons.csv.")
}

# Remove incorrect Spring classification for March 24, 2006.
# Retain the Clearwater classification for this date.
doy_season <- doy_season |>
  dplyr::filter(
    !(sampledate == as.Date("2006-03-24") & season == "Spring")
  )

# Remove exact duplicate assignments and check for conflicting dates
# Conflicting assignments would duplicate observations in the random forest input
doy_season <- doy_season |>
  dplyr::distinct(sampledate, doy, season, year, .keep_all = TRUE)

if (anyDuplicated(doy_season$sampledate) > 0) {
  stop("Conflicting seasonal assignments in dates_seasons.csv.")
}

doy_season <- doy_season |>
  dplyr::mutate(
    season = as.factor(season),
    year = as.factor(year)
  )

cat("Number of unique dates in seasonal metadata:", nrow(doy_season), "\n")

#### Select top 50 OTUs by mean relative abundance ###############

# Confirm the scale of relative abundances for abundance plots
# (Ranking the OTUs by mean relative abundance does not depend on this scale)
max_abund <- max(OTU_relabund$abund)
sample_abundance_totals <- OTU_relabund |>
  dplyr::group_by(date) |>
  dplyr::summarise(total_abundance = sum(abund), .groups = "drop")
median_sample_total <- stats::median(sample_abundance_totals$total_abundance)

if (REL_ABUND_UNITS == "auto") {
  # Per-sample totals distinguish percentages from proportions
  REL_ABUND_UNITS <- if (max_abund > 1 || median_sample_total > 2) {
    "percent"
  } else {
    "proportion"
  }
}

stopifnot(REL_ABUND_UNITS %in% c("proportion", "percent"),
          max_abund <= if (REL_ABUND_UNITS == "proportion") 1 else 100)

# TOP_N_OTUS is set near the start of this script
abundance_to_percent <- if (REL_ABUND_UNITS == "proportion") 100 else 1

# Calculate mean relative abundance and prevalence over all sampling dates
# Absent OTU/date combinations contribute zeros to the mean and prevalence
n_sample_dates <- nrow(date_lookup)
otu_means <- OTU_relabund |>
  dplyr::group_by(seqID) |>
  dplyr::summarise(
    mean_relative_abundance = sum(abund) / n_sample_dates,
    max_relative_abundance = max(abund),
    n_observations = n_sample_dates,
    n_nonzero_observations = sum(abund > 0),
    prevalence = n_nonzero_observations / n_observations, # nonzero dates / all dates
    .groups = "drop"
  ) |>
  dplyr::mutate(
    mean_relative_abundance_pct = mean_relative_abundance * abundance_to_percent,
    max_relative_abundance_pct = max_relative_abundance * abundance_to_percent
  ) |>
  dplyr::arrange(dplyr::desc(mean_relative_abundance))

# Rank all OTUs by their mean relative abundance and retain the 50 most abundant
top_otus <- otu_means |>
  dplyr::slice_max(
    order_by = mean_relative_abundance,
    n = TOP_N_OTUS,
    with_ties = FALSE
  )

stopifnot(nrow(top_otus) == TOP_N_OTUS)

cat("Number of OTUs in the full dataset:", nrow(otu_means), "\n")
cat("Number of OTUs retained in top-50 models:", nrow(top_otus), "\n")

# Plot of mean relative abundances for top OTUs, colored by prevalence
# prevalence = (nonzero observations / number of dates) of top OTUs
top_otu_abundance_plot <- ggplot2::ggplot(
  top_otus,
  ggplot2::aes(
    x = reorder(seqID, mean_relative_abundance_pct),
    y = mean_relative_abundance_pct,
    fill = prevalence
  )
) +
  ggplot2::geom_col() +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_viridis_c(
    name = "Prevalence",
    labels = scales::percent
  ) +
  ggplot2::labs(
    x = "OTU",
    y = "Mean relative abundance (%)",
    title = "Mean relative abundance of retained OTUs"
  ) +
  ggplot2::theme_bw(base_size = 15)

if (interactive()) print(top_otu_abundance_plot)

# Write OTU mean abundance and prevalence summaries to csv files
readr::write_csv(
  otu_means,
  here::here(OUTPUT_DIR, "all_otus_mean_relative_abundance.csv")
)

readr::write_csv(
  top_otus,
  here::here(OUTPUT_DIR, "top_otus_mean_relative_abundance.csv")
)

# Optional: save plot to png file
ggplot2::ggsave(
  filename = here::here(FIGURE_DIR, "top-otu-mean-relative-abundance.png"),
  plot = top_otu_abundance_plot,
  width = 9,
  height = 9,
  dpi = 300
)

#### Subset original OTU data to retained OTUs and perform rclr transformation ########

# Construct sample (row) x OTU (column) matrices. 
# This is also the correct orientation for rclr,
# which centers relative abundances within each sample
make_otu_matrix <- function(otu_data) {
  otu_matrix <- otu_data |>
    dplyr::select(date, seqID, abund) |>
    tidyr::pivot_wider(
      id_cols = date,
      names_from = seqID,
      values_from = abund,
      values_fill = 0
    ) |>
    tibble::column_to_rownames(var = "date") |>
    as.matrix()
  
  # Samples with no selected OTUs cannot be transformed or modeled
  keep_samples <- rowSums(otu_matrix > 0) >= 2
  if (any(!keep_samples)) {
    message(sum(!keep_samples), " samples with fewer than two nonzero OTUs omitted.")
  }
  otu_matrix <- otu_matrix[keep_samples, , drop = FALSE]
  
  keep_otus <- colSums(otu_matrix) > 0
  otu_matrix <- otu_matrix[, keep_otus, drop = FALSE]
  
  otu_matrix
}

# Convert transformed OTU matrices into tables with the original sampling dates.
# rclr uses observed positive abundances and matrix completion to handle zeros
# without adding a pseudocount. We do not discard entire taxa because a zero
# was present.
rclr_to_wide <- function(otu_matrix) {
  otu_matrix_rclr <- vegan::decostand(
    x = otu_matrix,
    method = "rclr",
    na.rm = TRUE,
    impute = TRUE
  )
  
  if (any(!is.finite(otu_matrix_rclr))) {
    stop("rclr transformation returned missing/non-finite values.")
  }
  
  # Explicitly restore names
  dimnames(otu_matrix_rclr) <- dimnames(otu_matrix)
  
  otu_matrix_rclr |>
    as.data.frame(check.names = FALSE) |>
    tibble::rownames_to_column(var = "date") |>
    dplyr::left_join(date_lookup, by = "date") |>
    dplyr::relocate(sampledate, .before = date)
}

# Subset the top 50 most abundant OTUs from OTU_relabund based on their
# mean relative abundance across sampling dates
OTU_relabund_top <- OTU_relabund |>
  dplyr::filter(seqID %in% top_otus$seqID)

otu_matrix_top <- make_otu_matrix(OTU_relabund_top)
# rclr matrix completion can use randomized algorithms; seed this step
set.seed(SEED)
otu_top_rclr_wide <- rclr_to_wide(otu_matrix_top)

otu_predictors_top <- setdiff(names(otu_top_rclr_wide), c("sampledate", "date"))

# Save wide format, transformed OTU data to file
readr::write_csv(
  otu_top_rclr_wide,
  here::here(OUTPUT_DIR, "top_otu_rclr_transformed_wide.csv")
)

#### Create random forest input data ################################################

# Join transformed microbial data with NPP, respiration, and season metadata.
rf_input <- otu_top_rclr_wide |>
  dplyr::inner_join(
    metabolism |>
      dplyr::select(sampledate, EpiNPP_mgC_L, EpiResp_mgC_L),
    by = "sampledate"
  ) |>
  dplyr::left_join(
    doy_season,
    by = "sampledate"
  )

if (anyNA(rf_input$season)) {
  warning("Some dates lack season assignments; these dates will be excluded only from seasonal models.")
}

# Report dimensions of final modeling dataset
n_npp_matched <- sum(is.finite(rf_input$EpiNPP_mgC_L))
n_respiration_matched <- sum(is.finite(rf_input$EpiResp_mgC_L))
cat("Number of same-day microbial-metabolism observations:", nrow(rf_input), "\n")
cat("Number of same-day microbial-NPP observations:", n_npp_matched, "\n")
cat("Number of same-day microbial-respiration observations:", n_respiration_matched, "\n")
cat("Number of OTU predictor columns:", length(otu_predictors_top), "\n")
if (n_npp_matched != EXPECTED_NPP_DATES) {
  warning("The manuscript reports ", EXPECTED_NPP_DATES, " matched microbial-NPP dates, but ",
          n_npp_matched, " remain after the current preprocessing. Check the inputs.")
}

# Save modeling dataset to file
readr::write_csv(
  rf_input,
  here::here(OUTPUT_DIR, "random_forest_input_data.csv")
)

# Check season sample sizes separately for each metabolism response
season_sample_sizes <- rf_input |>
  dplyr::group_by(year, season) |>
  dplyr::summarise(
    n_npp = sum(is.finite(EpiNPP_mgC_L)),
    n_respiration = sum(is.finite(EpiResp_mgC_L)),
    .groups = "drop"
  )

print(season_sample_sizes)
readr::write_csv(
  season_sample_sizes,
  here::here(OUTPUT_DIR, "metabolism_sample_sizes_by_year_season.csv")
)

#### Transform the full OTU community ################################################

# Save the full rclr input once; this is the slow step in the original script
otu_matrix_all <- make_otu_matrix(OTU_relabund)
if (RUN_ALL_OTU_PREP) {
  set.seed(SEED + 2)
  otu_all_rclr_wide <- rclr_to_wide(otu_matrix_all)
  rf_input_all <- otu_all_rclr_wide |>
    dplyr::inner_join(
      rf_input |> dplyr::select(date, EpiNPP_mgC_L, EpiResp_mgC_L, season, year),
      by = "date"
    )
  saveRDS(rf_input_all, file.path(PROCESSED_DIR, "rf-input-all-otus.rds"))
  rm(otu_all_rclr_wide, rf_input_all)
  invisible(gc())
}

saveRDS(rf_input, file.path(PROCESSED_DIR, "rf-input-top50.rds"))
saveRDS(list(
  otu_means = otu_means,
  top_otus = top_otus,
  taxonomy = OTU_data_long |>
    dplyr::select(seqID, phylum, class, order,
                  dplyr::any_of(c("family", "genus", "species"))) |>
    dplyr::distinct(seqID, .keep_all = TRUE),
  otu_predictors_top = otu_predictors_top,
  response_vars = c(npp = "EpiNPP_mgC_L", respiration = "EpiResp_mgC_L"),
  respiration_column = "EpiR_mgC_L",
  otu_count = nrow(otu_means)
), file.path(PROCESSED_DIR, "analysis-metadata.rds"))

#### NMDS of microbial community composition across seasons ################

if (RUN_NMDS) {
  
  # Keep the ordination separate from the random forests.
  
  # Use the full set of OTUs to visualize overall community variability
  # Bray-Curtis distances are calculated from sample standardized abundances.
  # Only dates with known season/year are used for seasonal comparisons.
  
  nmds_meta <- date_lookup |>
    dplyr::left_join(doy_season, by = "sampledate") |>
    dplyr::filter(!is.na(season), !is.na(year)) |>
    dplyr::filter(date %in% rownames(otu_matrix_all)) |>
    dplyr::mutate(season = droplevels(season), year = droplevels(year))
  
  nmds_matrix <- otu_matrix_all[nmds_meta$date, , drop = FALSE]
  
  # Convert each sample to relative abundances summing to one before Bray-Curtis
  nmds_matrix <- vegan::decostand(nmds_matrix, method = "total")
  
  stopifnot(nrow(nmds_matrix) >= 4, dplyr::n_distinct(nmds_meta$season) >= 2)
  set.seed(SEED)
  nmds_dist <- vegan::vegdist(nmds_matrix, method = "bray")
  
  # Fit a 2 dimensional NMDS
  nmds_result <- vegan::metaMDS(
    nmds_dist,
    k = 2,
    trymax = 100,
    trace = FALSE
  )
  
  cat("NMDS stress:", nmds_result$stress, "\n")
  
  nmds_scores <- vegan::scores(nmds_result, display = "sites") |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "date") |>
    dplyr::left_join(nmds_meta, by = "date")
  
  readr::write_csv(
    nmds_scores,
    here::here(OUTPUT_DIR, "microbial_community_nmds_scores.csv")
  )
  
  saveRDS(
    nmds_result,
    file = here::here(OUTPUT_DIR, "microbial_community_nmds_model.rds")
  )
  
  # Save NMDS scores and stress
  readr::write_csv(
    tibble::tibble(nmds_stress = nmds_result$stress, n_samples = nrow(nmds_scores)),
    here::here(OUTPUT_DIR, "microbial_community_nmds_summary.csv")
  )
  
  #### Test differences in microbial community composition among seasons ###########
  
  # Restrict permutations within years so the seasonal test accounts for
  # between-year differences
  
  stopifnot(dplyr::n_distinct(nmds_meta$year) > 1,
            any(rowSums(table(nmds_meta$year, nmds_meta$season) > 0) > 1),
            all(table(nmds_meta$season) >= 2))
  permutation_design <- permute::how(
    nperm = N_PERMUTATIONS,
    blocks = nmds_meta$year
  )
  
  permanova <- vegan::adonis2(
    nmds_dist ~ year + season,
    data = nmds_meta,
    permutations = permutation_design,
    by = "margin"
  )
  
  permanova_results <- as.data.frame(permanova) |>
    tibble::rownames_to_column(var = "term")
  
  print(permanova_results)
  readr::write_csv(
    permanova_results,
    here::here(OUTPUT_DIR, "microbial_community_permanova.csv")
  )
  
  # Check whether differences in community dispersion might contribute to
  # an apparent seasonal PERMANOVA effect
  season_dispersion <- vegan::betadisper(nmds_dist, group = nmds_meta$season)
  dispersion_test <- vegan::permutest(
    season_dispersion,
    permutations = permutation_design
  )
  
  print(dispersion_test)
  writeLines(
    capture.output(dispersion_test),
    con = here::here(OUTPUT_DIR, "microbial_community_dispersion_test.txt")
  )
}


writeLines(capture.output(sessionInfo()), here::here(OUTPUT_DIR, "sessionInfo-data-prep.txt"))
cat("Data preparation complete.")
cat("Run 02-random-forest-models.R to fit models; 03-figures-tables.R for plots.\n")
