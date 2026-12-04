#' Score one specimen across Mad4hatter runs
#'
#' Sums reads for the library samples of one specimen and classifies that sum
#' with the same sample rules as [summarise_samples()] and
#' [generate_reprep_repool_table()]. A missing reaction is marked `reprep` by
#' [fill_missing_data()], and the returned status is the worst reaction from
#' [sample_qc_status()].
#'
#' This does not render a plate report and does not look at controls. Primer
#' dimers, positive controls and negative controls stay in the per-run report
#' from [render_qc_report()]. Nextflow users keep calling that function on each
#' results directory.
#'
#' Coverage reads (`OutputPostprocessing`) are what the sample thresholds see.
#' `allele_table` is a separate sum of `allele_data.txt`: the same allele in
#' more than one library sample has its `reads` added, and `sample_name` is the
#' specimen id. Alleles are not filtered. Targets excluded from the QC
#' calculation stay in `allele_table`.
#'
#' @param results_dirs Two or more Mad4hatter results directories. Name the
#'   vector to use those names in `library_key$results_dir`.
#' @param library_key Data frame mapping specimens to the library samples to
#'   combine. One row per library sample, with columns `specimen_id`,
#'   `results_dir` (a name from `results_dirs`, or the directory path) and
#'   `sample_name` (the sample name in that results directory).
#' @param specimen_id Specimen to score. Required when `library_key` contains
#'   more than one specimen. That specimen's library samples must come from at
#'   least two of `results_dirs`.
#' @param panel Panel settings, see [panel_settings()]. The results directories
#'   used for the specimen must describe the same amplicon panel.
#' @param standardise_sample_name If `TRUE`, Illumina suffixes are removed
#'   from sample names so they match `library_key$sample_name`, see
#'   [standardise_illumina_sample_name()]. Names already in the key are not
#'   changed.
#' @param read_threshold Reads needed to count a target as amplified. Passed to
#'   [summarise_samples()].
#' @param reprep_threshold,repool_threshold Proportion of targets amplified
#'   below which a specimen needs re-prep or re-pool. Passed to
#'   [generate_reprep_repool_table()].
#' @param long_target_threshold Targets longer than this (bp, including
#'   primers) are excluded from the QC calculation. They remain in
#'   `allele_table`.
#'
#' @return A list with `status` (`pass`, `repool` or `reprep`) and
#'   `allele_table` (the summed allele table).
#' @export
#' @seealso [render_qc_report()]
#' @examples
#' \dontrun{
#' # After render_qc_report() on each Mad4hatter results directory:
#' score_pooled_specimen(
#'   results_dirs = c(
#'     run1 = "path/to/run1/results",
#'     run2 = "path/to/run2/results"
#'   ),
#'   library_key = data.frame(
#'     specimen_id = c("SP001", "SP001"),
#'     results_dir = c("run1", "run2"),
#'     sample_name = c("SP001", "SP001")
#'   )
#' )
#' }
score_pooled_specimen <- function(results_dirs,
                                  library_key,
                                  specimen_id = NULL,
                                  panel = default_panel_settings(),
                                  standardise_sample_name = TRUE,
                                  read_threshold = 100,
                                  reprep_threshold = 0.5,
                                  repool_threshold = 0.75,
                                  long_target_threshold = 275) {
  if (!inherits(panel, "ampseqQC_panel_settings")) {
    stop("`panel` must be created with panel_settings() or default_panel_settings().", call. = FALSE)
  }

  resolved_dirs <- resolve_results_dirs(results_dirs)
  key <- specimen_library_rows(library_key, resolved_dirs, specimen_id)
  pieces <- read_specimen_libraries(key, standardise_sample_name)
  panel_information <- shared_panel_information(pieces)

  coverage <- sum_coverage_reads(lapply(pieces, `[[`, "amplicon_coverage"), key$specimen_id[[1]])
  allele_table <- sum_allele_reads(lapply(pieces, `[[`, "allele_data"), key$specimen_id[[1]])
  status <- score_summed_coverage(
    coverage,
    panel_information,
    key$specimen_id[[1]],
    panel,
    read_threshold,
    reprep_threshold,
    repool_threshold,
    long_target_threshold
  )

  list(status = status, allele_table = allele_table)
}

resolve_results_dirs <- function(results_dirs) {
  if (!is.character(results_dirs) || length(results_dirs) < 2 || anyNA(results_dirs) || any(!nzchar(results_dirs))) {
    stop("`results_dirs` must be two or more Mad4hatter results directories.", call. = FALSE)
  }
  missing <- results_dirs[!dir.exists(results_dirs)]
  if (length(missing) > 0) {
    stop("Results directory not found: ", paste(missing, collapse = ", "), call. = FALSE)
  }

  resolved <- normalizePath(results_dirs, mustWork = TRUE)
  if (anyDuplicated(resolved)) {
    stop("`results_dirs` contains the same directory more than once.", call. = FALSE)
  }
  dir_names <- names(results_dirs)
  if (is.null(dir_names)) {
    dir_names <- rep("", length(resolved))
  }
  used_names <- dir_names[nzchar(dir_names)]
  if (anyDuplicated(used_names)) {
    stop("Duplicate names in `results_dirs`: ", paste(unique(used_names[duplicated(used_names)]), collapse = ", "), call. = FALSE)
  }
  names(resolved) <- dir_names
  resolved
}

specimen_library_rows <- function(library_key, resolved_dirs, specimen_id) {
  if (!is.data.frame(library_key)) {
    stop("`library_key` must be a data frame with columns specimen_id, results_dir and sample_name.", call. = FALSE)
  }
  required <- c("specimen_id", "results_dir", "sample_name")
  missing <- setdiff(required, names(library_key))
  if (length(missing) > 0) {
    stop("`library_key` is missing column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }

  key <- as.data.frame(library_key, stringsAsFactors = FALSE)[, required, drop = FALSE]
  key[] <- lapply(key, as.character)
  if (nrow(key) == 0 || anyNA(as.matrix(key)) || any(as.matrix(key) == "")) {
    stop("`library_key` rows need a specimen_id, results_dir and sample_name.", call. = FALSE)
  }

  ids <- unique(key$specimen_id)
  if (is.null(specimen_id)) {
    if (length(ids) != 1) {
      stop("`library_key` contains more than one specimen. Set `specimen_id` to the specimen to score.", call. = FALSE)
    }
    specimen_id <- ids
  } else {
    specimen_id <- as.character(specimen_id)
    if (length(specimen_id) != 1 || is.na(specimen_id) || !nzchar(specimen_id)) {
      stop("`specimen_id` must be one specimen id.", call. = FALSE)
    }
    if (!specimen_id %in% ids) {
      stop("Specimen '", specimen_id, "' is not in `library_key`.", call. = FALSE)
    }
  }

  key <- key[key$specimen_id == specimen_id, , drop = FALSE]
  key$results_dir <- match_library_results_dir(key$results_dir, resolved_dirs)
  if (anyDuplicated(key[, c("results_dir", "sample_name")])) {
    stop("The same library sample is listed more than once for specimen '", specimen_id, "'.", call. = FALSE)
  }
  if (nrow(key) < 2) {
    stop("Specimen '", specimen_id, "' needs two or more library samples to pool.", call. = FALSE)
  }
  if (length(unique(key$results_dir)) < 2) {
    stop("Specimen '", specimen_id, "' must include library samples from two or more results directories.", call. = FALSE)
  }
  rownames(key) <- NULL
  key
}

match_library_results_dir <- function(values, resolved_dirs) {
  dir_names <- names(resolved_dirs)
  if (is.null(dir_names)) {
    dir_names <- rep("", length(resolved_dirs))
  }
  vapply(values, function(value) {
    by_name <- nzchar(dir_names) & dir_names == value
    if (sum(by_name) == 1) {
      return(unname(resolved_dirs[by_name]))
    }
    if (dir.exists(value)) {
      norm <- normalizePath(value, mustWork = TRUE)
      by_path <- unname(resolved_dirs) == norm
      if (sum(by_path) == 1) {
        return(norm)
      }
    }
    stop(
      "`library_key$results_dir` value '", value, "' does not match a name or path in `results_dirs`.",
      call. = FALSE
    )
  }, character(1), USE.NAMES = FALSE)
}

read_specimen_libraries <- function(key, standardise_sample_name) {
  unlist(lapply(split(key, key$results_dir), function(rows) {
    results_dir <- rows$results_dir[[1]]
    results <- read_mad4hatter_results(
      results_dir,
      standardise_sample_name = standardise_sample_name,
      manifest_sample_names = rows$sample_name
    )
    lapply(seq_len(nrow(rows)), function(i) {
      extract_library_sample(results, rows$sample_name[[i]], results_dir)
    })
  }), recursive = FALSE)
}

extract_library_sample <- function(results, sample_name, results_dir) {
  coverage <- results$amplicon_coverage
  if (!sample_name %in% coverage$sample_name) {
    stop(
      "Library sample '", sample_name, "' was not found in ", results_dir, ".\n",
      "  Amplicon coverage sample names: ", format_sample_names(unique(coverage$sample_name)),
      call. = FALSE
    )
  }
  required <- c("sample_name", "target_name", "reads", "OutputDada2", "OutputPostprocessing")
  missing <- setdiff(required, names(coverage))
  if (length(missing) > 0) {
    stop("Amplicon coverage in ", results_dir, " is missing column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }

  alleles <- results$allele_data
  if (!all(c("sample_name", "target_name", "reads") %in% names(alleles))) {
    stop("Allele table in ", results_dir, " must contain sample_name, target_name and reads.", call. = FALSE)
  }

  list(
    results_dir = results_dir,
    panel_information = results$panel_information,
    amplicon_coverage = coverage[coverage$sample_name == sample_name, required, drop = FALSE],
    allele_data = alleles[alleles$sample_name == sample_name, , drop = FALSE]
  )
}

shared_panel_information <- function(pieces) {
  panels <- lapply(pieces, `[[`, "panel_information")
  reference <- panel_comparison_frame(panels[[1]])
  for (i in seq_along(panels)[-1]) {
    if (!isTRUE(all.equal(reference, panel_comparison_frame(panels[[i]]), check.attributes = FALSE))) {
      stop(
        "Panel information differs between ", pieces[[1]]$results_dir, " and ", pieces[[i]]$results_dir,
        ". Pool library samples from the same amplicon panel.",
        call. = FALSE
      )
    }
  }
  panels[[1]]
}

panel_comparison_frame <- function(panel_information) {
  cols <- c("target_name", "chrom", "insert_start", "insert_end", "fwd_primer", "rev_primer", "pool")
  missing <- setdiff(cols, names(panel_information))
  if (length(missing) > 0) {
    stop("Panel information is missing column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  panel <- panel_information[, cols, drop = FALSE]
  panel$target_name <- as.character(panel$target_name)
  panel$chrom <- as.character(panel$chrom)
  panel$insert_start <- as.numeric(panel$insert_start)
  panel$insert_end <- as.numeric(panel$insert_end)
  panel$fwd_primer <- as.character(panel$fwd_primer)
  panel$rev_primer <- as.character(panel$rev_primer)
  panel$pool <- as.character(panel$pool)
  panel <- panel[order(panel$target_name, panel$pool), , drop = FALSE]
  rownames(panel) <- NULL
  panel
}

sum_coverage_reads <- function(tables, specimen_id) {
  read_cols <- c("reads", "OutputDada2", "OutputPostprocessing")
  bound <- dplyr::bind_rows(tables)
  bound[read_cols] <- lapply(bound[read_cols], function(column) suppressWarnings(as.numeric(column)))
  bound %>%
    dplyr::group_by(target_name) %>%
    dplyr::summarise(
      dplyr::across(dplyr::all_of(read_cols), ~ sum(.x, na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    dplyr::mutate(sample_name = specimen_id, .before = 1) %>%
    dplyr::select(sample_name, target_name, dplyr::all_of(read_cols))
}

sum_allele_reads <- function(tables, specimen_id) {
  reference <- names(tables[[1]])
  if (!all(c("sample_name", "target_name", "reads") %in% reference)) {
    stop("Allele tables must contain sample_name, target_name and reads.", call. = FALSE)
  }
  tables <- lapply(tables, function(table) {
    if (!setequal(names(table), reference)) {
      stop("Allele tables from the results directories do not have the same columns.", call. = FALSE)
    }
    table[, reference, drop = FALSE]
  })

  bound <- dplyr::bind_rows(tables)
  if (nrow(bound) == 0) {
    bound$sample_name <- character()
    return(bound)
  }

  id_cols <- setdiff(reference, c("sample_name", "reads"))
  bound %>%
    dplyr::mutate(reads = suppressWarnings(as.numeric(reads))) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(id_cols))) %>%
    dplyr::summarise(reads = sum(reads, na.rm = TRUE), .groups = "drop") %>%
    dplyr::filter(!is.na(reads), reads > 0) %>%
    dplyr::mutate(sample_name = specimen_id) %>%
    dplyr::select(dplyr::all_of(reference)) %>%
    dplyr::arrange(dplyr::across(dplyr::all_of(id_cols)))
}

score_summed_coverage <- function(coverage, panel_information, specimen_id, panel,
                                  read_threshold, reprep_threshold, repool_threshold,
                                  long_target_threshold) {
  excluded <- qc_excluded_targets(panel_information, panel, long_target_threshold)$excluded
  panel_reactions <- assign_reactions(panel_information, panel) %>%
    dplyr::filter(!target_name %in% excluded)
  coverage_qc <- coverage[!coverage$target_name %in% excluded, , drop = FALSE]
  manifest <- one_specimen_manifest(specimen_id)

  summary_samples <- summarise_samples(
    merge_amplicon_coverage(coverage_qc, manifest, panel_reactions),
    count_targets_per_reaction(panel_reactions),
    manifest,
    read_threshold
  )
  calls <- generate_reprep_repool_table(summary_samples, reprep_threshold, repool_threshold)
  calls <- fill_missing_data(calls, manifest)
  status <- sample_qc_status(calls)

  if (nrow(status) != 1 || !status$status[[1]] %in% c("pass", "repool", "reprep")) {
    stop("The summed specimen could not be scored as pass, repool or reprep.", call. = FALSE)
  }
  status$status[[1]]
}

one_specimen_manifest <- function(specimen_id) {
  # SampleType "sample" keeps this specimen in the sample rules. Controls are
  # not part of this table; they stay in the per-run report.
  tibble::tibble(
    sample_name = specimen_id,
    SampleType = "sample",
    Batch = "pool",
    Column = NA_integer_,
    Row = NA_character_,
    Parasitemia = NA_real_
  )
}
