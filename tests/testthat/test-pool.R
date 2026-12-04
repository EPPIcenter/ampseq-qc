allele_row <- function(sample_name, target_name, asv, reads, pool = "D1.1") {
  data.frame(
    sample_name = sample_name,
    target_name = target_name,
    asv = asv,
    pseudocigar_unmasked = "1A",
    asv_masked = asv,
    pseudocigar_masked = "1A",
    reads = reads,
    pool = pool,
    stringsAsFactors = FALSE
  )
}

reads_for <- function(good_reads = 120, bad_targets = character(), bad_reads = 0) {
  targets <- fixture_panel()$target_name
  reads <- stats::setNames(rep(good_reads, length(targets)), targets)
  reads[bad_targets] <- bad_reads
  reads
}

write_pool_run <- function(dir, sample_name, reads_by_target, alleles, raw = FALSE, sample_index = 1) {
  targets <- fixture_panel()$target_name
  reads <- reads_for(0)
  reads[names(reads_by_target)] <- reads_by_target

  lib_name <- if (raw) raw_name(sample_name, sample_index) else sample_name
  neg_name <- if (raw) raw_name("negCtrl", sample_index + 9) else "negCtrl"

  lib_cov <- data.frame(
    sample_name = lib_name,
    target_name = targets,
    reads = unname(reads),
    OutputDada2 = unname(reads),
    OutputPostprocessing = unname(reads),
    stringsAsFactors = FALSE
  )
  neg_cov <- lib_cov
  neg_cov$sample_name <- neg_name
  neg_cov$reads <- 5000
  neg_cov$OutputDada2 <- 5000
  neg_cov$OutputPostprocessing <- 5000

  write_tsv(rbind(lib_cov, neg_cov), file.path(dir, "amplicon_coverage.txt"))
  write_tsv(
    data.frame(
      sample_name = rep(c(lib_name, neg_name), each = 2),
      stage = rep(c("Input", "OutputPostprocessing"), 2),
      reads = c(sum(reads), sum(reads), 5000 * length(targets), 5000 * length(targets)),
      stringsAsFactors = FALSE
    ),
    file.path(dir, "sample_coverage.txt")
  )

  alleles$sample_name <- lib_name
  neg_allele <- allele_row(neg_name, targets[[1]], "NEGALLELE", 99999)
  write_tsv(rbind(alleles, neg_allele), file.path(dir, "allele_data.txt"))
  write_tsv(fixture_panel(), file.path(dir, "panel_information", "amplicon_info.tsv"))
  invisible(dir)
}

pool_key <- function(specimen_id, dirs, sample_names = c("lib1", "lib2")) {
  data.frame(
    specimen_id = specimen_id,
    results_dir = dirs,
    sample_name = sample_names,
    stringsAsFactors = FALSE
  )
}

expected_pool_status <- function(summed_reads, read_threshold = 100, reprep_threshold = 0.5, repool_threshold = 0.75) {
  targets <- names(summed_reads)
  coverage <- data.frame(
    sample_name = "spec1",
    target_name = targets,
    reads = unname(summed_reads),
    OutputDada2 = unname(summed_reads),
    OutputPostprocessing = unname(summed_reads),
    stringsAsFactors = FALSE
  )
  panel_information <- fixture_panel()
  excluded <- qc_excluded_targets(panel_information)$excluded
  panel_reactions <- assign_reactions(panel_information)
  panel_reactions <- panel_reactions[!panel_reactions$target_name %in% excluded, ]
  coverage_qc <- coverage[!coverage$target_name %in% excluded, ]
  manifest <- tibble::tibble(
    sample_name = "spec1",
    SampleType = "sample",
    Batch = "pool",
    Column = NA_integer_,
    Row = NA_character_,
    Parasitemia = NA_real_
  )
  summary_samples <- summarise_samples(
    merge_amplicon_coverage(coverage_qc, manifest, panel_reactions),
    count_targets_per_reaction(panel_reactions),
    manifest,
    read_threshold
  )
  calls <- fill_missing_data(
    generate_reprep_repool_table(summary_samples, reprep_threshold, repool_threshold),
    manifest
  )
  sample_qc_status(calls)$status
}

test_that("summed reads are scored with the sample thresholds and alleles are added", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  half <- reads_for(60, bad_targets = "targetE", bad_reads = 0)
  alleles1 <- rbind(
    allele_row("lib1", "targetA", "ACGT", 10),
    allele_row("lib1", "targetA", "ACGC", 4),
    allele_row("lib1", "targetLong", "LONG", 8, pool = "R2.1")
  )
  alleles2 <- rbind(
    allele_row("lib2", "targetA", "ACGT", 7),
    allele_row("lib2", "targetB", "TTTT", 3)
  )
  write_pool_run(dir1, "lib1", half, alleles1)
  write_pool_run(dir2, "lib2", half, alleles2)
  before <- list(sort(list.files(dir1, recursive = TRUE)), sort(list.files(dir2, recursive = TRUE)))

  pooled <- score_pooled_specimen(
    c(run1 = dir1, run2 = dir2),
    pool_key("spec1", c("run1", "run2"))
  )

  summed <- half + half
  expect_equal(expected_pool_status(summed), "repool")
  expect_equal(pooled$status, "repool")
  expect_false(file.exists(file.path(dir1, "QC_report.html")))
  expect_identical(list(sort(list.files(dir1, recursive = TRUE)), sort(list.files(dir2, recursive = TRUE))), before)

  alleles <- pooled$allele_table
  expect_equal(unique(alleles$sample_name), "spec1")
  expect_false("NEGALLELE" %in% alleles$asv)
  acgt <- alleles[alleles$target_name == "targetA" & alleles$asv == "ACGT", ]
  expect_equal(acgt$reads, 17)
  expect_equal(alleles$reads[alleles$asv == "ACGC"], 4)
  expect_equal(alleles$reads[alleles$asv == "TTTT"], 3)
  expect_equal(alleles$reads[alleles$target_name == "targetLong"], 8)
})

test_that("a specimen below the read threshold in each run can pass once reads are summed", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  write_pool_run(dir1, "lib1", reads_for(60), allele_row("lib1", "targetA", "ACGT", 1))
  write_pool_run(dir2, "lib2", reads_for(60), allele_row("lib2", "targetA", "ACGT", 1))

  pooled <- score_pooled_specimen(c(dir1, dir2), pool_key("spec1", c(dir1, dir2)))

  expect_equal(expected_pool_status(reads_for(120)), "pass")
  expect_equal(pooled$status, "pass")
  expect_equal(expected_pool_status(reads_for(60)), "reprep")
})

test_that("libraries that stay under the read threshold after summing are reprep", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  write_pool_run(dir1, "lib1", reads_for(40), allele_row("lib1", "targetA", "ACGT", 1))
  write_pool_run(dir2, "lib2", reads_for(40), allele_row("lib2", "targetA", "ACGT", 1))

  pooled <- score_pooled_specimen(c(dir1, dir2), pool_key("spec1", c(dir1, dir2)))

  expect_equal(pooled$status, "reprep")
  expect_false("NEGALLELE" %in% pooled$allele_table$asv)
  expect_equal(pooled$allele_table$reads, 2)
})

test_that("Illumina suffixes in the results match library sample names in the key", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  write_pool_run(dir1, "lib1", reads_for(60), allele_row("ignored", "targetA", "ACGT", 5), raw = TRUE, sample_index = 1)
  write_pool_run(dir2, "lib2", reads_for(60), allele_row("ignored", "targetA", "ACGT", 6), raw = TRUE, sample_index = 2)

  pooled <- score_pooled_specimen(c(dir1, dir2), pool_key("spec1", c(dir1, dir2)))

  expect_equal(pooled$status, "pass")
  expect_equal(pooled$allele_table$reads, 11)
  expect_error(
    score_pooled_specimen(c(dir1, dir2), pool_key("spec1", c(dir1, dir2)), standardise_sample_name = FALSE),
    "was not found"
  )
})

test_that("only the requested specimen is summed", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  write_pool_run <- function(dir, samples) {
    targets <- fixture_panel()$target_name
    coverage <- do.call(rbind, lapply(samples, function(sample) {
      data.frame(
        sample_name = sample$name,
        target_name = targets,
        reads = sample$reads,
        OutputDada2 = sample$reads,
        OutputPostprocessing = sample$reads,
        stringsAsFactors = FALSE
      )
    }))
    write_tsv(coverage, file.path(dir, "amplicon_coverage.txt"))
    write_tsv(
      data.frame(sample_name = vapply(samples, `[[`, "", "name"), stage = "OutputPostprocessing", reads = 1),
      file.path(dir, "sample_coverage.txt")
    )
    alleles <- do.call(rbind, lapply(samples, function(sample) allele_row(sample$name, "targetA", sample$asv, sample$allele_reads)))
    write_tsv(alleles, file.path(dir, "allele_data.txt"))
    write_tsv(fixture_panel(), file.path(dir, "panel_information", "amplicon_info.tsv"))
  }
  write_pool_run(dir1, list(
    list(name = "low1", reads = 40, asv = "LOW", allele_reads = 4),
    list(name = "high1", reads = 500, asv = "HIGH", allele_reads = 50)
  ))
  write_pool_run(dir2, list(
    list(name = "low2", reads = 40, asv = "LOW", allele_reads = 6),
    list(name = "high2", reads = 500, asv = "HIGH", allele_reads = 70)
  ))
  key <- data.frame(
    specimen_id = c("low", "low", "high", "high"),
    results_dir = c(dir1, dir2, dir1, dir2),
    sample_name = c("low1", "low2", "high1", "high2"),
    stringsAsFactors = FALSE
  )

  low <- score_pooled_specimen(c(dir1, dir2), key, specimen_id = "low")
  high <- score_pooled_specimen(c(dir1, dir2), key, specimen_id = "high")

  expect_equal(low$status, "reprep")
  expect_equal(high$status, "pass")
  expect_equal(low$allele_table$reads, 10)
  expect_equal(unique(low$allele_table$asv), "LOW")
  expect_equal(high$allele_table$reads, 120)
})

test_that("the same manifest sample name can be pooled from two runs", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  write_pool_run(dir1, "SP001", reads_for(60), allele_row("SP001", "targetA", "ACGT", 2))
  write_pool_run(dir2, "SP001", reads_for(60), allele_row("SP001", "targetA", "ACGT", 3))

  pooled <- score_pooled_specimen(
    c(dir1, dir2),
    pool_key("SP001", c(dir1, dir2), c("SP001", "SP001"))
  )

  expect_equal(pooled$status, "pass")
  expect_equal(pooled$allele_table$sample_name, "SP001")
  expect_equal(pooled$allele_table$reads[pooled$allele_table$asv == "ACGT"], 5)
})

test_that("threshold arguments are the ones passed to the sample rules", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  write_pool_run(dir1, "lib1", reads_for(60), allele_row("lib1", "targetA", "ACGT", 1))
  write_pool_run(dir2, "lib2", reads_for(60), allele_row("lib2", "targetA", "ACGT", 1))
  key <- pool_key("spec1", c(dir1, dir2))

  expect_equal(
    score_pooled_specimen(c(dir1, dir2), key, read_threshold = 200)$status,
    "reprep"
  )
  expect_equal(
    score_pooled_specimen(c(dir1, dir2), key, reprep_threshold = 0, repool_threshold = 0)$status,
    "pass"
  )
})

test_that("pooling rejects a single run, a missing library and different panels", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  write_pool_run(dir1, "lib1", reads_for(60), allele_row("lib1", "targetA", "ACGT", 1))
  write_pool_run(dir2, "lib2", reads_for(60), allele_row("lib2", "targetA", "ACGT", 1))
  key <- pool_key("spec1", c(dir1, dir2))

  expect_error(score_pooled_specimen(dir1, key), "two or more")
  expect_error(
    score_pooled_specimen(c(dir1, dir2), pool_key("spec1", c(dir1, dir1))),
    "two or more results directories"
  )
  expect_error(
    score_pooled_specimen(c(dir1, dir2), pool_key("spec1", c(dir1, dir2), c("missing", "lib2"))),
    "was not found"
  )
  expect_error(
    score_pooled_specimen(c(dir1, dir2), rbind(key, pool_key("other", c(dir1, dir2), c("lib1", "lib2")))),
    "more than one specimen"
  )

  panel <- utils::read.delim(file.path(dir2, "panel_information", "amplicon_info.tsv"))
  panel$fwd_primer[[1]] <- paste0(panel$fwd_primer[[1]], "G")
  write_tsv(panel, file.path(dir2, "panel_information", "amplicon_info.tsv"))
  expect_error(score_pooled_specimen(c(dir1, dir2), key), "Panel information differs")
})

test_that("three library samples across two runs are summed", {
  root <- withr::local_tempdir()
  dir1 <- file.path(root, "run1")
  dir2 <- file.path(root, "run2")
  targets <- fixture_panel()$target_name
  write_two <- function(dir, samples) {
    coverage <- do.call(rbind, lapply(samples, function(sample) {
      data.frame(
        sample_name = sample$name,
        target_name = targets,
        reads = sample$reads,
        OutputDada2 = sample$reads,
        OutputPostprocessing = sample$reads,
        stringsAsFactors = FALSE
      )
    }))
    write_tsv(coverage, file.path(dir, "amplicon_coverage.txt"))
    write_tsv(
      data.frame(sample_name = vapply(samples, `[[`, "", "name"), stage = "OutputPostprocessing", reads = 1),
      file.path(dir, "sample_coverage.txt")
    )
    alleles <- do.call(rbind, lapply(samples, function(sample) {
      allele_row(sample$name, "targetA", "ACGT", sample$allele_reads)
    }))
    write_tsv(alleles, file.path(dir, "allele_data.txt"))
    write_tsv(fixture_panel(), file.path(dir, "panel_information", "amplicon_info.tsv"))
  }
  write_two(dir1, list(
    list(name = "a", reads = 30, allele_reads = 1),
    list(name = "b", reads = 30, allele_reads = 2)
  ))
  write_two(dir2, list(list(name = "c", reads = 30, allele_reads = 4)))

  pooled <- score_pooled_specimen(
    c(dir1, dir2),
    data.frame(
      specimen_id = "spec1",
      results_dir = c(dir1, dir1, dir2),
      sample_name = c("a", "b", "c"),
      stringsAsFactors = FALSE
    )
  )

  expect_equal(pooled$status, "reprep")
  expect_equal(pooled$allele_table$reads, 7)

  passing <- score_pooled_specimen(
    c(dir1, dir2),
    data.frame(
      specimen_id = "spec1",
      results_dir = c(dir1, dir1, dir2),
      sample_name = c("a", "b", "c"),
      stringsAsFactors = FALSE
    ),
    read_threshold = 80
  )
  expect_equal(passing$status, "pass")
})
