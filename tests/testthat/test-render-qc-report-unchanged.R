text_md5 <- function(lines) {
  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  writeLines(lines, path)
  unname(tools::md5sum(path))
}

render_qc_report_source <- function(fn) {
  fn_copy <- fn
  attr(fn_copy, "srcref") <- NULL
  if (!is.null(body(fn_copy))) {
    attr(body(fn_copy), "srcref") <- NULL
  }
  paste(deparse(fn_copy, width.cutoff = 500), collapse = "\n")
}

test_that("render_qc_report arguments, defaults, body and template are unchanged", {
  fn <- render_qc_report
  formals_fn <- formals(fn)
  expect_identical(
    names(formals_fn),
    c(
      "results_dir", "manifest_file", "output_dir", "output_file", "panel",
      "standardise_sample_name", "read_threshold", "read_filter", "af_filter",
      "negative_control_read_threshold", "reprep_threshold", "repool_threshold",
      "allele_col", "long_target_threshold", "filter_wsaf_final_allele_table",
      "quarto"
    )
  )
  expect_identical(deparse(formals_fn$results_dir), "")
  expect_identical(deparse(formals_fn$manifest_file), "")
  expect_identical(formals_fn$output_dir, ".")
  expect_identical(formals_fn$output_file, "QC_report.html")
  expect_identical(formals_fn$panel, quote(default_panel_settings()))
  expect_identical(formals_fn$standardise_sample_name, TRUE)
  expect_identical(formals_fn$read_threshold, 100)
  expect_identical(formals_fn$read_filter, 0)
  expect_identical(formals_fn$af_filter, 0.01)
  expect_identical(formals_fn$negative_control_read_threshold, 50)
  expect_identical(formals_fn$reprep_threshold, 0.5)
  expect_identical(formals_fn$repool_threshold, 0.75)
  expect_identical(formals_fn$allele_col, "pseudocigar_masked")
  expect_identical(formals_fn$long_target_threshold, 275)
  expect_identical(formals_fn$filter_wsaf_final_allele_table, TRUE)
  expect_identical(formals_fn$quarto, quote(Sys.which("quarto")))

  expect_identical(text_md5(render_qc_report_source(fn)), "0563cbcd86d285fee87b81c08b459a7f")

  srcref <- utils::getSrcref(fn)
  expect_false(is.null(srcref))
  expect_identical(text_md5(as.character(srcref)), "cc1441694ac31f4d9b767b6563d8fa87")

  expect_identical(unname(tools::md5sum(qc_report_template())), "9345623481aa94c0a7cc29ffe3e16162")
  template <- readLines(qc_report_template(), warn = FALSE)
  output_tables <- c(
    "reprep_repool_summary.csv",
    "positive_control_polyclonal_info.csv",
    "negative_control_amplified_targets.csv",
    "allele_data_filtered.txt",
    "allele_data_collapsed_filtered.txt",
    "missing_targets_report.csv",
    "samples_to_repool.csv",
    "samples_to_reprep.csv",
    "missing_samples_report.csv",
    "resmarker_table_filtered.txt",
    "resmarker_microhaplotype_table_filtered.txt"
  )
  expect_true(all(vapply(output_tables, function(name) any(grepl(name, template, fixed = TRUE)), logical(1))))

  shared <- c(
    "panel", "standardise_sample_name", "read_threshold",
    "reprep_threshold", "repool_threshold", "long_target_threshold"
  )
  for (arg in shared) {
    expect_identical(formals(score_pooled_specimen)[[arg]], formals_fn[[arg]], label = arg)
  }
})
