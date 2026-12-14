# ORD output files in the dashboard (#339)

ept <- data.frame(
  SummaryId = 1,
  EPCalc = c(1, 1, 2, 2, 3, 4, 1, 2),
  EPType = c(1, 3, 1, 3, 3, 3, 2, 4),  # 2 and 4 are TVAR rows
  ReturnPeriod = c(10, 10, 10, 10, 10, 10, 10, 10),
  Loss = c(11, 13, 21, 23, 33, 43, 99, 99)
)

settings <- list(
  gul_summaries = list(
    list(id = 1, ord_output = list(ept_full_uncertainty_aep = TRUE, ept_full_uncertainty_oep = TRUE,
                                   ept_mean_sample_aep = FALSE, alt_period = TRUE)),
    list(id = 2, oed_fields = list("LocNumber"), ord_output = list(ept_mean_sample_aep = TRUE))
  )
)

test_that("parse_output_filename finds the summary set and table", {
  expect_equal(parse_output_filename("gul_S1_ept.csv"),
               list(perspective = "gul", summary_set = 1L, table = "ept"))
  expect_equal(parse_output_filename("rl_IP1_S12_palt.parquet"),
               list(perspective = "rl", summary_set = 12L, table = "palt"))
  expect_equal(parse_output_filename("il_S2_leccalc_full_uncertainty_aep.csv")$table,
               "leccalc_full_uncertainty_aep")
  expect_true(is.na(parse_output_filename("analysis_settings.json")$summary_set))
})

test_that("an ept file is listed once per EPT report turned on for its summary", {
  rows <- .addDescription("gul_S1_ept.csv", settings)
  expect_equal(rows$report, c("EPT Full Uncertainty AEP", "EPT Full Uncertainty OEP"))
  expect_equal(unique(rows$files), "gul_S1_ept.csv")
  expect_equal(unique(rows$summary_level), "All Risks")
})

test_that("summary sets are matched by id and give their oed_fields", {
  rows <- .addDescription("gul_S2_ept.csv", settings)
  expect_equal(rows$report, "EPT Mean Sample AEP")
  expect_equal(rows$summary_level, "LocNumber")
})

test_that("other ORD, summary-info, ktools-style and settings files are described", {
  expect_equal(.addDescription("gul_S1_palt.csv", settings)$report, "ALT Period")
  expect_equal(.addDescription("gul_S1_summary-info.csv", settings)$report, "Summary Info")
  expect_equal(.addDescription("gul_S1_leccalc_full_uncertainty_aep.csv", settings)$report, "LEC Full Uncertainty AEP")
  expect_equal(.addDescription("analysis_settings.json", settings)$report, "Analysis Settings")
})

test_that("an ept file lists all its reports when the settings don't say", {
  expect_length(.addDescription("gul_S1_ept.csv", list())$report, 6)
})

test_that("EPT reports keep their curve and the mean damage ratio curve, as ktools-style columns", {
  aep <- ord_as_legacy(ept, "EPT Full Uncertainty AEP")
  expect_equal(names(aep), c("summary_id", "type", "return_period", "loss"))
  expect_equal(aep$type, c(1, 2))
  expect_equal(aep$loss, c(13, 23))
  expect_equal(ord_as_legacy(ept, "EPT Full Uncertainty OEP")$loss, c(11, 21))
  expect_equal(ord_as_legacy(ept, "EPT per Sample Mean AEP")$loss, c(13, 33))
  expect_equal(ord_as_legacy(ept, "EPT Mean Sample AEP")$loss, c(13, 43))
})

test_that("ALT and PSEPT files get ktools-style columns", {
  palt <- data.frame(SummaryId = c(1, 1), SampleType = c(1, 2), MeanLoss = c(5, 6), SDLoss = c(0.5, 0.6))
  alt <- ord_as_legacy(palt, "ALT Period")
  expect_equal(names(alt), c("summary_id", "type", "mean", "standard_deviation"))
  expect_equal(alt$mean, c(5, 6))
  psept <- data.frame(SummaryId = 1, SampleId = c(1, 2), EPType = c(3, 1), ReturnPeriod = 10, Loss = c(7, 8))
  expect_equal(ord_as_legacy(psept, "Psept OEP")$loss, 8)
})

test_that("files without ORD columns, or no report, are returned unchanged", {
  legacy <- data.frame(summary_id = 1, type = 1, return_period = 10, loss = 3)
  expect_identical(ord_as_legacy(legacy, "EPT Full Uncertainty AEP"), legacy)
  expect_identical(ord_as_legacy(ept, NULL), ept)
  expect_null(ord_as_legacy(NULL, "ALT Period"))
})
