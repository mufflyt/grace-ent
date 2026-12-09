# Adversarial tests for the hand-rolled helpers replaced by package calls
# (mysterycall >= 1.7.0, mufflyaccess >= 0.13.0).
#
# Each block exercises the helper AT ITS CALL SITE: the script is parsed, its
# top-level helper definitions plus the one statement that uses the helper are
# evaluated against synthetic or historical input. Re-introducing an old
# helper (FALSE-for-NA flag, pad5 zero-padding, hardcoded record counts, mean
# imputation) makes at least one expectation here fail.
#
# Fixtures (tests/testthat/fixtures/) are column subsets of the committed
# enriched call log BEFORE the corrections, recovered from git history:
#   enriched_pre_reconcile.csv  <- 76bb369^ (before offer/outcome reconcile)
#   enriched_pre_470_fix.csv    <- 448762b^ (before the record-470 fix)

library(testthat)

skip_if_not(utils::packageVersion("mysterycall") >= "1.7.0", "needs mysterycall >= 1.7.0")
skip_if_not(utils::packageVersion("mufflyaccess") >= "0.13.0", "needs mufflyaccess >= 0.13.0")

fixture <- function(name) {
  read.csv(test_path("fixtures", name), colClasses = "character", check.names = FALSE)
}

# Parse `script`, evaluate its top-level `name <- function` definitions and the
# single top-level statement matching `pattern` in an env seeded with `vars`.
run_call_site <- function(script, pattern, vars = list()) {
  ex   <- parse(P(script), keep.source = TRUE)
  srcs <- vapply(attr(ex, "srcref"), function(s) paste(as.character(s), collapse = "\n"), "")
  hit  <- grep(pattern, srcs)
  if (length(hit) != 1L) stop(sprintf("%s: %d statements match '%s'", script, length(hit), pattern))
  env <- list2env(vars, parent = globalenv())
  for (i in grep("^\\s*[A-Za-z_.][A-Za-z0-9_.]*\\s*<-\\s*function", srcs)) eval(ex[[i]], env)
  eval(ex[[hit]], env)
  env
}

# Run a whole data-fix script in a scratch copy of the repo layout.
run_fix_script <- function(script, input) {
  dir <- tempfile("grace-ent-"); dir.create(file.path(dir, "data", "processed"), recursive = TRUE)
  f <- file.path(dir, "data", "processed", "ent_phase2_enriched.csv")
  write.csv(input, f, row.names = FALSE, na = "")
  old <- setwd(dir); on.exit(setwd(old))
  out <- capture.output(source(P(script), local = new.env()))
  list(out = out, data = read.csv(f, colClasses = "character", check.names = FALSE))
}

# -----------------------------------------------------------------------------
# 1. Offer/outcome reconciliation (scripts/reconcile_offer_outcome.R)
# -----------------------------------------------------------------------------

pre <- fixture("enriched_pre_reconcile.csv")
grpA_ids <- c("257", "653", "696", "722", "805", "842", "846", "849")
grpB_ids <- c("203", "616", "790")

test_that("reconcile fixes exactly the 11 discordant records, 9 of them analytic", {
  r <- run_fix_script("scripts/reconcile_offer_outcome.R", pre)
  changed <- pre$record_id[pre$appointment_offered != r$data$appointment_offered]
  expect_setequal(changed, c(grpA_ids, grpB_ids))
  expect_length(changed, 11)
  analytic_ids <- pre$record_id[pre$complete == "Complete" & pre$ent_type != ""]
  expect_length(intersect(changed, analytic_ids), 9)
  expect_setequal(setdiff(changed, analytic_ids), c("653", "696"))
  # the count printed comes from the data, not a hardcoded 9
  expect_true(any(grepl("^Reconciled 11 discordant records", r$out)))
  expect_false(any(grepl("Reconciled 9 ", r$out)))
})

test_that("group A becomes offered, group B loses its stray wait and date", {
  r <- run_fix_script("scripts/reconcile_offer_outcome.R", pre)$data
  a <- r[match(grpA_ids, r$record_id), ]
  b <- r[match(grpB_ids, r$record_id), ]
  expect_equal(a$appointment_offered, rep("TRUE", 8))
  expect_equal(b$appointment_offered, rep("FALSE", 3))
  expect_equal(b$wait_days_business, rep("", 3))       # was 0, 0, 14
  expect_equal(b$appointment_date, rep("", 3))         # was 2026-06-18, -06-09, -07-16
  expect_equal(pre$wait_days_business[match("790", pre$record_id)], "14")
})

test_that("reconcile leaves the 'With different physician' rows and everything else alone", {
  r <- run_fix_script("scripts/reconcile_offer_outcome.R", pre)$data
  keep <- !r$record_id %in% c(grpA_ids, grpB_ids)
  expect_identical(r[keep, ], pre[keep, ])
  dp <- r[r$record_id %in% c("21", "96", "245", "291"), ]
  expect_equal(dp$appointment_offered, rep("FALSE", 4))
  expect_equal(unique(dp$appointment_outcome), "With different physician")
})

test_that("reconcile output equals the legacy hand-coded rule byte for byte", {
  legacy <- pre
  gA <- legacy$appointment_outcome == "With sampled physician" & legacy$appointment_offered != "TRUE"
  gB <- legacy$appointment_outcome == "No appointment offered" & legacy$appointment_offered == "TRUE"
  legacy$appointment_offered[gA] <- "TRUE"
  legacy$appointment_offered[gB] <- "FALSE"
  legacy$wait_days_business[gB]  <- ""
  legacy$appointment_date[gB]    <- ""
  expect_identical(run_fix_script("scripts/reconcile_offer_outcome.R", pre)$data, legacy)
})

test_that("reconcile is idempotent", {
  once  <- run_fix_script("scripts/reconcile_offer_outcome.R", pre)$data
  twice <- run_fix_script("scripts/reconcile_offer_outcome.R", once)
  expect_identical(twice$data, once)
  expect_true(any(grepl("already reconciled", twice$out)))
})

# -----------------------------------------------------------------------------
# 2. Wrong-year appointment (scripts/fix_data_errors.R), record 470
# -----------------------------------------------------------------------------

pre470 <- fixture("enriched_pre_470_fix.csv")
fix_env <- local({
  op <- options(grace_ent.define_only = TRUE); on.exit(options(op))
  e <- new.env(); sys.source(P("scripts/fix_data_errors.R"), e); e
})

test_that("the date rule flags record 470 and nothing else in the pre-fix file", {
  r470 <- pre470[pre470$record_id == "470", ]
  expect_equal(r470$appointment_date, "2029-07-28")
  expect_equal(r470$call_date, "2026-06-23")
  expect_equal(r470$wait_days_business, "774")
  out <- fix_env$fix_wrong_year_waits(pre470)
  expect_identical(attr(out, "fixed_ids"), "470")
  expect_equal(out$wait_days_business[out$record_id == "470"], "")
  expect_equal(out$appointment_date[out$record_id == "470"], "2029-07-28")  # date kept, not fabricated
  expect_equal(out$appointment_offered[out$record_id == "470"], "TRUE")      # stays offered for access
  expect_equal(sum(out$wait_days_business != pre470$wait_days_business), 1)
  expect_equal(max(as.numeric(out$wait_days_business), na.rm = TRUE), 160)
})

test_that("the rule reproduces the legacy record-ID fix exactly", {
  legacy <- pre470
  legacy$wait_days_business[legacy$record_id == "470"] <- ""
  out <- fix_env$fix_wrong_year_waits(pre470)
  attr(out, "fixed_ids") <- NULL
  expect_identical(out, legacy)
})

test_that("the date rule is idempotent and tolerates blanks, NA and tiny files", {
  once <- fix_env$fix_wrong_year_waits(pre470)
  expect_length(attr(fix_env$fix_wrong_year_waits(once), "fixed_ids"), 0)
  mk <- function(a, w) data.frame(record_id = as.character(seq_along(a)),
                                  appointment_date = a, wait_days_business = w)
  expect_length(attr(fix_env$fix_wrong_year_waits(mk(c("", "", ""), c("", "", ""))), "fixed_ids"), 0)
  expect_length(attr(fix_env$fix_wrong_year_waits(mk(c("2026-07-01", NA, "2026-07-02"),
                                                     c("5", NA, "6"))), "fixed_ids"), 0)
})

test_that("a year-plus keying error is caught but a long genuine wait is not", {
  a <- c(rep("2026-07-01", 5), "2027-05-01", "2027-08-01", "2026-12-15")
  w <- c(rep("5", 5), "200", "280", "120")
  out <- fix_env$fix_wrong_year_waits(data.frame(record_id = as.character(1:8),
                                                 appointment_date = a, wait_days_business = w))
  expect_identical(attr(out, "fixed_ids"), "7")                 # 396 days past the mode
  expect_equal(out$wait_days_business, c(w[1:6], "", w[8]))     # 304 and 167 days kept
})

test_that("fix_data_errors.R end to end blanks record 470 and is then a no-op", {
  r1 <- run_fix_script("scripts/fix_data_errors.R", pre470)
  expect_true(any(grepl("record\\(s\\) 470;", r1$out)))
  expect_equal(r1$data$wait_days_business[r1$data$record_id == "470"], "")
  r2 <- run_fix_script("scripts/fix_data_errors.R", r1$data)
  expect_identical(r2$data, r1$data)
  expect_true(any(grepl("already corrected", r2$out)))
})

# -----------------------------------------------------------------------------
# 3. ZIP cleaning (enrich_call_log.R join key, build_ent_locations_v3.R zip_5)
# -----------------------------------------------------------------------------

zip_in  <- c("80045", "3110", "1234-5678", "12345-6789", "123456789", " 80045 ",
             "03110, 03756", "", NA, "123456", "9")
zip_out <- c("80045", "03110", "01234", "12345", "12345", "80045",
             "03110", NA, NA, NA, "00009")

test_that("enrich_call_log.R builds the ZIP join key with leading zeros and no ZIP+4 bleed", {
  e <- run_call_site("scripts/enrich_call_log.R", "^cl\\$\\.zip5 +<- +[a-z]",
                     list(cl = data.frame(zip = zip_in)))
  expect_identical(unname(e$cl$.zip5), zip_out)
  # pad5 joined the +4 digits onto a ZIP that had lost its zero: 1234-5678 -> 12345
  expect_false("12345" %in% e$cl$.zip5[3])
})

test_that("enrich_call_log.R ZIP key handles factor and numeric input", {
  e <- run_call_site("scripts/enrich_call_log.R", "^cl\\$\\.zip5 +<- +[a-z]",
                     list(cl = data.frame(zip = factor(c("3110", "80045-1234", NA)))))
  expect_identical(unname(e$cl$.zip5), c("03110", "80045", NA))
  e <- run_call_site("scripts/enrich_call_log.R", "^cl\\$\\.zip5 +<- +[a-z]",
                     list(cl = data.frame(zip = c(3110, 80045, NA))))
  expect_identical(unname(e$cl$.zip5), c("03110", "80045", NA))
})

test_that("build_ent_locations_v3.R zip_5 matches the call-log key (one ZIP rule)", {
  src <- readLines(P("R/build_ent_locations_v3.R"), warn = FALSE)
  expect_true(any(grepl("zip_5 = mysterycall::mysterycall_clean_zip(zip)", src, fixed = TRUE)))
  expect_false(any(grepl("^\\s*(clean_zip|pad5)\\s*<-\\s*function", src)))
  expect_identical(mysterycall::mysterycall_clean_zip(zip_in), zip_out)
  # the old clean_zip returned NA for leading-zero-lost and padded ZIPs
  expect_identical(mysterycall::mysterycall_clean_zip(c("3110", " 80045 ")), c("03110", "80045"))
})

test_that("ZIP cleaning is idempotent", {
  once <- mysterycall::mysterycall_clean_zip(zip_in)
  expect_identical(mysterycall::mysterycall_clean_zip(once), once)
})

# -----------------------------------------------------------------------------
# 4. Logical flags (ent_registry_six_maps.R, ent_registry_7_figures.R)
# -----------------------------------------------------------------------------

six <- new.env(); sys.source(P("scripts/ent_registry_six_maps.R"), six)
seven <- new.env(); sys.source(P("scripts/ent_registry_7_figures.R"), seven)

test_that("six_maps flag keeps missing and 'unknown' as NA, not FALSE", {
  expect_identical(six$as_logical_flag(c("Yes", "no", NA, "", "unknown", "N/A", "present", "IN", " true ")),
                   c(TRUE, FALSE, NA, NA, NA, NA, TRUE, TRUE, TRUE))
  expect_identical(six$as_logical_flag(c(1, 0, NA)), c(TRUE, FALSE, NA))
  expect_identical(six$as_logical_flag(factor(c("y", "n", NA))), c(TRUE, FALSE, NA))
  expect_identical(six$as_logical_flag(c(TRUE, NA)), c(TRUE, NA))
})

test_that("six_maps flag refuses unrecognised values instead of calling them FALSE", {
  expect_error(six$as_logical_flag(c("yes", "maybe")), "maybe")
  expect_error(six$as_logical_flag(c(1, 2)))
})

test_that("seven_figures flag keeps NA, knows the audit vocabulary, refuses the unknown", {
  expect_identical(seven$as_logical_flag(c("Accepted", "declined", "ACTIVE", "inactive",
                                           "valid", "confirmed_invalid", NA, "")),
                   c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, NA, NA))
  tnp <- c("Yes", "No-changed practices", "No-not specified why",
           "No-on leave of absence (like parental leave)",
           "No-practice is full but physician does still see established patients",
           "No-retired or no longer practicing medicine", NA)
  expect_identical(seven$as_logical_flag(tnp), c(TRUE, rep(FALSE, 5), NA))
  expect_identical(seven$as_logical_flag(factor(c("1", "0", NA))), c(TRUE, FALSE, NA))
  expect_error(seven$as_logical_flag(c("Yes", "No-some new reason")), "No-some new reason")
})

test_that("the two registry scripts now agree on every shared token", {
  shared <- c("1", "0", "true", "false", "t", "f", "yes", "no", "y", "n", NA, "", "unknown")
  expect_identical(six$as_logical_flag(shared), seven$as_logical_flag(shared))
})

test_that("Map 5 corroboration counts treat NA as unknown and stop on bad codes", {
  skip_if_not_installed("sf")
  sq <- function(x0) sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1), c(x0, 1), c(x0, 0))))
  states <- sf::st_sf(STUSPS = c("AA", "BB"), geometry = sf::st_sfc(sq(0), sq(2), crs = 4326))
  listing <- data.frame(state = c("AA", "AA", "AA", "AA", "BB", "BB"),
                        in_aboto = c("yes", "no", NA, "yes", "unknown", "no"),
                        in_enthealth = c("yes", "no", "yes", NA, "no", NA))
  pop <- data.frame(state = c("AA", "BB"), population = c(1e5, 2e5))
  p <- suppressWarnings(suppressMessages(six$make_state_corroboration_map(states, listing, pop)))
  tbl <- sf::st_drop_geometry(p$layers[[1]]$data)
  tbl <- tbl[order(tbl$state_id), ]
  expect_equal(tbl$n_nppes, c(4, 2))
  expect_equal(tbl$n_any_corroborated, c(3, 0))
  expect_equal(tbl$corroboration_pct, c(0.75, 0))
  p3 <- suppressWarnings(suppressMessages(
    six$make_state_corroboration_map(states, listing, pop, corroboration_mode = "triple")))
  tbl3 <- sf::st_drop_geometry(p3$layers[[1]]$data); tbl3 <- tbl3[order(tbl3$state_id), ]
  expect_equal(tbl3$n_triple, c(1, 0))
  bad <- listing; bad$in_aboto[1] <- "maybe"
  expect_error(suppressWarnings(suppressMessages(six$make_state_corroboration_map(states, bad, pop))), "maybe")
})

test_that("prepare_registry_listings keeps unknown flags out of the denominators", {
  skip_if_not_installed("survey")
  skip_if_not_installed("patchwork")
  tbl <- data.frame(state = c("CO", "CO", "TX"), office_answered = c(TRUE, NA, FALSE),
                    taking_new_patients = c("Yes", NA, "No-changed practices"))
  out <- suppressMessages(seven$prepare_registry_listings(tbl))
  expect_identical(out$practice_reached, c(TRUE, NA, FALSE))
  expect_identical(out$accepting_new_patients, c(TRUE, NA, FALSE))
})

# -----------------------------------------------------------------------------
# 5. P values and state names
# -----------------------------------------------------------------------------

test_that("registry scripts no longer carry their own p formatter", {
  for (f in c("scripts/ent_registry_six_maps.R", "scripts/ent_registry_7_figures.R")) {
    src <- readLines(P(f), warn = FALSE)
    expect_false(any(grepl("format_p_value", src)), info = f)
    expect_true(any(grepl('mysterycall_format_p\\([^)]*name = "P"\\)', src)), info = f)
  }
})

test_that("access-penalty sentence prints the trend P in the one shared format", {
  skip_if_not_installed("sf")
  set.seed(1)
  n <- 40
  acc <- sf::st_sf(access_penalty_minutes = 10 + 2 * rep(1:4, each = 10) + rnorm(n, sd = 0.1),
                   tract_population = 1000, analysis_year = rep(2021:2024, each = 10),
                   geometry = sf::st_sfc(lapply(1:n, function(i) sf::st_point(c(i, i))), crs = 4326))
  s <- six$build_access_penalty_sentence(acc, include_year_trend = TRUE)
  expect_match(s, "(P < 0.001).", fixed = TRUE)
  expect_false(grepl("< .001", s, fixed = TRUE))
  expect_identical(mysterycall::mysterycall_format_p(c(0.0431, 0.0004, 0.001, 1), name = "P"),
                   c("P = 0.043", "P < 0.001", "P = 0.001", "P = 1.000"))
  expect_true(is.na(mysterycall::mysterycall_format_p(NA_real_, name = "P")))
})

test_that("normalize_state_name matches the old lookup for all 50 states and DC", {
  abb <- c(datasets::state.abb, "DC")
  nm  <- tolower(c(datasets::state.name, "District of Columbia"))
  expect_identical(seven$normalize_state_name(abb), nm)
  expect_identical(seven$normalize_state_name(tolower(abb)), nm)
  expect_identical(seven$normalize_state_name(toupper(nm)), nm)
  expect_identical(seven$normalize_state_name(c(" co ", "New York", "district of columbia")),
                   c("colorado", "new york", "district of columbia"))
})

test_that("normalize_state_name keeps unmapped values NA and is idempotent", {
  expect_identical(seven$normalize_state_name(c("XX", "", NA, "Atlantis")), rep(NA_character_, 4))
  expect_identical(seven$normalize_state_name(factor(c("TX", "ZZ"))), c("texas", NA))
  once <- seven$normalize_state_name(c("CO", "tx", "Utah"))
  expect_identical(seven$normalize_state_name(once), once)
  expect_identical(seven$normalize_state_name("PR"), "puerto rico")   # territories now map
  expect_true(is.na(seven$derive_census_region(seven$normalize_state_name("PR"))))
})

# -----------------------------------------------------------------------------
# 6. Median impute + z-score at every model call site
# -----------------------------------------------------------------------------

covs <- c("ent_per_100k", "medicaid_fee_index", "svi_overall", "dual_pct")
raw  <- c("1", "2", "", "10", NA)                 # median of observed = 2
expected_z <- (c(1, 2, 2, 10, 2) - 3.4) / stats::sd(c(1, 2, 2, 10, 2))
mean_imputed_z <- as.numeric(scale(c(1, 2, 13 / 3, 10, 13 / 3)))

impute_sites <- c("scripts/model_wait_days.R", "scripts/model_robustness.R",
                  "scripts/reanalyze_ruca_binary.R", "scripts/reviewer_response.R",
                  "scripts/supplementary_tables.R", "scripts/manuscript_prose_mysterycall.R")

for (site in impute_sites) {
  test_that(paste("median impute then z-score at", site), {
    d <- as.data.frame(setNames(rep(list(raw), 4), covs), stringsAsFactors = FALSE)
    e <- run_call_site(site, '_z"\\)\\]\\]\\s*<-', list(d = d))
    for (v in covs) {
      z <- e$d[[paste0(v, "_z")]]
      expect_equal(as.numeric(z), expected_z, tolerance = 1e-12, info = v)
      expect_false(isTRUE(all.equal(as.numeric(z), mean_imputed_z)), info = v)
      expect_equal(attr(z, "n_imputed"), 2L, info = v)
      expect_equal(attr(z, "impute_value"), 2, info = v)
    }
  })
}

test_that("sensitivity_analyses.R imputes with the median, and its raw arm keeps NA", {
  e <- run_call_site("scripts/sensitivity_analyses.R", "^zf_impute\\s*<-")
  z <- e$zf_impute(raw)
  expect_equal(as.numeric(z), expected_z, tolerance = 1e-12)
  expect_equal(attr(z, "n_imputed"), 2L)
  e2 <- run_call_site("scripts/sensitivity_analyses.R", "^zf_raw\\s*<-")
  expect_equal(sum(is.na(e2$zf_raw(raw))), 2)
})

test_that("impute-standardize: factors, garbage and degenerate input", {
  # the old num() read a factor's level codes (10 -> 1); the package refuses it
  expect_error(mysterycall::mysterycall_impute_standardize(factor(c("1", "2", NA, "10"))), "factor")
  z <- mysterycall::mysterycall_impute_standardize(as.character(factor(c("1", "2", NA, "10"))))
  expect_equal(as.numeric(z), as.numeric(scale(c(1, 2, 2, 10))), tolerance = 1e-12)
  expect_error(mysterycall::mysterycall_impute_standardize(c("1", "2", "12a")), "12a")
  expect_error(mysterycall::mysterycall_impute_standardize(c("5", "5", NA)))
  expect_error(mysterycall::mysterycall_impute_standardize(c(1, Inf, 2)))
})

test_that("no model script still defines its own impute/z-score helper", {
  for (f in c(impute_sites, "scripts/sensitivity_analyses.R")) {
    src <- readLines(P(f), warn = FALSE)
    expect_false(any(grepl("median\\(.*na\\.rm.*scale\\(", src)), info = f)
    expect_false(any(grepl("^zf\\s*<-\\s*function", src)), info = f)
  }
})
