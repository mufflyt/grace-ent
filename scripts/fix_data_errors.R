#!/usr/bin/env Rscript
# =============================================================================
# Correct known data-entry errors in the enriched call log.
#
# Wrong-year appointment dates: an appointment more than a year from the modal
# appointment date is a keying error (record 470: appointment_date = 2029-07-28
# for a 2026-06-23 call -> 774 business days). The true date is unverified, so
# the wait time is set to missing (the record stays offered for the ACCESS
# model but is excluded from the TIMELINESS model). If REDCap yields the true
# appointment date, restore it here.
#
# Detection is by rule (mysterycall_flag_date_outliers), not by record ID; on
# the pre-correction file the rule flags record 470 and nothing else
# (tests/testthat/test-package-helpers-adversarial.R pins this).
#
# Record 470 alone inflated the wait-time SD from ~24 to ~43 days.
# Idempotent.
# =============================================================================

fix_wrong_year_waits <- function(d) {
  appt <- as.Date(ifelse(d$appointment_date == "", NA, d$appointment_date))
  flagged <- suppressMessages(mysterycall::mysterycall_flag_date_outliers(
    data.frame(appt = appt), "appt", tolerance_days = 365L
  ))$date_flag %in% TRUE
  bad <- flagged & !is.na(d$wait_days_business) & d$wait_days_business != ""
  d$wait_days_business[bad] <- ""     # exclude from timeliness (kept as offered for access)
  attr(d, "fixed_ids") <- d$record_id[bad]
  d
}

if (!isTRUE(getOption("grace_ent.define_only"))) {  # tests source the function only
  f <- "data/processed/ent_phase2_enriched.csv"
  d <- fix_wrong_year_waits(read.csv(f, colClasses = "character"))
  ids <- attr(d, "fixed_ids")
  if (length(ids)) {
    cat(sprintf("Wrong-year appointment date (>365 days from modal date): record(s) %s; wait set to NA.\n",
                paste(ids, collapse = ", ")))
    attr(d, "fixed_ids") <- NULL
    write.csv(d, f, row.names = FALSE, na = "")
  } else {
    cat("No wrong-year appointment waits found (already corrected).\n")
  }
}
