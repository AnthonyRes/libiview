# ══════════════════════════════════════════════════════════════════════════════
# data-raw/generate_synthetic.R
# Generates the synthetic demo dataset shipped in inst/extdata/.
#
# These files contain NO real participant data — every value is randomly
# fabricated. They exist so the app runs out-of-the-box in "demo" mode after a
# fresh clone (see config.yml). Re-run this script to regenerate them:
#
#   Rscript data-raw/generate_synthetic.R
#
# The synthetic columns deliberately match the real data contract documented in
# R/data_load.R so that FIELD_LABELS, SCALE_BINS, and the CNB metadata in
# config.R / utils_cnb.R all work unchanged.
# ══════════════════════════════════════════════════════════════════════════════

set.seed(20260616)

out_dir <- file.path("inst", "extdata")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

n <- 200L
ids <- sprintf("SUBJ%04d", seq_len(n))

# Helper: sample a categorical column with optional NA rate
pick <- function(values, size = n, na_rate = 0) {
  out <- sample(values, size, replace = TRUE)
  if (na_rate > 0) out[runif(size) < na_rate] <- NA
  out
}

# ── 1. Demographics / survey ──────────────────────────────────────────────────
survey <- data.frame(
  subject_id              = ids,
  age_years               = round(rnorm(n, mean = 30, sd = 11), 1),
  sex                     = pick(c("Male", "Female"), na_rate = 0.02),
  completer               = sample(c("Completer", "Non-completer"), n,
                                   replace = TRUE, prob = c(0.65, 0.35)),
  dem_race                = pick(c("White", "Black", "Asian",
                                   "More than one race",
                                   "American Indian/Alaskan Native"),
                                 na_rate = 0.05),
  dem_ethnicity           = pick(c("Hispanic or Latino",
                                   "Not Hispanic or Latino"), na_rate = 0.05),
  dem_edu                 = pick(c("High school", "Some college",
                                   "Bachelor's degree", "Graduate degree"),
                                 na_rate = 0.05),
  ses_sr_martial          = pick(c("Single", "Married", "Divorced"), na_rate = 0.05),
  ses_sr_living           = pick(c("Own home", "Rent", "With family"), na_rate = 0.05),
  ses_sr_income_household = pick(c("<$25k", "$25k-$50k", "$50k-$100k", ">$100k"),
                                 na_rate = 0.08),
  ses_sr_income_src       = pick(c("Employment", "Family", "Benefits"), na_rate = 0.08),
  ses_sr_property         = pick(c("Yes", "No"), na_rate = 0.05),
  ses_sr_residents        = pick(as.character(1:6), na_rate = 0.05),
  goassessDxpmr7          = pick(c("TD", "ADHD", "Anxiety", "Other"), na_rate = 0.1),
  outcome                 = pick(c("Enrolled", "Declined", "No contact"), na_rate = 0.0),
  stringsAsFactors        = FALSE
)
# Keep ages in a sensible adult range
survey$age_years <- pmin(pmax(survey$age_years, 18), 65)

# ── 2. Scored scales (long) ───────────────────────────────────────────────────
# Only "Completer" participants have scale data, mirroring the real pipeline.
completers <- survey$subject_id[survey$completer == "Completer"]

mk_scale <- function(scale_name, score_fn) {
  data.frame(
    subject_id = completers,
    scale_name = scale_name,
    score      = score_fn(length(completers)),
    stringsAsFactors = FALSE
  )
}

scored <- rbind(
  mk_scale("GAD-7",  function(k) pmin(pmax(round(rnorm(k, 7,  5)), 0), 21)),
  mk_scale("PHQ-9",  function(k) pmin(pmax(round(rnorm(k, 9,  6)), 0), 27)),
  mk_scale("PSS-10", function(k) pmin(pmax(round(rnorm(k, 18, 7)), 0), 40)),
  mk_scale("PRIME-SR Threshold",
           function(k) rbinom(k, 1, 0.25))
)

# ── 3. CNB z-scores (wide) ────────────────────────────────────────────────────
# 12 tests with accuracy (_z), 14 tests with speed (_s_z). ~N(0, 1).
# A subset of participants have CNB data.
cnb_ids <- sample(survey$subject_id, size = 160)

acc_tests   <- c("abf","att","wm","vmem","fmem","smem","lan","nvr","spa","eid","edi","adi")
speed_tests <- c(acc_tests, "mot", "sm")

cnb <- data.frame(subject_id = cnb_ids, stringsAsFactors = FALSE)
for (t in acc_tests)   cnb[[paste0(t, "_z")]]   <- round(rnorm(length(cnb_ids)), 3)
for (t in speed_tests) cnb[[paste0(t, "_s_z")]] <- round(rnorm(length(cnb_ids)), 3)
# Sprinkle some missingness so the "hide NA / complete cases" toggles do something
for (col in setdiff(names(cnb), "subject_id")) {
  cnb[[col]][runif(nrow(cnb)) < 0.05] <- NA
}

# ── Write ─────────────────────────────────────────────────────────────────────
write.csv(survey, file.path(out_dir, "demo_survey.csv"), row.names = FALSE, na = "")
write.csv(scored, file.path(out_dir, "demo_scored.csv"), row.names = FALSE, na = "")
write.csv(cnb,    file.path(out_dir, "demo_cnb.csv"),    row.names = FALSE, na = "")

message("Wrote synthetic demo data to ", normalizePath(out_dir))
message("  demo_survey.csv : ", nrow(survey), " rows")
message("  demo_scored.csv : ", nrow(scored), " rows")
message("  demo_cnb.csv    : ", nrow(cnb),    " rows")
