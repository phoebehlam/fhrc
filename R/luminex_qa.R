# Luminex cell-culture quality assurance ---------------------------------------
#
# luminex_qa()          runs every check and returns a "luminex_qa" object
# luminex_contrasts()   the "A should be higher than B" comparisons
# luminex_dose_series() the inhibitor dose series (cortisol, IL-10)
# luminex_qa_report()   (see luminex_qa_report.R) renders the HTML report


#' Expected stimulation / inhibition comparisons for Luminex QA
#'
#' Each row is one check: within a participant, the `higher` well should have
#' more cytokine than the `lower` well. A stimulated well is flagged when US
#' reads higher; an inhibitor well (cortisol, IL-10) is flagged when it reads
#' above the LPS well (see `inhibitor_cytokines` in [luminex_qa()]).
#' `tier = "sensitive"` marks the low-dose checks (crt_6.5,
#' crt_7, the lowest IL-10 dose), where noise alone often produces small
#' reversals; these are kept out of the summary and listed separately
#' (`qa$low_dose`, the "Just in case" section of the report).
#'
#' Condition names must match the condition part of the sample id exactly
#' (lower case), e.g. `MHS_1000_V1_crt_5.5` -> `crt_5.5`.
#'
#' @param hsp60,r848 Does the study have HSP60 / R848 wells? Default `TRUE`.
#' @param il10 Does the study have IL-10 wells (`il10_.02`, `il10_.1`,
#'   `il10_.5`)? Default `FALSE`.
#' @param cort Number of cortisol doses: `4` (default; crt_5.5, crt_6, crt_6.5,
#'   crt_7) or `3` (crt_5.5, crt_6, crt_6.5).
#' @return A data frame with columns `higher`, `lower`, `tier`, `test`.
#' @examples
#' luminex_contrasts()
#' luminex_contrasts(il10 = TRUE)
#' @export
luminex_contrasts <- function(hsp60 = TRUE, r848 = TRUE, il10 = FALSE, cort = 4) {
  cort <- .lqa_check_cort(cort)
  out <- data.frame(
    higher = c("hsp60", "r848", "lps", "lps",     "lps",   "lps",       "lps"),
    lower  = c("us",    "us",   "us",  "crt_5.5", "crt_6", "crt_6.5",   "crt_7"),
    tier   = c("core",  "core", "core", "core",   "core",  "sensitive", "sensitive"),
    stringsAsFactors = FALSE
  )
  if (!isTRUE(hsp60)) out <- out[out$higher != "hsp60", ]
  if (!isTRUE(r848)) out <- out[out$higher != "r848", ]
  if (cort == 3) out <- out[out$lower != "crt_7", ]
  if (isTRUE(il10)) {
    out <- rbind(out, data.frame(
      higher = "lps", lower = c("il10_.5", "il10_.1", "il10_.02"),
      tier = c("core", "core", "sensitive"), stringsAsFactors = FALSE))
  }
  out$test <- .lqa_test_label(out$lower, out$higher)
  rownames(out) <- NULL
  out
}

# "us > lps", "crt_5.5 > lps"
.lqa_test_label <- function(lower, higher) paste0(lower, " > ", higher)

# label for an lps well that is barely above us
.lqa_low_lps_label <- "low lps response"

# lps - us per participant and cytokine (negatives set to 0 first), and the
# sample's median of it; `flag` when lps is at or above us but lps - us is
# below `pct`% of that median. Participants with lps below us are left to "us > lps".
.lqa_low_lps <- function(vals, pct = 10, us_zero = character(0), median = NULL) {
  empty <- data.frame(id_num = character(0), analyte = character(0), lps = numeric(0), us = numeric(0),
                      diff = numeric(0), median = numeric(0), flag = logical(0), stringsAsFactors = FALSE)
  if (is.null(pct) || is.na(pct) || !all(c("lps", "us") %in% vals$condition)) return(empty)
  key <- paste(vals$id_num, vals$condition, vals$analyte)
  g <- unique(vals[, c("id_num", "analyte")])
  lps <- pmax(vals$value[match(paste(g$id_num, "lps", g$analyte), key)], 0)
  us <- pmax(vals$value[match(paste(g$id_num, "us", g$analyte), key)], 0)
  us[g$id_num %in% us_zero] <- 0
  d <- data.frame(id_num = g$id_num, analyte = g$analyte, lps = lps, us = us, diff = lps - us,
                  stringsAsFactors = FALSE)
  if (is.null(median)) median <- tapply(d$diff, d$analyte, stats::median, na.rm = TRUE)
  d$median <- as.numeric(median[d$analyte])
  d$flag <- !is.na(d$diff) & !is.na(d$median) & d$diff >= 0 & d$diff < pct / 100 * d$median
  d
}

# "il1b, il6 (lps \u2212 us: il1b 6, il6 41; sample median: il1b 212, il6 3,690)"
.lqa_low_lps_text <- function(d) {
  n <- function(x) format(round(x), big.mark = ",", trim = TRUE)
  paste0(paste(d$analyte, collapse = ", "), " (lps \u2212 us: ", paste(d$analyte, n(d$diff), collapse = ", "),
         "; sample median: ", paste(d$analyte, n(d$median), collapse = ", "), ")")
}


#' Inhibitor dose series for Luminex QA
#'
#' Describes each inhibitor's wells so the report can check that cytokine
#' goes down as the dose goes up. `doses` is a named vector: names are the
#' condition labels, values are log10 concentrations (larger = more inhibitor).
#' `reference` is the stimulated-only well the inhibitor is added to.
#'
#' Cortisol labels are -log10 molar, so `crt_5.5` (10^-5.5 M) is the highest
#' dose. IL-10 labels are the concentration, so `il10_.5` is the highest dose.
#'
#' @param il10 Include the IL-10 series? Default `FALSE`.
#' @param cort Number of cortisol doses: `4` (default; crt_5.5 to crt_7) or `3`
#'   (crt_5.5, crt_6, crt_6.5).
#' @return A named list; each element has `reference`, `doses`, `unit`.
#' @examples
#' luminex_dose_series(il10 = TRUE)
#' @export
luminex_dose_series <- function(il10 = FALSE, cort = 4) {
  cort <- .lqa_check_cort(cort)
  out <- list(
    cortisol = list(reference = "lps",
                    doses = c(crt_7 = -7, crt_6.5 = -6.5, crt_6 = -6, crt_5.5 = -5.5),
                    unit = "log10 M")
  )
  if (cort == 3) out$cortisol$doses <- out$cortisol$doses[names(out$cortisol$doses) != "crt_7"]
  if (isTRUE(il10)) {
    out$il10 <- list(reference = "lps",
                     doses = c(il10_.02 = log10(0.02), il10_.1 = log10(0.1), il10_.5 = log10(0.5)),
                     unit = "log10 concentration")
  }
  out
}


#' Run Luminex cell-culture quality assurance checks
#'
#' Reads a master sheet (the "for master" or "final master" tab produced by
#' [luminex()]) and runs every QA check, returning the results as tables.
#' Nothing is written to disk; pass the result to [luminex_qa_report()] for
#' the HTML report, or look at the pieces directly (e.g. `qa$summary`).
#'
#' Sample ids must look like `STUDY_IDNUM_VISIT_condition`, e.g.
#' `MHS_1000_V1_crt_5.5` or `OTR_101_V3_il10_.1`: study letters, a 3- or
#' 4-digit id number, `V` plus the visit number, then the condition.
#' This is the pre-repeats QA: run it on the "for master" tab before any
#' repeats are done. If rows ending in `_repeat`, `_repeat2`, ... or
#' `_rerun`, or `_interassay` are present they are set aside and only the original run is
#' checked.
#'
#' @param data Path to the master `.xlsx`, or a data frame already read in.
#' @param sheet Sheet name when `data` is a path (default `"for master"`).
#' @param hsp60,r848 Does the study have HSP60 / R848 wells? Default `TRUE`.
#' @param il10 Does the study have IL-10 wells? Default `FALSE`.
#' @param cort Number of cortisol doses: `4` (default; crt_5.5, crt_6, crt_6.5,
#'   crt_7) or `3` (crt_5.5, crt_6, crt_6.5; any crt_7 rows are set aside).
#' @param analytes Cytokines to check. Default: detected from the
#'   `*_avg_mfi` columns.
#' @param contrasts,dose_series Advanced: replace the default checks
#'   (see [luminex_contrasts()], [luminex_dose_series()]). When given, these
#'   override `hsp60`, `r848` and `il10`.
#' @param expected_ids Optional vector of participant id numbers that should
#'   be present (e.g. everyone with a blood draw). Any not found are listed.
#' @param measure Which value to compare: `"avg_mfi"` (default) or
#'   `"avg_conc"`.
#' @param cv_threshold Replicate MFI CV (\%) above which a well is noted as
#'   high CV in the flag details (default 10).
#' @param tolerance Percent. A comparison is flagged only when the expected
#'   higher well is more than `tolerance`\% below the other. Default 0 (any
#'   reversal), matching the original script.
#' @param inhibitor_cytokines A cortisol or IL-10 well is tagged when it reads
#'   above the LPS well in at least this many cytokines (default 2). Cytokines
#'   where LPS is below US are skipped (that is "us > lps").
#' @param low_lps "low lps response": the LPS well is tagged when LPS minus US
#'   is below this percent of the sample's median LPS minus US, in any
#'   cytokine (default 10). `NULL` to skip.
#' @param dip_size In the dose-response check (values as ln(MFI + 1)), a well
#'   is listed as a dip or spike when it is more than this many units below or
#'   above BOTH neighbouring doses (default 1, i.e. under about 37\% / over
#'   about 2.7x of both neighbours) in at least `dip_cytokines` cytokines.
#' @param dip_cytokines Number of cytokines a dip or spike must show up in
#'   (default 2).
#' @param plate_run A plate is listed when at least this many participants next
#'   to each other on it (in id order) have the same problem (default 3).
#' @param userinput_ids Participants to draw in green in the "by comparison"
#'   and dose-response charts, so the team can look at them, e.g.
#'   `c("1066_V1", "1139")` (an id without a visit picks every visit). Only
#'   changes the charts.
#' @param userinput_high_cutoff Cutoffs for a "user-input high values" section:
#'   one number for every cytokine (`30000`), or one per cytokine
#'   (`c(il6 = 30000, tnfa = 20000)`). Wells above the cutoff are listed.
#' @param userinput_high_unit Units of the cutoffs: `"mfi"` (average MFI,
#'   default) or `"conc"` (average concentration; text such as "OOR >" counts
#'   as above).
#' @param no_cv Set `TRUE` when the sheet has no CV columns (or they should
#'   not be used): the cv% columns are left out of the report.
#' @param highlight,high,high_unit Older names for the three arguments above;
#'   still accepted.
#' @param study,visit Labels for the report. Default: taken from the ids.
#' @return An object of class `luminex_qa` (a list of data frames).
#' @examples
#' f <- tempfile(fileext = ".xlsx")
#' luminex_example(f)
#' qa <- luminex_qa(f, il10 = TRUE)
#' qa
#' head(qa$summary)
#' @export
luminex_qa <- function(data,
                       sheet = "for master",
                       hsp60 = TRUE,
                       r848 = TRUE,
                       il10 = FALSE,
                       cort = 4,
                       analytes = NULL,
                       contrasts = NULL,
                       dose_series = NULL,
                       expected_ids = NULL,
                       measure = "avg_mfi",
                       cv_threshold = 10,
                       tolerance = 0,
                       inhibitor_cytokines = 2,
                       low_lps = 10,
                       dip_size = 1,
                       dip_cytokines = 2,
                       plate_run = 3,
                       userinput_ids = NULL,
                       userinput_high_cutoff = NULL,
                       userinput_high_unit = "mfi",
                       no_cv = FALSE,
                       highlight = NULL,
                       high = NULL,
                       high_unit = NULL,
                       study = NULL,
                       visit = NULL) {

  cort <- .lqa_check_cort(cort)
  if (is.null(contrasts)) contrasts <- luminex_contrasts(hsp60 = hsp60, r848 = r848, il10 = il10, cort = cort)
  if (!"tier" %in% names(contrasts)) contrasts$tier <- "core"
  if (!"test" %in% names(contrasts)) contrasts$test <- .lqa_test_label(contrasts$lower, contrasts$higher)
  if (is.null(dose_series)) dose_series <- luminex_dose_series(il10 = il10, cort = cort)

  source_label <- if (is.character(data)) basename(data) else "data frame"
  if (is.character(data)) {
    if (!file.exists(data)) stop("File not found: ", data, call. = FALSE)
    raw <- openxlsx::read.xlsx(data, sheet = sheet)
  } else {
    raw <- as.data.frame(data, stringsAsFactors = FALSE)
    sheet <- NA_character_
  }
  raw <- .lqa_id_col(raw)
  if (!"id" %in% names(raw)) stop("The sheet needs an `id` column.", call. = FALSE)
  raw <- raw[!is.na(raw$id) & trimws(raw$id) != "", , drop = FALSE]
  raw$id <- trimws(as.character(raw$id))
  raw$.row <- seq_len(nrow(raw)) + 1   # excel row number (header is row 1)
  if (!"plate" %in% names(raw)) raw$plate <- NA_character_

  if (is.null(analytes)) {
    analytes <- sub("_avg_mfi$", "", grep("_avg_mfi$", names(raw), value = TRUE))
  }
  if (length(analytes) == 0) stop("No `*_avg_mfi` columns found.", call. = FALSE)
  miss_cols <- setdiff(paste0(analytes, "_", measure), names(raw))
  if (length(miss_cols)) stop("Missing columns: ", paste(miss_cols, collapse = ", "), call. = FALSE)

  # ---- parse ids ------------------------------------------------------------
  ids <- .lqa_parse_ids(raw$id)
  raw <- cbind(raw, ids[, c("study", "id_num", "visit", "condition", "round", "parsed")])

  unparsed <- raw[!raw$parsed, c(".row", "id", "plate")]
  names(unparsed)[1] <- "excel_row"
  raw <- raw[raw$parsed, , drop = FALSE]

  # ---- wells switched off (e.g. il10 = FALSE) but present in the file ---------
  off <- character(0)
  if (!isTRUE(hsp60)) off <- c(off, "hsp60")
  if (!isTRUE(r848)) off <- c(off, "r848")
  if (cort == 3) off <- c(off, "crt_7")
  is_off <- raw$condition %in% off | (!isTRUE(il10) & grepl("^il10", raw$condition))
  switched_off <- if (any(is_off)) sort(unique(raw$condition[is_off])) else character(0)
  raw <- raw[!is_off, , drop = FALSE]

  visits <- sort(unique(raw$visit))
  if (length(visits) > 1) raw$id_num <- paste0(raw$id_num, "_", raw$visit)
  if (is.null(study)) study <- .lqa_mode(raw$study)
  if (is.null(visit)) visit <- paste(visits, collapse = " & ")

  # ---- long format ----------------------------------------------------------
  long <- .lqa_long(raw, analytes, measure)
  if (isTRUE(no_cv)) long$cv <- NA_real_
  orig <- long[long$round == "original", , drop = FALSE]
  extra <- unique(raw[raw$round != "original", c(".row", "id", "id_num", "condition", "round", "plate")])
  names(extra)[1] <- "excel_row"

  # ---- which conditions to expect -------------------------------------------
  configured <- unique(c(contrasts$higher, contrasts$lower,
                         unlist(lapply(dose_series, function(s) c(s$reference, names(s$doses))))))
  seen <- unique(orig$condition)
  expected_conditions <- intersect(configured, seen)
  never_seen <- setdiff(configured, seen)
  contrasts <- contrasts[contrasts$higher %in% expected_conditions &
                           contrasts$lower %in% expected_conditions, , drop = FALSE]
  dose_series <- Filter(function(s) sum(names(s$doses) %in% seen) >= 2 && s$reference %in% seen,
                        dose_series)
  for (nm in names(dose_series)) {
    dose_series[[nm]]$doses <- dose_series[[nm]]$doses[names(dose_series[[nm]]$doses) %in% seen]
  }

  # ---- checks -----------------------------------------------------------------
  integrity <- .lqa_integrity(raw, expected_conditions, unparsed, study, visit)
  # one value per participant x condition x analyte (first original row)
  vals <- orig[!duplicated(orig[, c("id_num", "condition", "analyte")]), , drop = FALSE]
  missing <- .lqa_missing(vals, expected_conditions, analytes, expected_ids)
  cmp <- .lqa_contrasts(vals, contrasts, tolerance, cv_threshold, extra, inhibitor_cytokines)
  low_lps_tab <- .lqa_low_lps(vals, low_lps)
  pl0 <- unique(vals[, c("id_num", "plate")]); pl0 <- pl0[!duplicated(pl0$id_num), ]
  low_lps_tab$plate <- pl0$plate[match(low_lps_tab$id_num, pl0$id_num)]
  dose_all <- .lqa_dose(vals, dose_series, dip_size, dip_cytokines)
  dose <- dose_all$summary

  out <- list(
    settings = list(source = source_label, sheet = sheet, study = study, visit = visit,
                    hsp60 = hsp60, r848 = r848, il10 = il10, cort = cort,
                    analytes = analytes, measure = measure, cv_threshold = cv_threshold,
                    tolerance = tolerance, inhibitor_cytokines = inhibitor_cytokines, low_lps = low_lps,
                    dip_size = dip_size,
                    dip_cytokines = dip_cytokines, plate_run = plate_run,
                    contrasts = contrasts, dose_series = dose_series,
                    expected_conditions = expected_conditions, never_seen = never_seen,
                    switched_off = switched_off, expected_ids = expected_ids, run_at = Sys.time(),
                    fhrc_version = as.character(tryCatch(utils::packageVersion("fhrc"),
                                                         error = function(e) "dev"))),
    counts = list(rows = nrow(raw) + nrow(unparsed) + sum(is_off),
                  participants = length(unique(raw$id_num)),
                  plates = length(unique(stats::na.omit(raw$plate))), extra_rows = nrow(extra)),
    data = raw, long = orig, values = vals, extra_rows = extra,
    integrity = integrity, missing = missing,
    contrasts = cmp, low_lps = low_lps_tab, dose = dose, dose_points = dose_all$points, dose_issues = .lqa_dose_issues(dose)
  )
  out$summary <- .lqa_summary(out)
  out$low_dose <- .lqa_low_dose(out)
  out$plates <- .lqa_plate_runs(out, plate_run)
  if (is.null(userinput_ids)) userinput_ids <- highlight
  if (is.null(userinput_high_cutoff)) userinput_high_cutoff <- high
  if (!is.null(high_unit)) userinput_high_unit <- high_unit
  hl <- .lqa_highlight(userinput_ids, unique(vals$id_num))
  out$settings$highlight <- hl$keys
  out$settings$no_cv <- isTRUE(no_cv)
  out$settings$highlight_not_found <- hl$not_found
  out$high <- .lqa_high(vals, userinput_high_cutoff, userinput_high_unit, analytes, expected_conditions)
  class(out) <- c("luminex_qa", "list")
  out
}


#' @export
print.luminex_qa <- function(x, ...) {
  s <- x$settings
  cat("f h r c | luminex pre-repeats qa -", s$study, s$visit, "\n")
  cat("  source:      ", s$source, if (!is.na(s$sheet)) paste0("[", s$sheet, "]"), "\n")
  cat("  participants:", x$counts$participants, " rows:", x$counts$rows,
      " plates:", x$counts$plates, " repeat/interassay rows set aside:", x$counts$extra_rows, "\n")
  sm <- x$summary
  if (nrow(sm) == 0) {
    cat("  no problems found.\n")
  } else {
    cat("  problems listed:", nrow(sm), " participants involved:",
        length(unique(sm$participant[grepl("^[0-9]+$", sm$participant)])), "\n")
  }
  cat("  see qa$summary, or run luminex_qa_report(qa) for the full report.\n")
  invisible(x)
}


# ---- internal helpers ----------------------------------------------------------

.lqa_mode <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  names(sort(table(x), decreasing = TRUE))[1]
}

.lqa_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

# distance from the cohort median in robust SD units; NA where it cannot be computed
# (non-finite values, e.g. a ratio over a US well of 0, or no spread in the cohort)
.lqa_robust_z <- function(x) {
  ok <- is.finite(x)
  out <- rep(NA_real_, length(x))
  if (sum(ok) < 3) return(out)
  s <- stats::mad(x[ok]); if (!is.finite(s) || s == 0) s <- stats::sd(x[ok])
  if (!is.finite(s) || s == 0) return(out)
  out[ok] <- (x[ok] - stats::median(x[ok])) / s
  out
}

.lqa_parse_ids <- function(id) {
  pat <- "^([A-Za-z]+)_([0-9]{3,6})_([Vv][0-9]+)_(.+?)(?:_((?i)repeat[0-9]*|rerun[0-9]*|interassay))?$"
  m <- regmatches(id, regexec(pat, id, perl = TRUE))
  ok <- lengths(m) == 6
  get <- function(k) vapply(seq_along(m), function(i) if (ok[i]) m[[i]][k] else NA_character_, "")
  rnd <- tolower(get(6))
  rnd[ok & (is.na(rnd) | rnd == "")] <- "original"
  data.frame(study = get(2), id_num = get(3), visit = toupper(get(4)),
             condition = tolower(trimws(get(5))), round = rnd, parsed = ok,
             stringsAsFactors = FALSE)
}

.lqa_long <- function(raw, analytes, measure) {
  pieces <- lapply(analytes, function(a) {
    col <- function(suffix) {
      nm <- paste0(a, suffix)
      if (nm %in% names(raw)) raw[[nm]] else rep(NA, nrow(raw))
    }
    conc_raw <- as.character(col("_avg_conc"))
    data.frame(
      excel_row = raw$.row, id = raw$id, id_num = raw$id_num, condition = raw$condition,
      round = raw$round, plate = as.character(raw$plate), analyte = a,
      value = .lqa_num(col(paste0("_", measure))),
      mfi = .lqa_num(col("_avg_mfi")),
      rep1 = .lqa_num(col("_1_mfi")), rep2 = .lqa_num(col("_2_mfi")),
      cv = .lqa_num(col("_mfi_cv")),
      conc_raw = conc_raw, conc = .lqa_num(conc_raw),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, pieces)
}

.lqa_integrity <- function(raw, expected_conditions, unparsed, study, visit) {
  orig <- raw[raw$round == "original", , drop = FALSE]
  key <- paste(orig$id_num, orig$condition)
  dup_keys <- unique(key[duplicated(key)])
  duplicates <- orig[key %in% dup_keys, c(".row", "id", "id_num", "condition", "plate")]
  names(duplicates)[1] <- "excel_row"
  duplicates <- duplicates[order(duplicates$id_num, duplicates$condition), , drop = FALSE]
  if (nrow(duplicates)) {
    num_cols <- grep("_avg_mfi$", names(orig), value = TRUE)
    sig <- apply(orig[key %in% dup_keys, num_cols, drop = FALSE], 1, paste, collapse = "|")
    k2 <- key[key %in% dup_keys]
    duplicates$identical_values <- stats::ave(sig, k2, FUN = function(s) length(unique(s)) == 1)
    duplicates$identical_values <- duplicates$identical_values == "TRUE"
  }

  unexpected <- raw[!raw$condition %in% expected_conditions, c(".row", "id", "id_num", "condition", "plate")]
  names(unexpected)[1] <- "excel_row"

  vm <- raw[raw$study != study, c(".row", "id", "id_num", "study", "visit", "plate")]
  names(vm)[1] <- "excel_row"

  list(unparsed = unparsed, duplicates = duplicates, unexpected = unexpected, label_mismatch = vm)
}

.lqa_missing <- function(vals, expected_conditions, analytes, expected_ids) {
  people <- sort(unique(vals$id_num))
  out <- list()
  have <- unique(vals[, c("id_num", "condition")])
  for (p in people) {
    got <- have$condition[have$id_num == p]
    lack <- setdiff(expected_conditions, got)
    if (length(lack)) out[[length(out) + 1]] <- data.frame(
      id_num = p, condition = lack, analyte = "all", issue = "condition missing",
      stringsAsFactors = FALSE)
  }
  na <- vals[is.na(vals$value) & vals$condition %in% expected_conditions, ]
  if (nrow(na)) out[[length(out) + 1]] <- data.frame(
    id_num = na$id_num, condition = na$condition, analyte = na$analyte,
    issue = "value missing", stringsAsFactors = FALSE)
  if (!is.null(expected_ids)) {
    exp_ids <- as.character(expected_ids)
    people_num <- sub("_.*$", "", people)
    notfound <- setdiff(exp_ids, people_num)
    if (length(notfound)) out[[length(out) + 1]] <- data.frame(
      id_num = notfound, condition = "all", analyte = "all",
      issue = "expected participant not in data", stringsAsFactors = FALSE)
    extra <- people[!people_num %in% exp_ids]
    if (length(extra)) out[[length(out) + 1]] <- data.frame(
      id_num = extra, condition = "all", analyte = "all",
      issue = "in data but not in expected_ids", stringsAsFactors = FALSE)
  }
  res <- if (length(out)) do.call(rbind, out) else
    data.frame(id_num = character(0), condition = character(0), analyte = character(0),
               issue = character(0), stringsAsFactors = FALSE)
  res[order(.lqa_idnum(res$id_num), res$id_num, res$condition), , drop = FALSE]
}

# numeric part of a participant key ("1003" or "1003_V2") for sorting
.lqa_idnum <- function(x) suppressWarnings(as.numeric(sub("_.*$", "", x)))

.lqa_contrasts <- function(vals, contrasts, tolerance, cv_threshold, extra, inhibitor_cytokines = 2) {
  if (!nrow(contrasts)) return(data.frame())
  key <- paste(vals$id_num, vals$condition, vals$analyte)
  rep_key <- unique(paste(extra$id_num, extra$condition))
  people <- unique(vals[, c("id_num", "plate")])
  people <- people[!duplicated(people$id_num), ]
  res <- list()
  for (i in seq_len(nrow(contrasts))) {
    ct <- contrasts[i, ]
    for (a in unique(vals$analyte)) {
      hi <- vals[match(paste(people$id_num, ct$higher, a), key), ]
      lo <- vals[match(paste(people$id_num, ct$lower, a), key), ]
      us <- vals$value[match(paste(people$id_num, "us", a), key)]
      res[[length(res) + 1]] <- data.frame(
        id_num = people$id_num, plate = people$plate, analyte = a,
        test = ct$test, higher = ct$higher, lower = ct$lower, tier = ct$tier,
        higher_value = hi$value, lower_value = lo$value, us_value = us,
        higher_cv = hi$cv, lower_cv = lo$cv, stringsAsFactors = FALSE)
    }
  }
  d <- do.call(rbind, res)
  d$diff <- d$higher_value - d$lower_value
  d$ratio <- d$higher_value / d$lower_value
  d$reversal_pct <- ifelse(d$diff < 0, 100 * (d$lower_value - d$higher_value) / d$lower_value, 0)
  d$flag <- !is.na(d$diff) & d$higher_value < d$lower_value * (1 - tolerance / 100)
  # inhibitor wells (cortisol, IL-10 vs LPS): skip cytokines where LPS is below US
  # ("us > lps"), and tag only when the well is above LPS in enough cytokines
  inh <- d$lower != "us"
  d$flag[inh & !is.na(d$us_value) & d$higher_value < d$us_value] <- FALSE
  need <- min(inhibitor_cytokines, length(unique(vals$analyte)))
  n_cyt <- stats::ave(as.numeric(d$flag), d$id_num, d$test, FUN = sum)
  d$flag[inh & n_cyt < need] <- FALSE
  noise <- pmax(d$higher_cv, d$lower_cv, na.rm = TRUE)
  d$within_noise <- d$flag & !is.na(noise) & d$reversal_pct <= noise
  d$high_cv <- (!is.na(d$higher_cv) & d$higher_cv > cv_threshold) |
    (!is.na(d$lower_cv) & d$lower_cv > cv_threshold)
  d$repeat_exists <- paste(d$id_num, d$higher) %in% rep_key | paste(d$id_num, d$lower) %in% rep_key
  d[order(d$test, d$analyte, d$id_num), , drop = FALSE]
}

# Dose-response points: ln(MFI + 1) with values below 0 set to 0; dose 0 = the
# reference (LPS-only) well, then 1, 2, ... from the lowest to the highest dose.
.lqa_dose_points <- function(vals, dose_series) {
  if (!length(dose_series)) return(data.frame())
  key <- paste(vals$id_num, vals$condition, vals$analyte)
  people <- unique(vals$id_num)
  out <- list()
  for (nm in names(dose_series)) {
    s <- dose_series[[nm]]
    conds <- c(s$reference, names(sort(s$doses)))
    for (a in unique(vals$analyte)) {
      for (k in seq_along(conds)) {
        raw <- vals$value[match(paste(people, conds[k], a), key)]
        out[[length(out) + 1]] <- data.frame(id_num = people, series = nm, analyte = a, step = k - 1,
                                             condition = conds[k], score = log(pmax(raw, 0) + 1),
                                             stringsAsFactors = FALSE)
      }
    }
  }
  do.call(rbind, out)
}

# one line of text per participant x series with a dip or spike, e.g. "dip at crt_7 (il1b, il6, tnfa)"
.lqa_dose_issues <- function(ds) {
  empty <- data.frame(id_num = character(0), series = character(0), text = character(0), stringsAsFactors = FALSE)
  if (!length(ds) || !nrow(ds)) return(empty)
  out <- list()
  for (p in unique(ds$id_num[ds$issue])) {
    for (nm in unique(ds$series[ds$id_num == p & ds$issue])) {
      od <- ds[ds$id_num == p & ds$series == nm & ds$odd != "", ]
      ev <- unlist(strsplit(od$odd, ", "))
      an_of <- rep(od$analyte, lengths(strsplit(od$odd, ", ")))
      parts <- vapply(unique(ev), function(e) paste0(e, " (", paste(an_of[ev == e], collapse = ", "), ")"), "")
      out[[length(out) + 1]] <- data.frame(id_num = p, series = nm, text = paste(parts, collapse = "; "),
                                           stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(empty)
  do.call(rbind, out)
}

# A dip (spike) is one well more than `dip_size` below (above) BOTH neighbouring
# doses on the ln(MFI + 1) scale; it is kept only when the same well dips (spikes)
# in at least `dip_cytokines` cytokines.
.lqa_dose <- function(vals, dose_series, dip_size = 1, dip_cytokines = 2) {
  pts <- .lqa_dose_points(vals, dose_series)
  if (!nrow(pts)) return(list(points = pts, summary = data.frame()))
  plate <- unique(vals[, c("id_num", "plate")]); plate <- plate[!duplicated(plate$id_num), ]
  grp <- split(pts, list(pts$id_num, pts$series, pts$analyte), drop = TRUE)
  res <- lapply(grp, function(g) {
    g <- g[order(g$step), ]
    sc <- g$score
    ok <- !is.na(sc)
    slope <- if (sum(ok) >= 3) {
      x <- g$step[ok]; y <- sc[ok]
      sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)
    } else NA_real_
    odd <- character(0)
    if (length(sc) >= 3) for (k in 2:(length(sc) - 1)) {
      if (anyNA(sc[c(k - 1, k, k + 1)])) next
      if (sc[k] < sc[k - 1] - dip_size && sc[k] < sc[k + 1] - dip_size) odd <- c(odd, paste0("dip at ", g$condition[k]))
      if (sc[k] > sc[k - 1] + dip_size && sc[k] > sc[k + 1] + dip_size) odd <- c(odd, paste0("spike at ", g$condition[k]))
    }
    data.frame(id_num = g$id_num[1], series = g$series[1], analyte = g$analyte[1],
               n_doses = sum(ok), slope = slope, odd = paste(odd, collapse = ", "),
               stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, res)
  rownames(d) <- NULL
  # keep a dip / spike only when it shows up in enough cytokines
  need <- min(dip_cytokines, length(unique(pts$analyte)))
  ev <- strsplit(d$odd, ", ")
  ev_key <- paste(rep(d$id_num, lengths(ev)), rep(d$series, lengths(ev)), unlist(ev), sep = "\r")
  n_an <- table(ev_key)
  d$odd <- vapply(seq_len(nrow(d)), function(i) {
    e <- ev[[i]]
    if (!length(e)) return("")
    keep <- n_an[paste(d$id_num[i], d$series[i], e, sep = "\r")] >= need
    paste(e[keep], collapse = ", ")
  }, "")
  d$plate <- plate$plate[match(d$id_num, plate$id_num)]
  d$issue <- d$odd != ""
  list(points = pts, summary = d[order(.lqa_idnum(d$id_num), d$id_num, d$series, d$analyte), ])
}

# issue label for a comparison: "us > hsp60" stays as is; inhibitor wells are
# grouped by inhibitor, e.g. crt_5.5 > lps -> "crt > lps", il10_.1 > lps -> "il10 > lps"
.lqa_family <- function(lower, higher) {
  .lqa_test_label(ifelse(lower == "us", lower, sub("_.*$", "", lower)), higher)
}

# issues that are about the data file rather than the measured values
.lqa_file_issues <- c("set-up", "unreadable id", "duplicated data", "unknown condition",
                      "different study prefix", "missing data", "plate")

# label for dips / spikes in the dose-response
.lqa_dose_label <- "sus dose-response"

.lqa_summary <- function(x) {
  S <- x$settings
  rows <- list()
  add <- function(p, issue, detail, plate = NA_character_) {
    if (!length(p)) return(invisible())
    rows[[length(rows) + 1]] <<- data.frame(participant = as.character(p), issue = issue, detail = detail,
                                            plate = as.character(plate), stringsAsFactors = FALSE)
  }
  pl <- unique(x$long[, c("id_num", "plate")])
  plate_of <- function(ids) pl$plate[match(ids, pl$id_num)]
  # one row per participant x issue: join that participant's items with "; "
  add_joined <- function(ids, items, issues) {
    if (!length(ids)) return(invisible())
    key <- paste(ids, issues, sep = "\r")
    for (k in unique(key)) {
      w <- key == k
      add(ids[w][1], issues[w][1], paste(unique(items[w]), collapse = "; "), plate_of(ids[w][1]))
    }
  }

  # -- data entry ------------------------------------------------------------
  ig <- x$integrity
  if (nrow(ig$unparsed)) add("(row)", "unreadable id", paste0("'", ig$unparsed$id, "' (excel row ", ig$unparsed$excel_row, ")"),
                             ig$unparsed$plate)
  if (nrow(ig$duplicates)) {
    dd <- ig$duplicates[!duplicated(paste(ig$duplicates$id_num, ig$duplicates$condition)), ]
    add_joined(dd$id_num, paste0(dd$condition, " entered more than once"), rep("duplicated data", nrow(dd)))
  }
  if (nrow(ig$unexpected)) add_joined(ig$unexpected$id_num, paste0("'", ig$unexpected$condition, "'"),
                                      rep("unknown condition", nrow(ig$unexpected)))
  if (nrow(ig$label_mismatch)) add_joined(ig$label_mismatch$id_num, paste0("'", ig$label_mismatch$id, "'"),
                                          rep("different study prefix", nrow(ig$label_mismatch)))

  # -- missing ---------------------------------------------------------------
  m <- x$missing
  if (nrow(m)) {
    mi <- character(0); mt <- character(0)
    mc <- m[m$issue == "condition missing", ]
    mi <- c(mi, mc$id_num); mt <- c(mt, paste0(mc$condition, " missing"))
    mv <- m[m$issue == "value missing", ]
    if (nrow(mv)) {
      g <- stats::aggregate(analyte ~ id_num + condition, mv, function(z) paste(z, collapse = ", "))
      all_blank <- lengths(strsplit(g$analyte, ", ")) == length(S$analytes) & length(S$analytes) > 1
      mi <- c(mi, g$id_num); mt <- c(mt, paste0(g$condition, ": ", ifelse(all_blank, "all values", g$analyte), " blank"))
    }
    mo <- m[!m$issue %in% c("condition missing", "value missing"), ]
    mi <- c(mi, mo$id_num); mt <- c(mt, mo$issue)
    o <- order(.lqa_idnum(mi))
    add_joined(mi[o], mt[o], rep("missing data", length(mi)))
  }

  # -- comparisons at the regular wells (low-dose wells are listed separately) --
  cc <- x$contrasts
  bp_id <- character(0); bp_txt <- character(0); bp_issue <- character(0)
  # inhibitor wells listed from the lowest dose up (crt_6 before crt_5.5), as in the dose-response
  fam_all <- .lqa_family(S$contrasts$lower, S$contrasts$higher)
  tests_ord <- S$contrasts$test[order(match(fam_all, unique(fam_all)),
                                      ifelse(S$contrasts$lower == "us", 1, -1) * seq_along(fam_all))]
  if (nrow(cc) && any(!is.na(cc$diff))) {
    f <- cc[cc$flag & cc$tier == "core", ]
    for (p in unique(f$id_num)) {
      fp <- f[f$id_num == p, ]
      for (tt in intersect(tests_ord, fp$test)) {
        r <- fp[fp$test == tt, ]
        fam <- .lqa_family(r$lower[1], r$higher[1])
        cyt <- paste(r$analyte, collapse = ", ")
        bp_id <- c(bp_id, p); bp_issue <- c(bp_issue, fam)
        bp_txt <- c(bp_txt, if (r$lower[1] == "us") cyt else paste0(r$lower[1], " (", cyt, ")"))
      }
    }
  }
  add_joined(bp_id, bp_txt, bp_issue)

  # -- lps barely above us -----------------------------------------------------
  ll <- x$low_lps
  if (!is.null(ll) && nrow(ll) && any(ll$flag)) {
    ll <- ll[ll$flag, ]
    for (p in unique(ll$id_num)) {
      r <- ll[ll$id_num == p, ]
      r <- r[order(match(r$analyte, S$analytes)), ]
      add(p, .lqa_low_lps_label, .lqa_low_lps_text(r), plate_of(p))
    }
  }

  # -- dose response: dips and spikes ------------------------------------------
  di <- x$dose_issues
  if (length(di) && nrow(di)) add_joined(di$id_num, paste0(di$series, ": ", di$text), rep(.lqa_dose_label, nrow(di)))

  empty <- data.frame(participant = character(0), issue = character(0), detail = character(0),
                      plate = character(0), stringsAsFactors = FALSE)
  if (!length(rows)) return(empty)
  td <- do.call(rbind, rows)
  rank <- .lqa_issue_rank(td$issue, S)
  grp <- ifelse(td$participant == "(file)", 0, ifelse(td$participant %in% c("(row)", "(plate)"), 2, 1))
  td <- td[order(grp, .lqa_idnum(td$participant), td$participant, rank, td$issue), ]
  rownames(td) <- NULL
  td
}

# order of issues: data-file problems, then the checks in the order of
# luminex_contrasts() (us > hsp60, us > r848, us > lps, crt, il10), then dose-response
.lqa_issue_rank <- function(issue, S) {
  first <- c("set-up", "unreadable id", "different study prefix", "duplicated data", "unknown condition", "missing data")
  fam <- unique(.lqa_family(S$contrasts$lower, S$contrasts$higher))
  r <- ifelse(issue %in% first, match(issue, first),
              ifelse(issue %in% fam, 20 + match(issue, fam),
                     ifelse(issue == .lqa_low_lps_label, 90,
                            ifelse(issue == .lqa_dose_label, 100, 50))))
  as.numeric(r)
}

# reversals at the low-dose wells (crt_7, crt_6.5, lowest IL-10): counted and
# listed separately, "just in case"
.lqa_low_dose <- function(x) {
  cc <- x$contrasts
  empty <- data.frame(participant = character(0), test = character(0), cytokines = character(0),
                      plate = character(0), stringsAsFactors = FALSE)
  if (!nrow(cc)) return(empty)
  f <- cc[cc$flag & cc$tier == "sensitive", ]
  if (!nrow(f)) return(empty)
  f$plate[is.na(f$plate)] <- ""
  g <- stats::aggregate(analyte ~ id_num + test + plate, f, function(z) paste(z, collapse = ", "))
  rows <- data.frame(participant = g$id_num, test = g$test, cytokines = g$analyte, plate = g$plate,
                     stringsAsFactors = FALSE)
  ord <- match(rows$test, x$settings$contrasts$test); ord[is.na(ord)] <- 0
  rows <- rows[order(.lqa_idnum(rows$participant), rows$participant, ord), ]
  rownames(rows) <- NULL
  rows
}

# plates where `min_run` or more participants next to each other (in id order on
# that plate) share the same problem in their values
.lqa_plate_runs <- function(x, min_run = 3) {
  empty <- data.frame(plate = character(0), issue = character(0), n = integer(0),
                      participants = character(0), stringsAsFactors = FALSE)
  sm <- x$summary
  sm <- sm[!sm$issue %in% .lqa_file_issues & grepl("^[0-9]+(_V[0-9]+)?$", sm$participant), , drop = FALSE]
  pl <- unique(x$long[!is.na(x$long$plate) & x$long$plate != "", c("id_num", "plate")])
  if (!nrow(sm) || !nrow(pl)) return(empty)
  issues <- unique(sm$issue)
  issues <- issues[order(.lqa_issue_rank(issues, x$settings), issues)]
  out <- list()
  for (p in sort(unique(pl$plate))) {
    ids <- unique(pl$id_num[pl$plate == p])
    ids <- ids[order(.lqa_idnum(ids), ids)]
    for (iss in issues) {
      r <- rle(ids %in% sm$participant[sm$issue == iss])
      ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
      for (k in which(r$values & r$lengths >= min_run))
        out[[length(out) + 1]] <- data.frame(plate = p, issue = iss, n = r$lengths[k],
                                             participants = paste(ids[starts[k]:ends[k]], collapse = ", "),
                                             stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(empty)
  do.call(rbind, out)
}

# number of cortisol doses: 3 (crt_5.5, crt_6, crt_6.5) or 4 (plus crt_7)
.lqa_check_cort <- function(cort) {
  cort <- suppressWarnings(as.integer(cort))
  if (length(cort) != 1 || is.na(cort) || !cort %in% c(3L, 4L))
    stop("`cort` must be 3 (crt_5.5, crt_6, crt_6.5) or 4 (crt_5.5, crt_6, crt_6.5, crt_7).", call. = FALSE)
  cort
}

# the id column, whatever its case ("id", "ID", "Id")
.lqa_id_col <- function(d) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  k <- which(tolower(trimws(names(d))) == "id")
  if (length(k) && !"id" %in% names(d)) names(d)[k[1]] <- "id"
  d
}

# participants to draw in green: "1066_V1", "MHS_1066_V1", or "1066" (every visit)
.lqa_highlight <- function(highlight, keys) {
  out <- list(keys = character(0), not_found = character(0))
  if (!length(highlight)) return(out)
  norm <- function(x) tolower(sub("^[A-Za-z]+_", "", trimws(as.character(x))))
  k <- tolower(keys)
  for (x in highlight) {
    y <- norm(x)
    hit <- keys[k == y | startsWith(k, paste0(y, "_")) | k == sub("_v[0-9]+$", "", y)]
    if (length(hit)) out$keys <- c(out$keys, hit) else out$not_found <- c(out$not_found, as.character(x))
  }
  out$keys <- unique(out$keys)
  if (length(out$not_found)) warning("userinput_ids: not found in the data: ", paste(out$not_found, collapse = ", "), call. = FALSE)
  out
}

# wells above user-input cutoffs (mfi or concentration), with the means per well for comparison
.lqa_high <- function(vals, high, unit, analytes, conds) {
  if (is.null(high) || !length(high)) return(NULL)
  unit <- tolower(unit)
  if (!unit %in% c("mfi", "conc")) stop("`userinput_high_unit` must be \"mfi\" or \"conc\".", call. = FALSE)
  if (!is.numeric(high)) stop("`userinput_high_cutoff` must be numbers, e.g. c(il6 = 30000).", call. = FALSE)
  if (is.null(names(high)) || all(!nzchar(names(high)))) {
    if (length(high) != 1) stop("`userinput_high_cutoff`: give one number, or one per cytokine, e.g. c(il6 = 30000).", call. = FALSE)
    high <- stats::setNames(rep(high, length(analytes)), analytes)
  }
  bad <- setdiff(names(high), analytes)
  if (length(bad)) stop("`userinput_high_cutoff`: no such cytokine in the sheet: ", paste(bad, collapse = ", "),
                        " (the sheet has ", paste(analytes, collapse = ", "), ").", call. = FALSE)
  cut <- data.frame(analyte = names(high), cutoff = as.numeric(high), stringsAsFactors = FALSE)
  v <- vals[vals$analyte %in% cut$analyte & vals$condition %in% conds, , drop = FALSE]
  v$value <- if (unit == "mfi") v$mfi else v$conc
  txt <- trimws(as.character(v$conc_raw))
  v$above_range <- unit == "conc" & is.na(v$value) & !is.na(txt) & grepl(">", txt)
  v$cutoff <- cut$cutoff[match(v$analyte, cut$analyte)]
  v$high <- (v$value > v$cutoff) %in% TRUE | v$above_range
  mn <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  key <- unique(v[, c("condition", "analyte")])
  means <- data.frame(condition = key$condition, analyte = key$analyte, stringsAsFactors = FALSE)
  means$mean_mfi <- vapply(seq_len(nrow(key)), function(i) mn(v$mfi[v$condition == key$condition[i] & v$analyte == key$analyte[i]]), 0)
  means$mean_conc <- vapply(seq_len(nrow(key)), function(i) mn(v$conc[v$condition == key$condition[i] & v$analyte == key$analyte[i]]), 0)
  means$mean <- if (unit == "mfi") means$mean_mfi else means$mean_conc
  list(unit = unit, cutoffs = cut,
       points = v[, c("id_num", "condition", "analyte", "value", "mfi", "conc", "conc_raw", "above_range", "cutoff", "high", "plate")],
       means = means)
}
