# =============================================================================
# PD CALCULATION (data.table version)
#
# Same method as "1. PD CALCULATION.r":
#   1. Link every account-month to its state 12 months later
#   2. Count 12-month transitions per SEGMENT x date x STATE -> default rates
#   3. Average them over all dates -> 1-year transition matrix
#   4. Rescale so each row sums to 1 without the "6" (exit / unknown) column
#   5. Raise the matrix to powers 1..30 -> cumulative and marginal yearly PD
#   6. Split each yearly PD into 12 monthly PDs
#
# Only data.table is required; clipr and rstudioapi are optional.
# =============================================================================

suppressPackageStartupMessages(library(data.table))

# ---- 0. PARAMETERS ----------------------------------------------------------
CURRENT_MONTH  <- as.IDate("2026-10-31")      # reporting date (a month end)
INPUT_FILE     <- sprintf("PD_DATA_%s.csv", format(CURRENT_MONTH, "%Y%m%d"))
OUTPUT_DIR     <- "output"
HORIZON_YEARS  <- 30L                           # lifetime horizon
DEFAULT_STATE  <- "4"
PREPAID_STATE  <- "5"
EXIT_STATE     <- "6"                           # closed / unknown, rescaled away
COPY_TO_CLIP   <- FALSE                         # TRUE: copy PD_matrix to clipboard

# Work in the script's folder when run from RStudio; otherwise keep getwd()
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  p <- rstudioapi::getActiveDocumentContext()$path
  if (nzchar(p)) setwd(dirname(p))
}
begin_time <- Sys.time()

# ---- helpers ------------------------------------------------------------------
# Last day of the same month one year earlier (2026-10-31 -> 2025-10-31).
# Equal to ceiling_date(floor_date(d,"month") - years(1), "month") - days(1),
# but never NA on 29 February and computed once per distinct date.
month_end_1y_back <- function(d) {
  u <- unique(d)
  y <- year(u) - 1L
  m <- month(u) + 1L
  y[m == 13L] <- y[m == 13L] + 1L
  m[m == 13L] <- 1L
  res <- as.IDate(sprintf("%04d-%02d-01", y, m)) - 1L
  res[is.na(u)] <- NA
  res[match(d, u)]
}

is_month_end <- function(d) mday(d + 1L) == 1L

# ---- 1. LOAD & DATE FORMAT -------------------------------------------------
stopifnot(file.exists(INPUT_FILE), is_month_end(CURRENT_MONTH))

need <- c(G_FORACID = "character", B_TXNDATE = "character", SEGMENT = "character",
          STATE = "character", MONTH_GRADE = "numeric", DEF_GRADE = "numeric",
          PP_FLG = "numeric")
hdr <- names(fread(INPUT_FILE, nrows = 0L))
miss <- setdiff(names(need), hdr)
if (length(miss)) stop("Missing columns in ", INPUT_FILE, ": ", toString(miss))

# Reading only the needed columns is much faster than the whole file.
# Account ids are read as text so leading zeros / long ids are kept.
PD_DATA <- fread(INPUT_FILE, select = need, na.strings = c("", "NA", "NULL"))

date_cols <- grep("DATE", names(PD_DATA), value = TRUE)
for (col in date_cols) {
  x <- PD_DATA[[col]]
  parsed <- as.IDate(x, tryFormats = c("%Y-%m-%d", "%Y/%m/%d", "%d.%m.%Y", "%m/%d/%Y"),
                     optional = TRUE)
  bad <- sum(is.na(parsed) & !is.na(x))
  if (bad) warning(bad, " values of ", col, " could not be read as dates")
  set(PD_DATA, j = col, value = parsed)
}
if (!all(is_month_end(PD_DATA[!is.na(B_TXNDATE), unique(B_TXNDATE)])))
  warning("Some B_TXNDATE values are not month ends; they will not find a 12-month match")

# ---- 2. DATA ADJUSTMENTS ----------------------------------------------------
cutoff <- month_end_1y_back(CURRENT_MONTH)      # CURRENT_MONTH - 1 year

# Observation (base) month: at least 12 months old, with a default grade
PD_DATA_first <- PD_DATA[B_TXNDATE <= cutoff & !is.na(DEF_GRADE)]

# Outcome month: last 12 months, keyed by the base date 12 months earlier
PD_DATA_second <- PD_DATA[B_TXNDATE >= cutoff,
                          .(G_FORACID,
                            B_TXNDATE       = month_end_1y_back(B_TXNDATE),
                            M12_TXNDATE     = B_TXNDATE,
                            M12_MONTH_GRADE = MONTH_GRADE,
                            M12_PP_FLG      = PP_FLG,
                            M12_STATE       = STATE)]

dups <- PD_DATA_second[, .N, by = .(G_FORACID, B_TXNDATE)][N > 1L, .N]
if (dups) warning(dups, " account/base-date pairs have several 12-month outcomes; ",
                  "all are kept (as in the original script)")

# Left join: every base row keeps its place, with the outcome where it exists
PD_CALC_data <- merge(PD_DATA_first, PD_DATA_second,
                      by = c("G_FORACID", "B_TXNDATE"),
                      all.x = TRUE, allow.cartesian = TRUE)
rm(PD_DATA, PD_DATA_first, PD_DATA_second); invisible(gc())

# ---- 3. STATE AFTER 12 MONTHS ----------------------------------------------
#  outcome found : default ("4") if defaulted then or at any time, else its state
#  no outcome    : default if defaulted, prepaid ("5") if PP_FLG = 1, else exit ("6")
PD_CALC_data[, M12_STATE_final := fifelse(
  !is.na(M12_MONTH_GRADE),
  fifelse(M12_MONTH_GRADE == 4 | DEF_GRADE == 4, DEFAULT_STATE, M12_STATE),
  fifelse(DEF_GRADE == 4, DEFAULT_STATE,
          fifelse(PP_FLG == 1, PREPAID_STATE, EXIT_STATE))
)]
n_na <- PD_CALC_data[is.na(M12_STATE_final), .N]
if (n_na) warning(n_na, " rows have no 12-month state (NA PP_FLG or M12_STATE); ",
                  "they count in TOTAL_FORACID only, as in the original script")

# ---- 4. DEFAULT RATES PER DATE ----------------------------------------------
grp <- c("B_TXNDATE", "SEGMENT", "STATE")
base <- PD_CALC_data[!is.na(B_TXNDATE) & !is.na(SEGMENT) & !is.na(STATE)]

count_state_FORACID <- base[, .(TOTAL_FORACID = .N), by = grp]
count_FORACID <- base[!is.na(M12_STATE_final),
                      .(COUNT_FORACID = .N), by = c(grp, "M12_STATE_final")]

# Groups without any default still need a "4" row with 0 (replaces the triple loop)
no_default <- count_FORACID[, .(has_def = any(M12_STATE_final == DEFAULT_STATE)), by = grp
                            ][has_def == FALSE, ..grp]
no_default[, `:=`(M12_STATE_final = DEFAULT_STATE, COUNT_FORACID = 0L)]

PD_calc_main <- rbind(count_FORACID, no_default)
PD_calc_main[count_state_FORACID, TOTAL_FORACID := i.TOTAL_FORACID, on = grp]
PD_calc_main[, DR := fifelse(COUNT_FORACID == 0L, 0, COUNT_FORACID / TOTAL_FORACID)]
setorderv(PD_calc_main, c(grp, "M12_STATE_final"))

# ---- 5. AVERAGE TRANSITION MATRIX & SCALING ---------------------------------
count_STATE <- PD_calc_main[, .(COUNT = uniqueN(B_TXNDATE)), by = .(SEGMENT, STATE)]
PD_mean <- PD_calc_main[, .(SUM = sum(DR)), by = .(SEGMENT, STATE, M12_STATE_final)]
PD_mean[count_STATE, COUNT := i.COUNT, on = .(SEGMENT, STATE)]
PD_mean[, PD_1YEAR := SUM / COUNT]

absorbing <- c(DEFAULT_STATE, PREPAID_STATE)
PD_mean[, `:=`(
  scalling_factor_1 = if (any(!M12_STATE_final %chin% c(absorbing, EXIT_STATE)))
    sum(PD_1YEAR[!M12_STATE_final %chin% c(absorbing, EXIT_STATE)]) else NA_real_,
  scalling_factor_2 = if (any(M12_STATE_final %chin% absorbing))
    sum(PD_1YEAR[M12_STATE_final %chin% absorbing]) else NA_real_
), by = .(SEGMENT, STATE)]
PD_mean[, scalling_factor := scalling_factor_1 / (1 - scalling_factor_2)]
PD_mean[is.na(scalling_factor), scalling_factor := 1]

PD_mean_SF <- PD_mean[M12_STATE_final != EXIT_STATE & STATE != DEFAULT_STATE]
PD_mean_SF[, PD_1YEAR_SF := fifelse(M12_STATE_final %chin% absorbing,
                                    PD_1YEAR, PD_1YEAR / scalling_factor)]

PD_mean_SF_matrix <- dcast(PD_mean_SF, SEGMENT + STATE ~ M12_STATE_final,
                           value.var = "PD_1YEAR_SF", fill = 0)

# ---- 6. LIFETIME PD FROM MATRIX POWERS --------------------------------------
# State order: transient states, then default and prepaid (absorbing).
# Rows and columns are matched by name, so the matrix is always square and the
# default column is found by name, not by position.
transient <- sort(setdiff(unique(c(PD_mean_SF$STATE, PD_mean_SF$M12_STATE_final)),
                          c(absorbing, EXIT_STATE)))
all_states <- c(transient, absorbing)

odd <- PD_mean_SF[!STATE %chin% transient, unique(STATE)]
if (length(odd)) {
  warning("Starting states not modelled as transient rows: ", toString(odd))
  PD_mean_SF <- PD_mean_SF[STATE %chin% transient]
}

lifetime_pd <- function(seg_dt, segment) {
  P <- matrix(0, length(all_states), length(all_states),
              dimnames = list(all_states, all_states))
  P[cbind(seg_dt$STATE, seg_dt$M12_STATE_final)] <- seg_dt$PD_1YEAR_SF
  P[DEFAULT_STATE, DEFAULT_STATE] <- 1
  P[PREPAID_STATE, PREPAID_STATE] <- 1

  rs <- rowSums(P[unique(seg_dt$STATE), , drop = FALSE])
  if (any(abs(rs - 1) > 1e-6))
    warning("Segment ", segment, ": rows not summing to 1 for states ",
            toString(names(rs)[abs(rs - 1) > 1e-6]))

  keep <- c(unique(seg_dt$STATE), absorbing)      # rows the original reported
  Pt <- P
  cum <- vector("list", HORIZON_YEARS)
  for (t in seq_len(HORIZON_YEARS)) {
    if (t > 1L) Pt <- P %*% Pt
    cum[[t]] <- data.table(STATE = keep, t = t, CUM_PD = Pt[keep, DEFAULT_STATE])
  }
  rbindlist(cum)
}

PD_matrix <- PD_mean_SF[, lifetime_pd(.SD, .BY$SEGMENT), by = SEGMENT]
setorder(PD_matrix, SEGMENT, STATE, t)
# Marginal (unconditional) PD of year t = cumulative(t) - cumulative(t - 1)
PD_matrix[, PD := CUM_PD - shift(CUM_PD, fill = 0), by = .(SEGMENT, STATE)]
setnames(PD_matrix, "CUM_PD", DEFAULT_STATE)     # same column name as before ("4")

# ---- 7. MONTHLY PD ----------------------------------------------------------
# Yearly PD split into 12 equal monthly hazards:
#   PD_1M = 1 - (1 - PD)^(1/12); month m of year t: (1 - PD_1M)^(m - 1) * PD_1M
pd_months <- PD_matrix[STATE %chin% transient, .(SEGMENT, STATE, t, PD)]
pd_months[, PD_1M := fifelse(PD <= 0, 0, 1 - (1 - PD)^(1 / 12))]
pd_months <- pd_months[rep(seq_len(.N), each = 12L)]
pd_months[, m := rep_len(1:12, .N)]
pd_months[, `:=`(MONTH = (t - 1L) * 12L + m,
                 VALUE = (1 - PD_1M)^(m - 1L) * PD_1M)]

pd_months_melted <- pd_months[, .(SEGMENT, GRADE = STATE, MONTH, VALUE,
                                  TXNDATE = CURRENT_MONTH)]
setorder(pd_months_melted, SEGMENT, GRADE, MONTH)

# ---- 8. OUTPUT --------------------------------------------------------------
dir.create(OUTPUT_DIR, showWarnings = FALSE)
stamp <- format(CURRENT_MONTH, "%Y%m%d")
fwrite(PD_calc_main,      file.path(OUTPUT_DIR, sprintf("PD_calc_main_%s.csv", stamp)))
fwrite(PD_mean_SF,        file.path(OUTPUT_DIR, sprintf("PD_mean_SF_%s.csv", stamp)))
fwrite(PD_mean_SF_matrix, file.path(OUTPUT_DIR, sprintf("PD_transition_matrix_%s.csv", stamp)))
fwrite(PD_matrix,         file.path(OUTPUT_DIR, sprintf("PD_matrix_%s.csv", stamp)))
fwrite(pd_months_melted,  file.path(OUTPUT_DIR, sprintf("PD_monthly_%s.csv", stamp)))

if (COPY_TO_CLIP && interactive() && requireNamespace("clipr", quietly = TRUE))
  clipr::write_clip(PD_matrix)

message(sprintf("PD calculation done in %.1f s: %d segments, %d transient states, outputs in '%s/'",
                as.numeric(difftime(Sys.time(), begin_time, units = "secs")),
                uniqueN(PD_matrix$SEGMENT), length(transient), OUTPUT_DIR))
