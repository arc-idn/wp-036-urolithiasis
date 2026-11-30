# NCD-X-02: corrections to the frozen bundle for edition 3. Needs A and pt from R/01_bundle.R. The bundle itself is not changed.
#
# Fault 1, Table G.2 (number of comorbidities). In the engine SQL each of the five terms is
#   max((FKL15A ~ x OR SDX ~ y)::int)
# which is NULL when every claim of a patient has NULL in both fields for that term (a NULL OR FALSE is NULL), the sum of the five
# terms is then NULL, and CASE ... ELSE '3+' filed that patient under 3+. Edition 2 printed 3+ = 5,123 patients (12.9%), more than
# the recorded conditions can hold (see the bound below), and the section showed a chart but no table. The table is rebuilt here from
# the raw hospital rows (data/hospital_claims.rds, made by R/00_extract.R), where a missing field is "no diagnosis here". Until that
# file is in data/ the table is withheld (A$comorbid_count is NULL) and the edition-2 table is kept as A$ed2_comorbid_count.
# The comorbidity SHARES of Table G.1 are not affected (count(DISTINCT CASE WHEN ... THEN pid END) ignores NULL); their denominator
# was checked: all 39,610 patients have at least one hospital claim (the cohort was defined by a scan of reguler.fkrtl), and the
# comorbidity scan reads all FKRTL claims of all of them, so cohort = patients scanned = denominator.
# Cost: the engine already sums FKL48, the verified amount (cost = FKL48 > 0; engine_urolithiasis.R). Nothing to switch. When the raw rows
# are present the cost tables are re-derived from FKL48 and compared with the bundle (A$cost_check, recorded, not a stop).
# Headline: the 2024 spending in the published edition (Rp 4,222.4 billion) is not in the bundle; the bundle's own Table 8.0 gives
# Rp 3,857.9 billion, which is what the headline now reads (R chunk headline-box).
stopifnot(nrow(pt) == A$cohort_flow$analytic_cohort, A$n_uro_pts == nrow(pt))

# ---- Denominator of the comorbidity shares ------------------------------------------------------------------------
HOSP_PTS <- sum(pt$n_rjtl + pt$n_ritl > 0)
stopifnot(HOSP_PTS == nrow(pt), HOSP_PTS == A$meta$case_pids, HOSP_PTS == A$cohort_flow$uro_dx_pts)
A$n_hosp_pts <- HOSP_PTS
A$comorbid$pct <- round(100 * A$comorbid$n_pts / HOSP_PTS, 1)
# a share below 0.1% is shown as "<0.1", not as 0 (Hyperparathyroidism: 19 patients)
A$comorbid$pct_lab <- ifelse(A$comorbid$pct < 0.1, "<0.1", formatC(A$comorbid$pct, format = "f", digits = 1))

# ---- Conditions (regular expressions exactly as the engine wrote them) ---------------------------------------------
COM_RX <- c(dm = "E1[0-4]", ht = "I1[0-5]", gout = "M10", uti = "N3[09]", ckd = "N1[789]",
            obesity = "E6[56]", hyperpara = "E21", ihd = "I2[0-5]")
COM_FIVE <- c("dm", "ht", "gout", "ckd", "uti") # the five conditions the engine counted for Table G.2
COM_KEY <- c("Diabetes (E10-14)" = "dm", "Hipertensi (I10-15)" = "ht", "Gout/asam urat (M10)" = "gout",
             "ISK (N30/N39)" = "uti", "Penyakit Ginjal Kronik (N17-19)" = "ckd", "Obesitas (E65-66)" = "obesity",
             "Hiperparatiroid (E21)" = "hyperpara", "Penyakit Jantung Iskemik (I20-25)" = "ihd")
stopifnot(all(A$comorbid$komorbid %in% names(COM_KEY)))
up <- function(x) toupper(as.character(x))
# SQL three-valued logic: NULL ~ pattern is NULL (here NA), NULL OR TRUE is TRUE, NULL OR FALSE is NULL.
rxm <- function(rx, x) { r <- grepl(rx, x, perl = TRUE); r[is.na(x)] <- NA; r }
or3 <- function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE))
# SQL round() on numeric rounds halves away from zero; R round() rounds halves to even.
rnd <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-7) / 10^d

# ---- What the bundle itself allows (no raw rows needed) ------------------------------------------------------------
# Patients in the 0, 1 and 2 groups have a non-NULL sum, so their conditions are counted exactly. The conditions that remain,
# out of the patient-condition pairs of the five terms, belong to the patients of the 3+ group; each truly 3+ patient holds at
# least three of them.
A$ed2_comorbid_count <- A$comorbid_count
ed2 <- setNames(A$ed2_comorbid_count$n_pts, A$ed2_comorbid_count$n_komorbid)
S5 <- sum(A$comorbid$n_pts[COM_KEY[A$comorbid$komorbid] %in% COM_FIVE]) # patient-condition pairs of the five conditions
S012 <- sum(c(0, 1, 2) * ed2[c("0", "1", "2")])
A$cc_bound <- list(
  printed_3plus = ed2[["3+"]], printed_3plus_pct = A$ed2_comorbid_count$pct[A$ed2_comorbid_count$n_komorbid == "3+"],
  pairs_five = S5, pairs_left = S5 - S012,
  max_3plus = floor((S5 - S012) / 3), max_3plus_pct = round(100 * floor((S5 - S012) / 3) / HOSP_PTS, 1),
  min_misfiled = ed2[["3+"]] - floor((S5 - S012) / 3))
A$comorbid_count <- NULL # no corrected Table G.2 until the raw hospital rows are in data/
A$comorbid_recomputed <- FALSE
A$cost_check <- NULL
A$spend_by_year <- NULL
FROZEN <- "data/frozen/published_2026-07-03" # tables of the 3 July 2026 edition carried as printed (code not kept)

# ---- Raw hospital rows (R/00_extract.R); absent until the extract has been run ---------------------------------------
claims_file <- "data/hospital_claims.rds"
if (file.exists(claims_file)) {
  cl <- readRDS(claims_file)
  cl$PSTV01 <- as.character(cl$PSTV01)
  stopifnot(length(unique(cl$PSTV01)) == HOSP_PTS, all(unique(cl$PSTV01) %in% as.character(pt$pid)))

  # comorbidity flags per patient (a missing field is "no diagnosis here")
  dxu <- up(cl$FKL15A)
  sdu <- up(cl$SDX)
  has <- function(rx) (!is.na(dxu) & grepl(paste0("^", rx), dxu, perl = TRUE)) |
    (!is.na(sdu) & grepl(paste0("(^|[^A-Z])", rx), sdu, perl = TRUE))
  flags <- rowsum(sapply(COM_RX, function(rx) as.integer(has(rx))), cl$PSTV01, reorder = TRUE) > 0
  stopifnot(nrow(flags) == HOSP_PTS)
  # the counts of Table G.1 must come back exactly from the raw rows
  old <- setNames(A$comorbid$n_pts, COM_KEY[A$comorbid$komorbid])
  if (!all(colSums(flags)[names(old)] == old)) stop("Table G.1 counts from the raw hospital rows differ from the bundle.")
  ncc <- rowSums(flags[, COM_FIVE, drop = FALSE])
  lab <- ifelse(ncc >= 3, "3+", as.character(ncc))
  cc <- data.frame(n_komorbid = c("0", "1", "2", "3+"))
  cc$n_pts <- as.numeric(vapply(cc$n_komorbid, function(k) sum(lab == k), numeric(1)))
  cc$pct <- round(100 * cc$n_pts / sum(cc$n_pts), 1)
  stopifnot(sum(cc$n_pts) == HOSP_PTS)
  # edition-2 rule on the same rows (the SQL as written: case-sensitive, NULL OR FALSE is NULL): a term is NULL when every claim of the
  # patient is NULL for it, and a NULL sum fell into "3+"
  term3 <- function(rx) {
    a <- or3(rxm(paste0("^", rx), cl$FKL15A), rxm(paste0("(^|[^A-Z])", rx), cl$SDX))
    pid_any <- tapply(a %in% TRUE, cl$PSTV01, any)
    pid_na <- tapply(!is.na(a), cl$PSTV01, any) # TRUE when the patient has at least one non-NULL claim for the term
    ifelse(pid_any, 1L, ifelse(pid_na, 0L, NA_integer_))
  }
  t3 <- sapply(COM_RX[COM_FIVE], term3)
  s3 <- rowSums(t3)
  lab_old <- ifelse(is.na(s3), "3+", ifelse(s3 >= 3, "3+", as.character(s3)))
  old_tab <- vapply(cc$n_komorbid, function(k) sum(lab_old == k), numeric(1))
  if (!all(old_tab == ed2[cc$n_komorbid])) stop("The edition-2 count table (NULL rule) does not come back from the raw hospital rows.")
  A$n_null_misfiled <- sum(is.na(s3)) # patients with a missing term, filed under 3+ by the NULL rule
  A$comorbid_count <- cc
  A$comorbid_recomputed <- TRUE

  # ---- Cost check from the raw rows: FKL48, claim-level scope of the engine (a urolithiasis code in any diagnosis field) ----
  stone <- Reduce(`|`, lapply(list(cl$FKL15A, cl$FKL16, cl$FKL17A, cl$FKL18), function(x) rxm("^N2[013]", up(x))), accumulate = FALSE)
  stone <- or3(stone, rxm("(^|[^A-Z])N2[013]", up(cl$SDX)))
  n13 <- or3(or3(rxm("^N13", up(cl$FKL15A)), rxm("^N13", up(cl$FKL16))), rxm("(^|[^A-Z])N13", up(cl$SDX)))
  scope <- (stone %in% TRUE) | (n13 %in% TRUE)
  mh <- cl[scope, ]
  mh$lvl <- ifelse(mh$FKL10 %in% 2, "fkrtl_inp", "fkrtl_out")
  got <- table(mh$year, mh$lvl)
  u <- A$util_year[A$util_year$lvl != "fktp", ]
  want <- tapply(u$raw_visits, list(u$yr, u$lvl), sum)
  rows_ok <- setequal(rownames(got), rownames(want)) && all(as.matrix(got) == want[rownames(got), colnames(got), drop = FALSE])
  mh$cost <- ifelse(mh$FKL48 > 0, mh$FKL48, NA_real_)
  pos <- mh[!is.na(mh$cost), ]
  cy <- do.call(rbind, lapply(split(pos, pos$year), function(g) data.frame(
    yr = g$year[1], n_claims = nrow(g), total_bil_idr = rnd(sum(g$cost * as.numeric(g$PSTV15)) / 1e9, 1))))
  # Table 8.0a of edition 2 (in-sample and national spending by year), recomputed from the same rows and compared with the printed values
  sp <- do.call(rbind, lapply(split(pos, pos$year), function(g) data.frame(yr = g$year[1], n_claims = nrow(g),
    insample_bil = rnd(sum(g$cost) / 1e9, 1), national_bil = rnd(sum(g$cost * as.numeric(g$PSTV15)) / 1e9, 1), mean_cost = rnd(mean(g$cost)))))
  A$spend_by_year <- sp
  pub <- read.csv(file.path(FROZEN, "T8_0a_annual_spending.csv"), check.names = FALSE)
  A$spend_matches_published <- nrow(pub) == nrow(sp) && all(pub[[2]] == sp$n_claims) && all(abs(pub[[3]] - sp$insample_bil) < 1e-9) &&
    all(abs(pub[[4]] - sp$national_bil) < 1e-9) && all(abs(pub[[5]] - sp$mean_cost) <= 1)
  # Table 4.2 of edition 2: its episode counts are all FKRTL claims of the cohort by year and setting; the FKP02 link column is not in the extract
  ep <- table(cl$year, ifelse(cl$FKL10 %in% 2, "Inpatient", "Outpatient"))
  g42 <- read.csv(file.path(FROZEN, "T4_2_fkp02_referral_gate.csv"), check.names = FALSE)
  A$gate_episodes_match <- all(mapply(function(y, st, n) as.character(y) %in% rownames(ep) && ep[as.character(y), st] == n, g42$Year, g42$Setting, g42[[3]]))
  m <- merge(cy, A$cost_year[, c("yr", "n_claims", "total_bil_idr")], by = "yr", suffixes = c(".raw", ".bundle"))
  A$cost_check <- list(rows_by_year_level_equal = rows_ok, years = nrow(m),
    claims_equal = nrow(m) == nrow(A$cost_year) && all(m$n_claims.raw == m$n_claims.bundle),
    billion_within_0.1 = nrow(m) == nrow(A$cost_year) && all(abs(m$total_bil_idr.raw - m$total_bil_idr.bundle) <= 0.1001))
}
COST_LABEL <- "verified amount FKL48"
A$pt <- pt
