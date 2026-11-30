# Step 9. Checks of the data, the equity measures and the arithmetic of the tables (Appendix A.4). Reads the list A, the patient table pt and the claim rows
# of the hospital claims of the patients (data/hospital_claims.rds); writes the list CK that the appendix and the number register read, and nothing to disk.
# A check that fails stops the render.

CK <- list()
stopifnot(isTRUE(A$comorbid_recomputed))
up <- function(x) toupper(as.character(x))

# ---- claim rows: empty admission diagnosis (FKL15A) by year, positive amounts, and the scan of other conditions over all diagnosis fields ---------------------
cl <- readRDS("data/hospital_claims.rds")
empty15 <- is.na(cl$FKL15A) | trimws(cl$FKL15A) == ""
CK$n_rows <- nrow(cl)
CK$na15_total <- sum(empty15)
CK$na15_year <- do.call(rbind, lapply(split(seq_len(nrow(cl)), cl$year), function(i) data.frame(yr = cl$year[i[1]], rows = length(i), empty = sum(empty15[i]))))
CK$na15_year$share <- 100 * CK$na15_year$empty / CK$na15_year$rows
CK$na15_pts <- sum(tapply(empty15, cl$PSTV01, all))       # patients whose every hospital claim has an empty admission diagnosis field
CK$n_nonpos <- sum(!(cl$FKL48 > 0))                        # claims of the file without a positive verified amount
# scan of the five other conditions over the admission diagnosis, the three other main diagnosis fields and the secondary diagnoses (sensitivity; the paper keeps the scan of the earlier editions)
dxcols <- c("FKL15A", "FKL16", "FKL17A", "FKL18")
hasx <- function(rx) {
  r <- rep(FALSE, nrow(cl))
  for (cn in dxcols) { v <- up(cl[[cn]]); r <- r | (!is.na(v) & grepl(paste0("^", rx), v, perl = TRUE)) }
  s <- up(cl$SDX); r | (!is.na(s) & grepl(paste0("(^|[^A-Z])", rx), s, perl = TRUE))
}
.fl <- rowsum(sapply(COM_RX, function(rx) as.integer(hasx(rx))), cl$PSTV01) > 0
CK$ext <- 100 * colMeans(.fl)
rm(cl, empty15, .fl)

# ---- tests and concentration indexes of the two shares among the patients (ARC-locked method) ----------------------------------------------------------------
source("R/arc_equity.R")
.r_inp  <- pt |> group_by(segmen = seg_lab) |> summarise(r = sum(w[any_inp]) / sum(w), .groups = "drop")
.r_proc <- pt |> group_by(segmen = seg_lab) |> summarise(r = sum(w[any_proc]) / sum(w), .groups = "drop")
.j_inp  <- A$ses_gradient      |> select(segmen, genpop_wt) |> left_join(.r_inp,  by = "segmen")
.j_proc <- A$ses_gradient_proc |> select(segmen, genpop_wt) |> left_join(.r_proc, by = "segmen")
CK$ci_inp  <- arc_ci(.j_inp$segmen,  .j_inp$genpop_wt,  .j_inp$r,  index = "kakwani")$CI
CK$ci_proc <- arc_ci(.j_proc$segmen, .j_proc$genpop_wt, .j_proc$r, index = "kakwani")$CI
.seg5 <- c("Bukan Pekerja", "PBI APBD", "PBI APBN", "PBPU (Mandiri)", "PPU")
.pses <- pt |> dplyr::filter(seg_lab %in% .seg5)
CK$pct_inp_seg <- .pses |> group_by(seg_lab) |> summarise(pct_inp = 100 * sum(w[any_inp]) / sum(w), .groups = "drop")
.tp <- table(.pses$seg_lab, .pses$any_proc)
.ch <- suppressWarnings(chisq.test(.tp, correct = FALSE))
CK$chi2 <- unname(.ch$statistic)
CK$cramer <- sqrt(CK$chi2 / (sum(.tp) * (min(dim(.tp)) - 1)))
# inverse care law ratios from the raw numerator and denominator (the stored rates are rounded)
CK$icl_ann  <- arc_icl(A$ses_gradient$segmen, A$ses_gradient$genpop_wt, A$ses_gradient$uro_wt / A$ses_gradient$genpop_wt * 1000)
CK$icl_proc <- arc_icl(A$ses_gradient_proc$segmen, A$ses_gradient_proc$genpop_wt, A$ses_gradient_proc$proc_wt / A$ses_gradient_proc$genpop_wt * 1e5)

# ---- arithmetic checks: each must hold, or the render stops ----------------------------------------------------------------------------------------------------------
chk <- c(
  "The patient table holds the analytic cohort of the cohort flow" = nrow(pt) == A$cohort_flow$analytic_cohort,
  "The patients seen in hospital only and at both levels add up to the cohort" = sum(A$coverage$raw) == nrow(pt),
  "The diagnostic groups add up to the cohort" = sum(A$strata_patient$raw) == nrow(pt),
  "The weighted patients of the groups are at least the patients of the sample in every group" = all(A$strata_patient$weighted >= A$strata_patient$raw),
  "The weighted patients of the groups equal the weighted patients of the characteristics table" = abs(sum(A$strata_patient$weighted) - A$table1_n$wt[A$table1_n$kolom == "Overall"]) < 1,
  "The shares of each characteristic of the patients add up to 100 per cent" = all(abs(tapply(as.numeric(A$table1$Overall), A$table1$char, sum, na.rm = TRUE) - 100) < 1),
  "The patients of the islands add up to the weighted patients of the provinces with a known code" = abs(sum(A$geo_island$wt_pts) - sum(A$geo_prov$wt_pts[A$geo_prov$prov_name != "Unknown"])) < 1,
  "The patients with a procedure do not exceed the cohort" = A$cohort_flow$proc_pts <= nrow(pt),
  "The inpatient and outpatient claims of the setting table equal the claims of the amount table" = sum(A$setting_split$raw) == sum(A$cost_year$n_claims),
  "The claims of the category table equal the claims of the amount table" = sum(A$cost_setting$n_claims) == sum(A$cost_year$n_claims),
  "The spending by category equals the spending by year" = abs(sum(A$cost_setting$total_bil_idr) - sum(A$cost_year$total_bil_idr)) < 0.5,
  "The spending of the procedure modalities equals the spending on procedures by year" = abs(sum(A$proc_unit_cost$total_bil_idr) - sum(A$proc_cost_year$proc_bil, na.rm = TRUE)) < 0.5,
  "The spending by year equals the total of the summary tables" = abs(sum(A$cost_year$total_bil_idr) - A$cost_total_bil) < 0.5,
  "The inpatient claims of the length-of-stay table equal the inpatient claims of the case fatality" = sum(A$los$n_inp) == A$cfr_inp$n_inp,
  "The rows of the table of the number of conditions add up to the patients with a hospital claim" = sum(A$comorbid_count$n_pts) == A$n_hosp_pts,
  "The rates of the segments are not negative" = all(A$ses_gradient$rate_per1000 >= 0),
  "The concentration indexes lie between -1 and 1" = all(abs(c(CK$ci_inp, CK$ci_proc)) <= 1),
  "The raw rows by year and setting equal the counts of the summary tables" = isTRUE(A$cost_check$rows_by_year_level_equal),
  "The spending by year equals the spending of an earlier calculation of the same data" = isTRUE(A$spend_matches_published),
  "The episode counts of the referral gate equal the hospital claims of the patients by year and setting" = isTRUE(A$gate_episodes_match))
stopifnot(all(chk))
CK$checks <- chk
