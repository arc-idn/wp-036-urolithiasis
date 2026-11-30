# NCD-X-02 STEP 0: copy the raw hospital (FKRTL) claim rows of the urolithiasis cohort into data/hospital_claims.rds.
# Run only to create or refresh that file. SELECT only, one read-only snapshot. No cleaning, flags, counts or aggregation
# in SQL: the comorbidity logic is in R/02_corrections.R, which runs from the file.
#
# Who: the 39,610 patients of the frozen bundle (pt$pid). All of them have at least one hospital claim, because the engine
# defined the cohort by scanning reguler.fkrtl (R/engine_urolithiasis.R, "uropid"); the comorbidity scan of Table G.1 and
# Table G.2 reads the same claims. What: every FKRTL claim 2015-2024 of those patients, whatever its diagnosis, exactly as the
# engine's "urortl" table did, with the raw columns the report needs and their BPJS names:
#   PSTV01 patient, year, PSTV15 weight of the claim row, FKL10 outpatient (1) / inpatient (2),
#   FKL15A FKL16 FKL17A FKL18 SDX diagnosis fields, FKL48 verified amount (the amount every ARC cost figure uses).
# FKL48 is kept only so that R/02_corrections.R can check, from the raw rows, that the bundle's cost tables are the verified amount.
#
# Credentials: libpq reads PGPASSWORD or ~/.pgpass; nothing is stored here. Optional: BPJS_DB_HOST, BPJS_DB_PORT,
# BPJS_DB_NAME, BPJS_DB_USER. Run from the project folder: Rscript analysis/R/00_extract.R
# Expected: 39,610 patients (every patient has >= 1 row); at least 152,075 claim rows (the rows that carry a urolithiasis code,
# 126,340 outpatient + 25,735 inpatient in the bundle), and more because the file holds every FKRTL claim of the patients.
required <- c("DBI", "RPostgres", "bit64")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing, FALSE), collapse = ", "), "))")
suppressPackageStartupMessages(library(bit64))
ROOT <- if (dir.exists("analysis")) "analysis" else "."
DATA <- file.path(ROOT, "data")
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
B <- readRDS(file.path(ROOT, "uro_jkn_aggregates.rds"))
pids <- unique(as.character(B$pt$pid))
n_expected <- as.numeric(B$cohort_flow$analytic_cohort)
if (length(pids) != n_expected) stop("Patients in the bundle: ", length(pids), ", expected ", n_expected)
if (!all(as.numeric(B$pt$n_rjtl) + as.numeric(B$pt$n_ritl) > 0)) stop("The bundle holds a patient without a hospital claim.")
n_rows_min <- sum(as.numeric(B$util_year$raw_visits[B$util_year$lvl != "fktp"]))
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST", Sys.getenv("BPJS_DB_HOST")),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER", Sys.getenv("BPJS_DB_USER"))
)
DBI::dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
q <- function(sql) DBI::dbGetQuery(con, sql)
rows <- list()
n_sql <- 0
for (ch in split(pids, ceiling(seq_along(pids) / 2000))) {
  where <- paste0(
    "year BETWEEN 2015 AND 2024 AND (\"PSTV01\"::bigint)::text IN (",
    paste(DBI::dbQuoteLiteral(con, ch), collapse = ","), ")"
  )
  rows[[length(rows) + 1]] <- q(paste0(
    "SELECT (\"PSTV01\"::bigint)::text AS \"PSTV01\", year::int AS year, \"PSTV15\"::numeric AS \"PSTV15\", ",
    "\"FKL10\"::int AS \"FKL10\", \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\", ",
    "\"FKL48\"::numeric AS \"FKL48\" FROM reguler.fkrtl WHERE ", where
  ))
  n_sql <- n_sql + as.numeric(q(paste0("SELECT count(*)::int AS n FROM reguler.fkrtl WHERE ", where))$n)
}
x <- do.call(rbind, rows)
if (nrow(x) != n_sql) stop("Row count mismatch: ", nrow(x), " read, ", n_sql, " in the source.")
n_pts <- length(unique(x$PSTV01))
if (n_pts != length(pids)) stop("Patients with a hospital claim: ", n_pts, " read, ", length(pids), " expected from the bundle.")
if (nrow(x) < n_rows_min) stop("Fewer claim rows (", nrow(x), ") than the ", n_rows_min, " rows the bundle counts as urolithiasis hospital claims.")
saveRDS(x, file.path(DATA, "hospital_claims.rds"), compress = "xz")
DBI::dbExecute(con, "COMMIT")
DBI::dbDisconnect(con)
message("hospital_claims.rds: ", nrow(x), " claim rows, ", n_pts, " patients (expected ", n_expected, " patients, at least ", n_rows_min, " rows)")
f <- file.path(DATA, "hospital_claims.rds")
write.csv(data.frame(
  file = "hospital_claims.rds", rows = nrow(x), source_rows = n_sql, patients = n_pts, expected_patients = n_expected,
  md5 = unname(tools::md5sum(f)), bytes = file.size(f), extracted = format(Sys.time())
), file.path(DATA, "hospital_claims_manifest.csv"), row.names = FALSE)
