# NCD-X-02: load the frozen aggregate bundle written by R/engine_urolithiasis.R (PostgreSQL, run on the R host).
# The bundle stays at the analysis root because paper-build/ and deck/ read it by that path.
# Result: A = list of JKN tables, pt = the patient-level table (39,610 patients of the analytic cohort).
bundle <- "uro_jkn_aggregates.rds"
if (!file.exists(bundle)) stop("Missing ", bundle, " next to the report (rebuild it with R/engine_urolithiasis.R).")
fix64 <- function(x) {
  # integer64 counts read as ~1e-319 garbage unless converted; convert every integer64 column
  if (is.data.frame(x)) {
    x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
    x
  } else if (is.list(x)) {
    lapply(x, fix64)
  } else if (inherits(x, "integer64")) {
    as.numeric(x)
  } else {
    x
  }
}
A <- fix64(readRDS(bundle))
pt <- A$pt
