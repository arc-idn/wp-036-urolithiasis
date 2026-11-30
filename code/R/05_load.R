# Step 5. Loads the frozen aggregate bundle, applies the corrections of edition 3 and the English display labels (R/01_bundle.R, R/02_corrections.R,
# R/03_labels_en.R), and defines the palette, the chart theme, the table helper, the denominators of the rates and the helpers that several exhibits
# share. The bundle holds the Indonesian category strings of the engine; only the display strings change here, never a count.
# Reads: uro_jkn_aggregates.rds, data/hospital_claims.rds. Writes: nothing (the exhibits write their companion tables with addXL(), and the last chunk
# of the paper writes the workbook).

# ---- the bundle, the corrections and the labels (list A, patient table pt) ------------------------------------------------------
source("R/01_bundle.R")
source("R/02_corrections.R")
source("R/03_labels_en.R")
CODE <- "NCD-X-02"

# ---- palette: the colours of the earlier editions, kept (text that names a colour matches these values) ----------------------------
NAVY <- ARC_THEMES$navy[["theme"]]
BLUE <- "#5f8fbf"
RED <- ARC_DEEP
AMBER <- ARC_GOLD
TEAL <- "#1F5E6B"
GREY <- ARC_MUTED
GREEN <- "#7FB6BF"
PURPLE <- "#6E1A34"
ORANGE <- ARC_RUST
COLS6 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE)
GRP_COLS <- c("Kidney/ureteric stone (N20)" = NAVY, "Lower urinary tract stone (N21)" = TEAL,
              "Unspecified renal colic (N23)" = AMBER, "Obstructive uropathy (N13)" = RED, "Other" = GREY)
LVL_COLS <- c("FKTP (Primary)" = TEAL, "FKRTL Outpatient" = BLUE, "FKRTL Inpatient" = NAVY)
MOD_COLS <- c("ESWL (lithotripsy)" = TEAL, "Endoscopic/URS" = BLUE, "Upper tract surgery (PCNL/open)" = RED,
              "Upper tract surgery" = RED, "Conservative/medical management" = GREY)
th <- function(b = 12) theme_arc(b)             # ARC chart theme: black x and y axes, no grid
gfmt <- function(g) gt_arc(g)                   # ARC table style

# ---- helpers of the exhibits ---------------------------------------------------------------------------------------------------------
CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024 (regular sample) | ICD-10 N20, N21, N23 (link N13) | FKTP + FKRTL | cost FKL48 (verified) | weighted PSTV15"   # kept for the chart code; the paper prints the source in each caption
fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
rp <- function(x) paste0("IDR ", formatC(round(x), format = "d", big.mark = ","))
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
# DJSN national JKN membership per year (million) is the denominator of the annual rates per 100,000 members.
denom <- tibble::tibble(
  yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6
)
jkn24 <- denom$jkn[denom$yr == 2024]
# Every companion table is kept for the workbook and written to outputs/tables/<name>.csv (the names of edition 3).
XL <- list()
dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)
addXL <- function(name, df) {
  XL[[name]] <<- as.data.frame(df)
  utils::write.csv(as.data.frame(df), file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df)
}
