# Step 11. Companion workbook: every companion table of the exhibits is written to one workbook, outputs/urolithiasis_companion_tables.xlsx, with one sheet for
# each table (the names and the content of edition 3). The csv file of each exhibit is written by the chunk of the exhibit itself (addXL, R/05_load.R).
# Reads the list XL that the exhibits filled; writes the workbook.
write_workbook <- function() {
  safe <- function(n) substr(gsub("[^A-Za-z0-9_]", "_", n), 1, 31)
  X <- XL
  names(X) <- vapply(names(X), safe, character(1))
  X <- X[!duplicated(names(X))]
  writexl::write_xlsx(X, file.path(OUT_DIR, "urolithiasis_companion_tables.xlsx"))
  invisible(length(X))
}
