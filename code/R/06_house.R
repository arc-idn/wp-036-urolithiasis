# Step 6. House look of the exhibits: a chart has no title, subtitle or source line of its own (the caption in the text carries all three), and a table
# has no header or source note of its own (the caption and the source line in the text carry both). Reads R/05_load.R (palette, helpers, list A)
# through the setup chunk; writes nothing by itself.

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all three ----------------------------
# (the x and y labels are set with ggplot2::labs(), which keeps them; panel titles of two-panel charts are set with ggtitle())
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

# ---- one-line labels used by the tables of the paper ---------------------------------------------------------------------------------
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")

# ---- display labels: the en dash of the age groups (15-24) is shown as a hyphen; the companion csv files keep the labels that the deck builder reads ----
relab <- function(d) { d[] <- lapply(d, function(x) if (is.factor(x)) { levels(x) <- gsub("\u2013", "-", levels(x)); x } else if (is.character(x)) gsub("\u2013", "-", x) else x); d }

# ---- a compact table under a figure: the caption in the text carries title, unit and source; counts show thousands separators, years and codes do not,
# and other numbers show the decimals they hold (up to one) ----------------------------------------------------------------------------------------------
ctab <- function(df) {
  g <- gt::gt(df) |> gt::sub_missing(columns = gt::everything(), missing_text = "-")
  for (cn in names(df)[vapply(df, is.numeric, logical(1))]) {
    if (cn %in% c("Year", "yr", "year")) {
      g <- g |> gt::fmt_number(columns = gt::all_of(cn), decimals = 0, use_seps = FALSE)
    } else {
      g <- g |> gt::fmt_number(columns = gt::all_of(cn), decimals = 1, use_seps = TRUE, drop_trailing_zeros = TRUE)
    }
  }
  gfmt(g)
}
# A table carried from edition 2 as printed: the values are in data/frozen/published_2026-07-03/<file>.csv; the code that computed them was not kept.
carried <- function(file) {
  d <- read.csv(file.path("data/frozen/published_2026-07-03", file), colClasses = "character", check.names = FALSE)
  for (cn in setdiff(names(d), "Year")) if (all(grepl("^-?[0-9]+$", d[[cn]]))) d[[cn]] <- formatC(as.numeric(d[[cn]]), format = "d", big.mark = ",")
  addXL(sub("\\.csv$", "", file), d)
  ctab(d)
}
