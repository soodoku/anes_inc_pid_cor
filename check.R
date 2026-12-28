# Run from the repository root with Rscript --vanilla check.R.
source("anes_inc_pid_over_time.R")
counts <- read.csv("income_pid_counts.csv")
correlations <- read.csv("income_pid_correlations.csv")

# Start from the codebook's categories, independent of the plotting data.
white <- subset(anes, VCF0105a == 1 & VCF0303 %in% 1:3 & VCF0114 %in% 1:5)
stopifnot(
  nrow(anes) == 68224, nrow(white) == 46746,
  !anyDuplicated(white[c("VCF0004", "VCF0006")]),
  all(white$VCF0112 %in% 1:4),
  setequal(setdiff(anes$VCF0004, white$VCF0004), c(1948, 1954, 2002)),
  nrow(counts) == 29 * 3 * 5, nrow(correlations) == 29 * 3,
  !anyDuplicated(counts[c("area", "year", "income")]),
  !anyDuplicated(correlations[c("area", "year")]),
  all(counts$percentile_band == c("0–16","17–33","34–67","68–95","96–100")[counts$income])
)

# Cross-tabulate the three party codes for each income band and year.
regions <- list(US = 1:4, South = 3, "Non-South" = c(1, 2, 4))
for (region in names(regions)) {
  x <- subset(white, VCF0112 %in% regions[[region]])
  tab <- with(x, table(VCF0004, VCF0114, VCF0303))
  cells <- subset(counts, area == region)
  keys <- as.matrix(cells[c("year", "income")])
  storage.mode(keys) <- "character"
  stopifnot(
    nrow(cells) == 29 * 5,
    all(cells$n == apply(tab, c(1, 2), sum)[keys]),
    all(cells$rep_n == tab[, , "3"][keys]),
    all(abs(cells$prop_rep - cells$rep_n / cells$n) < 1e-12)
  )
  annual <- subset(correlations, area == region)
  by_year <- split(x, x$VCF0004)
  r <- vapply(by_year, function(d) cor(d$VCF0114, d$VCF0303), numeric(1))
  stopifnot(
    nrow(annual) == 29,
    all(annual$n == table(x$VCF0004)[as.character(annual$year)]),
    all(abs(annual$inc_party_cor - r[as.character(annual$year)]) < 1e-12)
  )
}

check_cell <- function(yr, region, band, numerator, denominator) {
  cell <- subset(counts, year == yr & area == region & income == band)
  stopifnot(nrow(cell) == 1, cell$rep_n == numerator, cell$n == denominator)
}
check_cell(2020, "US", 1, 443, 981)
check_cell(2020, "South", 1, 194, 369)
check_cell(1988, "South", 5, 2, 5)
message("Checked all 435 shares and 87 correlations.")

# Both charts must draw the checked shares and denominators without smoothing.
for (plot in list(national, regional)) {
  expected <- if (identical(plot, national)) {
    subset(counts, area == "US")
  } else {
    subset(counts, area != "US")
  }
  layers <- ggplot_build(plot)$data
  stopifnot(
    all(plot$data$area == expected$area), all(plot$data$year == expected$year),
    nrow(layers[[3]]) == nrow(expected),
    all(layers[[3]]$x == expected$income),
    all(abs(layers[[3]]$y - expected$prop_rep) < 1e-12),
    all(layers[[4]]$label == expected$n)
  )
}
