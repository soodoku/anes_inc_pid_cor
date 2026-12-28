library(readr)
library(dplyr)
library(ggplot2)

# The September 2022 archive also contains a Mac metadata file.
read_anes <- function() {
  member <- "anes_timeseries_cdf_csv_20220916.csv"
  archive <- file.path("data", paste0(member, ".zip"))
  if (!file.exists(archive)) {
    # A sparse checkout may omit the archive even when Git has the data.
    tmp <- tempfile(fileext = ".zip")
    on.exit(unlink(tmp))
    if (system2("git", c("show", paste0("HEAD:", archive)), stdout = tmp) != 0) {
      stop("Cannot read ", archive)
    }
    archive <- tmp
  }
  read_csv(
    unz(archive, member), show_col_types = FALSE,
    col_select = c(VCF0004, VCF0006, VCF0105a, VCF0112, VCF0114, VCF0303)
  )
}

# VCF0114 is an ordered family income band, with unequal percentile ranges.
# VCF0303 includes leaners with Democrats (1) and Republicans (3).
bands <- c("0–16", "17–33", "34–67", "68–95", "96–100")
anes <- read_anes()
respondents <- anes %>%
  filter(VCF0105a == 1, VCF0114 %in% 1:5, VCF0303 %in% 1:3) %>%
  transmute(
    year = VCF0004, id = VCF0006, income = VCF0114, party = VCF0303,
    area = case_when(
      VCF0112 == 3 ~ "South",
      VCF0112 %in% c(1, 2, 4) ~ "Non-South"
    )
  )

# Each respondent contributes once to the US and once to their region.
by_area <- bind_rows(
  mutate(respondents, area = "US"),
  filter(respondents, !is.na(area))
)

inc_party_cor <- by_area %>%
  group_by(year, area) %>%
  summarize(n = n(), inc_party_cor = cor(income, party), .groups = "drop")
print(inc_party_cor, n = Inf)

proportion_data <- by_area %>%
  group_by(year, area, income) %>%
  summarize(n = n(), rep_n = sum(party == 3), .groups = "drop") %>%
  mutate(percentile_band = bands[income], prop_rep = rep_n / n)

write_csv(inc_party_cor, "income_pid_correlations.csv")
write_csv(proportion_data, "income_pid_counts.csv")

plot_shares <- function(data, title) {
  colors <- c("US" = "#204F86", "Non-South" = "#A94432", "South" = "#006961")
  data <- mutate(data, count_row = if_else(area == "South", -.24, -.09))
  ggplot(data, aes(income, prop_rep, color = area, group = area)) +
    geom_hline(yintercept = 0, color = "grey60", linewidth = .3) +
    geom_line(linewidth = .6) +
    geom_point(size = 1.9) +
    geom_text(aes(y = count_row, label = n), size = 3.1) +
    facet_wrap(~year, ncol = 5) +
    scale_color_manual(values = colors, name = NULL) +
    scale_x_continuous(breaks = 1:5, labels = bands,
                       expand = expansion(add = .48)) +
    scale_y_continuous(limits = c(NA, 1), breaks = c(0, .25, .5, .75, 1),
                       labels = scales::label_percent(accuracy = 1),
                       expand = expansion(add = c(.08, .01))) +
    labs(
      title = title,
      subtitle = "Unweighted shares among White respondents, including Republican leaners. Counts below each panel give the sample size in each income band.",
      x = "Family income percentile band", y = "Share identifying as Republican",
      caption = "American National Election Studies, 1948–2020 Cumulative Data File (September 2022)."
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = "grey90", linewidth = .3),
      panel.spacing = grid::unit(13, "pt"),
      axis.text.x = element_text(size = 8.5, color = "grey20"),
      axis.text.y = element_text(size = 9, color = "grey30"),
      axis.title = element_text(size = 12),
      strip.text = element_text(face = "bold", size = 12),
      legend.position = if (n_distinct(data$area) == 1) "none" else "top",
      plot.title = element_text(face = "bold", size = 17),
      plot.title.position = "plot",
      plot.caption = element_text(hjust = 0, color = "grey35"),
      plot.margin = margin(12, 15, 12, 12)
    )
}

national <- plot_shares(
  filter(proportion_data, area == "US"),
  "Republican identification by family income"
)
regional <- plot_shares(
  filter(proportion_data, area != "US"),
  "Republican identification by family income in the South and elsewhere"
)
ggsave("income_band_prop_rep_over_time_white_anes.png", national,
       width = 14.5, height = 14, dpi = 180, device = ragg::agg_png)
ggsave("income_band_prop_rep_over_time_white_south_anes.png", regional,
       width = 14.5, height = 15.5, dpi = 180, device = ragg::agg_png)
