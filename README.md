### Cor(Income, PID) Over Time

How does party identification vary with family income among White respondents to the American National Election Studies (ANES)?

The [correlations](income_pid_correlations.csv) use the five family income codes and the three party identification codes (1 Democrat, 2 independent, 3 Republican). ANES counts leaners with their party. The figures show the [share identifying as Republican](income_pid_counts.csv) in each income band. Lines connect the observed shares. The numbers below each panel give the sample sizes.

In 2020, the national correlation was −0.021 among 5,755 respondents. In the lowest income band, 443 of 981 (45.2%) identified as Republican. In the highest band, 167 of 362 (46.1%) did.

![Republican identification by family income among White ANES respondents](income_band_prop_rep_over_time_white_anes.png)

Regional samples can be small. In 1988, for example, the 40% in the highest income band in the South represents two of five respondents.

![Republican identification by family income among White ANES respondents in the South and elsewhere](income_band_prop_rep_over_time_white_south_anes.png)

### Data and replication

Both figures and the correlations describe the unweighted sample. The September 2022 [ANES cumulative file](data/anes_timeseries_cdf_csv_20220916.csv.zip) has 46,746 records in 29 waves with White respondents (`VCF0105a = 1`), reported family income (`VCF0114 = 1–5`) and party identification (`VCF0303 = 1–3`). No records in 1948, 1954 or 2002 meet all three criteria. The South is Census region 3 (`VCF0112`).

The [codebook](data/anes_timeseries_cdf_codebook_var_20220916.pdf) gives approximate percentile bands of 0–16, 17–33, 34–67, 68–95 and 96–100. Income refers to the current year before 1972 and the previous year from 1972 on. Race measurement also changed over time, from interviewer observation to self-report.

Run `Rscript --vanilla check.R` from the repository root with readr, dplyr, ggplot2, scales and ragg installed. It runs the [analysis](anes_inc_pid_over_time.R) directly from the ZIP archive, rebuilds both tables and figures, and checks them against the survey records.
