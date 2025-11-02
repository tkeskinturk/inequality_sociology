
# - sociology's inequality problem --------------------------------- #
# - viz ------------------------------------------------------------ #

### note: this script
###       (a) collects & cleans data from ASR, AJS, ARS, and SF,
###       (b) describes the trajectory of "inequality" in sociology.

rm(list = ls()) # clean-up
pacman::p_load(hrbrthemes, tidyverse, wesanderson)

# --- data
ineq <- read.csv("data/ineq_articles.csv") |>
  summarize(ineq = n(), .by = c("year", "journal")) |>
  filter(year >= 1940 & year <= 2019) |>
  arrange(journal, year)
full <-
  bind_rows(
    read.csv("data/counts_ars.csv"),
    read.csv("data/counts_ssf.csv")
  ) |>
  summarize(full = n(), .by = c("year", "journal")) |>
  bind_rows(read.csv("data/counts_asr.csv") |>
    mutate(journal = "American Sociological Review") |>
    select(year, journal, full)) |>
  filter(year >= 1940 & year <= 2019) |>
  arrange(journal, year)

# --- organize
d <- full |>
  left_join(ineq, by = c("year", "journal")) |>
  mutate(
    ineq =
      ifelse(is.na(ineq) == TRUE, 0, ineq)
  )
d <- d |>
  mutate(per = ineq / full) |>
  filter(is.na(journal) == FALSE)

# --- plot
png(
  "ineq_plot.png",
  w = 10,
  h = 6,
  units = "in",
  res = 500
)
d |>
  select(year, journal, per) |>
  ggplot(aes(x = year, y = per, col = journal)) +
  geom_point() +
  geom_smooth() +
  theme_ipsum_rc() +
  theme(legend.position = "none") +
  facet_wrap(~journal) +
  scale_color_manual(values = wesanderson::wes_palette("IsleofDogs1", n = 4)) +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 10)) +
  labs(
    title = 
      "Inequality in Sociology",
    subtitle = 
      "The % of Articles Using the Word Inequality Across 4 Journals, 1940-2019",
    caption = 
      "Data compiled from Constellate.",
    x = "Year", y = "% Usage"
  )
dev.off()

# ------------------------------------------------------------------ #
