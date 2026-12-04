# ---------------------------------------------------------------------------
# ERA SYNTHESIS TABLE (Chapter 4, Section 4.4)
# One row per era: measurable signatures of the three periodisation buckets
# (matching f1_driver_summary: 1950-1968 | 1969-1993 | 1994-present)
# ---------------------------------------------------------------------------

# ---- Era labelling ---------------------------------------------------------
era_label <- function(year) {
  cut(year,
      breaks = c(1949, 1968, 1993, Inf),
      labels = c("Pioneering era (1950-1968)",
                 "Professionalisation (1969-1993)",
                 "Modern era (1994-present)"))
}

# ---- Base: one row per entry, with per-race winner's distance attached -----
# Abandonment definition per Chapter 3, PLACEHOLDER 1:
#   - abandoned = completed less than 90% of the winner's distance;
#   - shared drives of the 1950s attach one car's result to several drivers,
#     slightly double-counting entries (carry this caveat into the caption).
f1_era_entries <- f1_result_summary %>%
  group_by(year, round) %>%
  mutate(winner_distance = max(laps, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    era          = era_label(year),
    is_abandoned = laps < 0.9 * winner_distance
  )

# ---- Validation of the abandonment definition ------------------------------
# Should be ~0 (a "Finished" driver under 90% shouldn't exist, except in
# shortened races where the whole field falls below the nominal distance):
f1_era_entries %>% filter(is_abandoned, status == "Finished")   %>% nrow()
# Should also be ~0 (an "Abandoned" driver classified shouldn't exist):
f1_era_entries %>% filter(!is_abandoned, status == "Abandoned") %>% nrow()

# ---- Season champions -------------------------------------------------------
# Uses per-race `points`, summed over the season.
# NOTE: for retention-rule seasons this points-leader heuristic coincides
# with the official title holder in the vast majority of cases, but the
# authoritative mapping already exists in `differences` (Chapter 3, Section
# 3.5.2). To use official champions instead, join driverName_Champion from
# `differences` by year in place of the slice_max below.
season_champions <- f1_result_summary %>%
  group_by(year, driverName) %>%
  summarise(season_points = sum(points, na.rm = TRUE), .groups = "drop_last") %>%
  slice_max(season_points, n = 1, with_ties = FALSE) %>%
  ungroup()

# If `cumulPoints` turns out to be a within-season running total and you
# prefer deriving the total from it, replace the summarise above with:
#   summarise(season_points = last(cumulPoints[order(round)]), ...)
# Verify first whether cumulPoints grows across rounds for one driver.

# ---- Era synthesis table ----------------------------------------------------
era_synthesis_table <- f1_era_entries %>%
  group_by(era) %>%
  summarise(
    Seasons              = n_distinct(year),
    Races_per_season     = round(n_distinct(year, round) / n_distinct(year), 1),
    Drivers              = n_distinct(driverName),
    Winners              = n_distinct(driverName[positionOrder == 1]),
    Mean_abandonment_pct = round(mean(is_abandoned, na.rm = TRUE) * 100, 1)
  ) %>%
  left_join(
    season_champions %>%
      mutate(era = era_label(year)) %>%
      group_by(era) %>%
      summarise(Champions = n_distinct(driverName)),
    by = "era"
  ) %>%
  select(era, Seasons, Races_per_season, Drivers, Winners,
         Champions, Mean_abandonment_pct) %>%
  rename(Era                   = era,
         `Races/season`        = Races_per_season,
         `Mean abandonment (\\%)` = Mean_abandonment_pct)

# ---- Render (used in the 04-History.rmd chunk) -----------------------------
kbl(era_synthesis_table, format = "latex", booktabs = TRUE, escape = FALSE,
    linesep = "",
    caption = "Measurable Signatures of the Three Eras") %>%
  kableExtra::kable_styling(font_size = 9, latex_options = "hold_position")

# ---------------------------------------------------------------------------
# CHAPTER 4 : ERA-RESTRICTED PLOTS
# ---------------------------------------------------------------------------

library(ggplot2)

ERA_COLS <- c("Pioneering era (1950-1968)"      = "#E69F00",
              "Professionalisation (1969-1993)" = "#56B4E9",
              "Modern era (1994-present)"       = "#009E73")

# `f1_era_entries` (built by the era_synthesis_table block) already carries
# year, round, era, laps, winner_distance and is_abandoned per entry.

# ---------------------------------------------------------------------------
# 4.1 - plot_abandonment_ratio_era1
# Era-restricted version of Chapter 3, PLACEHOLDER 1:
# share of abandoned entries per season, 1950-1968, with rolling mean.
# ---------------------------------------------------------------------------
plot_abandonment_ratio_era1 <- f1_era_entries %>%
  filter(year <= 1968) %>%
  group_by(year) %>%
  summarise(abandonment_share = mean(is_abandoned, na.rm = TRUE),
            n_entries = n(), .groups = "drop") %>%
  mutate(rolling = zoo::rollapply(abandonment_share, width = 3,
                                  FUN = mean, partial = TRUE,
                                  align = "center")) %>%
  ggplot(aes(x = year)) +
  geom_col(aes(y = abandonment_share), alpha = 0.25,
           fill = ERA_COLS[["Pioneering era (1950-1968)"]]) +
  geom_line(aes(y = rolling), linewidth = 1,
            colour = ERA_COLS[["Pioneering era (1950-1968)"]]) +
  geom_point(aes(y = rolling), size = 1.5,
             colour = ERA_COLS[["Pioneering era (1950-1968)"]]) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  scale_x_continuous(breaks = seq(1950, 1968, by = 3)) +
  labs(title    = "Abandonment Ratio per Season, 1950-1968",
       subtitle = "Share of entries completing less than 90% of the winner's distance (3-season rolling mean)",
       x = "Season", y = "Abandoned entries") +
  theme_minimal(base_size = 11)

# ---------------------------------------------------------------------------
# 4.2 - plot_constructor_results_era2
# Era-restricted version of plotConstructorResults (Section 3.4.1):
# cumulative points per constructor, 1969-1993, top 5 of the era.
# NOTE: f1_result_summary shows no constructor column in the visible prefix;
# substitute the real column name below (constructorName assumed).
# ---------------------------------------------------------------------------
top_constructors_era2 <- f1_result_summary %>%
  filter(year >= 1969, year <= 1993) %>%
  group_by(constructorName) %>%
  summarise(total_points = sum(points, na.rm = TRUE), .groups = "drop") %>%
  slice_max(total_points, n = 5) %>%
  pull(constructorName)

plot_constructor_results_era2 <- f1_result_summary %>%
  filter(year >= 1969, year <= 1993,
         constructorName %in% top_constructors_era2) %>%
  group_by(constructorName, year) %>%
  summarise(season_points = sum(points, na.rm = TRUE), .groups = "drop") %>%
  group_by(constructorName) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(cumulative_points = cumsum(season_points)) %>%
  ungroup() %>%
  ggplot(aes(x = year, y = cumulative_points, colour = constructorName)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_colour_brewer(palette = "Dark2") +
  scale_x_continuous(breaks = seq(1970, 1990, by = 5)) +
  labs(title    = "Constructor Trajectories of the Professionalisation Era",
       subtitle = "Cumulative championship points, top 5 constructors, 1969-1993",
       x = "Season", y = "Cumulative points", colour = NULL) +
  theme_minimal(base_size = 11)

# ---------------------------------------------------------------------------
# 4.3 - wins_vs_races_era3
# Era-restricted version of wins_vs_races (Section 3.3.1):
# career wins vs career races for era-3 drivers, champions highlighted.
# ---------------------------------------------------------------------------
highlight_drivers <- c("Michael Schumacher", "Lewis Hamilton",
                       "Max Verstappen", "Fernando Alonso")

wins_vs_races_era3 <- f1_result_summary %>%
  filter(year >= 1994) %>%
  group_by(driverName) %>%
  summarise(races = n_distinct(year, round),
            wins  = n_distinct(ifelse(positionOrder == 1, round, NA),
                               na.rm = TRUE) +
              # count distinct races won; a driver can win a race
              # only once, so this equals row-level wins post-1959
              0,
            .groups = "drop") %>%
  # simpler and clearer:
  { f1_result_summary %>%
      filter(year >= 1994) %>%
      group_by(driverName) %>%
      summarise(races = n_distinct(year, round),
                wins  = n_distinct(year[positionOrder == 1],
                                   na.rm = TRUE),
                .groups = "drop") } %>%
  mutate(is_highlight = driverName %in% highlight_drivers) %>%
  ggplot(aes(x = races, y = wins)) +
  geom_point(aes(colour = is_highlight, size = is_highlight), alpha = 0.7) +
  geom_text(aes(label = driverName, colour = is_highlight),
            data = ~ filter(.x, is_highlight | wins > 40),
            vjust = -0.9, size = 2.8, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = "grey55", `TRUE` = "#009E73"),
                      guide = "none") +
  scale_size_manual(values = c(`FALSE` = 1.5, `TRUE` = 3), guide = "none") +
  labs(title    = "Wins vs Races in the Modern Era",
       subtitle = "Career wins vs career races, drivers active 1994-present",
       x = "Races contested", y = "Wins") +
  theme_minimal(base_size = 11)