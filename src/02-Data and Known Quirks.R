# ---------------------------------------------------------------------------
# Load the analytics schema (formula1.db): the dbt-built f1summary view plus
# the season-scoped nationality correction tables promised in report §2.4.11.
# ---------------------------------------------------------------------------

con <- NULL

tryCatch({
  
  # Connect to the dbt-transformed analytics database
  con <- dbConnect(SQLite(), dbname = "data/formula1.db")
  
  # List all tables and views — informational only (does not distinguish
  # tables from views; use sqlite_master via dbGetQuery for that)
  tables <- dbListTables(con)
  message(sprintf("Database contains %d tables/views:", length(tables)))
  message(paste(tables, collapse = "\n"))
  
  # Load the nationality correction tables. These repair the "single
  # nationality retrojected onto all history" defect documented in §2.4.10
  # (e.g. Alfa Romeo recorded as Swiss even for its Italian-era entries,
  # Bertrand Gachot's Belgian/French dual nationality).
  # driver_nationality_corrections <- dbReadTable(con, "driver_nationality_corrections")
  # team_nationality_corrections <- dbReadTable(con, "team_nationality_corrections")
  
  # Attach to the global environment so report chunks can access them
  # regardless of where this script is sourced from
  # assign("driver_nationality_corrections", driver_nationality_corrections, envir = .GlobalEnv)
  # assign("team_nationality_corrections", team_nationality_corrections, envir = .GlobalEnv)
  
  # Load the f1_result_summary view: the main per-driver/per-constructor aggregate
  # used throughout Chapter 4 (EDA)
  f1_result_summary <- dbReadTable(con, "f1_result_summary")

  # Attach to the global environment (same rationale as above)
  assign("f1_result_summary", f1_result_summary, envir = .GlobalEnv)
  
  # Report what was loaded
  message(sprintf("Successfully loaded 'f1_result_summary' view with %d rows and %d columns",
                  nrow(f1_result_summary), ncol(f1_result_summary)))
  
  # Load the f1_driver_summary view: one row per driver with career
  # aggregates (wins, races, seasons, points, span) and title statistics
  # (titles, title_first, title_last, ratios), replicating the former
  # f1_summary construction from R (see Chapter 3 / EDA)
  f1_driver_summary <- dbReadTable(con, "f1_driver_summary")
  
  # Attach to the global environment (same rationale as above)
  assign("f1_driver_summary", f1_driver_summary, envir = .GlobalEnv)
  
  # Report what was loaded
  message(sprintf("Successfully loaded 'f1_driver_summary' view with %d rows and %d columns",
                  nrow(f1_driver_summary), ncol(f1_driver_summary)))
  
  # Load the f1_season_summary view: one row per driver-season with
  # full standings (constructor, countries, age, season points, best
  # cumulative championship points, standings position) and the number
  # of titles the driver had won strictly before that season
  f1_season_summary <- dbReadTable(con, "f1_season_summary")
  
  # Attach to the global environment (same rationale as above)
  assign("f1_season_summary", f1_season_summary, envir = .GlobalEnv)
  
  # Report what was loaded
  message(sprintf("Successfully loaded 'f1_season_summary' view with %d rows and %d columns",
                  nrow(f1_season_summary), ncol(f1_season_summary)))
  
}, error = function(e) {
  
  # Report any failure (missing dbt output, stale database, ...)
  message(sprintf("Error during database import: %s", conditionMessage(e)))
  
}, finally = {
  
  # Always close the connection if it was opened
  if (!is.null(con)) {
    tryCatch(
      dbDisconnect(con),
      warning = function(w) message("Warning while closing connection: ", conditionMessage(w))
    )
  }
  con <- NULL
  
})

# ---------------------------------------------------------------------------
# Races with more than one recorded winner (shared drives, cf. report §2.4.3)
# ---------------------------------------------------------------------------

# Count how many drivers are recorded in position 1 for each race session;
# keep only sessions where more than one driver shares the win.
shared_positions <- f1_result_summary %>%
  filter(!is.na(positionOrder)) %>%
  group_by(year, round, positionOrder) %>%
  summarise(circuit = first(circuit), n = n(), .groups = "drop") %>%
  filter(n > 1) %>%
  arrange(year, round, positionOrder)

multi_winner_races <- shared_positions %>% filter(positionOrder == 1)

shared_positions_extract <- shared_positions %>% slice_head(n = 5)

# ---------------------------------------------------------------------------
# Survey of fractional point values (cf. report §2.4.5)
# ---------------------------------------------------------------------------

# All non-integer point values in the export, grouped by their fractional
# part. Rounding to 3 decimals before counting is essential: the 1/7-point
# shares of the 1954 British GP are stored as binary floats whose low-order
# digits differ row to row, so without round() identical fractions would
# split into several near-identical groups (e.g. four 0.14 buckets instead
# of one).
fractional_points_survey <- f1_result_summary %>%
  filter(!is.na(points), points %% 1 != 0) %>%              # fractional values only
  mutate(fractional_part = round(points %% 1, 3)) %>%       # normalise float noise
  count(fractional_part, name = "n_rows") %>%
  arrange(desc(n_rows))                                     # most common first

# ---------------------------------------------------------------------------
# Fine fractions: values that are neither integers nor exact halves
# (cf. report §2.4.6) — the 1/7 shares of the 1954 British GP and the
# 4/3 shares of the 1955 Argentine GP
# ---------------------------------------------------------------------------
flag_prefix <- function(path, width = "0.25cm") {
  if (is.na(path) || !nzchar(path)) return("")
  full <- normalizePath(here::here(path), winslash = "/", mustWork = FALSE)
  sprintf("\\includegraphics[width=%s]{%s} ", width, full)
}

fine_fraction_rows <- f1_result_summary %>%
  filter(points %% 1 != 0, abs(points %% 1 - 0.5) > 1e-9) %>%
  mutate(constructorName = paste0(map_chr(constructorImage, flag_prefix), constructorName),
         driverName      = paste0(map_chr(driverImage, flag_prefix), driverName)) %>%
  mutate(fastestlap = coalesce(as.integer(is_fastest_lap), 0L)) %>%
  select(year, circuit,
         driver      = driverName,
         constructor = constructorName,
         position    = positionOrder,
         points, fastestlap)

# ---------------------------------------------------------------------------
# Ineligible drivers who nevertheless scored points (cf. report §2.4.8)
# ---------------------------------------------------------------------------

# Violation of the eligibility/points correspondence: rows flagged as
# ineligible (is_eligible_for_points == "f") yet carrying positive points.
# Expected to return exactly ONE row — Fangio's uncollected 1.5 share at
# the 1956 Monaco GP, where the points column preserves the notional share
# while the flag records that it went unawarded. If this ever returns more
# rows (or none), Jolpica or the dbt layer has changed and §2.4.8's prose
# ("violates this expectation exactly once") must be revisited.
ineligible_scorers <- f1_result_summary %>%
  filter(!is.na(points),
         is_eligible_for_points == "f",
         points > 0) %>%
  mutate(constructorName = paste0(map_chr(constructorImage, flag_prefix), constructorName),
         driverName      = paste0(map_chr(driverImage, flag_prefix), driverName)) %>%
  transmute(year, circuit, driver = driverName,
            constructor = constructorName, position = positionOrder, points, status, laps) %>%
  arrange(year, circuit)

# ---------------------------------------------------------------------------
# Context for the eligibility violation: Ferrari entries at the 1956
# Monaco GP (cf. report §2.4.8)
# ---------------------------------------------------------------------------

# All Ferrari entries in the race where Fangio's ineligible 1.5 share
# occurred. The extract shows, in one view:
#   - the shared second place (Fangio + Collins, car #26), where Fangio's
#     extra point vs Collins is the era's fastest-lap bonus;
#   - the shared fourth place (Castellotti + Fangio, car #20, "+1 Lap"),
#     where Fangio's 1.5 is flagged eligible = "f" — the single violating
#     row singled out by ineligible_scorers above;
#   - Castellotti's and Musso's retirements, still classified — the
#     classified-but-retired convention §2.4.9 relies on.
# Constant columns (year, circuit, team) are dropped to save table width.
ferrari_monaco_1956 <- f1_result_summary %>%
  filter(year == 1956,
         constructorName == "Ferrari",
         circuit == "Monaco Grand Prix") %>%
  transmute(car = car_number, driverImage, driverName, positionOrder, points,
            eligible = is_eligible_for_points,
            status, laps) %>%
  arrange(positionOrder) %>%
  mutate(driver = paste0(map_chr(driverImage, flag_prefix), driverName)) %>%
  select(car, driver, position = positionOrder, points, eligible, status, laps)

# ---------------------------------------------------------------------------
# Cars entered per constructor per race (cf. report §2.4.9)
# ---------------------------------------------------------------------------

# Motivated by ferrari_monaco_1956, which shows FOUR Ferrari cars at the
# 1956 Monaco GP — surprising from a modern viewpoint, where regulations
# cap constructors at two entries per race. Is multi-car entries an era
# artefact, or a one-off?

# One row per constructor per race: count the DISTINCT car numbers the
# team fielded. filter(!is.na(car_number)) drops unnumbered entries, and
# n_distinct() guards against the same car appearing twice in the results
# (e.g. a driver swap mid-race sharing one car number).
# circuit is kept in the grouping purely as a readable label alongside
# the (year, round_id) race identifier — it is functionally determined
# by them and does not change the grain.
cars_per_race <- f1_result_summary %>%
  filter(!is.na(car_number)) %>%          # drop unnumbered entries, if any
  group_by(year, round, constructorImage, constructorName, circuit) %>%
  summarise(cars = n_distinct(car_number), .groups = "drop")

# Quick look at the shape: earliest seasons first, so the multi-car era
# is what the reader sees before the summary numbers below.
cars_per_race %>% head(10)

# Races where a constructor fielded more than 2 cars — most extreme first
cars_per_race_extremes <- cars_per_race %>%
  filter(cars > 10) %>%
  mutate(constructor = paste0(map_chr(constructorImage, flag_prefix), constructorName)) %>%
  transmute(year, circuit, constructor, cars) %>%
  arrange(desc(cars), year)

# How unusual are multi-car entries overall? The MEAN of ~2.02 cars per
# constructor per race suggests the two-car norm dominates the whole
# 1950–present sample — the historical excess is concentrated, not
# systematic.
mean_cars_per_race <- mean(cars_per_race$cars)

# The MAXIMUM, 23 cars fielded by a single constructor in one race, is
# far beyond anything seen today — establishing that multi-car entries
# were not merely tolerated but extreme in the early years.
max_cars_per_race <- max(cars_per_race$cars)

# Where do those extremes come from? Filtering races with more than 10
# cars per constructor reveals that nearly all of them are Kurtis-Kraft
# entries at the Indianapolis 500 — the Indy roadster era, when teams
# routinely entered a dozen or more cars. The phenomenon is therefore
# track-specific (oval racing at Indy), not an F1-wide convention of
# the period.
cars_per_race %>% filter(cars > 10)

# ---------------------------------------------------------------------------
# Unclassified drivers who nevertheless scored points (cf. report §2.4.10)
# ---------------------------------------------------------------------------

# Mirror image of ineligible_scorers: rows flagged as unclassified
# (is_classified == "f") yet carrying positive points. This is NOT a single
# anomaly but a group with one coherent explanation — the fastest-lap bonus
# point: a driver who sets the fastest lap and then retires (mechanical
# failure, accident, or disqualification) cannot be classified, yet the
# bonus point earned remains attached to his name.
#
# Corroboration structure (used in the prose):
#   - is_fastest_lap == 1
#
# Historical curiosity embedded here: Stirling Moss at the 1959 French GP —
# disqualified after setting the fastest lap, the only disqualified driver
# of the period to score a championship point.
unclassified_scorers <- f1_result_summary %>%
  filter(!is.na(points),
         is_classified == "f",
         points > 0) %>%
  transmute(year, circuit, driverImage, driverName,
            constructorImage, constructorName, position = positionOrder, points, status, fastestlap = is_fastest_lap) %>%
  arrange(year, circuit)
unclassified_scorers <- unclassified_scorers %>%
  mutate(constructor = paste0(map_chr(constructorImage, flag_prefix), constructorName),
         driver = paste0(map_chr(driverImage, flag_prefix), driverName)) %>%
  select(year, circuit, driver, constructor, position, points, status, fastestlap)