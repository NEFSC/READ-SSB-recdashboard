library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)

set.seed(123)
# NOTE ON SUMMER FLOUNDER / BLACK SEA BASS / SCUP: the current data files hold
# only cod and haddock, so the code that reads in or offers the three SFSBSB
# stocks is commented out. Search for "SFSBSB-OFF" to find every spot; uncomment
# them all once updated files for those stocks are in data/main.

# ── Mode codes ────────────────────────────────────────────────────────────────
# Every source is mapped to the same for_hire/private/shore vocabulary. Handles
# the short codes in the current files (fh/pr/sh) and the older long names.
recode_mode <- function(mode) {
  dplyr::case_when(
    mode %in% c("fh", "charter", "headboat") ~ "for_hire",
    mode == "pr" ~ "private",
    mode == "sh" ~ "shore",
    TRUE ~ mode
  )
}

# ── Load trip_catch RDS (cod/haddock) ─────────────────────────────────────────
trip_catch_raw <- tryCatch(
  readRDS(here::here("data", "main", "trip_catch_gf.Rds")),
  error = function(e) readRDS("data/main/trip_catch_gf.Rds")
) %>%
  dplyr::ungroup()

trips_data <- trip_catch_raw %>%
  filter(metric == "directed trips") %>%
  mutate(wave = as.integer(wave), year = as.integer(year),
         mode = recode_mode(mode)) %>%
  group_by(across(-value)) %>%
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop")

catch_data <- trip_catch_raw %>%
  filter(metric %in% c("harvest", "catch", "discards")) %>%
  mutate(wave = as.integer(wave), year = as.integer(year),
         common = tools::toTitleCase(common),
         mode = recode_mode(mode)) %>%
  group_by(across(-value)) %>%
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop")

# SFSBSB-OFF: no trip/catch file for these stocks yet. When re-enabling, the file
# needs a management_cycle column, otherwise the cycle filter drops its rows.
# ── Load Trip/Catch RDS for Summer Flounder, Black Sea Bass & Scup ────────────
# NEW SPECIES: adds these three mid-Atlantic stocks (fishery = "SFSBSB") to the
# existing trips/catch metrics. Unlike the cod/haddock CSV, this source is
# state-level (has a "state" column), so it powers the State checkbox filter.
# Modes (charter/headboat/private/shore) are mapped to the same
# for_hire/private/shore vocabulary used everywhere else, and common names are
# title-cased to match the existing species_map convention
# ("Summerflounder"/"Blackseabass"/"Scup").
# trip_catch_sfsbsb_raw <- tryCatch(
#   readRDS(here::here("data", "main", "trip_catch_sfsbsb2026-08-25.Rds")),
#   error = function(e) readRDS("data/main/trip_catch_sfsbsb2026-08-25.Rds")
# )
#
# trip_catch_sfsbsb <- trip_catch_sfsbsb_raw %>%
#   dplyr::ungroup() %>%
#   mutate(wave = as.integer(wave), year = as.integer(year),
#          common = tools::toTitleCase(common),
#          mode = dplyr::case_when(
#            mode %in% c("charter", "headboat") ~ "for_hire",
#            TRUE ~ mode
#          ))
#
# trips_data_sfsbsb <- trip_catch_sfsbsb %>%
#   filter(metric == "directed trips") %>%
#   group_by(across(-value)) %>%
#   summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
#
# catch_data_sfsbsb <- trip_catch_sfsbsb %>%
#   filter(metric %in% c("harvest", "catch", "discards")) %>%
#   group_by(across(-value)) %>%
#   summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
#
# # Align shared-column types before binding. The CSV-derived trips_data/catch_data
# # never touch data_version, so it stays character from read.csv(), while the RDS
# # gives data_version as class Date — bind_rows() errors on that mismatch. This
# # coerces any shared column on the new side to match the old side's type, so it's
# # robust to that (and any similar) mismatch without needing to know the CSV's
# # exact schema.
# align_types <- function(new_df, ref_df) {
#   for (col in intersect(names(new_df), names(ref_df))) {
#     ref_class <- class(ref_df[[col]])[1]
#     if (!identical(class(new_df[[col]])[1], ref_class)) {
#       new_df[[col]] <- switch(ref_class,
#         "Date"      = as.Date(new_df[[col]]),
#         "character" = as.character(new_df[[col]]),
#         "numeric"   = as.numeric(new_df[[col]]),
#         "double"    = as.double(new_df[[col]]),
#         "integer"   = as.integer(new_df[[col]]),
#         "factor"    = as.character(new_df[[col]]),
#         new_df[[col]]
#       )
#     }
#   }
#   new_df
# }
#
# trips_data_sfsbsb <- align_types(trips_data_sfsbsb, trips_data)
# catch_data_sfsbsb <- align_types(catch_data_sfsbsb, catch_data)
#
# trips_data <- dplyr::bind_rows(trips_data, trips_data_sfsbsb)
# catch_data <- dplyr::bind_rows(catch_data, catch_data_sfsbsb)

# Friendlier display label for the SFSBSB fishery code in the Fishery dropdown
# (underlying value passed to the server stays "SFSBSB").
fishery_display_labels <- function(fishery_values) {
  setNames(fishery_values,
           ifelse(fishery_values == "SFSBSB",
                  "Summer Flounder / Black Sea Bass / Scup",
                  fishery_values))
}

# Shared species -> common-name-key map for the catch/trips (MRIP) metrics,
# covering cod/haddock; SF/BSB/Scup are switched off until their data are added.
catch_tc_species_map <- c(
  "Atlantic Cod"     = "Atlanticcod",
  "Haddock"          = "Haddock"
  # SFSBSB-OFF (add a comma after the Haddock line when re-enabling)
  # "Summer Flounder"  = "Summerflounder",
  # "Black Sea Bass"   = "Blackseabass",
  # "Scup"             = "Scup"
)

# ── Load NAA RDS files ────────────────────────────────────────────────────────
pivot_naa_long <- function(df) {
  age_cols <- grep("^age\\d+$", names(df), value = TRUE)
  df %>%
    tidyr::pivot_longer(cols = all_of(age_cols),
                        names_to  = "age",
                        values_to = "naa") %>%
    mutate(age = as.integer(sub("age", "", age)))
}

parse_metric_naa <- function(df) {
  # Handles both the older cod/haddock convention ("Numbers of Age 1") and the
  # newer species files ("2024 Numbers at Age 1" / "2026 Projected Numbers At Age 1")
  # — age is just the trailing number, and metric_parsed strips any leading year
  # and trailing "of/at Age N" (case-insensitive, since capitalization varies).
  df %>%
    mutate(
      age           = as.integer(str_extract(metric, "\\d+$")),
      metric_parsed = metric %>%
        str_remove("^\\d{4}\\s+") %>%
        str_remove(stringr::regex("\\s+(of|at)\\s+Age\\s*\\d+$", ignore_case = TRUE))
    )
}

# Cod/haddock NAA files now carry a management_cycle column ("2026" / "2027"), The column is stored as a glue
# string, so it's coerced to plain character here for clean filtering.
read_naa_cycle <- function(file) {
  readRDS(here::here("data", "main", file)) %>%
    dplyr::ungroup() %>%
    mutate(management_cycle = as.character(management_cycle)) %>%
    parse_metric_naa()
}

naa_data <- list(
  cod_historical     = read_naa_cycle("WGOM_Cod_historical_NAA.Rds"),
  cod_projected      = read_naa_cycle("WGOM_Cod_projected_NAA.Rds"),
  haddock_historical = read_naa_cycle("GOM_Haddock_historical_NAA.Rds"),
  haddock_projected  = read_naa_cycle("GOM_Haddock_projected_NAA.Rds")

  # SFSBSB-OFF (add a comma after the haddock_projected line when re-enabling)
  # bsb_n_historical   = parse_metric_naa(readRDS(here::here("data", "main", "BlackSeaBassNorth_historicalNAA_2026_07_30.Rds"))),
  # bsb_n_projected    = parse_metric_naa(readRDS(here::here("data", "main", "BlackSeaBassNorth_projectedNAA_2026_07_30.Rds"))),
  # bsb_s_historical   = parse_metric_naa(readRDS(here::here("data", "main", "BlackSeaBassSouth_historicalNAA_2026_07_30.Rds"))),
  # bsb_s_projected    = parse_metric_naa(readRDS(here::here("data", "main", "BlackSeaBassSouth_projectedNAA_2026_07_30.Rds"))),
  #
  # scup_historical   = parse_metric_naa(readRDS(here::here("data", "main", "Scup_historicalNAA_2026_07_30.Rds"))),
  # scup_projected    = parse_metric_naa(readRDS(here::here("data", "main", "Scup_projectedNAA_2026_07_30.Rds"))),
  # sf_historical     = parse_metric_naa(readRDS(here::here("data", "main", "SummerFlounder_historicalNAA_2026_07_30.Rds"))),
  # sf_projected      = parse_metric_naa(readRDS(here::here("data", "main", "SummerFlounder_projectedNAA_2026_07_30.Rds")))
)

# ── Load Catch-per-Trip RDS ───────────────────────────────────────────────────
# NEW METRIC: leaves all other metrics untouched. Modes are mapped to the same
# for_hire/private/shore vocabulary used by the trips/catch controls, and common
# names are title-cased to match the existing species_map ("Atlanticcod"/"Haddock").
cpt_raw <- tryCatch(
  readRDS(here::here("data", "main", "rdb_catch_per_trip.Rds")),
  error = function(e) readRDS("data/main/rdb_catch_per_trip.Rds")
)

cpt_data <- cpt_raw %>%
  mutate(
    year   = as.integer(year),
    wave   = as.integer(wave),
    month  = as.integer(month),
    common = tools::toTitleCase(common),
    mode   = recode_mode(mode)
  )

# ── Load Simulated Directed Trips RDS ─────────────────────────────────────────
# NEW METRIC: calibrated directed trips by month and mode, split into weekday and
# weekend (the "metric" column). Fishery-wide, so it has no species dimension.
dtrips_raw <- tryCatch(
  readRDS(here::here("data", "main", "rdb_dtrips.Rds")),
  error = function(e) readRDS("data/main/rdb_dtrips.Rds")
)

dtrips_data <- dtrips_raw %>%
  dplyr::ungroup() %>%
  mutate(
    year     = as.integer(year),
    month    = as.integer(month),
    mode     = recode_mode(mode),
    day_type = factor(tools::toTitleCase(metric), levels = c("Weekday", "Weekend"))
  )

# ── Load Catch-at-Length RDS ──────────────────────────────────────────────────
# NEW METRIC: metric column encodes "<season> <length>" (e.g. "summer 6.7"), so
# season and the numeric length (used for the x-axis) are parsed out here. The
# "units" column distinguishes projected vs. baseline (fitted/observed) values;
# common names are title-cased to match the existing species_map ("Atlanticcod"/"Haddock").
catch_len_raw <- tryCatch(
  readRDS(here::here("data", "main", "rdb_catch_at_length.Rds")),
  error = function(e) readRDS("data/main/rdb_catch_at_length.Rds")
)

catch_len_data <- catch_len_raw %>%
  mutate(
    common = tools::toTitleCase(common),
    season = stringr::str_extract(metric, "^[A-Za-z]+"),
    length = as.numeric(stringr::str_extract(metric, "[0-9.]+$"))
  )

# ── Management cycle ──────────────────────────────────────────────────────────
# Choices come from every loaded dataset that has a management_cycle column, so
# new cycles appear automatically when the data are updated. The dropdown
# defaults to the latest (max) cycle.
cycle_sources <- c(naa_data,
                   list(trips_data, catch_data, cpt_data, dtrips_data, catch_len_data))

management_cycle_choices <- cycle_sources %>%
  lapply(function(df) if ("management_cycle" %in% names(df))
    as.character(df$management_cycle)) %>%
  unlist() %>%
  unique() %>%
  na.omit() %>%
  as.character() %>%
  sort()

default_management_cycle <- if (length(management_cycle_choices) > 0)
  as.character(max(as.numeric(management_cycle_choices))) else NULL

# Filters a dataset to the selected cycle. Datasets with no management_cycle
# column are returned unchanged. If the dataset has the column but no rows for
# the selected cycle, a message is shown instead of an empty plot.
filter_cycle <- function(df, cycle) {
  if (is.null(df) || !"management_cycle" %in% names(df) || is.null(cycle) || cycle == "") {
    return(df)
  }
  out <- df[as.character(df$management_cycle) == cycle &
              !is.na(df$management_cycle), , drop = FALSE]
  shiny::validate(shiny::need(nrow(out) > 0,
                              paste0("No data available for management cycle ", cycle,
                                     " for this selection.")))
  out
}

# Same filter without the message — used to build the year/wave/month checkboxes,
# so they only list values that exist in the selected cycle.
cycle_rows <- function(df, cycle) {
  if (!"management_cycle" %in% names(df) || is.null(cycle) || cycle == "") return(df)
  df[as.character(df$management_cycle) %in% cycle, , drop = FALSE]
}

# ── All-years data for Catch - MRIP and Catch per trip - MRIP ─────────────────
# These two metrics have no Management Cycle dropdown and show every year in the
# data. A year can appear in more than one cycle (e.g. 2025 is in both 2026 and
# 2027), so each year is taken from its latest cycle only, to avoid counting it
# twice. Dropping the management_cycle column is what hides the dropdown and
# removes the cycle from the title for these metrics.
latest_cycle_per_year <- function(df) {
  if (!"management_cycle" %in% names(df)) return(df)
  df %>%
    mutate(.cycle = as.numeric(as.character(management_cycle))) %>%
    group_by(fishery, year) %>%
    filter(.cycle == max(.cycle)) %>%
    ungroup() %>%
    select(-.cycle, -management_cycle)
}

catch_all_years <- latest_cycle_per_year(catch_data)
trips_all_years <- latest_cycle_per_year(trips_data)

# ── Colour palettes ───────────────────────────────────────────────────────────
mode_colors_tc <- c("for_hire" = "#003087",
                    "private"  = "#5EB6D9",
                    "shore"    = "#C6E6F0")

# Catch - MRIP by wave: one colour per year, darker shade = harvest and lighter
# shade = discards. Colours are assigned from all years in the data, so a year
# keeps its colour when others are unticked. Add a pair to extend the palette
# (it repeats after the last pair).
catch_year_shades <- list(
  c(Harvest = "#003087", Discards = "#8FB3E8"),  # blue
  c(Harvest = "#B34700", Discards = "#FDBE85"),  # orange
  c(Harvest = "#00695C", Discards = "#86D1C4"),  # teal
  c(Harvest = "#5E2A84", Discards = "#C9A9E0"),  # purple
  c(Harvest = "#8C1D40", Discards = "#EFA3B8"),  # red
  c(Harvest = "#4D4D4D", Discards = "#BDBDBD")   # grey
)
catch_year_colors <- unlist(lapply(seq_along(sort(unique(catch_all_years$year))), function(i) {
  shades <- catch_year_shades[[(i - 1) %% length(catch_year_shades) + 1]]
  setNames(shades, paste(sort(unique(catch_all_years$year))[i], names(shades)))
}))

# Directed Trips - MRIP: one colour per year (same hues as Catch - MRIP), with a
# shade per mode: darkest = private, then for hire, then shore.
trips_year_shades <- list(
  c("Private" = "#003087", "For Hire" = "#6C9BE0", "Shore" = "#CFDFF7"),  # blue
  c("Private" = "#B34700", "For Hire" = "#F79646", "Shore" = "#FDDDBD"),  # orange
  c("Private" = "#00695C", "For Hire" = "#4DB6A5", "Shore" = "#C5E9E2"),  # teal
  c("Private" = "#5E2A84", "For Hire" = "#A678CC", "Shore" = "#E2D2EF"),  # purple
  c("Private" = "#8C1D40", "For Hire" = "#DB7391", "Shore" = "#F6D0DA"),  # red
  c("Private" = "#4D4D4D", "For Hire" = "#969696", "Shore" = "#D9D9D9")   # grey
)
trips_color_years <- unique(c(sort(unique(catch_all_years$year)),
                              sort(unique(trips_data$year))))
trips_year_colors <- unlist(lapply(seq_along(trips_color_years), function(i) {
  shades <- trips_year_shades[[(i - 1) %% length(trips_year_shades) + 1]]
  setNames(shades, paste(trips_color_years[i], names(shades)))
}))

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_fillable(
  theme = bs_theme(
    version   = 5,
    bg        = "#F1F2F3",
    fg        = "#323C46",
    primary   = "#0085CA",
    secondary = "#5EB6D9",
    base_font = font_google("Open Sans")
  ),
  
  shinyjs::useShinyjs(),
  
  tags$input(id = "current_tab", type = "hidden", value = "overview"),
  
  # ── Banner + Nav ────────────────────────────────────────────────────────────
  div(
    style = "
      background-color: #003087;
      border-bottom: 4px solid #0085CA;
      margin: 0;
      padding: 5px 30px;
      display: flex;
      flex-direction: column;
      box-sizing: border-box;
    ",
    
    div(
      style = "display: flex; justify-content: space-between; align-items: center; width: 100%;",
      
      div(
        style = "display: flex; align-items: center; gap: 12px;",
        img(
          src    = "https://www.fisheries.noaa.gov/themes/custom/noaa_components/images/fisheries_header_logo_jul2019.png",
          height = "50px",
          style  = "display: block; vertical-align: top; margin: 0; padding: 0;"
        ),
        div(
          h3("Recreational Fisheries DST Dashboard",
             style = "color: white; margin: 0; padding: 0; font-weight: 700; font-size: 18px; line-height: 1;"),
          div("Northeast & Mid-Atlantic Region",
              style = "color: #C6E6F0; font-size: 11px; margin: 0; padding: 0; line-height: 1;")
        )
      )
    ),
    
    div(
      style = "display: flex; gap: 5px; align-items: center; margin-top: 5px; height: 35px;",
      
      actionLink("nav_overview", "Overview",
                 style = "color: white; font-size: 12.5px; font-weight: 600; padding: 5px 15px; cursor: pointer; margin: 0; line-height: 1; text-decoration: none;",
                 class = "nav-link active-nav"),
      
      actionLink("nav_documentation", "Documentation",
                 style = "color: white; font-size: 12.5px; font-weight: 600; padding: 5px 15px; cursor: pointer; margin: 0; line-height: 1; text-decoration: none;",
                 class = "nav-link")
    )
  ),
  
  tags$style(HTML("
    .nav-link {
      border-bottom: 3px solid transparent;
      transition: border-bottom 0.3s;
    }
    .active-nav {
      border-bottom: 3px solid #0085CA !important;
    }
  ")),
  
  # ── Overview panel ──────────────────────────────────────────────────────────
  div(id = "overview_panel",
      layout_sidebar(
        sidebar = sidebar(
          width = 280,
          style = "background-color: #ffffff; border-right: 1px solid #CBCFD1;",
          
          # Stock selector — hidden for trips/catch metrics
          div(id = "stock_selector",
              div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                  "Stock"),
              selectInput("species", NULL,
                          # SFSBSB-OFF: "Summer Flounder", "Black Sea Bass", "Scup"
                          choices  = c("Atlantic Cod", "Haddock"),
                          selected = "Atlantic Cod")
          ),
          
          # Data Metric — now includes Trips, Catch, and Catch per Trip
          div(
            style = "margin-top: 15px;",
            div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                "Data Metric"),
            selectInput("data_metric", NULL,
                        choices = c(
                          "Numbers at Age - Stock Assessment"    = "naa",
                          "Directed Trips - MRIP"                = "trips",
                          "Catch - MRIP"                         = "catch_tc",
                          "Catch per trip - MRIP"                = "cpt_mrip",
                          "Simulated Catch per trip - model intermediate"  = "cpt",
                          "Simulated Directed Trips - model intermediate" = "dtrips",
                          "Simulated Catch-at-Length - model intermediate" = "catch_len"
                        ),
                        selected = "naa")
          ),

          # Management cycle — filters every dataset that has a management_cycle
          # column; defaults to the latest cycle in the data. Starts hidden and is
          # shown by the server only when the current data has that column.
          shinyjs::hidden(
            div(id = "management_cycle_control",
                div(
                  style = "margin-top: 15px;",
                  div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                      "Management Cycle"),
                  selectInput("management_cycle", NULL,
                              choices  = management_cycle_choices,
                              selected = default_management_cycle)
                )
            )
          ),
          
          # Fishing Mode — for standard fish data metrics
          div(id = "fishing_mode_control",
              div(
                style = "margin-top: 15px;",
                div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                    "Fishing Mode"),
                checkboxGroupInput("mode", NULL,
                                   choices  = c("Shore", "Private", "For Hire"),
                                   selected = c("Shore", "Private", "For Hire"))
              )
          ),
          
          # Fishing Mode — for trips/catch/catch-per-trip CSV metrics
          div(id = "tc_mode_control",
              div(
                style = "margin-top: 15px;",
                div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                    "Fishing Mode"),
                checkboxGroupInput("tc_mode", NULL,
                                   choices  = c("For Hire" = "for_hire", "Private" = "private", "Shore" = "shore"),
                                   selected = c("for_hire", "private", "shore"))
              )
          ),
          
          # Fishing Mode for Catch per trip - MRIP: all modes combined (default) or
          # one mode at a time. Shore is removed by the server when it has no data.
          shinyjs::hidden(
            div(id = "cpt_mrip_mode_control",
                div(
                  style = "margin-top: 15px;",
                  div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                      "Fishing Mode"),
                  radioButtons("cpt_mrip_mode", NULL,
                               choices  = c("All Modes Combined" = "all", "For Hire" = "for_hire",
                                            "Private" = "private", "Shore" = "shore"),
                               selected = "all")
                )
            )
          ),

          # Season — only shown when data_metric == "catch_len"
          div(id = "season_control",
              div(
                style = "margin-top: 15px;",
                div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                    "Season"),
                checkboxGroupInput("catch_len_season", NULL,
                                   choices  = c("Summer" = "summer", "Winter" = "winter"),
                                   selected = c("summer", "winter"))
              )
          ),
          
          # Catch metric sub-selector — only shown when data_metric == "catch_tc"
          div(id = "catch_metric_control",
              div(
                style = "margin-top: 15px;",
                div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                    "Catch Type"),
                selectInput("tc_catch_type", NULL,
                            choices  = c("Harvest" = "harvest", "Discards" = "discards", "Total Catch" = "catch"),
                            selected = "harvest")
              )
          ),
          
          # Fishery selector — only for trips/catch metrics
          div(id = "fishery_control",
              div(
                style = "margin-top: 15px;",
                div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                    "Fishery"),
                selectInput("tc_fishery", NULL,
                            choices  = fishery_display_labels(sort(unique(trips_data$fishery))),
                            selected = sort(unique(trips_data$fishery))[1])
              )
          ),
          
          # State selector — mid-atlantic species only (Catch: species-driven;
          # Trips: driven by the SFSBSB fishery selection instead, since Trips
          # has no species dimension of its own)
          conditionalPanel(
            condition = "((input.data_metric == 'catch_tc' || input.data_metric == 'cpt_mrip') && (input.species == 'Summer Flounder' || input.species == 'Black Sea Bass' || input.species == 'Scup')) || (input.data_metric == 'trips' && input.tc_fishery == 'SFSBSB')",
            div(
              style = "margin-top: 15px;",
              div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                  "State"),
              checkboxGroupInput("state", NULL,
                                 choices  = c("MA", "RI", "CT", "NY", "NJ", "DE", "MD", "VA", "NC"),
                                 selected = c("MA", "RI", "CT", "NY", "NJ", "DE", "MD", "VA", "NC"))
            )
          ),
          
          # Time Interval
          div(id = "time_interval_control",
              div(
                style = "margin-top: 15px;",
                div(style = "background-color: #003087; color: white; padding: 8px 12px; margin: -10px -10px 10px -10px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                    "Time Interval"),
                
                # Standard + trips/catch time options
                div(id = "time_standard",
                    radioButtons("time_interval", NULL,
                                 choices  = c("Annual" = "annual", "By Wave (2-month periods)" = "wave"),
                                 selected = "annual"),
                    # Catch per trip - MRIP is by wave only: the server hides the
                    # Annual / By Wave choice and both year and wave boxes show
                    conditionalPanel(
                      condition = "input.time_interval == 'annual' || input.data_metric == 'cpt_mrip'",
                      uiOutput("year_selector_ui")
                    ),
                    conditionalPanel(
                      condition = "input.time_interval == 'wave' || input.data_metric == 'cpt_mrip'",
                      uiOutput("year_wave_ui"),
                      uiOutput("wave_selector_ui")
                    )
                ),
                
                # NAA period options
                shinyjs::hidden(
                  div(id = "time_naa",
                      radioButtons("naa_period", NULL,
                                   choices  = c("Historical" = "historical", "Projected" = "projected"),
                                   selected = "historical")
                  )
                ),
                
                # Catch-per-trip / simulated-trips time options — explore by month (and by mode via the
                # Fishing Mode control above). Year + month pickers are data-driven.
                shinyjs::hidden(
                  div(id = "time_cpt",
                      uiOutput("cpt_year_ui"),
                      uiOutput("cpt_month_ui")
                  )
                )
              )
          ),
          
          # Download data — bottom of sidebar. Downloads exactly what's shown in the
          # table on the right, with the table's title used as the CSV filename.
          div(
            style = "margin-top: 20px; padding-top: 15px; border-top: 1px solid #CBCFD1;",
            downloadButton("download_data", "Download Data",
                           style = "background-color: #0085CA; border: none; color: white; font-size: 13px; border-radius: 3px; padding: 6px 12px; width: 100%;")
          )
        ),
        
        layout_columns(
          col_widths = c(12, 12),
          card(
            style = "border: 1px solid #CBCFD1; border-radius: 3px;",
            card_header(textOutput("plot_title"),
                        style = "background-color: #003087; color: white; font-weight: 700; font-size: 13px;"),
            plotlyOutput("main_plot", height = "500px")
          ),
          card(
            style = "border: 1px solid #CBCFD1; border-radius: 3px;",
            # ── CHANGED: use separate table_title output instead of reusing plot_title ──
            card_header(textOutput("table_title"),
                        style = "background-color: #003087; color: white; font-weight: 700; font-size: 13px;"),
            tableOutput("summary_table")
          )
        )
      )
  ),
  
  # ── Documentation panel ─────────────────────────────────────────────────────
  shinyjs::hidden(
    div(id = "documentation_panel",
        style = "padding: 30px;",
        card(
          style = "border: 1px solid #CBCFD1; border-radius: 3px;",
          card_header("Documentation",
                      style = "background-color: #003087; color: white; font-weight: 700; font-size: 15px;"),
          card_body(
            style = "padding: 0;",
            div(
              style = "display: flex; height: 100%;",
              
              div(
                style = "
                  width: 240px;
                  min-width: 240px;
                  background-color: #f8f9fa;
                  border-right: 1px solid #CBCFD1;
                  padding: 20px 15px;
                ",
                div(
                  style = "background-color: #003087; color: white; padding: 8px 12px; margin: -20px -15px 15px -15px; font-weight: 600; font-size: 11px; text-transform: uppercase; letter-spacing: 0.03em;",
                  "Data Metric"
                ),
                selectInput(
                  "doc_metric", NULL,
                  choices  = c("Cod Numbers at age"       = "naa_cod_doc",
                               "Haddock Numbers at age"   = "naa_haddock_doc",
                               "Black Sea Bass Numbers at age"   = "naa_bsb_doc",
                               "Summer Flounder Numbers at age"  = "naa_sf_doc",
                               "Scup Numbers at age"             = "naa_scup_doc",
                               "Groundfish Directed Trips and Catch" = "trips_catch_cod_haddock_doc", 
                               "SFBSBS Directed Trips and Catch" = "trips_catch_sfbsbs_doc", 
                               "Catch per trip"           = "cpt_cod_haddock_doc",
                               "Simulated Directed Trips"    = "dtrips_cod_haddock_doc",
                               "Catch at length"          = "catch_at_len_doc"),
                  selected = "catch_at_len_doc",
                  width    = "100%"
                )
              ),
              
              div(
                style = "flex: 1; padding: 25px 30px; overflow-y: auto;",
                uiOutput("documentation_content")
              )
            )
          )
        )
    )
  )
)


# ── Server ────────────────────────────────────────────────────────────────────
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

server <- function(input, output, session) {
  
  shiny::addResourcePath("docs", here::here("docs"))
  
  # ── Sidebar visibility logic ───────────────────────────────────────────────
  observeEvent(input$data_metric, {
    is_naa       <- input$data_metric == "naa"
    is_cpt       <- input$data_metric == "cpt"
    is_catch_len <- input$data_metric == "catch_len"
    is_dtrips    <- input$data_metric == "dtrips"
    # tc_mode_control (for_hire/private/shore) is shared by trips, catch, cpt, and dtrips
    is_tc       <- input$data_metric %in% c("trips", "catch_tc", "cpt_mrip", "cpt", "dtrips")
    # species limited to cod/haddock for catch, catch-per-trip, and catch-at-length
    is_catch    <- input$data_metric %in% c("catch_tc", "cpt", "catch_len")
    is_standard <- !is_naa && !is_tc && !is_catch_len
    
    # Stock selector — hide for trips and dtrips (no species); show for the rest
    if (input$data_metric %in% c("trips", "dtrips")) shinyjs::hide("stock_selector") else shinyjs::show("stock_selector")
    
    # Fishing mode controls — mutually exclusive sets (catch_len has no mode dimension, so hide both)
    if (is_tc) {
      shinyjs::hide("fishing_mode_control")
      shinyjs::show("tc_mode_control")
    } else if (is_naa || is_catch_len) {
      shinyjs::hide("fishing_mode_control")
      shinyjs::hide("tc_mode_control")
    } else {
      shinyjs::show("fishing_mode_control")
      shinyjs::hide("tc_mode_control")
    }
    
    # Catch per trip - MRIP has its own single-choice mode selector
    if (input$data_metric == "cpt_mrip") {
      shinyjs::hide("tc_mode_control")
      shinyjs::show("cpt_mrip_mode_control")
    } else {
      shinyjs::hide("cpt_mrip_mode_control")
    }

    # Season selector — only for catch_len
    if (is_catch_len) shinyjs::show("season_control") else shinyjs::hide("season_control")
    
    # Catch type sub-selector — no longer needed (always shows all metrics in chart)
    shinyjs::hide("catch_metric_control")
    
    # Fishery selector — only for trips (catch / cpt / catch_len show all species across fisheries)
    if (input$data_metric == "trips") {
      shinyjs::show("fishery_control")
      updateSelectInput(session, "tc_fishery",
                        selected = grep("Groundfish|groundfish|NE Groundfish", 
                                        sort(unique(trips_data$fishery)), 
                                        value = TRUE, ignore.case = TRUE)[1] %||%
                          sort(unique(trips_data$fishery))[1])
    } else {
      shinyjs::hide("fishery_control")
    }
    
    # Time interval: catch_len doesn't use it at all (baseline vs. projected panels are
    # fixed, and time is filtered via Season instead), so hide the whole control for it.
    if (is_catch_len) {
      shinyjs::hide("time_interval_control")
    } else {
      shinyjs::show("time_interval_control")
      if (is_naa) {
        shinyjs::hide("time_standard"); shinyjs::show("time_naa");  shinyjs::hide("time_cpt")
      } else if (is_cpt || is_dtrips) {
        shinyjs::hide("time_standard"); shinyjs::hide("time_naa");  shinyjs::show("time_cpt")
      } else {
        shinyjs::show("time_standard"); shinyjs::hide("time_naa");  shinyjs::hide("time_cpt")
      }
    }
    
    # Catch per trip - MRIP is always by wave, so it has no Annual / By Wave choice
    shinyjs::toggle("time_interval", condition = input$data_metric != "cpt_mrip")

    # Species choices — cod/haddock only until the SFSBSB data are added.
    naa_species_choices <- c("Atlantic Cod", "Haddock")
    # SFSBSB-OFF: replace the line above with
    # naa_species_choices <- c("Atlantic Cod", "Haddock", "Black Sea Bass (North)",
    #                          "Black Sea Bass (South)", "Scup", "Summer Flounder")
    if (is_naa) {
      updateSelectInput(session, "species",
                        choices  = naa_species_choices,
                        selected = if (input$species %in% naa_species_choices) input$species else "Atlantic Cod")
    } else if (input$data_metric %in% c("catch_tc", "cpt_mrip")) {
      # Catch and Catch per Trip (MRIP) cover whatever is listed in catch_tc_species_map
      catch_tc_choices <- names(catch_tc_species_map)
      updateSelectInput(session, "species",
                        choices  = catch_tc_choices,
                        selected = if (input$species %in% catch_tc_choices) input$species else "Atlantic Cod")
    } else if (is_cpt || is_catch_len) {
      # Catch-per-trip and Catch-at-Length (model-derived) remain cod/haddock only
      updateSelectInput(session, "species",
                        choices  = c("Atlantic Cod", "Haddock"),
                        selected = if (input$species %in% c("Atlantic Cod", "Haddock")) input$species else "Atlantic Cod")
    } else if (is_standard) {
      updateSelectInput(session, "species",
                        choices  = c("Atlantic Cod", "Haddock", "Summer Flounder",
                                     "Black Sea Bass", "Scup", "Bluefish"),
                        selected = input$species)
    }
  })
  
  # ── Shore checkbox — offered only when the data behind the current metric
  # (and stock / fishery / cycle, where those apply) has shore rows ────────────
  shore_available <- reactive({
    req(input$data_metric %in% c("trips", "catch_tc", "cpt_mrip", "cpt", "dtrips"))
    df <- cycle_rows(current_source_data(), input$management_cycle)
    if (input$data_metric == "trips") {
      req(input$tc_fishery)
      df <- df[df$fishery %in% input$tc_fishery, ]
    } else if (input$data_metric != "dtrips") {
      req(input$species %in% names(catch_tc_species_map))
      df <- df[df$common %in% catch_tc_species_map[[input$species]], ]
    }
    "shore" %in% df$mode
  })

  shore_offered <- reactiveVal(TRUE)  # the UI starts with Shore listed
  observeEvent(shore_available(), {
    if (shore_available() == shore_offered()) return()
    shore_offered(shore_available())
    # Keep the user's For Hire / Private choices; Shore comes back ticked
    updateCheckboxGroupInput(session, "tc_mode",
                             choices  = c("For Hire" = "for_hire", "Private" = "private",
                                          if (shore_available()) c("Shore" = "shore")),
                             selected = c(setdiff(input$tc_mode, "shore"),
                                          if (shore_available()) "shore"))
    # Same for the Catch per trip - MRIP selector; falls back to all modes if
    # Shore was selected and is no longer available
    updateRadioButtons(session, "cpt_mrip_mode",
                       choices  = c("All Modes Combined" = "all", "For Hire" = "for_hire",
                                    "Private" = "private",
                                    if (shore_available()) c("Shore" = "shore")),
                       selected = if (!shore_available() && input$cpt_mrip_mode == "shore")
                         "all" else input$cpt_mrip_mode)
  })

  # ── Dynamic year/wave selectors (shared by standard + trips/catch) ──────────
  active_years <- reactive({
    if (input$data_metric == "trips") {
      req(input$tc_fishery)
      df <- cycle_rows(trips_data, input$management_cycle)
      sort(unique(df$year[df$fishery == input$tc_fishery]))
    } else if (input$data_metric %in% c("catch_tc", "cpt_mrip")) {
      req(input$species)
      selected_common <- catch_tc_species_map[[input$species]]
      sort(unique(catch_all_years$year[catch_all_years$common == selected_common]))
    } else {
      2020:2023
    }
  })
  
  output$year_selector_ui <- renderUI({
    yrs <- active_years()
    checkboxGroupInput("years", "Select Years:", choices = yrs, selected = yrs)
  })
  
  output$wave_selector_ui <- renderUI({
    if (input$data_metric %in% c("trips", "catch_tc", "cpt_mrip")) {
      df <- if (input$data_metric == "trips") {
        req(input$tc_fishery)
        trips_data %>% filter(fishery == input$tc_fishery)
      } else {
        req(input$species)
        selected_common <- catch_tc_species_map[[input$species]]
        catch_all_years %>% filter(common == selected_common)
      }
      avail_waves <- sort(unique(cycle_rows(df, input$management_cycle)$wave))
      wave_names  <- setNames(avail_waves, paste("Wave", avail_waves))
      checkboxGroupInput("waves", "Select Waves:", choices = wave_names, selected = avail_waves)
    } else {
      checkboxGroupInput("waves", "Select Waves:",
                         choices  = setNames(1:6, paste("Wave", 1:6,
                                                        c("(Jan-Feb)", "(Mar-Apr)", "(May-Jun)",
                                                          "(Jul-Aug)", "(Sep-Oct)", "(Nov-Dec)"))),
                         selected = 1:6)
    }
  })
  
  # ── Year/month selectors shared by catch-per-trip and simulated trips ──────
  monthly_source <- reactive({
    req(input$data_metric %in% c("cpt", "dtrips"))
    df <- if (input$data_metric == "dtrips") dtrips_data else cpt_data
    cycle_rows(df, input$management_cycle)
  })

  output$cpt_year_ui <- renderUI({
    yrs <- sort(unique(monthly_source()$year))
    checkboxGroupInput("cpt_years", "Select Years:", choices = yrs, selected = yrs)
  })
  
  output$cpt_month_ui <- renderUI({
    mos <- sort(unique(monthly_source()$month))
    checkboxGroupInput("cpt_months", "Select Months:",
                       choices  = setNames(mos, month.name[mos]),
                       selected = mos)
  })
  
  # ── NAA reactive ───────────────────────────────────────────────────────────
  naa_species_key_map <- c(
    "Atlantic Cod"           = "cod",
    "Haddock"                = "haddock",
    "Black Sea Bass (North)" = "bsb_n",
    "Black Sea Bass (South)" = "bsb_s",
    "Scup"                   = "scup",
    "Summer Flounder"        = "sf"
  )

  stock_abbrev <- reactive({
    switch(input$species,
           "Atlantic Cod"           = "WGOM",
           "Haddock"                = "GOM",
           "Black Sea Bass (North)" = "North",
           "Black Sea Bass (South)" = "South",
           "Scup"                   = "",
           "Summer Flounder"        = "")
  })
  
  filtered_naa <- reactive({
    req(input$data_metric == "naa", input$species, input$naa_period)
    key <- paste0(naa_species_key_map[[input$species]], "_", input$naa_period)
    filter_cycle(naa_data[[key]], input$management_cycle)
  })
  
  # ── Trips reactive ─────────────────────────────────────────────────────────
  filtered_trips <- reactive({
    req(input$data_metric == "trips", input$tc_mode, input$tc_fishery)
    df <- trips_data %>%
      filter(fishery %in% input$tc_fishery, mode %in% input$tc_mode) %>%
      filter_cycle(input$management_cycle)
    
    # State filter only applies to the SFSBSB fishery; groundfish trips are
    # summed across states (ME/NH/MA).
    if (input$tc_fishery == "SFSBSB") {
      req(input$state)
      df <- df %>% filter(state %in% input$state)
    }
    
    if (input$time_interval == "annual") {
      req(input$years)
      df <- df %>% filter(year %in% as.numeric(input$years))
    } else {
      req(input$waves, input$years)
      df <- df %>% filter(year %in% as.numeric(input$years), wave %in% as.numeric(input$waves))
    }
    shiny::validate(shiny::need(nrow(df) > 0, "No data available for this selection."))
    df
  })
  
  # ── Catch (CSV) reactive ───────────────────────────────────────────────────
  filtered_catch_tc <- reactive({
    req(input$data_metric == "catch_tc", input$tc_mode, input$species)
    
    selected_common <- catch_tc_species_map[[input$species]]
    
    df <- catch_all_years %>%
      filter(mode %in% input$tc_mode, common == selected_common)
    
    # State filter only applies to the SFSBSB stocks; cod/haddock catch is
    # summed across states (ME/NH/MA).
    if (input$species %in% c("Summer Flounder", "Black Sea Bass", "Scup")) {
      req(input$state)
      df <- df %>% filter(state %in% input$state)
    }
    
    if (input$time_interval == "annual") {
      req(input$years)
      df <- df %>% filter(year %in% as.numeric(input$years))
    } else {
      req(input$waves, input$years)
      df <- df %>% filter(year %in% as.numeric(input$years), wave %in% as.numeric(input$waves))
    }
    shiny::validate(shiny::need(nrow(df) > 0, "No data available for this selection."))
    df
  })
  
  # ── Catch-per-trip (MRIP) reactive ─────────────────────────────────────────
  # One row per state/mode/year/wave with total catch and directed trips.
  # Ratios can't be summed or averaged across modes or waves, so catch per
  # trip is always total catch / total trips for whatever is selected. Trips are
  # counted only where the species has a catch record, which reproduces the
  # "catch per trip" rows in trip_catch_gf.Rds (by mode and "all modes").
  filtered_cpt_mrip <- reactive({
    req(input$data_metric == "cpt_mrip", input$cpt_mrip_mode, input$species,
        input$years, input$waves)

    keys <- c("fishery", "state", "mode", "year", "wave")

    catch_rows <- catch_all_years %>%
      filter(metric == "catch",
             input$cpt_mrip_mode == "all" | mode == input$cpt_mrip_mode,
             common == catch_tc_species_map[[input$species]]) %>%
      filter(year %in% as.numeric(input$years),
             wave %in% as.numeric(input$waves))

    # State filter only applies to the SFSBSB stocks (same as Catch - MRIP)
    if (input$species %in% c("Summer Flounder", "Black Sea Bass", "Scup")) {
      req(input$state)
      catch_rows <- catch_rows %>% filter(state %in% input$state)
    }

    trip_rows <- trips_all_years %>%
      group_by(across(all_of(keys))) %>%
      summarise(trips = sum(value, na.rm = TRUE), .groups = "drop")

    df <- catch_rows %>%
      group_by(across(all_of(keys))) %>%
      summarise(catch = sum(value, na.rm = TRUE), .groups = "drop") %>%
      inner_join(trip_rows, by = keys)

    shiny::validate(shiny::need(sum(df$trips) > 0, "No data available for this selection."))
    df
  })

  # Total catch per trip for the given grouping columns.
  # Groups with zero trips have no defined catch per trip and are dropped.
  summarise_cpt_mrip <- function(df, group_cols) {
    df %>%
      group_by(across(all_of(group_cols))) %>%
      summarise(catch = sum(catch), trips = sum(trips), .groups = "drop") %>%
      filter(trips > 0) %>%
      mutate(cpt = catch / trips)
  }

  # ── Catch-per-trip reactive ────────────────────────────────────────────────
  filtered_cpt <- reactive({
    req(input$data_metric == "cpt", input$tc_mode, input$species,
        input$cpt_years, input$cpt_months)
    
    species_map <- c("Atlantic Cod" = "Atlanticcod", "Haddock" = "Haddock")
    selected_common <- species_map[[input$species]]
    
    cpt_data %>%
      filter(common == selected_common,
             mode  %in% input$tc_mode,
             year  %in% as.numeric(input$cpt_years),
             month %in% as.numeric(input$cpt_months)) %>%
      filter_cycle(input$management_cycle)
  })
  
  # ── Simulated directed trips reactive ──────────────────────────────────────
  filtered_dtrips <- reactive({
    req(input$data_metric == "dtrips", input$tc_mode, input$cpt_years, input$cpt_months)

    dtrips_data %>%
      filter(mode  %in% input$tc_mode,
             year  %in% as.numeric(input$cpt_years),
             month %in% as.numeric(input$cpt_months)) %>%
      filter_cycle(input$management_cycle)
  })

  # ── Catch-at-Length reactive ───────────────────────────────────────────────
  filtered_catch_len <- reactive({
    req(input$data_metric == "catch_len", input$species, input$catch_len_season)
    
    species_map <- c("Atlantic Cod" = "Atlanticcod", "Haddock" = "Haddock")
    selected_common <- species_map[[input$species]]
    
    catch_len_data %>%
      filter(common == selected_common, season %in% input$catch_len_season) %>%
      filter_cycle(input$management_cycle)
  })
  
  # ── Plot title reactive (shared by both headers) ───────────────────────────
  # ── CHANGED: extracted into a reactive so both plot and table headers
  #             can reference the same logic without duplicating code ──────────
  # Unfiltered dataset behind the current metric — used to check whether it has
  # a management_cycle column (so the title only names a cycle when one applies)
  current_source_data <- reactive({
    switch(input$data_metric,
           "naa"       = {
             req(input$species, input$naa_period)
             # Single-bracket lookup: during a metric switch the species can
             # briefly be one with no NAA data, which would otherwise error
             sp_key <- unname(naa_species_key_map[input$species])
             if (is.na(sp_key)) NULL else naa_data[[paste0(sp_key, "_", input$naa_period)]]
           },
           "trips"     = trips_data,
           "catch_tc"  = catch_all_years,
           "cpt_mrip"  = catch_all_years,
           "cpt"       = cpt_data,
           "dtrips"    = dtrips_data,
           "catch_len" = catch_len_data,
           NULL)
  })

  plot_title_text <- reactive({
    base_title <- base_title_text()
    if (!is.null(input$management_cycle) && input$management_cycle != "" &&
        "management_cycle" %in% names(current_source_data())) {
      glue::glue("{base_title} ({input$management_cycle} Management Cycle)")
    } else {
      base_title
    }
  })

  # Show the Management Cycle dropdown only when the data behind the current
  # metric (and stock/period, for NAA) has a management_cycle column
  observe({
    has_cycle <- "management_cycle" %in% names(current_source_data())
    shinyjs::toggle("management_cycle_control", condition = has_cycle)
  })

  base_title_text <- reactive({
    switch(input$data_metric,
           "naa" = {
             req(input$species, input$naa_period)
             stringr::str_squish(
               paste(stock_abbrev(), input$species, "\u2014 Numbers-at-Age,",
                     ifelse(input$naa_period == "historical", "Historical", "Projected"))
             )
           },
           "trips" = paste("Directed Trips ", names(fishery_display_labels(input$tc_fishery))),
           "catch_tc" = {
             req(input$species)
             paste(input$species, " Catch")
           },
           "cpt_mrip" = {
             req(input$species)
             paste0(input$species, " Catch per Trip - MRIP, ",
                    switch(input$cpt_mrip_mode, "for_hire" = "For Hire", "private" = "Private",
                           "shore" = "Shore", "All Modes Combined"))
           },
           "cpt" = {
             req(input$species)
             paste(input$species, "Catch per Trip")
           },
           "dtrips" = paste("Simulated Directed Trips", unique(dtrips_data$fishery)[1]),
           "catch_len" = {
             req(input$species)
             paste(input$species, "Catch-at-Length (Projected vs. Baseline)")
           },
           {
             metric_label <- switch(input$data_metric,
                                    "length" = "Catch at Length",
                                    "cpue"   = "CPUE (fish per trip)",
                                    "weight" = "Average Weight (kg)")
             paste(input$species, "-", metric_label)
           }
    )
  })
  
  # ── CHANGED: both outputs draw from the same reactive ─────────────────────
  output$plot_title  <- renderText({ plot_title_text() })
  output$table_title <- renderText({ plot_title_text() })
  
  # ── Main plot ──────────────────────────────────────────────────────────────
  plot_obj <- reactive({
    
    # ── NAA ──
    if (input$data_metric == "naa") {
      req(filtered_naa())
      df          <- filtered_naa()
      yaxis_label <- glue::glue("{df$metric_parsed[1]} at Age ({df$units[1]})")
      
      # Multi-year historical time series (e.g. Cod/Haddock) get the line-per-year
      # view; a single historical assessment year or the projected replicates
      # (e.g. Scup, Summer Flounder, Black Sea Bass N/S) get a boxplot showing
      # the spread across replicates/estimates instead.
      use_line_view <- input$naa_period == "historical" &&
        (length(unique(df$year)) > 1 ||
           input$species %in% c("Black Sea Bass (North)", "Black Sea Bass (South)",
                                "Scup", "Summer Flounder"))
      
      if (use_line_view) {
        n_years     <- length(unique(tail(sort(unique(df$year)), 5)))
        year_colors <- colorRampPalette(c("#C6E6F0", "#0085CA", "#003087"))(n_years)
        plot_data   <- df %>%
          mutate(year = factor(year, levels = tail(sort(unique(df$year)), 5))) %>%
          filter(year %in% tail(sort(unique(df$year)), 5))
        
        g <- ggplot(plot_data, aes(x = age, y = value, color = year, group = year)) +
          geom_line(linewidth = 0.7, alpha = 0.8) +
          geom_point(size = 1.5, alpha = 0.8) +
          scale_color_manual(values = year_colors, name = "Year") +
          scale_x_continuous(breaks = sort(unique(df$age)),
                             labels = paste0("Age ", sort(unique(df$age)))) +
          scale_y_continuous(labels = scales::comma) +
          labs(x = "Age", y = yaxis_label) +
          theme_minimal(base_size = 12) +
          theme(legend.position = "right", axis.text.x = element_text(angle = 45, hjust = 1))
        
      } else {
        n_reps    <- df %>% dplyr::count(age) %>% dplyr::pull(n) %>% max()
        plot_data <- df %>%
          mutate(age = factor(paste0("Age ", age), levels = paste0("Age ", sort(unique(df$age)))))
        
        g <- ggplot(plot_data, aes(x = age, y = value)) +
          geom_boxplot(fill = "#5EB6D9", color = "#003087",
                       outlier.fill = "#5EB6D9", outlier.alpha = 0.1, outlier.color = "transparent") +
          scale_y_continuous(labels = scales::comma) +
          labs(x = "Age", y = yaxis_label,
               caption = paste0("Boxes show distribution across ", scales::comma(n_reps),
                                " replicate", ifelse(n_reps == 1, "", "s"))) +
          theme_minimal(base_size = 12) +
          theme(axis.text.x = element_text(angle = 45, hjust = 1))
      }
      return(ggplotly(g))
      
      # ── Trips ──
    } else if (input$data_metric == "trips") {
      req(filtered_trips())
      df    <- filtered_trips()
      grp   <- if (input$time_interval == "annual") "year" else "wave"
      y_lab <- if (nrow(df) > 0) df$units[1] else "number of trips"

      # Stacked bars: colour = year, shade = mode (private at the bottom)
      plot_data <- df %>%
        mutate(mode = factor(mode, levels = c("private", "for_hire", "shore"),
                             labels = c("Private", "For Hire", "Shore"))) %>%
        group_by(x_val = .data[[grp]], year, mode) %>%
        summarise(total = sum(value, na.rm = TRUE), .groups = "drop") %>%
        mutate(x_label = if (grp == "wave") paste0("Wave ", x_val) else as.character(x_val),
               x_label = factor(x_label, levels = unique(x_label[order(x_val)])),
               # Legend order: 2025 Private, 2025 For Hire, 2025 Shore, 2026 Private, ...
               year_mode = factor(paste(year, mode),
                                  levels = intersect(names(trips_year_colors),
                                                     paste(year, mode)))) %>%
        arrange(x_label, year, mode) %>%
        group_by(x_label, year) %>%
        mutate(ymax = cumsum(total),
               ymin = ymax - total) %>%
        ungroup()

      # Annual: one bar per year. By wave: one bar per year, side by side.
      years     <- sort(unique(plot_data$year))
      n_side    <- if (grp == "wave") length(years) else 1
      bar_width <- if (grp == "wave") min(0.35, 0.8 / n_side) else 0.65

      plot_data <- plot_data %>%
        mutate(x_mid   = as.integer(x_label) +
                 (if (grp == "wave") (match(year, years) - (n_side + 1) / 2) * bar_width else 0),
               x_left  = x_mid - bar_width / 2,
               x_right = x_mid + bar_width / 2)

      g <- ggplot() +
        geom_rect(data = plot_data,
                  aes(xmin = x_left, xmax = x_right, ymin = ymin, ymax = ymax,
                      fill = year_mode,
                      text = paste0("Mode: ", mode,
                                    if (grp == "wave") paste0("<br>Wave: ", x_label) else "",
                                    "<br>Year: ", year,
                                    "<br>Value: ", scales::comma(round(total, 0))))) +
        scale_x_continuous(breaks = seq_along(levels(plot_data$x_label)),
                           labels = levels(plot_data$x_label)) +
        scale_fill_manual(values = trips_year_colors, name = NULL) +
        scale_y_continuous(labels = scales::comma) +
        labs(x = tools::toTitleCase(grp), y = y_lab) +
        theme_minimal(base_size = 12) +
        theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")
      
      return(ggplotly(g, tooltip = "text"))
      
      # ── Catch (CSV) ──
    } else if (input$data_metric == "catch_tc") {
      
      req(filtered_catch_tc())
      df    <- filtered_catch_tc()
      grp   <- if (input$time_interval == "annual") "year" else "wave"
      y_lab <- if (nrow(df) > 0) df$units[1] else "number of fish"
      
      mode_label <- function(m) dplyr::case_when(
        m == "for_hire" ~ "For Hire", m == "private" ~ "Private",
        m == "shore" ~ "Shore", TRUE ~ tools::toTitleCase(m)
      )
      
      if (grp == "wave") {
        
        bars <- df %>%
          filter(metric %in% c("harvest", "discards")) %>%
          group_by(x_val = .data[[grp]], year, metric) %>%
          summarise(total = sum(value, na.rm = TRUE), .groups = "drop") %>%
          mutate(x_label = factor(paste0("Wave ", x_val),
                                  levels = unique(paste0("Wave ", sort(unique(x_val))))),
                 year    = factor(year),
                 metric  = factor(tools::toTitleCase(metric),
                                  levels = c("Harvest", "Discards"))) %>%
          arrange(x_label, year, metric) %>%
          group_by(x_label, year) %>%
          mutate(ymax = cumsum(total),
                 ymin = ymax - total) %>%
          ungroup()
        
        year_levels <- levels(bars$year)
        n_years     <- length(year_levels)
        bar_width   <- min(0.35, 0.8 / n_years)  # keeps 3+ years from overlapping
        offsets     <- setNames(seq(-bar_width * (n_years - 1) / 2,
                                    bar_width * (n_years - 1) / 2,
                                    length.out = n_years),
                                year_levels)
        
        bars <- bars %>%
          mutate(x_num   = as.integer(x_label),
                 x_mid   = x_num + offsets[as.character(year)],
                 x_left  = x_mid - bar_width / 2,
                 x_right = x_mid + bar_width / 2,
                 # Legend order: 2024 Harvest, 2024 Discards, 2025 Harvest, ...
                 year_metric = factor(paste(year, metric),
                                      levels = intersect(names(catch_year_colors),
                                                         paste(year, metric))))
        
        g <- ggplot() +
          geom_rect(data = bars,
                    aes(xmin = x_left, xmax = x_right, ymin = ymin, ymax = ymax,
                        fill = year_metric,
                        text = paste0(metric, "<br>Wave: ", x_label,
                                      "<br>Year: ", year,
                                      "<br>Value: ", scales::comma(round(total, 0))))) +
          scale_x_continuous(breaks = seq_along(levels(bars$x_label)),
                             labels = levels(bars$x_label)) +
          scale_fill_manual(values = catch_year_colors, name = NULL) +
          scale_y_continuous(labels = scales::comma) +
          labs(x = "Wave", y = y_lab) +
          theme_minimal(base_size = 12) +
          theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")
        
      } else {
        
        bars <- df %>%
          filter(metric %in% c("harvest", "discards")) %>%
          group_by(x_val = .data[[grp]], metric) %>%
          summarise(total = sum(value, na.rm = TRUE), .groups = "drop") %>%
          mutate(x_label = if (grp == "wave") paste0("Wave ", x_val) else as.character(x_val),
                 x_label = factor(x_label, levels = unique(x_label[order(x_val)])),
                 metric  = factor(tools::toTitleCase(metric),
                                  levels = c("Harvest", "Discards")))
        
        pts <- df %>%
          filter(metric == "catch") %>%
          group_by(x_val = .data[[grp]]) %>%
          summarise(total = sum(value, na.rm = TRUE), .groups = "drop") %>%
          mutate(x_label = if (grp == "wave") paste0("Wave ", x_val) else as.character(x_val),
                 x_label = factor(x_label, levels = levels(bars$x_label)))
        
        g <- ggplot() +
          geom_col(data = bars,
                   aes(x = x_label, y = total, fill = metric,
                       text = paste0(metric, "<br>",
                                     tools::toTitleCase(grp), ": ", x_label,
                                     "<br>Value: ", scales::comma(round(total, 0)))),
                   position = "stack", width = 0.65) +
          geom_point(data = pts,
                     aes(x = x_label, y = total,
                         text = paste0("Total Catch<br>",
                                       tools::toTitleCase(grp), ": ", x_label,
                                       "<br>Value: ", scales::comma(round(total, 0)))),
                     shape = 21, size = 3.5, fill = "white", color = "#323C46", stroke = 1.2) +
          scale_fill_manual(values = c("Harvest" = "#003087", "Discards" = "#5EB6D9"),
                            name = NULL) +
          scale_y_continuous(labels = scales::comma) +
          labs(x = tools::toTitleCase(grp), y = y_lab,
               caption = "Bars = Harvest + Discards; Points = Total Catch") +
          theme_minimal(base_size = 12) +
          theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")
      }
      
      return(ggplotly(g, tooltip = "text"))
      
      # ── Catch per Trip (MRIP) ──
      # By wave only: one bar per year in each wave (total catch / directed trips).
    } else if (input$data_metric == "cpt_mrip") {

      req(filtered_cpt_mrip())
      df    <- filtered_cpt_mrip()
      y_lab <- "catch per trip (number of fish)"

      bars <- summarise_cpt_mrip(df, c("wave", "year")) %>%
        mutate(x_label = factor(paste0("Wave ", wave),
                                levels = paste0("Wave ", sort(unique(wave)))),
               year    = factor(year))

      year_levels <- levels(bars$year)
      n_years     <- length(year_levels)
      bar_width   <- min(0.35, 0.8 / n_years)  # keeps 3+ years from overlapping
      offsets     <- setNames(seq(-bar_width * (n_years - 1) / 2,
                                  bar_width * (n_years - 1) / 2,
                                  length.out = n_years),
                              year_levels)

      bars <- bars %>%
        mutate(x_num   = as.integer(x_label),
               x_mid   = x_num + offsets[as.character(year)],
               x_left  = x_mid - bar_width / 2,
               x_right = x_mid + bar_width / 2)

      g <- ggplot() +
        geom_rect(data = bars,
                  aes(xmin = x_left, xmax = x_right, ymin = 0, ymax = cpt,
                      alpha = year,
                      text = paste0("Catch per trip<br>Wave: ", x_label,
                                    "<br>Year: ", year,
                                    "<br>Value: ", scales::comma(cpt, accuracy = 0.01))),
                  fill = "#003087") +
        scale_x_continuous(breaks = seq_along(levels(bars$x_label)),
                           labels = levels(bars$x_label)) +
        scale_alpha_manual(values = setNames(seq(1, 0.45, length.out = n_years), year_levels),
                           name = "Year") +
        scale_y_continuous(labels = scales::comma) +
        labs(x = "Wave", y = y_lab) +
        theme_minimal(base_size = 12) +
        theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")

      return(ggplotly(g, tooltip = "text"))

      # ── Catch per Trip ──
      # By month (x-axis) and by mode (colour). Point = median catch per trip;
      # error bar spans min–max. Multiple selected years are faceted.
    } else if (input$data_metric == "cpt") {
      
      req(filtered_cpt())
      df    <- filtered_cpt()
      y_lab <- if (nrow(df) > 0) paste0("catch per trip (", df$units[1], ")") else "catch per trip"
      
      plot_data <- df %>%
        mutate(metric = dplyr::recode(metric,
                                      "min catch per trip"    = "min",
                                      "median catch per trip" = "median",
                                      "max catch per trip"    = "max")) %>%
        tidyr::pivot_wider(names_from = metric, values_from = value) %>%
        mutate(
          mode = factor(mode, levels = c("for_hire", "private", "shore"),
                        labels = c("For Hire", "Private", "Shore")),
          year       = factor(year),
          date_order = as.Date(paste(year, month, "01"), "%Y %m %d"),
          month_year = format(date_order, "%b %Y"),
        )
      
      # Build complete grid of all mode x month-year combos
      all_combos <- tidyr::expand_grid(
        mode       = levels(plot_data$mode),
        date_order = seq(min(plot_data$date_order),
                         max(plot_data$date_order),
                         by = "month")
      ) %>%
        mutate(
          mode       = factor(mode, levels = levels(plot_data$mode)),
          year       = factor(format(date_order, "%Y")),
          month_year = format(date_order, "%b %Y")
        )
      
      plot_data <- all_combos %>%
        left_join(plot_data %>% select(mode, date_order, median, min, max),
                  by = c("mode", "date_order")) %>%
        mutate(month_year = factor(month_year,
                                   levels = unique(format(sort(unique(date_order)), "%b %Y"))))
      
      pd <- position_dodge(width = 0.5)
      
      g <- ggplot(plot_data,
                  aes(x = month_year, y = median, color = mode,
                      group = interaction(mode, year),
                      text = paste0("Mode: ", mode,
                                    "<br>Month/Year: ", month_year,
                                    "<br>Median: ", scales::comma(round(median, 2)),
                                    "<br>Min: ",    scales::comma(round(min, 2)),
                                    "<br>Max: ",    scales::comma(round(max, 2))))) +
        geom_errorbar(aes(ymin = min, ymax = max), width = 0.25, position = pd, alpha = 0.6,
                      na.rm = TRUE) +
        
        geom_point(position = pd, size = 2.2, na.rm = TRUE) +
        scale_color_manual(values = c("For Hire" = "#003087", "Private" = "#5EB6D9", "Shore" = "#C6E6F0"),
                           name = "Mode") +
        scale_y_continuous(labels = scales::comma) +
        labs(x = "Month / Year", y = y_lab,
             caption = "Points = median catch per trip; bars span min\u2013max") +
        theme_minimal(base_size = 12) +
        theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")
      
      return(ggplotly(g, tooltip = "text"))
      
      # ── Simulated Directed Trips ──
      # Monthly weekday + weekend trips stacked, one panel per mode. Panels have
      # their own y-axis because private trips are far more numerous than for-hire.
    } else if (input$data_metric == "dtrips") {

      req(filtered_dtrips())
      df    <- filtered_dtrips()
      y_lab <- df$units[1]

      plot_data <- df %>%
        mutate(
          mode       = factor(mode, levels = c("for_hire", "private", "shore"),
                              labels = c("For Hire", "Private", "Shore")),
          date_order = as.Date(paste(year, month, "01"), "%Y %m %d"),
          month_year = factor(format(date_order, "%b %Y"),
                              levels = format(sort(unique(date_order)), "%b %Y"))
        ) %>%
        group_by(mode, month_year, day_type) %>%
        summarise(total = sum(value, na.rm = TRUE), .groups = "drop")

      g <- ggplot(plot_data,
                  aes(x = month_year, y = total, fill = day_type,
                      text = paste0("Mode: ", mode,
                                    "<br>Month/Year: ", month_year,
                                    "<br>", day_type, ": ", scales::comma(round(total, 0))))) +
        geom_col(position = "stack", width = 0.7) +
        facet_wrap(~ mode, ncol = 1, scales = "free_y") +
        scale_fill_manual(values = c("Weekday" = "#003087", "Weekend" = "#5EB6D9"), name = NULL) +
        scale_y_continuous(labels = scales::comma) +
        labs(x = NULL, y = y_lab) +
        theme_minimal(base_size = 12) +
        theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")

      return(ggplotly(g, tooltip = "text"))

      # ── Catch-at-Length ──
      # One figure per season (faceted), with Baseline and Projected overlaid as
      # two colored lines on the same panel. Length (parsed from the metric
      # column) is the x-axis.
    } else if (input$data_metric == "catch_len") {
      
      req(filtered_catch_len())
      df <- filtered_catch_len()
      
      plot_data <- df %>%
        filter(units %in% c("projected fitted percent of catch",
                            "baseline fitted percent of catch")) %>%
        mutate(
          Panel  = dplyr::if_else(units == "projected fitted percent of catch",
                                  "Projected", "Baseline"),
          Panel  = factor(Panel, levels = c("Projected", "Baseline")),
          Season = factor(tools::toTitleCase(season), levels = c("Summer", "Winter"))
        ) %>%
        arrange(Season, Panel, length)
      
      g <- ggplot(plot_data,
                  aes(x = length, y = value, color = Panel, group = Panel,
                      text = paste0("Series: ", Panel,
                                    "<br>Season: ", Season,
                                    "<br>Length: ", length,
                                    "<br>Value: ", scales::comma(round(value, 5))))) +
        geom_line(linewidth = 0.8, alpha = 0.85) +
        geom_point(size = 1.2, alpha = 0.7) +
        facet_wrap(~ Season, ncol = 1) +
        scale_color_manual(values = c("Projected" = "#0085CA", "Baseline" = "#003087"), name = NULL) +
        scale_y_continuous(labels = scales::comma) +
        labs(x = "Length (in)", y = "Percentage of Catch") +
        theme_minimal(base_size = 12) +
        theme(legend.position = "right")
      
      return(ggplotly(g, tooltip = "text"))
    } 
  })
  
  output$main_plot <- renderPlotly({ plot_obj() })
  
  # ── Summary table ──────────────────────────────────────────────────────────
  summary_table_data <- reactive({
    
    if (input$data_metric == "naa") {
      req(filtered_naa())
      df <- filtered_naa()
      use_line_view <- input$naa_period == "historical" && length(unique(df$year)) > 1
      if (use_line_view) {
        df %>%
          group_by(Year = as.integer(year)) %>%
          summarise(across(c(), ~ NULL),
                    `Age 1` = scales::comma(round(sum(value[age == 1], na.rm = TRUE), 0)),
                    `Age 2` = scales::comma(round(sum(value[age == 2], na.rm = TRUE), 0)),
                    `Age 3` = scales::comma(round(sum(value[age == 3], na.rm = TRUE), 0)),
                    `Age 4` = scales::comma(round(sum(value[age == 4], na.rm = TRUE), 0)),
                    `Age 5` = scales::comma(round(sum(value[age == 5], na.rm = TRUE), 0)),
                    `Age 6` = scales::comma(round(sum(value[age == 6], na.rm = TRUE), 0)),
                    `Age 7` = scales::comma(round(sum(value[age == 7], na.rm = TRUE), 0)),
                    `Age 8` = scales::comma(round(sum(value[age == 8], na.rm = TRUE), 0)),
                    `Age 9` = scales::comma(round(sum(value[age == 9], na.rm = TRUE), 0)),
                    .groups = "drop") %>%
          arrange(-Year)
      } else {
        df %>%
          group_by(Year = as.integer(year), age) %>%
          summarise(median_naa = median(value, na.rm = TRUE), .groups = "drop") %>%
          group_by(Year) %>%
          summarise(
            `Median Age 1` = scales::comma(round(sum(median_naa[age == 1]), 0)),
            `Median Age 2` = scales::comma(round(sum(median_naa[age == 2]), 0)),
            `Median Age 3` = scales::comma(round(sum(median_naa[age == 3]), 0)),
            `Median Age 4` = scales::comma(round(sum(median_naa[age == 4]), 0)),
            `Median Age 5` = scales::comma(round(sum(median_naa[age == 5]), 0)),
            `Median Age 6` = scales::comma(round(sum(median_naa[age == 6]), 0)),
            `Median Age 7` = scales::comma(round(sum(median_naa[age == 7]), 0)),
            `Median Age 8` = scales::comma(round(sum(median_naa[age == 8]), 0)),
            `Median Age 9` = scales::comma(round(sum(median_naa[age == 9]), 0)),
            .groups = "drop")
      }
      
    } else if (input$data_metric == "trips") {
      req(filtered_trips())
      filtered_trips() %>%
        mutate(Mode = dplyr::case_when(
          mode == "for_hire" ~ "For Hire",
          mode == "private"  ~ "Private",
          mode == "shore"    ~ "Shore",
          TRUE ~ tools::toTitleCase(mode)
        )) %>%
        group_by(Year = year, Wave = wave, Mode) %>%
        summarise(Total = scales::comma(round(sum(value, na.rm = TRUE), 0)),
                  .groups = "drop") %>%
        arrange(Year, Wave, Mode)
      
    } else if (input$data_metric == "catch_tc") {
      req(filtered_catch_tc())
      filtered_catch_tc() %>%
        mutate(Mode = dplyr::case_when(
          mode == "for_hire" ~ "For Hire",
          mode == "private"  ~ "Private",
          mode == "shore"    ~ "Shore",
          TRUE ~ tools::toTitleCase(mode)
        )) %>%
        group_by(Year = year, Wave = wave, Mode) %>%
        summarise(
          Harvest       = scales::comma(round(sum(value[metric == "harvest"],  na.rm = TRUE), 0)),
          Discards      = scales::comma(round(sum(value[metric == "discards"], na.rm = TRUE), 0)),
          `Total Catch` = scales::comma(round(sum(value[metric == "catch"],    na.rm = TRUE), 0)),
          .groups = "drop"
        ) %>%
        arrange(Year, Wave, Mode)
      
    } else if (input$data_metric == "cpt_mrip") {
      req(filtered_cpt_mrip())
      filtered_cpt_mrip() %>%
        # Table matches the plot: all modes combined, or the one selected mode
        mutate(mode = if (input$cpt_mrip_mode == "all") "All Modes" else mode) %>%
        summarise_cpt_mrip(c("year", "wave", "mode")) %>%
        mutate(Mode = dplyr::case_when(
          mode == "for_hire" ~ "For Hire",
          mode == "private"  ~ "Private",
          mode == "shore"    ~ "Shore",
          TRUE ~ tools::toTitleCase(mode)
        )) %>%
        transmute(Year = year, Wave = wave, Mode,
                  `Catch per Trip` = round(cpt, 2)) %>%
        arrange(Year, Wave, Mode)

    } else if (input$data_metric == "cpt") {
      req(filtered_cpt())
      filtered_cpt() %>%
        mutate(Mode = dplyr::case_when(
                 mode == "for_hire" ~ "For Hire",
                 mode == "private"  ~ "Private",
                 mode == "shore"    ~ "Shore",
                 TRUE ~ tools::toTitleCase(mode)),
               metric = dplyr::recode(metric,
                 "min catch per trip"    = "Min",
                 "median catch per trip" = "Median",
                 "max catch per trip"    = "Max")) %>%
        tidyr::pivot_wider(id_cols = c(year, month, Mode),
                           names_from = metric, values_from = value) %>%
        transmute(Year   = year,
                  Month  = factor(month.name[month], levels = month.name),
                  Mode,
                  Min    = round(Min, 2),
                  Median = round(Median, 2),
                  Max    = round(Max, 2)) %>%
        arrange(Year, Month, Mode) %>%
        mutate(Month = as.character(Month))
      
    } else if (input$data_metric == "dtrips") {
      req(filtered_dtrips())
      filtered_dtrips() %>%
        mutate(Mode = dplyr::case_when(
          mode == "for_hire" ~ "For Hire",
          mode == "private"  ~ "Private",
          mode == "shore"    ~ "Shore",
          TRUE ~ tools::toTitleCase(mode)
        )) %>%
        group_by(Year = year, month, Mode) %>%
        summarise(
          Weekday = scales::comma(round(sum(value[day_type == "Weekday"], na.rm = TRUE), 0)),
          Weekend = scales::comma(round(sum(value[day_type == "Weekend"], na.rm = TRUE), 0)),
          Total   = scales::comma(round(sum(value, na.rm = TRUE), 0)),
          .groups = "drop"
        ) %>%
        arrange(Year, month, Mode) %>%
        transmute(Year, Month = month.name[month], Mode, Weekday, Weekend, Total)

    } else if (input$data_metric == "catch_len") {
      req(filtered_catch_len())
      filtered_catch_len() %>%
        filter(units %in% c("projected fitted percent of catch",
                            "baseline fitted percent of catch")) %>%
        mutate(
          Panel  = dplyr::if_else(units == "projected fitted percent of catch",
                                  "Projected", "Baseline"),
          Season = tools::toTitleCase(season)
        ) %>%
        transmute(Panel, Season, Length = length,
                  `Proportion of Catch` = scales::comma(round(value, 5))) %>%
        arrange(Panel, Season, Length)
      
    } else {
      metric_name <- switch(input$data_metric,
                            "length" = "catch_count", "cpue" = "cpue", "weight" = "weight_kg")
      time_var <- if (input$time_interval == "annual") "year" else "wave"
      filtered_data() %>%
        filter(metric == metric_name) %>%
        group_by(mode, .data[[time_var]]) %>%
        summarise(Median = round(median(value, na.rm = TRUE), 2),
                  Q25    = round(quantile(value, 0.25, na.rm = TRUE), 2),
                  Q75    = round(quantile(value, 0.75, na.rm = TRUE), 2),
                  N      = n(), .groups = "drop") %>%
        rename(!!time_var := .data[[time_var]])
    }
  })
  
  output$summary_table <- renderTable({ summary_table_data() })
  
  # ── Downloads ──────────────────────────────────────────────────────────────
  # Downloads exactly what's shown in the summary table, named after the table's title.
  output$download_data <- downloadHandler(
    filename = function() {
      title_clean <- plot_title_text() %>%
        stringr::str_replace_all("[^A-Za-z0-9]+", "_") %>%
        stringr::str_replace_all("^_+|_+$", "")
      paste0(title_clean, "_", Sys.Date(), ".csv")
    },
    content = function(file) write.csv(summary_table_data(), file, row.names = FALSE)
  )
  
  # ── Nav observers ──────────────────────────────────────────────────────────
  observeEvent(input$nav_overview, {
    shinyjs::show("overview_panel")
    shinyjs::hide("documentation_panel")
    shinyjs::runjs("
      Shiny.setInputValue('current_tab', 'overview');
      document.querySelectorAll('.nav-link').forEach(el => el.classList.remove('active-nav'));
      document.getElementById('nav_overview').classList.add('active-nav');
      window.dispatchEvent(new Event('resize'));
    ")
  })
  
  observeEvent(input$nav_documentation, {
    shinyjs::hide("overview_panel")
    shinyjs::show("documentation_panel")
    shinyjs::runjs("
      Shiny.setInputValue('current_tab', 'documentation');
      document.querySelectorAll('.nav-link').forEach(el => el.classList.remove('active-nav'));
      document.getElementById('nav_documentation').classList.add('active-nav');
    ")
  })
  
  output$documentation_content <- renderUI({
    doc_path <- switch(input$doc_metric,
                       "catch_at_len_doc"            = "docs/catch_at_len_GF.html",
                       "naa_cod_doc"                 = "docs/NAA_cod.html",
                       "naa_haddock_doc"             = "docs/NAA_haddock.html",
                       "naa_bsb_doc"                 = "docs/NAA_blackseabass.html",
                       "naa_sf_doc"                  = "docs/NAA_summerflounder.html",
                       "naa_scup_doc"                = "docs/NAA_scup.html",
                       "trips_catch_cod_haddock_doc" = "docs/trips_catch_cod_haddock.html",
                       "trips_catch_sfbsbs_doc"      = "docs/trips_catch_sfsbsb.html",
                       "dtrips_cod_haddock_doc"      = "docs/directed_trips_GF.html",
                       "cpt_cod_haddock_doc"         = "docs/cpt_cod_haddock.html")

    tags$iframe(src = doc_path, style = "width: 100%; height: 800px; border: none;", seamless = NA)
  })
}

shinyApp(ui, server)
