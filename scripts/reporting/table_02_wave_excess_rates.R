#!/usr/bin/env Rscript

# Run from the project root. Use --download once to obtain the two public
# population files. All mortality inputs are saved summaries used by Table 1.
source("scripts/data_access/common.R")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) && !identical(args, "--download")) stop("Expected --download or no arguments.")
cache <- prepare_download_directory("provider_downloads/table_02")
out <- "output/tables/table_02"
bundle <- "docs/assets/supplementary"
waves <- c("initial", "alpha", "delta", "omicron")

population_file <- function(url, sha256) {
  path <- file.path(cache, basename(url))
  if (!file.exists(path) && "--download" %in% args) download_provider_file(url, path)
  if (!file.exists(path)) stop("Missing ", path, ". Run with --download.")
  if (digest::digest(file = path, algo = "sha256") != sha256) {
    stop("Population file differs from the version used for Table 2: ", path)
  }
  path
}

un <- population_file(
  paste0("https://population.un.org/wpp/assets/Excel%20Files/1_Indicator%20(Standard)/",
         "CSV_FILES/WPP2024_PopulationByAge5GroupSex_Medium.csv.gz"),
  "a04d7d1486a5eb2832cc812d599448f0a71e8ac9e1e7e6fa4066673d6a2487cd"
)
us <- population_file(
  paste0("https://www2.census.gov/programs-surveys/popest/datasets/2020-2025/",
         "state/asrh/sc-est2025-alldata6.csv"),
  "505fd45bfb15b96c0da1d67cf54d47b3b4cb8765a7814de6e0629dabd13258aa"
)
table1 <- read.csv("tables/manuscript/table_01_wave_pscores.csv")
summary_data <- read.csv(file.path(bundle, "downloads/wave_summary.csv"))
europe <- table1$geography[table1$region_set == "Europe"]
states <- table1$geography[table1$region_set == "United States"]
stopifnot(length(europe) == 15, length(states) == 11, !anyDuplicated(table1$geography))

# WPP 2024 reports July 1 populations in thousands. Retain the four age
# bands 60–64 through 75–79. The 2024 population is a medium projection.
read_wpp <- function(path) {
  stream <- gzfile(path, "rt", encoding = "UTF-8")
  on.exit(close(stream))
  rows <- readLines(stream, 1L)
  repeat {
    chunk <- readLines(stream, 50000L)
    if (!length(chunk)) break
    rows <- c(rows, grep(",Medium,202[0-4],", chunk, value = TRUE))
  }
  x <- read.csv(text = rows, check.names = FALSE)
  x <- subset(x, ISO2_code %in% europe & LocTypeName == "Country/Area" &
                AgeGrpStart %in% c(60, 65, 70, 75))
  stopifnot(all(x$AgeGrpSpan == 5), all(x$Variant == "Medium"),
            nrow(x) == length(europe) * 5 * 4,
            !anyDuplicated(x[c("ISO2_code", "Time", "AgeGrpStart")]),
            all(abs(x$PopMale + x$PopFemale - x$PopTotal) < 0.0011))
  aggregate(cbind(male = round(x$PopMale * 1000), female = round(x$PopFemale * 1000)),
            list(geography = x$ISO2_code, year = x$Time), sum)
}

# Vintage 2025 resident population. ORIGIN 0 includes all Hispanic origins.
# The six race categories partition the population at each single year of age.
read_states <- function(path) {
  x <- read.csv(path)
  x <- subset(x, NAME %in% states & SUMLEV == 40 & ORIGIN == 0 & AGE %in% 65:84)
  stopifnot(all(x$RACE %in% 1:6), all(x$SEX %in% 0:2),
            nrow(x) == length(states) * 3 * 6 * 20,
            !anyDuplicated(x[c("NAME", "SEX", "RACE", "AGE")]))
  do.call(rbind, lapply(2020:2023, function(y) {
    n <- tapply(x[[paste0("POPESTIMATE", y)]], list(x$NAME, x$SEX), sum)
    stopifnot(all(n[, "1"] + n[, "2"] == n[, "0"]))
    data.frame(geography = rownames(n), year = y, male = n[, "1"], female = n[, "2"])
  }))
}
pop <- rbind(read_wpp(un), read_states(us))
stopifnot(nrow(pop) == 119, all(pop$male > 0), all(pop$female > 0))

# The wave label is assigned by the same date as in the frozen summary.
# Include every day of each reported week (Monday start) or calendar month
# (month-end label), including days across a year boundary. Gaps add no days.
observed_days <- function(dates, frequency) {
  if (frequency == "weekly") {
    stopifnot(all(format(dates, "%u") == "1"))
    first <- dates
    size <- rep(7L, length(dates))
  } else {
    stopifnot(frequency == "monthly", all(format(dates + 1, "%d") == "01"))
    first <- as.Date(format(dates, "%Y-%m-01"))
    size <- as.integer(format(dates, "%d"))
  }
  days <- rep(first, size) + sequence(size) - 1L
  stopifnot(!anyDuplicated(days))
  days
}

estimate <- function(row, series, population) {
  dates <- as.Date(unlist(series$date))
  keep <- dates >= as.Date(row$start) & dates < as.Date(row$end_exclusive)
  stopifnot(row$status == "success", row$frequency == series$frequency,
            sum(keep) == row$observed_periods,
            sum(unlist(series$observed)[keep]) == row$observed_deaths,
            row$observed_deaths - row$expected_median == row$delta_median)
  days <- observed_days(dates[keep], row$frequency)
  year <- as.integer(format(days, "%Y"))
  # This denominator is a mean population, not accumulated person-time.
  denominator <- mean(population[[row$sex]][match(year, population$year)])
  rate <- 1e5 * row$delta_median / denominator
  stopifnot(is.finite(rate), denominator > 0)
  data.frame(
    geography = row$geography, age_group = row$age_group, wave = row$wave,
    sex = row$sex, frequency = row$frequency, first_day = min(days), last_day = max(days),
    observed_periods = row$observed_periods, observed_days = length(days),
    observed_deaths = row$observed_deaths, expected_median = row$expected_median,
    excess_median = row$delta_median, mean_population = denominator,
    excess_per_100000 = rate, p_median = row$p_median
  )
}

table2 <- table1
details <- list()
for (i in seq_len(nrow(table1))) {
  geo <- table1$geography[i]
  age <- table1$estimand_age_group[i]
  family <- if (geo %in% europe) "europe" else "us_sex"
  stopifnot(age == if (geo %in% europe) "60-79" else "65-84")
  slug <- gsub(" ", "-", tolower(geo))
  path <- file.path(bundle, "series", family, paste0(slug, ".json"))
  series <- jsonlite::read_json(path)$series
  ids <- vapply(series, function(s) s$analysis_id, character(1))
  rows <- subset(summary_data, analysis_family == family & geography == geo &
                   age_group == age & sex %in% c("male", "female"))
  population <- subset(pop, geography == geo)
  for (w in waves) {
    pair <- subset(rows, wave == w)
    stopifnot(nrow(pair) == 2, setequal(pair$sex, c("male", "female")))
    pair <- pair[match(c("male", "female"), pair$sex), ]
    scores <- sprintf("M: %.3f; F: %.3f", pair$p_median[1], pair$p_median[2])
    stopifnot(scores == table1[[w]][i])
    result <- do.call(rbind, lapply(1:2, function(j) {
      s <- series[[match(pair$analysis_id[j], ids)]]
      estimate(pair[j, ], s, population)
    }))
    rates <- result$excess_per_100000
    table2[[w]][i] <- sprintf("M: %.1f; F: %.1f", rates[1], rates[2])
    details[[length(details) + 1L]] <- result
  }
}
detail <- do.call(rbind, details)
stopifnot(nrow(detail) == 208, !anyNA(detail),
          !anyDuplicated(detail[c("geography", "wave", "sex")]))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(table2, file.path(out, "table_02_wave_excess_rates.csv"))
readr::write_csv(detail, file.path(out, "table_02_estimates.csv"))
readr::write_csv(pop, file.path(out, "table_02_annual_population.csv"))
message("Verified all 208 Table 1 P-scores and wrote Table 2 to ", out)
