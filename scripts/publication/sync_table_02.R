#!/usr/bin/env Rscript

# Publish the appendix table separately from the original submission freeze.
source_dir <- "output/tables/table_02"
destination <- "tables/appendix"
stem <- "table_02_wave_excess_rates"
csv <- paste0(stem, ".csv")
html <- paste0(stem, ".html")
table1 <- read.csv("tables/manuscript/table_01_wave_pscores.csv")
rates <- read.csv(file.path(source_dir, csv))
waves <- c("initial", "alpha", "delta", "omicron")
pair <- "^M: -?[0-9]+[.][0-9]; F: -?[0-9]+[.][0-9]$"
stopifnot(identical(names(rates), names(table1)), identical(rates[1:5], table1[1:5]),
          nrow(rates) == 26L, all(grepl(pair, unlist(rates[waves]))))

# The standalone download and the workflowr page share this HTML fragment.
first_column <- 'style="position:sticky;left:0;background:#fff;text-align:left"'
region_rows <- function(region) {
  x <- rates[rates$region_set == region, ]
  age <- unique(x$estimand_age_group)
  stopifnot(length(age) == 1L)
  labels <- paste0(region, " (ages ", sub("-", "–", age), ")")
  values <- apply(x[waves], 1L, function(row) {
    paste0("<td>", row, "</td>", collapse = "")
  })
  c(
    "<tbody>",
    paste0('<tr class="age-band"><th scope="rowgroup" colspan="7" ',
           'style="background:#f0f4f8;text-align:left;color:#243b53">',
           '<span style="position:sticky;left:5px">', labels, '</span></th></tr>'),
    sprintf('<tr><th scope="row" %s>%s</th><td>%.2f</td><td>%s</td>%s</tr>',
            first_column, htmltools::htmlEscape(x$geography), x$people_vaccinated_per_hundred,
            htmltools::htmlEscape(x$vaccination_group), values),
    "</tbody>"
  )
}

page <- c(
  '<!doctype html>',
  '<html lang="en"><head><meta charset="utf-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>Table 2. Excess deaths per 100,000 by sex and wave</title>',
  '<style>',
  'body{max-width:1100px;margin:2rem auto;padding:0 1rem;font:16px/1.5 Arial,sans-serif;color:#222}',
  'table{border-collapse:collapse;width:100%;font-size:14px}',
  'th,td{padding:6px 9px;border-bottom:1px solid #ddd;text-align:left}',
  'thead{border-bottom:2px solid #222}.table-caption{margin-bottom:1rem}',
  '</style></head>',
  '<body>',
  '<div class="table-caption" id="rates-caption"><strong>Table 2.</strong>',
  'Cumulative excess deaths per 100,000 people by sex and pandemic wave in selected',
  'European countries (ages 60–79) and US states (ages 65–84). Values are posterior',
  'medians for males (M) and females (F). Within each region, rows are ordered by',
  'decreasing vaccination coverage on July 1, 2021.</div>',
  '<div style="overflow-x:auto" role="region" aria-labelledby="rates-caption" tabindex="0">',
  '<table class="table table-condensed" aria-labelledby="rates-caption" style="display:table;white-space:nowrap">',
  '<thead><tr>',
  sprintf('<th scope="col" %s>Geography</th>', first_column),
  '<th scope="col">Vaccinated<br>per 100</th><th scope="col">Group</th>',
  paste0('<th scope="col">', tools::toTitleCase(waves), '</th>', collapse = ""),
  '</tr></thead>',
  region_rows("Europe"),
  region_rows("United States"),
  '</table></div>',
  '<p>For each age and sex group, we divided excess deaths by the mean population',
  'over the observed weeks or months of each wave and multiplied by 100,000.',
  'Negative values indicate fewer deaths than expected.</p>',
  '<p>The first three waves were Initial (March–October 2020), Alpha (November 2020–June 2021)',
  'and Delta (July–December 2021). Omicron ran from January 2022 through March 2024 in Europe',
  'and August 2023 in the US. Spain contributed 34 of 35 weeks in Alpha and Serbia',
  'contributed 100 of 117 weeks in Omicron.</p>',
  '<p>We weighted annual midyear populations by the number of observed days in each year.',
  'European denominators use the United Nations',
  '<a href="https://population.un.org/wpp/">World Population Prospects 2024</a>',
  '(medium projection for 2024). US denominators use the',
  '<a href="https://www.census.gov/data/tables/time-series/demo/popest/2020s-state-detail.html">',
  'US Census Bureau’s Vintage 2025 state population estimates</a>.</p>',
  '</body></html>'
)
writeLines(page, file.path(source_dir, html), useBytes = TRUE)
dir.create(destination, showWarnings = FALSE, recursive = TRUE)
paths <- file.path(destination, c(csv, html))
sources <- file.path(source_dir, c(csv, html))
stopifnot(all(file.copy(sources, paths, overwrite = TRUE)))
hash <- function(paths) {
  vapply(paths, digest::digest, character(1L), algo = "sha256", file = TRUE, USE.NAMES = FALSE)
}
stopifnot(identical(hash(paths), hash(sources)))
manifest <- data.frame(
  artifact_id = "table_02", manuscript_label = "Table 2", format = c("csv", "html"),
  public_path = paths, source_freeze = "", source_relative_path = sources,
  bytes = file.size(paths), sha256 = hash(paths), metadata = c("rows=26; columns=9", ""),
  generation_script = c("scripts/reporting/table_02_wave_excess_rates.R",
                        "scripts/publication/sync_table_02.R")
)
write.csv(manifest, file.path(destination, "manifest.csv"), row.names = FALSE)
