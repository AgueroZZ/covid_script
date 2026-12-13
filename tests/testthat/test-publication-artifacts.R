test_that("tracked manuscript artifacts match their publication manifests", {
  manifests <- c(
    here::here("figures", "manuscript", "manifest.csv"),
    here::here("tables", "manuscript", "manifest.csv"),
    here::here("tables", "appendix", "manifest.csv")
  )
  expect_true(all(file.exists(manifests)))

  publication <- do.call(
    rbind,
    lapply(manifests, utils::read.csv, stringsAsFactors = FALSE, check.names = FALSE)
  )
  expect_equal(nrow(publication), 14L)
  expect_setequal(unique(publication$artifact_id), c(sprintf("figure_%02d", 1:5), "table_01", "table_02"))

  public_paths <- here::here(publication$public_path)
  expect_true(all(file.exists(public_paths)))
  expect_true(all(file.info(public_paths)$size > 0L))

  observed_hashes <- vapply(
    public_paths,
    digest::digest,
    character(1L),
    algo = "sha256",
    file = TRUE,
    serialize = FALSE
  )
  expect_identical(unname(observed_hashes), unname(publication$sha256))
  expect_equal(sum(publication$format == "pdf"), 5L)
  expect_equal(sum(publication$format == "png"), 5L)
  expect_equal(sum(publication$format == "csv"), 2L)
  expect_equal(sum(publication$format == "html"), 2L)
})

test_that("Table 2 keeps the Table 1 cohort and exposes both downloads", {
  table1 <- read.csv(here::here("tables/manuscript/table_01_wave_pscores.csv"))
  table2 <- read.csv(here::here("tables/appendix/table_02_wave_excess_rates.csv"))
  expect_identical(names(table2), names(table1))
  expect_identical(table2[1:5], table1[1:5])
  expect_equal(nrow(table2), 26L)

  html <- readLines(here::here("tables/appendix/table_02_wave_excess_rates.html"))
  rows <- grep('<th scope="row"', html, fixed = TRUE, value = TRUE)
  pairs <- apply(table2[c("initial", "alpha", "delta", "omicron")], 1L, function(values) {
    paste0("<td>", values, "</td>", collapse = "")
  })
  expect_true(all(endsWith(rows, paste0(pairs, "</tr>"))))
  expect_length(rows, nrow(table2))

  nav <- yaml::read_yaml(here::here("analysis/_site.yml"))$navbar$left
  items <- Filter(function(x) x$text == "Manuscript", nav)[[1]]$menu
  links <- vapply(items, function(x) x$href, character(1))
  expect_identical(links[match("table_01.html", links) + 1L], "table_02.html")
  page <- readLines(here::here("analysis/table_02.Rmd"))
  for (ext in c("csv", "html")) {
    path <- paste0("assets/tables/table_02_wave_excess_rates.", ext)
    expect_true(any(grepl(path, page, fixed = TRUE)))
  }
})

test_that("reporting scripts write only to the ignored output tree", {
  registry <- utils::read.csv(
    here::here("config", "reporting_outputs.csv"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  expect_true(all(startsWith(registry$primary_artifact, "output/")))
  expect_false(any(startsWith(registry$primary_artifact, "figures/manuscript/")))
  expect_false(any(startsWith(registry$primary_artifact, "tables/manuscript/")))

  scripts <- lapply(here::here(registry$script_path), readLines, warn = FALSE)
  script_text <- paste(unlist(scripts, use.names = FALSE), collapse = "\n")
  expect_false(grepl("figures/manuscript|tables/manuscript", script_text, fixed = FALSE))
})
