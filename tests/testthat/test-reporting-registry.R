test_that("submission output registry covers the authoritative document", {
  outputs <- readr::read_csv(
    here::here("config", "reporting_outputs.csv"),
    show_col_types = FALSE
  )
  panels <- readr::read_csv(
    here::here("config", "reporting_panels.csv"),
    show_col_types = FALSE
  )

  expect_equal(nrow(outputs), 6L)
  expect_setequal(
    outputs$output_id,
    c(
      "figure_01",
      "figure_02",
      "figure_03",
      "figure_04",
      "figure_05",
      "table_01"
    )
  )
  expect_equal(anyDuplicated(outputs$output_id), 0L)
  expect_true(all(file.exists(here::here(outputs$script_path))))
  expect_true(all(outputs$scientific_status %in% c(
    "confirmed",
    "caption_review_required"
  )))

  expect_setequal(unique(panels$output_id), outputs$output_id[1:5])
  expect_equal(anyDuplicated(panels[c("output_id", "panel_id")]), 0L)
  expect_equal(nrow(panels[panels$output_id == "figure_01", ]), 3L)
  expect_equal(nrow(panels[panels$output_id %in% c("figure_02", "figure_03"), ]), 8L)
  expect_equal(nrow(panels[panels$output_id %in% c("figure_04", "figure_05"), ]), 12L)
  expect_equal(
    panels$display_label[
      panels$output_id == "figure_04" & panels$panel_id %in% c("a", "b")
    ],
    c("Ages 40-79, Europe", "Ages 40-79, US")
  )
  public_trajectory_panels <- panels[
    panels$output_id %in% c("figure_04", "figure_05"),
  ]
  expect_false(any(grepl("\\bEU\\b", public_trajectory_panels$display_label)))
  expect_true(all(
    panels$scientific_status[
      panels$output_id == "figure_04" & panels$panel_id %in% c("a", "b")
    ] == "confirmed"
  ))
  expect_equal(
    panels$scientific_status[
      panels$output_id == "figure_05" & panels$panel_id == "a"
    ],
    "confirmed"
  )
  expect_equal(
    panels$data_age_group[
      panels$output_id == "figure_05" & panels$panel_id == "a"
    ],
    "40-79"
  )
  panel_d <- panels[panels$output_id == "figure_05" & panels$panel_id == "d", ]
  expect_equal(panel_d$region, "United States")
  expect_equal(panel_d$data_age_group, "45-64")
  expect_equal(panel_d$estimand_age_groups, "45-64")
  expect_equal(panel_d$display_label, "45-64, US")
  expect_equal(
    panels$data_age_group[
      panels$output_id == "figure_05" & panels$panel_id == "f"
    ],
    "65-84"
  )
  expect_equal(
    panels$display_label[
      panels$output_id == "figure_05" & panels$panel_id == "f"
    ],
    "65-84, US"
  )
})
