# Run with: Rscript tests/test_plate.R  (from the PlateDesigner folder)
library(testthat)
source(file.path(if (basename(getwd()) == "tests") ".." else ".", "R", "plate.R"))

test_that("plate geometry matches standard formats", {
  expected <- list("6" = c(2, 3), "12" = c(3, 4), "24" = c(4, 6), "48" = c(6, 8), "96" = c(8, 12), "384" = c(16, 24))
  for (n in names(expected)) {
    p <- blank_plate(as.integer(n))
    expect_equal(nrow(p), as.integer(n))
    expect_equal(length(unique(p$well_row)), expected[[n]][1])
    expect_equal(max(p$well_col), expected[[n]][2])
  }
  p <- blank_plate(384)
  expect_equal(p$well[c(1, 24, 25, 384)], c("A1", "A24", "B1", "P24"))
  expect_error(blank_plate(100))
})

test_that("parse_wells understands wells, ranges, rows, columns", {
  p <- blank_plate(96)
  expect_equal(parse_wells("A1, b2", p), c("A1", "B2"))
  expect_equal(parse_wells("A1:B2", p), c("A1", "A2", "B1", "B2"))
  expect_equal(parse_wells("B2:A1", p), c("A1", "A2", "B1", "B2"))
  expect_length(parse_wells("C", p), 12)
  expect_length(parse_wells("12", p), 8)
  expect_error(parse_wells("Z9", p))
})

test_that("assign and series fills", {
  p <- add_variable(blank_plate(24), "sample")
  expect_error(add_variable(p, "sample"))
  expect_error(add_variable(p, "1bad"))
  p <- assign_value(p, c("A1", "B1"), "sample", "NTC")
  expect_equal(p$sample[p$well %in% c("A1", "B1")], c("NTC", "NTC"))
  p <- assign_value(p, "A1", "sample", "")
  expect_true(is.na(p$sample[p$well == "A1"]))

  w <- parse_wells("A1:B3", p)                       # 2 rows x 3 cols
  get <- function(q) q$sample[match(w, q$well)]      # A1 A2 A3 B1 B2 B3
  expect_equal(get(fill_series(p, w, "sample", c("x", "y", "z"), "across", each = 1)),
               c("x", "y", "z", "x", "y", "z"))
  expect_equal(get(fill_series(p, w, "sample", c("x", "y", "z"), "down")),
               c("x", "z", "y", "y", "x", "z"))
  expect_equal(get(fill_series(p, w, "sample", c("x", "y"), "row")),
               c("x", "x", "x", "y", "y", "y"))
  expect_equal(get(fill_series(p, w, "sample", c("x", "y", "z"), "column")),
               c("x", "y", "z", "x", "y", "z"))
  # replicates: 3 technical reps across each row
  expect_equal(get(fill_series(p, w, "sample", c("S1", "S2"), "across", each = 3)),
               c("S1", "S1", "S1", "S2", "S2", "S2"))
  expect_error(fill_series(p, w, "sample", c(" ", ""), "across"))
})

test_that("CSV export/import round trip, and tidyqpcr compatibility", {
  p <- add_variable(add_variable(blank_plate(384), "target"), "dilution")
  p <- fill_series(p, parse_wells("A1:P24", p), "target", c("ACT1", "PGK1"), "row")
  p <- fill_series(p, parse_wells("1, 2, 5", p), "dilution", c("1", "10", "100"), "down")
  f <- tempfile(fileext = ".csv")
  write_layout(p, f)
  r <- read_layout(f)
  expect_equal(r$n_wells, 384)
  expect_equal(r$plate, p)
  # plate size is inferred from the largest well; missing wells come back empty
  utils::write.csv(data.frame(well = c("A1", "C4"), sample = c("a", "b")), f, row.names = FALSE)
  r <- read_layout(f)
  expect_equal(r$n_wells, 12)
  expect_equal(sum(!is.na(r$plate$sample)), 2)
  if (requireNamespace("tidyqpcr", quietly = TRUE)) {
    expect_s3_class(tidyqpcr::display_plate(p), "ggplot")
  }
})

test_that("plot selection helpers map plot coordinates to wells", {
  p <- blank_plate(96)
  expect_equal(nearest_well(p, 3.1, -2.2), "B3")
  expect_length(nearest_well(p, 3.5, -2.5), 0)
  expect_equal(wells_in_box(p, 0.6, 2.4, -2.4, -0.6), c("A1", "A2", "B1", "B2"))
  expect_s3_class(plot_plate(add_variable(p, "s"), "s", "s", "A1"), "ggplot")
})
