# Run with: Rscript tests/test_plate.R  (from the PlateDesigner folder)
library(testthat)
source(file.path(if (basename(getwd()) == "tests") ".." else ".", "R", "plate.R"))

test_that("plate geometry matches standard formats", {
  expected <- list("6" = c(2, 3), "12" = c(3, 4), "24" = c(4, 6), "48" = c(6, 8), "96" = c(8, 12),
                   "384" = c(16, 24), "1536" = c(32, 48))
  for (n in names(expected)) {
    p <- blank_plate(as.integer(n))
    expect_equal(nrow(p), as.integer(n))
    expect_equal(length(unique(p$well_row)), expected[[n]][1])
    expect_equal(max(p$well_col), expected[[n]][2])
  }
  p <- blank_plate(384)
  expect_equal(p$well[c(1, 24, 25, 384)], c("A1", "A24", "B1", "P24"))
  expect_error(blank_plate(100))
  p <- blank_plate(1536)
  expect_equal(p$well[c(1, 48, 26 * 48 + 1, 1536)], c("A1", "A48", "AA1", "AF48"))
  p <- blank_plate(rows = 5, cols = 7)
  expect_equal(nrow(p), 35); expect_equal(tail(p$well, 1), "E7")
  expect_error(blank_plate(rows = 0, cols = 3)); expect_error(blank_plate(rows = 53, cols = 3))
  expect_error(blank_plate(rows = 3, cols = 101))
})

test_that("two-letter rows on 1536 plates", {
  p <- blank_plate(1536)
  expect_equal(parse_wells("AA1-2", p), c("AA1", "AA2"))
  expect_equal(parse_wells("z-ab:48", p), c("Z48", "AA48", "AB48"))
  expect_equal(parse_wells("Y47:AA48", p), c("Y47", "Y48", "Z47", "Z48", "AA47", "AA48"))
  expect_length(parse_wells("AF", p), 48)
  expect_error(parse_wells("AG1", p))
  expect_equal(nearest_well(p, 2, -27), "AA2")
  expect_equal(box_text(p, 0.6, 1.4, -27.4, -25.6), "Z-AA:1")
  q <- fill_series(p, c("Z1", "AA1"), "s", c("x", "y"), "down")
  expect_equal(q$s[match(c("Z1", "AA1"), q$well)], c("x", "y"))
})

test_that("parse_wells understands all the well formats", {
  p <- blank_plate(96)
  expect_equal(parse_wells("A1, b2", p), c("A1", "B2"))
  expect_equal(parse_wells("A1-3", p), c("A1", "A2", "A3"))
  expect_equal(parse_wells("A:1-3", p), c("A1", "A2", "A3"))
  expect_equal(parse_wells("A-B:1-2", p), c("A1", "A2", "B1", "B2"))
  expect_equal(parse_wells("a - b : 1 - 2", p), c("A1", "A2", "B1", "B2"))
  expect_equal(parse_wells("B-A:5", p), c("A5", "B5"))
  expect_equal(parse_wells("A1:B2", p), parse_wells("B2-A1", p))
  expect_length(parse_wells("C", p), 12)
  expect_length(parse_wells("C-D", p), 24)
  expect_length(parse_wells(":12", p), 8)
  expect_length(parse_wells(":1-3", p), 24)
  expect_error(parse_wells("Z9", p))
  expect_error(parse_wells("A13", p))
  expect_error(parse_wells("5", p), "Start columns")
  expect_error(parse_wells("", p))
  expect_equal(wells_text(c("A", "B", "C"), 1:3), "A-C:1-3")
  expect_equal(wells_text("B", 4), "B4")
  expect_equal(parse_wells(box_text(p, 0.6, 2.4, -2.4, -0.6), p), c("A1", "A2", "B1", "B2"))
})

test_that("fills with repeats and directions", {
  p <- blank_plate(24)
  expect_error(fill_series(p, "A1", "1bad", "x"))
  expect_error(fill_series(p, "A1", "well", "x"))
  w <- parse_wells("A-B:1-3", p)                     # A1 A2 A3 B1 B2 B3
  get <- function(q) q$sample[match(w, q$well)]
  expect_equal(get(fill_series(p, w, "sample", c("x", "y", "z"))), c("x", "y", "z", "x", "y", "z"))
  expect_equal(get(fill_series(p, w, "sample", c("x", "y", "z"), "down")), c("x", "z", "y", "y", "x", "z"))
  # same value along each row: repeat = number of columns
  expect_equal(get(fill_series(p, w, "sample", c("x", "y"), "across", each = 3)), c("x", "x", "x", "y", "y", "y"))
  # same value down each column: direction down, repeat = number of rows
  expect_equal(get(fill_series(p, w, "sample", c("x", "y", "z"), "down", each = 2)), c("x", "y", "z", "x", "y", "z"))
  expect_true(all(is.na(fill_series(p, w, "sample", "x")$sample[!p$well %in% w])))
  expect_error(fill_series(p, w, "sample", c(" ", "")))
  # different repeats per value
  expect_equal(get(fill_series(p, w, "sample", c("x", "y", "z"), each = c(3, 2, 1))), c("x", "x", "x", "y", "y", "z"))
  expect_equal(get(fill_series(p, w, "sample", c("x", "y"), each = c("1", "2"))), c("x", "y", "y", "x", "y", "y"))
  expect_error(fill_series(p, w, "sample", c("x", "y", "z"), each = c(1, 2)), "one repeat number per value")
  expect_error(fill_series(p, w, "sample", "x", each = 0))
  expect_error(fill_series(p, w, "sample", "x", each = "two"))
})

test_that("build_plate applies assignments in order and reports bad ones", {
  rules <- rbind(empty_rules(),
    data.frame(variable = "sample", values = "S1, S2", each = "3", wells = "A-B:1-3", by = "across"),
    data.frame(variable = "sample", values = "NTC", each = "1", wells = "B3", by = "across"),
    data.frame(variable = "target", values = "ACT1", each = "2, 1", wells = "D:20", by = "across"))
  r <- build_plate(blank_plate(24), rules)
  expect_equal(r$plate$sample[1:9], c("S1", "S1", "S1", NA, NA, NA, "S2", "S2", "NTC"))
  expect_length(r$errors, 1)                         # D20 is not on a 24-well plate
  expect_match(r$errors, "^#3")
  expect_false("target" %in% names(r$plate))
})

test_that("CSV export/import round trip, and tidyqpcr compatibility", {
  p <- blank_plate(384)
  p <- fill_series(p, parse_wells("A-P", p), "target", c("ACT1", "PGK1"), each = 24)
  p <- fill_series(p, parse_wells(":1-2, :5", p), "dilution", c("1", "10", "100"), "down")
  f <- tempfile(fileext = ".csv")
  write_layout(p, f)
  r <- read_layout(f)
  expect_equal(r$format, "384")
  expect_equal(r$plate, p)
  # plate size is inferred from the largest well; missing wells come back empty
  utils::write.csv(data.frame(well = c("A1", "C4"), sample = c("a", "b")), f, row.names = FALSE)
  r <- read_layout(f)
  expect_equal(r$format, "12")
  expect_equal(sum(!is.na(r$plate$sample)), 2)
  # custom plate round trip, and 1536
  p <- fill_series(blank_plate(rows = 5, cols = 7), "E7", "s", "x")
  write_layout(p, f); r <- read_layout(f)
  expect_equal(r$format, "custom"); expect_equal(r$plate, p)
  p <- fill_series(blank_plate(1536), "AF48", "s", "x")
  write_layout(p, f); r <- read_layout(f)
  expect_equal(r$format, "1536"); expect_equal(r$plate, p)
  if (requireNamespace("tidyqpcr", quietly = TRUE)) {
    expect_s3_class(tidyqpcr::display_plate(p), "ggplot")
  }
})

test_that("plot click maps to wells", {
  p <- blank_plate(96)
  expect_equal(nearest_well(p, 3.1, -2.2), "B3")
  expect_length(nearest_well(p, 3.5, -2.5), 0)
  expect_s3_class(plot_plate(fill_series(p, "A1", "s", "x"), "s", "s", "A1"), "ggplot")
})

test_that("values understand ranges and seq()", {
  expect_equal(parse_values("S1, S2 ,NTC"), c("S1", "S2", "NTC"))
  expect_equal(parse_values("1-4"), c("1", "2", "3", "4"))
  expect_equal(parse_values("4 - 2, x"), c("4", "3", "2", "x"))
  expect_equal(parse_values("-1-1"), c("-1", "0", "1"))
  expect_equal(parse_values("seq(1,4, by=1)"), c("1", "2", "3", "4"))
  expect_equal(parse_values("seq(1, 4)"), c("1", "2", "3", "4"))
  expect_equal(parse_values("seq(0, 1, length.out = 5)"), c("0", "0.25", "0.5", "0.75", "1"))
  expect_equal(parse_values("seq(0.1, 0.3, by = 0.1)"), c("0.1", "0.2", "0.3"))
  expect_equal(parse_values("NTC, seq(10, 30, by = 10), 1-2"), c("NTC", "10", "20", "30", "1", "2"))
  expect_equal(parse_values("S1-2"), "S1-2")                 # not a number range: kept as text
  expect_error(parse_values("seq(1, system('ls'))"), "numbers")
  expect_error(parse_values("seq(1, 10, by = -1)"), "Could not use")
  expect_error(parse_values("1-100000"), "too long")
  expect_error(parse_values(" , "))
  # text + range, combinations, quotes
  expect_equal(parse_values("S(1-2)"), c("S1", "S2"))
  expect_equal(parse_values("S(1-3)_rep"), c("S1_rep", "S2_rep", "S3_rep"))
  expect_equal(parse_values("S(1-2)_(1-2)"), c("S1_1", "S1_2", "S2_1", "S2_2"))
  expect_equal(parse_values("Dil(seq(10, 30, by = 10))"), c("Dil10", "Dil20", "Dil30"))
  expect_equal(parse_values('"S(1-2)", NTC'), c("S(1-2)", "NTC"))
  expect_equal(parse_values("'1-4'"), "1-4")
  expect_equal(parse_values('"a, b", c'), c("a, b", "c"))
  expect_equal(parse_values("Ctrl (pos)"), "Ctrl (pos)")    # not a range: kept as text
  expect_error(parse_values('"open'), "not closed")
  p <- fill_series(blank_plate(6), "A1", "s", "Sample 1")
  g <- plot_plate(p, "s", "s", label_pt = 20)
  expect_equal(g$layers[[3]]$aes_params$size, 20 / ggplot2::.pt)
  r <- build_plate(blank_plate(24), rbind(empty_rules(),
         data.frame(variable = "dil", values = "seq(1, 3)", each = "2", wells = "A", by = "across")))
  expect_equal(r$plate$dil[1:6], c("1", "1", "2", "2", "3", "3"))
})

test_that("audit fixes", {
  # 1: plate-order colours; legend hidden when there are many values
  p <- fill_series(blank_plate(96), parse_wells("A-H", blank_plate(96)), "sample", parse_values("S(1-96)"))
  b <- ggplot2::ggplot_build(plot_plate(p, "sample", "sample"))
  expect_equal(levels(b$plot$data$.pfill)[1:3], c("S1", "S2", "S3"))
  has_legend <- function(g) { g <- ggplot2::ggplotGrob(g)
    any(grepl("guide-box", g$layout$name) & !vapply(g$grobs, inherits, logical(1), "zeroGrob")) }
  expect_false(has_legend(plot_plate(p, "sample")))
  q <- fill_series(blank_plate(6), c("A1", "A2", "A3"), "s", c("a", "b", "c"))
  expect_true(has_legend(plot_plate(q, "s")))
  # 2: apostrophes stay text; leading quotes still quote
  expect_equal(parse_values("5' primer, 3' UTR"), c("5' primer", "3' UTR"))
  expect_equal(parse_values("Pat's sample"), "Pat's sample")
  expect_equal(parse_values("'a, b', c"), c("a, b", "c"))
  # 3: resizing keeps values by well name and drops wells that no longer exist
  old <- fill_series(blank_plate(96), c("A1", "H12"), "s", c("x", "y"))
  big <- resize_plate(old, blank_plate(384))
  expect_equal(big$s[match(c("A1", "H12", "P24"), big$well)], c("x", "y", NA))
  small <- resize_plate(old, blank_plate(6))
  expect_equal(sum(!is.na(small$s)), 1)
  # 4: variables named like plot helpers still plot correctly
  for (v in c("x", "y", "fill", "lab", "sel")) {
    p <- fill_series(blank_plate(6), c("A1", "A2", "A3"), v, c("ctrl", "ctrl", "drug"))
    d <- ggplot2::ggplot_build(plot_plate(p, v, v))$data
    expect_equal(d[[3]]$label[1:3], c("ctrl", "ctrl", "drug"))
  }
  # 5: column 0 is an error
  expect_error(parse_wells("A0", blank_plate(96)), "Column not on this plate")
  expect_error(parse_wells(":0", blank_plate(96)))
  # 6: repeats must be whole numbers
  expect_error(fill_series(blank_plate(6), "A1", "s", "x", each = 2.5), "whole numbers")
  # 7: header-only CSV
  f <- tempfile(fileext = ".csv"); writeLines("well,sample", f)
  expect_error(read_layout(f), "no wells")
})

test_that("colours", {
  expect_equal(normalize_hex(c("#e41a1c", "377EB8", " #f00 ")), c("#E41A1C", "#377EB8", "#FF0000"))
  expect_error(normalize_hex("red"), "HEX")
  expect_error(normalize_hex("#12345"), "HEX")
  # one per value, blanks = default, a single colour for all, empty = no change
  expect_equal(parse_colours("#E41A1C, , #00f", c("a", "b", "c")), c(a = "#E41A1C", b = NA, c = "#0000FF"))
  expect_equal(parse_colours("#E41A1C", c("a", "b", "a")), c(a = "#E41A1C", b = "#E41A1C"))
  expect_length(parse_colours("  ", c("a", "b")), 0)
  expect_error(parse_colours("#E41A1C, #00F", c("a", "b", "c")), "one colour per value")
  # palette: defaults, with the user's colours on top; unknown values ignored
  pal <- fill_palette(c("x", "y"), c(y = "#000000", zz = "#FFFFFF"))
  expect_equal(names(pal), c("x", "y"))
  expect_equal(pal[["y"]], "#000000")
  expect_equal(pal[["x"]], scales::hue_pal()(2)[1])
  # the plot uses them
  p <- fill_series(blank_plate(6), c("A1", "A2"), "g", c("SLC38A7", "empty"))
  d <- ggplot2::ggplot_build(plot_plate(p, "g", colours = c(empty = "#123456")))$data[[1]]
  expect_equal(d$fill[1:3], c(scales::hue_pal()(2)[1], "#123456", NA))
})

test_that("colours are saved in and read back from the CSV", {
  p <- fill_series(blank_plate(6), c("A1", "A2", "A3", "B1"), "gRNA", c("SLC38A7", "empty", "gAAVS", "empty"))
  p <- fill_series(p, "A1", "dose", "1")
  f <- tempfile(fileext = ".csv")
  write_layout(p, f, list(gRNA = c(empty = "#FFCC00", gAAVS = "#0000FF"), dose = character()))
  x <- read.csv(f, colClasses = "character", na.strings = "")
  expect_equal(x$gRNA_colour[1:4], c(NA, "#FFCC00", "#0000FF", "#FFCC00"))
  expect_false("dose_colour" %in% names(x))          # no own colours -> no column
  r <- read_layout(f)
  expect_equal(r$plate, p)                            # colour column is not a variable
  expect_equal(r$colours, list(gRNA = c(empty = "#FFCC00", gAAVS = "#0000FF")))
  # empty colour column -> default colours; a non-HEX "_colour" column stays a variable
  x$gRNA_colour <- NA; x$dose_colour <- c("red", rep(NA, 5)); write.csv(x, f, row.names = FALSE, na = "")
  r <- read_layout(f)
  expect_equal(r$colours, list(gRNA = setNames(character(), character())))
  expect_true("dose_colour" %in% variable_names(r$plate))
  expect_equal(fill_palette(c("SLC38A7", "empty"), r$colours$gRNA), fill_palette(c("SLC38A7", "empty")))
})
