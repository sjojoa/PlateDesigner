# Plate logic, kept free of Shiny so it can be tested on its own.
# Column names follow tidyqpcr: well ("A1"), well_row ("A"), well_col (1).

PLATE_FORMATS <- list(
  "6" = c(2, 3), "12" = c(3, 4), "24" = c(4, 6),
  "48" = c(6, 8), "96" = c(8, 12), "384" = c(16, 24)
)

plate_dims <- function(n_wells) {
  d <- PLATE_FORMATS[[as.character(n_wells)]]
  if (is.null(d)) stop("Unsupported plate size: ", n_wells)
  c(rows = d[1], cols = d[2])
}

# One row per well, ordered across rows (A1, A2, ... B1, ...) like tidyqpcr.
blank_plate <- function(n_wells) {
  d <- plate_dims(n_wells)
  p <- expand.grid(well_col = seq_len(d[["cols"]]), well_row = LETTERS[seq_len(d[["rows"]])],
                   stringsAsFactors = FALSE)
  p <- p[, c("well_row", "well_col")]
  data.frame(well = paste0(p$well_row, p$well_col), p, stringsAsFactors = FALSE)
}

variable_names <- function(plate) setdiff(names(plate), c("well", "well_row", "well_col"))

add_variable <- function(plate, name) {
  name <- trimws(name)
  if (!nzchar(name) || !grepl("^[A-Za-z][A-Za-z0-9_.]*$", name))
    stop("Variable names must start with a letter and use only letters, numbers, _ or .")
  if (name %in% names(plate)) stop("'", name, "' already exists.")
  plate[[name]] <- NA_character_
  plate
}

# Parse "A1, B3:C5, D" style text into well ids: "B3:C5" is a rectangle,
# a bare letter is a whole row, a bare number a whole column.
parse_wells <- function(text, plate) {
  parts <- trimws(unlist(strsplit(toupper(text), "[,; ]+")))
  parts <- parts[nzchar(parts)]
  rows <- unique(plate$well_row)
  out <- character()
  for (p in parts) {
    if (grepl("^[A-Z]+$", p)) {
      out <- c(out, plate$well[plate$well_row == p])
    } else if (grepl("^[0-9]+$", p)) {
      out <- c(out, plate$well[plate$well_col == as.integer(p)])
    } else if (grepl("^[A-Z][0-9]+:[A-Z][0-9]+$", p)) {
      ends <- strsplit(p, ":")[[1]]
      r <- match(substr(ends, 1, 1), rows)
      cl <- as.integer(substring(ends, 2))
      if (anyNA(r)) stop("Unknown row in '", p, "'")
      out <- c(out, plate$well[match(plate$well_row, rows) >= min(r) & match(plate$well_row, rows) <= max(r) &
                                 plate$well_col >= min(cl) & plate$well_col <= max(cl)])
    } else if (p %in% plate$well) {
      out <- c(out, p)
    } else {
      stop("Not a well on this plate: '", p, "'")
    }
  }
  plate$well[plate$well %in% out]
}

# Set one value in every listed well.
assign_value <- function(plate, wells, var, value) {
  if (!var %in% variable_names(plate)) stop("Unknown variable: ", var)
  plate[[var]][plate$well %in% wells] <- if (nzchar(value)) value else NA_character_
  plate
}

# Fill a series of values over the selected wells.
#   by = "across": well by well, left to right then next row
#   by = "down":   well by well, top to bottom then next column
#   by = "row":    every well in a row gets the same value, next row next value
#   by = "column": every well in a column gets the same value
# each = how many consecutive wells/rows/columns repeat a value (replicates).
# Values recycle if there are more targets than values.
fill_series <- function(plate, wells, var, values, by = c("across", "down", "row", "column"), each = 1) {
  by <- match.arg(by)
  if (!var %in% variable_names(plate)) stop("Unknown variable: ", var)
  values <- trimws(values)
  values <- values[nzchar(values)]
  if (!length(values)) stop("Give at least one value.")
  idx <- which(plate$well %in% wells)
  if (!length(idx)) return(plate)
  r <- match(plate$well_row[idx], LETTERS)
  cl <- plate$well_col[idx]
  key <- switch(by,
    across = order(order(r, cl)),
    down   = order(order(cl, r)),
    row    = match(r, sort(unique(r))),
    column = match(cl, sort(unique(cl))))
  plate[[var]][idx] <- rep(values, each = each, length.out = max(key))[key]
  plate
}

write_layout <- function(plate, file) utils::write.csv(plate, file, row.names = FALSE, na = "")

# Read a layout CSV and return list(plate, n_wells). Every variable becomes
# text; missing wells are added back as empty so the plate is complete.
read_layout <- function(file) {
  x <- utils::read.csv(file, colClasses = "character", na.strings = "", check.names = FALSE)
  if (!all(c("well_row", "well_col") %in% names(x))) {
    if (!"well" %in% names(x)) stop("CSV needs a 'well' column or 'well_row' and 'well_col' columns.")
    x$well_row <- sub("[0-9]+$", "", toupper(x$well))
    x$well_col <- sub("^[A-Za-z]+", "", x$well)
  }
  x$well_row <- toupper(trimws(x$well_row))
  x$well_col <- as.integer(x$well_col)
  if (anyNA(x$well_col) || !all(x$well_row %in% LETTERS)) stop("Could not read well rows/columns.")
  nr <- max(match(x$well_row, LETTERS)); nc <- max(x$well_col)
  fits <- vapply(PLATE_FORMATS, function(d) d[1] >= nr && d[2] >= nc, logical(1))
  if (!any(fits)) stop("Layout is larger than a 384-well plate.")
  n <- as.integer(names(PLATE_FORMATS)[which(fits)[1]])
  plate <- blank_plate(n)
  x$well <- paste0(x$well_row, x$well_col)
  for (v in setdiff(names(x), c("well", "well_row", "well_col"))) {
    plate[[v]] <- x[[v]][match(plate$well, x$well)]
  }
  list(plate = plate, n_wells = n)
}

# Draw the plate. x = column number, y = -row number (row A on top); plain
# numeric axes so Shiny brush/click coordinates map straight onto wells.
plot_plate <- function(plate, fill_var = NULL, label_vars = character(), selected = character(),
                       title = NULL) {
  nr <- length(unique(plate$well_row)); nc <- max(plate$well_col)
  df <- plate
  df$x <- df$well_col
  df$y <- -match(df$well_row, LETTERS)
  df$sel <- df$well %in% selected
  has_fill <- !is.null(fill_var) && fill_var %in% names(df)
  df$fill <- if (has_fill) df[[fill_var]] else NA
  label_vars <- intersect(label_vars, names(df))
  df$lab <- if (length(label_vars)) {
    apply(df[label_vars], 1, function(v) paste(v[!is.na(v) & nzchar(v)], collapse = "\n"))
  } else ""
  size <- 4.2 * min(1, 12 / nc)
  g <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
    ggplot2::geom_tile(ggplot2::aes(fill = fill), colour = "grey60", width = 0.95, height = 0.95) +
    ggplot2::geom_tile(data = df[df$sel, ], fill = NA, colour = "black", linewidth = 1.2,
                       width = 0.95, height = 0.95) +
    ggplot2::geom_text(ggplot2::aes(label = lab), size = size, lineheight = 0.85) +
    ggplot2::scale_x_continuous(breaks = seq_len(nc), position = "top", expand = c(0, 0.1)) +
    ggplot2::scale_y_continuous(breaks = -seq_len(nr), labels = LETTERS[seq_len(nr)], expand = c(0, 0.1)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = NULL, y = NULL, fill = if (has_fill) fill_var else NULL, title = title) +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "bottom")
  if (!has_fill) g <- g + ggplot2::scale_fill_manual(values = "white", na.value = "white", guide = "none")
  else g <- g + ggplot2::scale_fill_discrete(na.value = "white", na.translate = FALSE)
  g
}

# Wells whose centres fall inside a plot brush (plot coordinates, see plot_plate) (xmin/xmax/ymin/ymax).
wells_in_box <- function(plate, xmin, xmax, ymin, ymax) {
  y <- -match(plate$well_row, LETTERS)
  plate$well[plate$well_col >= xmin & plate$well_col <= xmax & y >= ymin & y <= ymax]
}

nearest_well <- function(plate, x, y) {
  y0 <- -match(plate$well_row, LETTERS)
  d <- (plate$well_col - x)^2 + (y0 - y)^2
  if (min(d) > 0.5^2) return(character())
  plate$well[which.min(d)]
}
