# Plate logic, kept free of Shiny so it can be tested on its own.
# Column names follow tidyqpcr: well ("A1"), well_row ("A"), well_col (1).

PLATE_FORMATS <- list(
  "6" = c(2, 3), "12" = c(3, 4), "24" = c(4, 6),
  "48" = c(6, 8), "96" = c(8, 12), "384" = c(16, 24), "1536" = c(32, 48)
)
# Row labels A-Z then AA-AZ (the usual 1536-well naming; tidyqpcr's own
# 1536 helper uses Aa-Hd instead).
ROW_LABELS <- c(LETTERS, paste0("A", LETTERS))
MAX_COLS <- 100

plate_dims <- function(n_wells) {
  d <- PLATE_FORMATS[[as.character(n_wells)]]
  if (is.null(d)) stop("Unsupported plate size: ", n_wells)
  c(rows = d[1], cols = d[2])
}

# One row per well, ordered across rows (A1, A2, ... B1, ...) like tidyqpcr.
# Give a standard size (blank_plate(96)) or your own rows and columns
# (blank_plate(rows = 5, cols = 7)).
blank_plate <- function(n_wells, rows = plate_dims(n_wells)[["rows"]], cols = plate_dims(n_wells)[["cols"]]) {
  rows <- as.integer(rows); cols <- as.integer(cols)
  if (length(rows) != 1 || is.na(rows) || rows < 1 || rows > length(ROW_LABELS))
    stop("Rows must be between 1 and ", length(ROW_LABELS), ".")
  if (length(cols) != 1 || is.na(cols) || cols < 1 || cols > MAX_COLS)
    stop("Columns must be between 1 and ", MAX_COLS, ".")
  p <- expand.grid(well_col = seq_len(cols), well_row = ROW_LABELS[seq_len(rows)],
                   stringsAsFactors = FALSE)
  p <- p[, c("well_row", "well_col")]
  data.frame(well = paste0(p$well_row, p$well_col), p, stringsAsFactors = FALSE)
}

plate_shape <- function(plate) c(rows = length(unique(plate$well_row)), cols = max(plate$well_col))

variable_names <- function(plate) setdiff(names(plate), c("well", "well_row", "well_col"))

check_var_name <- function(name) {
  if (!grepl("^[A-Za-z][A-Za-z0-9_.]*$", name))
    stop("Variable names must start with a letter and use only letters, numbers, _ or . ('", name, "')")
  if (name %in% c("well", "well_row", "well_col")) stop("'", name, "' is reserved.")
  name
}

# Turn well text into well ids (in plate order). Pieces are separated by
# commas, semicolons or spaces; each piece can be:
#   A1          one well
#   A1-3        row A, columns 1 to 3
#   A:1-3       same, written row:columns;  A-C:1-3 = rows A to C, columns 1 to 3
#   A-C:5       rows A to C, column 5
#   A  or  A-C  whole row(s)
#   :5 or :1-3  whole column(s)
#   A1:C3       block from corner A1 to corner C3 (A1-C3 also works)
parse_wells <- function(text, plate) {
  t <- gsub("\\s*([-:])\\s*", "\\1", toupper(text))   # allow "A - C : 1 - 3"
  parts <- unlist(strsplit(t, "[,; ]+"))
  parts <- parts[nzchar(parts)]
  if (!length(parts)) stop("Type some wells, e.g. A1, A1-3 or A-C:1-3")
  rows <- unique(plate$well_row); ncol <- max(plate$well_col)
  span <- function(x, all) {            # "A-C" / "1-3" / "" -> vector
    if (!nzchar(x)) return(all)
    e <- strsplit(x, "-")[[1]]
    if (is.character(all)) { i <- match(e, all); if (anyNA(i)) stop("Row not on this plate: '", x, "'"); all[i[1]:i[length(i)]] }
    else { i <- as.integer(e); if (any(i < 1 | i > max(all))) stop("Column not on this plate: '", x, "'"); i[1]:i[length(i)] }
  }
  out <- character()
  for (p in parts) {
    m <- regmatches(p, regexec("^([A-Z]{1,2}(?:-[A-Z]{1,2})?)?:?([0-9]+(?:-[0-9]+)?)?$", p, perl = TRUE))[[1]]
    if (grepl("^[A-Z]{1,2}[0-9]+[:-][A-Z]{1,2}[0-9]+$", p)) {     # corner to corner
      e <- strsplit(p, "[:-]")[[1]]
      r <- span(paste(sub("[0-9]+$", "", e), collapse = "-"), rows)
      cl <- span(paste(sub("^[A-Z]+", "", e), collapse = "-"), seq_len(ncol))
    } else if (length(m) && nzchar(p) && p != ":") {
      if (grepl("^[0-9]", p)) stop("Start columns with ':' (e.g. :5) or give a row (e.g. A5): '", p, "'")
      r <- span(m[2], rows)
      cl <- span(m[3], seq_len(ncol))
    } else stop("Could not read '", p, "'. Use e.g. A1, A1-3, A-C:1-3, B or :5")
    out <- c(out, plate$well[plate$well_row %in% r & plate$well_col %in% cl])
  }
  plate$well[plate$well %in% out]
}

# Turn the Values text into a vector of values. Comma-separated; each piece
# can be:
#   1-4                 whole-number range -> 1 2 3 4 ("4-1" counts down)
#   seq(1, 4, by = 1)   R-style seq() with numbers only (parsed, never run)
#   S(1-3), S(seq(...)) text + range -> S1 S2 S3; several groups combine:
#                       S(1-2)_(1-2) -> S1_1 S1_2 S2_1 S2_2
#   "S(1-2)"            anything in quotes is kept exactly as typed
#   anything else       kept as text
parse_values <- function(text) {
  out <- unlist(lapply(split_top(text), expand_value))
  if (!length(out)) stop("Give at least one value.")
  out
}

# Split on commas that are outside brackets and quotes. A quote only counts
# when it starts a value.
split_top <- function(text) {
  chars <- strsplit(text, "")[[1]]
  pieces <- character(); cur <- ""; depth <- 0; quote <- ""
  for (ch in chars) {
    if (nzchar(quote)) { if (ch == quote) quote <- "" }
    else if (ch %in% c('"', "'") && !nzchar(trimws(cur))) quote <- ch   # only a value's first character opens a quote, so 5' and Pat's stay text
    else if (ch == "(") depth <- depth + 1
    else if (ch == ")") depth <- max(0, depth - 1)
    else if (ch == "," && depth == 0) { pieces <- c(pieces, cur); cur <- ""; next }
    cur <- paste0(cur, ch)
  }
  if (nzchar(quote)) stop("A quote is not closed: ", text)
  pieces <- trimws(c(pieces, cur))
  pieces[nzchar(pieces)]
}

RANGE_RE <- "^(-?[0-9]+) *- *(-?[0-9]+)$"

expand_value <- function(p) {
  if (grepl('^".*"$|^\'.*\'$', p)) return(substr(p, 2, nchar(p) - 1))
  if (grepl(RANGE_RE, p)) {
    ends <- as.numeric(regmatches(p, regexec(RANGE_RE, p))[[1]][2:3])
    if (abs(diff(ends)) >= 10000) stop("Range too long: '", p, "'")
    return(as.character(ends[1]:ends[2]))
  }
  if (grepl("^seq *\\(.*\\)$", p)) return(expand_seq(p))
  # text(range)rest: expand the first bracket group, then the rest, and combine
  m <- regmatches(p, regexec("^([^()]*)\\((seq *\\([^()]*\\)|[^()]*)\\)(.*)$", p))[[1]]
  if (length(m) && (grepl(RANGE_RE, trimws(m[3])) || grepl("^seq *\\(", m[3]))) {
    inner <- expand_value(trimws(m[3]))
    rest <- if (nzchar(m[4])) expand_value(m[4]) else ""
    out <- paste0(m[2], rep(inner, each = length(rest)), rest)
    if (length(out) > 10000) stop("Too many values from '", p, "'")
    return(out)
  }
  p
}

expand_seq <- function(p) {
  args <- trimws(strsplit(sub("^seq *\\((.*)\\)$", "\\1", p), ",")[[1]])
  nm <- ifelse(grepl("=", args), trimws(sub("=.*", "", args)), "")
  val <- suppressWarnings(as.numeric(trimws(sub(".*=", "", args))))
  nm[nm == "length"] <- "length.out"
  if (anyNA(val) || !all(nm %in% c("", "from", "to", "by", "length.out")))
    stop("seq() takes numbers for from, to, by or length.out: '", p, "'")
  x <- tryCatch(do.call(seq, setNames(as.list(val), nm)),
                error = function(e) stop("Could not use '", p, "': ", conditionMessage(e)))
  if (length(x) > 10000) stop("seq() gives too many values: '", p, "'")
  as.character(x)
}

# Compact text for a rectangle of wells, used when the mouse selects a block.
wells_text <- function(rows, cols) {
  r <- if (length(rows) > 1) paste0(rows[1], "-", rows[length(rows)]) else rows
  cl <- if (length(cols) > 1) paste0(cols[1], "-", cols[length(cols)]) else cols
  if (length(rows) == 1 && length(cols) == 1) paste0(r, cl) else paste0(r, ":", cl)
}

# Put values into wells. Values are used in order, each repeated `each`
# times (replicates; one number for all, or one number per value), going across rows (A1, A2, ...) or down columns
# (A1, B1, ...); the list starts again from the top if wells remain.
# The variable column is created if it does not exist yet.
fill_series <- function(plate, wells, var, values, by = c("across", "down"), each = 1) {
  by <- match.arg(by)
  var <- check_var_name(trimws(var))
  values <- trimws(values)
  values <- values[nzchar(values)]
  if (!length(values)) stop("Give at least one value.")
  if (!var %in% names(plate)) plate[[var]] <- NA_character_
  idx <- which(plate$well %in% wells)
  if (!length(idx)) return(plate)
  r <- match(plate$well_row[idx], ROW_LABELS); cl <- plate$well_col[idx]
  pos <- if (by == "across") order(order(r, cl)) else order(order(cl, r))
  each <- suppressWarnings(as.numeric(each))
  if (!length(each) || anyNA(each) || any(each < 1 | each != round(each))) stop("Repeats must be whole numbers of 1 or more.")
  if (!length(each) %in% c(1, length(values)))
    stop("Give one repeat number per value (", length(values), " values, ", length(each), " repeat numbers).")
  plate[[var]][idx] <- rep_len(rep(values, times = rep_len(each, length(values))), length(idx))[pos]
  plate
}

# An assignment = one row of: variable, values ("a, b, c"), each ("3" or
# "3, 2, 1"), wells, by.
# The plate is the base plate with every assignment applied in order; ones
# that fail are skipped and their error is returned alongside.
build_plate <- function(base, rules) {
  errors <- character()
  for (i in seq_len(nrow(rules))) {
    x <- rules[i, ]
    res <- tryCatch(fill_series(base, parse_wells(x$wells, base), x$variable,
                                parse_values(x$values), x$by, strsplit(as.character(x$each), ",")[[1]]),
                    error = function(e) { errors[[length(errors) + 1]] <<- paste0("#", i, ": ", conditionMessage(e)); NULL })
    if (!is.null(res)) base <- res
  }
  list(plate = base, errors = errors)
}

empty_rules <- function() data.frame(variable = character(), values = character(), each = character(),
                                     wells = character(), by = character(), stringsAsFactors = FALSE)

# Move a plate's variables onto a plate of another size, matching by well
# name; wells that no longer exist are dropped.
resize_plate <- function(old, new) {
  for (v in variable_names(old)) new[[v]] <- old[[v]][match(new$well, old$well)]
  new
}

# Write the layout CSV. Each variable with colours of its own gets an extra
# column "<variable>_colour": the HEX code of that well's value, or blank
# for values that use the default colour.
write_layout <- function(plate, file, colours = list()) {
  for (v in intersect(names(colours), variable_names(plate))) {
    if (length(colours[[v]])) plate[[paste0(v, "_colour")]] <- unname(colours[[v]][plate[[v]]])
  }
  utils::write.csv(plate, file, row.names = FALSE, na = "")
}

# Read a layout CSV and return list(plate, format, colours), format = "96"
# etc. or "custom", colours as used by the app (see write_layout). Every variable becomes
# text; missing wells are added back as empty so the plate is complete.
read_layout <- function(file) {
  x <- utils::read.csv(file, colClasses = "character", na.strings = "", check.names = FALSE)
  if (!nrow(x)) stop("The CSV has no wells.")
  if (!all(c("well_row", "well_col") %in% names(x))) {
    if (!"well" %in% names(x)) stop("CSV needs a 'well' column or 'well_row' and 'well_col' columns.")
    x$well_row <- sub("[0-9]+$", "", toupper(x$well))
    x$well_col <- sub("^[A-Za-z]+", "", x$well)
  }
  x$well_row <- toupper(trimws(x$well_row))
  x$well_col <- as.integer(x$well_col)
  if (anyNA(x$well_col) || !all(x$well_row %in% ROW_LABELS)) stop("Could not read well rows/columns.")
  nr <- max(match(x$well_row, ROW_LABELS)); nc <- max(x$well_col)
  x$well <- paste0(x$well_row, x$well_col)
  # "<variable>_colour" columns holding only HEX codes become colours, not variables.
  colours <- list()
  for (cc in grep("_colour$", names(x), value = TRUE)) {
    v <- sub("_colour$", "", cc)
    if (!v %in% names(x) || v %in% c("well", "well_row", "well_col") || !all(is_hex(stats::na.omit(x[[cc]])))) next
    ok <- !is.na(x[[cc]]) & !is.na(x[[v]]) & !duplicated(x[[v]])
    colours[[v]] <- stats::setNames(normalize_hex(x[[cc]][ok]), x[[v]][ok])
    x[[cc]] <- NULL
  }
  # A full grid that is not a standard size is a custom plate; otherwise use
  # the smallest standard plate it fits on.
  fits <- vapply(PLATE_FORMATS, function(d) d[1] >= nr && d[2] >= nc, logical(1))
  full <- all(outer(ROW_LABELS[seq_len(nr)], seq_len(nc), paste0) %in% x$well)
  exact <- vapply(PLATE_FORMATS, function(d) d[1] == nr && d[2] == nc, logical(1))
  format <- if (any(exact)) names(PLATE_FORMATS)[exact]
            else if (!full && any(fits)) names(PLATE_FORMATS)[which(fits)[1]] else "custom"
  plate <- if (format == "custom") blank_plate(rows = nr, cols = nc) else blank_plate(as.integer(format))
  for (v in setdiff(names(x), c("well", "well_row", "well_col"))) {
    plate[[v]] <- x[[v]][match(plate$well, x$well)]
  }
  list(plate = plate, format = format, colours = colours)
}

# Values of a variable in plate order (A1, A2, ...), blanks left out. Colours
# and the legend follow this order.
fill_levels <- function(plate, var) {
  if (is.null(var) || !var %in% variable_names(plate)) return(character())
  unique(stats::na.omit(plate[[var]]))
}

# Colour for each value: the default ggplot palette, with the user's own
# colours (a named vector, value -> "#RRGGBB") put on top.
fill_palette <- function(levels, colours = NULL) {
  pal <- stats::setNames(scales::hue_pal()(length(levels)), levels)
  own <- colours[names(colours) %in% levels]
  pal[names(own)] <- own
  pal
}

is_hex <- function(x) grepl("^#?([0-9A-Fa-f]{3}|[0-9A-Fa-f]{6})$", trimws(x))

# "#e41a1c" / "E41A1C" / "#f00" -> "#E41A1C"; anything else is an error.
normalize_hex <- function(x) {
  if (!length(x)) return(character())
  if (!all(is_hex(x))) stop("Colours must be HEX codes like #E41A1C or #F00: '", paste(trimws(x[!is_hex(x)]), collapse = "', '"), "'")
  x <- toupper(sub("^#", "", trimws(x)))
  short <- nchar(x) == 3
  x[short] <- vapply(strsplit(x[short], ""), function(ch) paste(rep(ch, each = 2), collapse = ""), "")
  paste0("#", x)
}

# Read the form's Colours text for these values. Returns a named vector
# value -> colour, where NA means "back to the default colour". One colour
# is used for every value; otherwise give one per value (blank = default).
# Empty text returns an empty vector (leave colours as they are).
parse_colours <- function(text, values) {
  cols <- trimws(strsplit(text, ",", fixed = TRUE)[[1]])
  if (!length(cols) || all(!nzchar(cols))) return(stats::setNames(character(), character()))
  values <- unique(values)
  if (length(cols) == 1) cols <- rep(cols, length(values))
  if (length(cols) != length(values))
    stop("Give one colour per value (", length(values), " different values, ", length(cols), " colours), or a single colour for all.")
  out <- stats::setNames(rep(NA_character_, length(values)), values)
  given <- nzchar(cols)
  out[given] <- normalize_hex(cols[given])
  out
}

# Draw the plate. x = column number, y = -row number (row A on top); plain
# numeric axes so Shiny brush/click coordinates map straight onto wells.
# well_in = printed width of one well in inches; text is sized to fit it
# unless label_pt (well text size in points) is given. colours = the
# user's colours for fill_var's values (see fill_palette).
plot_plate <- function(plate, fill_var = NULL, label_vars = character(), selected = character(),
                       well_in = 0.5, label_pt = NA, colours = NULL, show_legend = TRUE) {
  nr <- length(unique(plate$well_row)); nc <- max(plate$well_col)
  # Helper columns start with "." so they never clash with a variable's name.
  df <- plate
  df$.px <- df$well_col
  df$.py <- -match(df$well_row, ROW_LABELS)
  df$.psel <- df$well %in% selected
  has_fill <- !is.null(fill_var) && fill_var %in% variable_names(plate)
  # Colours in plate order (S1, S2, ... S10), not alphabetical (S1, S10, S2).
  lv <- fill_levels(plate, fill_var)
  df$.pfill <- if (has_fill) factor(df[[fill_var]], levels = lv) else NA
  label_vars <- intersect(label_vars, variable_names(plate))
  df$.plab <- if (length(label_vars)) {
    apply(df[label_vars], 1, function(v) paste(v[!is.na(v) & nzchar(v)], collapse = "\n"))
  } else ""
  # Fit the longest label line across ~75% of the well and all lines down it
  # (a character is ~0.6 of the font size wide). Sizes in mm, axis text in pt.
  well_mm <- well_in * 25.4
  lines <- strsplit(df$.plab[nzchar(df$.plab)], "\n")
  max_chars <- max(1, nchar(unlist(lines))); max_lines <- max(1, lengths(lines))
  size <- max(0.5, min(0.75 * well_mm / (0.6 * max_chars), 0.8 * well_mm / max_lines, 6))
  if (isTRUE(label_pt > 0)) size <- label_pt / ggplot2::.pt
  axis_pt <- max(5, min(well_mm * 1.2, 18))
  g <- ggplot2::ggplot(df, ggplot2::aes(.px, .py)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .pfill), colour = "grey60", width = 0.95, height = 0.95) +
    ggplot2::geom_tile(data = df[df$.psel, ], fill = NA, colour = "black", linewidth = 1.2,
                       width = 0.95, height = 0.95) +
    ggplot2::geom_text(ggplot2::aes(label = .plab), size = size, lineheight = 0.85) +
    ggplot2::scale_x_continuous(breaks = seq_len(nc), position = "top", expand = c(0, 0.1)) +
    ggplot2::scale_y_continuous(breaks = -seq_len(nr), labels = ROW_LABELS[seq_len(nr)], expand = c(0, 0.1)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = NULL, y = NULL, fill = if (has_fill) fill_var else NULL) +
    ggplot2::theme_minimal(base_size = max(10, axis_pt)) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "bottom",
                   axis.text = ggplot2::element_text(size = axis_pt))
  if (!has_fill) g <- g + ggplot2::scale_fill_manual(values = "white", na.value = "white", guide = "none")
  # With many values the legend would bury the plate; the well labels show them instead.
  else g <- g + ggplot2::scale_fill_manual(values = fill_palette(lv, colours), breaks = lv,
                                           na.value = "white", na.translate = FALSE,
                                           guide = if (!show_legend || length(lv) > 12) "none" else "legend")
  g
}

# Wells text for a mouse-drawn box (plot coordinates, see plot_plate), or "".
box_text <- function(plate, xmin, xmax, ymin, ymax) {
  rows <- unique(plate$well_row)
  r <- rows[seq_along(rows) >= -ymax - 0.5 & seq_along(rows) <= -ymin + 0.5]
  cl <- seq_len(max(plate$well_col)); cl <- cl[cl >= xmin - 0.5 & cl <= xmax + 0.5]
  if (!length(r) || !length(cl)) "" else wells_text(r, cl)
}

nearest_well <- function(plate, x, y) {
  y0 <- -match(plate$well_row, ROW_LABELS)
  d <- (plate$well_col - x)^2 + (y0 - y)^2
  if (min(d) > 0.5^2) return(character())
  plate$well[which.min(d)]
}
