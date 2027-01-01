# PlateDesigner

A point-and-click app for designing multi-well plate layouts, built with R Shiny.
Pick a plate, say which values go in which wells, and export a tidy table
(one row per well) plus a figure.

Inspired by the [tidyqpcr](https://github.com/ropensci/tidyqpcr) functions
`create_blank_plate()`, `label_plate_rowcol()` and `display_plate()`. It does
the same job without code, and its CSV uses the same column names
(`well`, `well_row`, `well_col`), so it joins straight onto qPCR data.

![The PlateDesigner interface: assignment form on the left, the plate, its legend and the list of assignments on the right](docs/interface.png)

An exported figure:

![Example 96-well layout](docs/example.png)

## Features

- Plates with **6, 12, 24, 48, 96, 384 or 1536 wells**, or a **custom** number of rows × columns
- Any number of variables (sample, target, dilution, replicate, ...)
- Short notation for values and wells, or click and drag on the plate
- Replicates: repeat each value a fixed number of times, or a different number per value
- A list of assignments that you can click to edit, or delete
- Colour by any variable, show any variables as text in the wells
- Choose your own colours: HEX codes in the form, or click a colour square under the plate to open a colour picker
- Export the layout as **CSV** and the figure as **PNG** or **PDF**; import a CSV to keep editing

## Install

You need [R](https://cran.r-project.org/) 4.4 or newer. In R:

```r
install.packages(c("shiny", "bslib", "DT", "ggplot2"))
```

Then download this repository (green **Code** button → *Download ZIP*, or `git clone`).

## Run

In R, pointing at the folder you downloaded:

```r
shiny::runApp("path/to/PlateDesigner")
```

The app opens in your browser.

**macOS double-click launcher (optional):** run `bash tools/make_desktop_app.sh` once.
It builds `~/Applications/PlateDesigner.app`, which starts the app and opens it in your browser.
Quit it from the Dock to stop R. Run the script again if you move the folder or reinstall R.

## How to use it

1. **Pick the plate** in the sidebar. For *Custom*, type rows (up to 52) and columns (up to 100).
   Rows are lettered A–Z, then AA, AB, ...
2. **Add an assignment** and click **Add to plate**:
   - **Variable name**, e.g. `sample`
   - **Values**, separated by commas (click the **?** for the full list)
   - **Colours** (optional): HEX codes, one per value (`#E41A1C, #377EB8`), or one for all.
     A blank entry (`#E41A1C, , #4DAF4A`) means the default colour for that value.
   - **Repeat each value**, e.g. 3 for triplicates. Tick *Different repeats per value* to give one number per value.
   - **Fill direction**: across rows (A1, A2, ...) or down columns (A1, B1, ...)
   - **Wells** (click the **?** for the full list), or click wells / drag a box on the plate

   If there are more wells than values, the values start again from the first one.
3. Assignments are listed under the plate and applied top to bottom, so later ones overwrite earlier ones.
   **Click one to edit it**, or select it and click *Delete selected*.
4. Choose **Colour by** and **Show in wells**. Under the plate, **click a colour square** to pick
   a new colour; **↺** puts that value back to its default colour, and **Reset all colours** resets everything. Text is sized to fit each well;
   type a *Well text size* (pt) to set it yourself.
5. **Download** the layout CSV, PNG or PDF. **Import layout CSV** to continue later.

### Values

| You type | You get |
|---|---|
| `S1, S2, NTC` | S1, S2, NTC |
| `1-4` | 1, 2, 3, 4 (`4-1` counts down) |
| `seq(1, 10, by = 3)` | 1, 4, 7, 10 (also `length.out =`) |
| `S(1-3)` | S1, S2, S3 |
| `S(1-2)_(1-2)` | S1_1, S1_2, S2_1, S2_2 |
| `Dil(seq(10, 30, by = 10))` | Dil10, Dil20, Dil30 |
| `"S(1-2)"` | S(1-2), kept exactly as typed |

`seq()` is read by the app, not run as R code, and only takes numbers.

### Wells

| You type | Means |
|---|---|
| `A1, A2` | those wells |
| `A1-3` | row A, columns 1–3 |
| `A-C:1-3` | rows A–C, columns 1–3 |
| `A:5`, `A-C:5` | row(s), column 5 |
| `B`, `B-D` | whole row(s) |
| `:5`, `:1-3` | whole column(s) |
| `A1:C3`, `A1-C3` | block from corner A1 to corner C3 |
| `AA1-4` | two-letter rows on big plates |

Mix them with commas: `A1-3, C, :12`.

**Tips:** for the same value along each row, fill *across rows* with *Repeat* = number of columns.
For the same value down each column, fill *down columns* with *Repeat* = number of rows.

## The CSV

One row per well: `well`, `well_row`, `well_col`, then one column per variable.

```csv
well,well_row,well_col,target,sample
A1,A,1,ACT1,S1
A2,A,2,ACT1,S1
...
```

**Colours:** a variable with colours you picked gets an extra column `<variable>_colour`
(e.g. `gRNA_colour`) holding each well's HEX code, blank where the default colour is used.
Importing the CSV restores those colours; blank cells, or no colour column, get the default colours.
A `_colour` column only counts as colours if it holds HEX codes and matches another column's name.

Use it with tidyqpcr or any tidyverse code:

```r
layout <- read.csv("plate_layout.csv")
dplyr::left_join(my_qpcr_data, layout, by = "well")
tidyqpcr::display_plate_qpcr(layout)   # needs variables named target_id, sample_id, prep_type
```

Note: tidyqpcr's `create_blank_plate_1536well()` names 1536-well rows `Aa`–`Hd`.
This app uses the standard A–AF, so join on this app's `well` column rather than mixing the two.

## Tests

```bash
Rscript tests/test_plate.R
```

Needs the `testthat` package. The tests cover plate sizes, the value and well notation,
fills and repeats, CSV export/import, resizing and plotting.

## Files

- `app.R` – the Shiny app (screen layout and buttons)
- `R/plate.R` – the plate logic, with no Shiny code, so it can be tested on its own
- `tests/test_plate.R` – tests
- `tools/make_desktop_app.sh` – builds the optional macOS launcher

## License

[MIT](LICENSE)
