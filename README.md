# PlateDesigner

Point-and-click plate layouts (6, 12, 24, 48, 96, 384 wells), inspired by
`tidyqpcr`'s `create_blank_plate()` / `label_plate_rowcol()` / `display_plate()`.

## Start it
- Double-click **~/Applications/PlateDesigner.app** (opens in your browser), or
- in R: `shiny::runApp("~/Documents/Scripts/PlateDesigner")`

If you move this folder or reinstall R, rebuild the launcher:
`bash tools/make_desktop_app.sh`

## Use it
1. Pick the plate size, click **New blank plate**.
2. Add variables (e.g. `sample`, `target`, `dilution`).
3. Select wells: drag a box, click wells to toggle, or type `A1:B6`, `C` (row C), `12` (column 12).
   Tick **Add to selection** to build up a selection.
4. Fill: **One value** for every selected well, or **Series** (`S1, S2, S3`) across/down wells,
   or one value per row / per column. **Repeat each** = replicates (3 → S1 S1 S1 S2 S2 S2 ...).
5. **Colour by** and **Show in wells** control the picture.
6. Download the layout CSV (and PNG/PDF). **Import layout CSV** to keep editing later.

## Using the CSV with tidyqpcr
Columns are `well`, `well_row`, `well_col`, then one per variable — the same names tidyqpcr uses:
```r
layout <- read.csv("plate_layout.csv")
tidyqpcr::display_plate_qpcr(layout)   # needs variables named sample_id, target_id, prep_type
dplyr::left_join(my_qpcr_data, layout, by = "well")
```

## Tests
`Rscript tests/test_plate.R`
