# PlateDesigner

Point-and-click plate layouts (6, 12, 24, 48, 96, 384, 1536 wells, or your own rows x columns), inspired by
`tidyqpcr`'s `create_blank_plate()` / `label_plate_rowcol()` / `display_plate()`.

## Start it
- Double-click **~/Applications/PlateDesigner.app** (opens in your browser), or
- in R: `shiny::runApp("~/Documents/Scripts/PlateDesigner")`

If you move this folder or reinstall R, rebuild the launcher:
`bash tools/make_desktop_app.sh`

## Use it
1. Pick the plate size, or **Custom** and type rows (up to 52) and columns (up to 100).
   Rows go A-Z then AA, AB, ... (1536-well rows are A-AF). Changing size keeps your assignments.
2. Fill in an **assignment** and click **Add to plate**:
   - **Variable name**, e.g. `sample`
   - **Values**, comma-separated, e.g. `S1, S2, S3`. Also understood, and mixable:
     `1-4` (1, 2, 3, 4), `seq(1, 4, by = 1)`, `seq(0, 1, length.out = 5)`,
     `S(1-3)` (S1, S2, S3), `S(1-2)_(1-2)` (S1_1, S1_2, S2_1, S2_2), `Dil(seq(10, 30, by = 10))`.
     Put a value in quotes to keep it exactly as typed: `"S(1-2)"`, `"1-4"`, `"a, b"`.
     The line under the box shows the values it will use.
   - **Repeat each value**: 3 gives S1 S1 S1 S2 S2 S2 ... (replicates).
     Tick **Different repeats per value** to give one number per value instead,
     e.g. values `S1, S2, NTC` with repeats `3, 3, 2`.
   - **Fill direction**: across rows (A1, A2, ...) or down columns (A1, B1, ...)
   - **Wells**, any mix of:

     | Type        | Means                          |
     |-------------|--------------------------------|
     | `A1, A2`    | those wells                    |
     | `A1-3`      | row A, columns 1 to 3          |
     | `A-C:1-3`   | rows A to C, columns 1 to 3    |
     | `A:5`       | row A, column 5                |
     | `B` / `B-D` | whole row(s)                   |
     | `:5` / `:1-3` | whole column(s)              |
     | `A1:C3`     | block from corner A1 to C3     |

     Or click wells / drag a box on the plate to fill the Wells box in.
   If there are more wells than values, the values start again from the first.
3. Assignments are listed under the plate and applied top to bottom (later ones win).
   Click one to load it back into the form, change it, then **Update assignment**
   (click it again, or **Cancel**, to stop editing). **Delete selected** removes it.
   **Clear whole plate** (asks first) removes everything.
4. **Colour by** and **Show in wells** control the picture. Well text is sized to fit each
   well; type a **Well text size** (pt) to set it yourself (used in PNG/PDF exports too).
5. Download the layout CSV (and PNG/PDF). **Import layout CSV** to keep editing later.

Tips: same value along each row = Across rows with Repeat = number of columns.
Same value down each column = Down columns with Repeat = number of rows.

## Using the CSV with tidyqpcr
Note: tidyqpcr's `create_blank_plate_1536well()` names rows Aa-Hd; this app uses the
standard A-AF, so join on `well` from this app's CSV rather than mixing the two.

Columns are `well`, `well_row`, `well_col`, then one per variable — the same names tidyqpcr uses:
```r
layout <- read.csv("plate_layout.csv")
tidyqpcr::display_plate_qpcr(layout)   # needs variables named sample_id, target_id, prep_type
dplyr::left_join(my_qpcr_data, layout, by = "well")
```

## Tests
`Rscript tests/test_plate.R`
