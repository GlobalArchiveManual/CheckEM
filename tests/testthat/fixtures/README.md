# Test fixtures

Small subsets of real exports already in this repository, trimmed to a few rows
so the tests run in seconds. Files are copied verbatim (header + selected rows),
so column names and formatting match what each platform actually writes.

| Folder | Source | Rows kept |
|---|---|---|
| `em_bruvs/` | `data-raw/release-assets/examples/2024-05_Exmouth-Gulf_stereo-BRUVs_*` (EventMeasure) | OpCodes EG-C01-001 and EG-C01-043: 3 lengths, 2 3D points, 3 points and the period of each; matching metadata rows |
| `em_dovs/` | `data-raw/release-assets/examples/2014-08_small subset_stereoDOVs_*` (EventMeasure), renamed to `2014-08_small-subset_stereoDOVs_*` because R CMD check warns about spaces in file names | Fish_MB5, periods 1 and 2: 2 lengths and 2 3D points each; first 2 periods; first 2 metadata rows |
| `generic_bruvs/` | `manuscript/data/upload/2024-05_Exmouth-Gulf_stereo-BRUVs_*` (Generic) | 2 count and 2 length rows for each of EG-C01-001 and EG-C01-043; matching metadata rows |
| `generic_dovs/` | `r-workflows/data/raw/DOVs/2017-04_Marmion.MP.Monitoring_stereoDOVs_*` (Generic, old-style column names) | First 3 count and length rows; first metadata row |
| `tm/` | `r-workflows/data/raw/2023-03_SwC_stereo-BRUVs_Forwards_Dot Point Measurements.txt` (TransectMeasure) | 4-line header + first 3 points |

If you change these files, update the expected values in the tests too.

The TransectMeasure file keeps the spaces in its name because `read_TM()` looks for
`_Dot Point Measurements.txt`. R CMD check warns about that one file name.

The "no files found" tests use a temporary empty folder (`empty_dir()` in
`helper-fixtures.R`).
