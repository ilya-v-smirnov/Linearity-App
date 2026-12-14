# Plate Maps Format

A workbook with one plate grid (rows A, B, ...; columns 1, 2, ...) per
column of the data set. The sheet name is the column name: `type`,
`conc`, `sample.name`, `sample.date`, `dilution`, `OD` or any other
name, which becomes an additional column. The `type` sheet is required:
every well with a type is a row of the data set (`standard`,
`chromogen blank`, `wash buffer blank`, `blank sample`, `zero`,
`no-capture wash`, `no-capture sample`, `no-capture calibrator`, `QC`,
`sample`; see
[`type_names()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/type_names.md)
and
[`normalize_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/normalize_table.md)).
A no-capture control with a sample takes the name, date and dilution of
its sample (formulas in the template); one with a calibrator the
concentration of its level. Cells that still contain the placeholder `X`
are treated as empty. Sheets without a grid are ignored.

## Details

The template is written by
[`make_plate_maps()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/make_plate_maps.md)
and read by
[`read_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_assay.md).
