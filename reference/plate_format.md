# Plate Format

The plate workbook has the sheets:

## Details

- `OD` - optical densities as a plate grid (rows A, B, ...; columns 1,
  2, ...), pasted from the plate reader export;

- `Layout` - the same grid with well codes: `S1`...`Sn` standards, `B`
  wash-buffer blank, `CB` chromogen blank, `BS` blank sample, `Z` zero
  calibrator, `NC` negative control (files of earlier versions),
  `NCC-W`, `NCC-X3`, `NCC-S3` no-capture controls with wash buffer, with
  a sample (here `X3`) or with a calibrator level (here `S3`), `QC...`
  quality controls (e.g. `QC-L`), `X1`...`Xn` samples (or any id listed
  on the `Samples` sheet); empty cells are not used (see
  [`well_types()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_types.md));

- `Standards` - columns `level` (`S1` or `1`) and `conc`;

- `Samples` - columns `id`, `name`, `dilution` and any metadata (e.g.
  `date`);

- `QC` - columns `id` and `conc` (nominal concentration).

Sheet names may be in any supported language (see
[`supported_languages()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/supported_languages.md));
column names and well codes are the same in all languages. Replicates
are wells with the same code.
