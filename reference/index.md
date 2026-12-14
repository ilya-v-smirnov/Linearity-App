# Package index

## Run the app

- [`run_app()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/run_app.md)
  : Run the Linearity App

## Read and check data

- [`read_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_assay.md)
  : Read Assay Data from a File
- [`read_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_table.md)
  : Read Data Table from File
- [`read_plate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_plate.md)
  : Read a Plate Workbook
- [`read_plate_maps()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/read_plate_maps.md)
  : Read a Plate Maps Workbook
- [`plate_format`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_format.md)
  : Plate Format
- [`plate_maps_format`](https://ilya-v-smirnov.github.io/Linearity-App/reference/plate_maps_format.md)
  : Plate Maps Format
- [`normalize_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/normalize_table.md)
  : Normalize a Table of Wells
- [`format_input_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/format_input_table.md)
  : Format Input Data Table
- [`check_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_assay.md)
  : Validate Input Data and Stop on Errors
- [`validate_assay()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/validate_assay.md)
  : Find All Problems in Input Data
- [`check_input_file()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/check_input_file.md)
  : Validate Input Data (Table Format)
- [`problems_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/problems_table.md)
  : Problems as a Table for Display

## Templates

- [`make_plate_maps()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/make_plate_maps.md)
  : Write a Plate Maps Template
- [`make_long_table()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/make_long_table.md)
  : Long Table Template from a Plate Layout
- [`make_plate_template()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/make_plate_template.md)
  : Create a Plate Template Workbook
- [`make_template()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/make_template.md)
  : Create Experiment Data Template

## Calculate concentrations

- [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md)
  : Calculate Sample Concentrations
- [`calibration_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calibration_models.md)
  : Calibration Models
- [`weighting_schemes()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/weighting_schemes.md)
  : Weighting Schemes
- [`background_roles()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/background_roles.md)
  : Roles of Background Wells
- [`default_background()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/default_background.md)
  : Default Background Roles
- [`blank_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/blank_rules.md)
  : Rules for a Signal at or Below the Background
- [`substitution_methods()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/substitution_methods.md)
  : Substitution of Values Below the Limit of Detection
- [`FLAGS`](https://ilya-v-smirnov.github.io/Linearity-App/reference/FLAGS.md)
  : Result Flags
- [`well_keys()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/well_keys.md)
  : Keys of Wells

## Calibration curve

- [`fit_curve()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/fit_curve.md)
  : Fit a Calibration Curve
- [`compare_models()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/compare_models.md)
  : Compare Calibration Models
- [`back_calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/back_calculate.md)
  : Back-Calculated Concentrations of the Standards
- [`inverse_predict_ci()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/inverse_predict_ci.md)
  : Inverse Prediction with Confidence Intervals
- [`get_coef_ci()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_coef_ci.md)
  : Extract Coefficients and Confidence Intervals
- [`exclusion_effect()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/exclusion_effect.md)
  : Effect of Excluded Standard Points
- [`get_plots()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/get_plots.md)
  : Standard Curve and Residual Plots

## Quality assessment

- [`qc_criteria()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/qc_criteria.md)
  : Acceptance Criteria
- [`criteria_presets()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/criteria_presets.md)
  : Presets of the Acceptance Criteria
- [`edge_level_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/edge_level_rules.md)
  : Rules for the Boundary Calibrators
- [`replicate_loss_rules()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/replicate_loss_rules.md)
  : Rules for a Standard Level That Lost a Replicate
- [`assess_standards()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_standards.md)
  : Assess Standard Levels
- [`assess_samples()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_samples.md)
  : Quality Assessment of Samples
- [`assess_estimates()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/assess_estimates.md)
  : Quality Assessment of the Exploratory Values
- [`dilution_linearity()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/dilution_linearity.md)
  : Dilution Linearity
- [`quality_tables()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/quality_tables.md)
  : Quality Tables for Display

## Tables and reports

- [`aggregate_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/aggregate_result.md)
  : Aggregate Results by Grouping Parameters
- [`round_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/round_result.md)
  : Round a Result Table for the Report
- [`localize_result()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/localize_result.md)
  : Translate the Status Columns of a Result Table
- [`translate_flags()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/translate_flags.md)
  : Translate Result Flags
- [`save_report()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/save_report.md)
  : Save the Word Report
- [`report_theme()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/report_theme.md)
  : Plot Theme for the Word Report
- [`save_xlsx()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/save_xlsx.md)
  : Save Data Frame as Excel File
- [`save_csv()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/save_csv.md)
  : Save Data Frame as CSV File

## Languages

- [`i18n`](https://ilya-v-smirnov.github.io/Linearity-App/reference/i18n.md)
  : Translations
- [`tr()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/tr.md)
  : Translate a Text
- [`message_text()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/message_text.md)
  : Text of Messages in a Language
- [`supported_languages()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/supported_languages.md)
  : Supported Languages
