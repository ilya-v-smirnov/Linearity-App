# Calculate and Check a Saved Analysis

`analysis_result()` calculates the run of an analysis file without the
app. `analysis_check()` takes the main results of a run: the status of
the calibration, its range, the coefficients of the model and the
concentrations of the sample wells within the range. They are saved in
the file and compared with those calculated when it is read
(`analysis_differences()`): a difference of more than 0.1 % means that
this version of the app calculates otherwise than the one that saved the
file.

## Usage

``` r
analysis_result(state)

analysis_check(result)

decode_check(x)

analysis_differences(state)
```

## Arguments

- state:

  See
  [`read_analysis()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/analysis_file.md).

- result:

  Output of
  [`calculate()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/calculate.md).

- x:

  The parsed `check` of the file.

## Value

`analysis_check()`: a list with `accepted`, `range`, `coefficients` and
`conc`; `NULL` without a result. `analysis_differences()`: a list of
`lin_message`, empty when the results are the same or the file has no
check.
