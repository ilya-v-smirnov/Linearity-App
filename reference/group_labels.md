# Labels of Groups

Values of the grouping columns joined by a dot; columns that are empty
in every group are left out, dilutions are shown as `x5`.

## Usage

``` r
group_labels(groups, group_vars)
```

## Arguments

- groups:

  A data.frame with the grouping columns.

- group_vars:

  Grouping columns.

## Value

Character vector, one label per row.
