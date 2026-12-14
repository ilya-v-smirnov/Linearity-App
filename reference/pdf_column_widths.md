# Column Widths of a PDF Table

The widths the content asks for; a table wider than the text shares the
width: the columns narrower than an equal share keep their width and the
others share the rest in proportion, so that their text wraps, but none
gets narrower than its longest word. A preferred fraction of the text
width widens a narrower table to it.

## Usage

``` r
pdf_column_widths(wanted, available, fraction = 0, least = 0)
```

## Arguments

- wanted:

  Widths the content asks for, in inches.

- available:

  Width of the text, in inches.

- fraction:

  Preferred fraction of the text width; zero for none.

- least:

  Least widths of the columns (their longest word), in inches.

## Value

The widths, in inches.
