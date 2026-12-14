# Read Optical Densities Pasted as Text

The text copied from the export of a plate reader or a spreadsheet:
cells separated by tabs, semicolons or spaces (commas when the decimal
mark is a point). A grid with its row letters and column numbers is
found anywhere in the text and placed by them; numbers alone are placed
from the well `start` on, to the right and down.

## Usage

``` r
parse_od(text, layout, start = "A1")
```

## Arguments

- text:

  The text.

- layout:

  Character matrix of the plate (its size and well names).

- start:

  Name of the well of the first number.

## Value

A list: `values`, a character vector named by the wells pasted (`NA` for
a cell without a number), and `bad`, the texts that are not numbers,
named by their wells. An error when the text has no numbers or goes
beyond the plate.
