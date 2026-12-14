# Lay the Report Out on Pages

The items follow each other down the page; an item that does not fit
goes to the next page, a table is split by rows (a table of up to 10
rows that fits on a page is kept whole, and a break leaves at least two
rows on each side), a heading or a caption stays with what follows it,
and an empty line goes before a table (not after a caption, nor at the
top of a page).

## Usage

``` r
pdf_layout(items, height)
```

## Arguments

- items:

  Items of
  [`pdf_block_items()`](https://ilya-v-smirnov.github.io/Linearity-App/reference/pdf_block_items.md),
  in order, and `gap` items (space in inches, kept with the next item).

- height:

  Height of the text on a page, in inches.

## Value

A list of pages, each a list of placed items (`item` with `y`, the
distance of its top from the top of the text).
