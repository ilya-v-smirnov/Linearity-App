# Open the Device of the PDF Report

Cairo draws with the fonts installed on the computer. On macOS it needs
XQuartz: without it
[`cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html) only warns and
opens no device, and the report would be drawn on the default device,
which has no such fonts. The PDF is then written by Quartz, which is
part of macOS.

## Usage

``` r
open_pdf_device(
  file,
  width,
  height,
  family,
  cairo = grDevices::cairo_pdf,
  quartz = quartz_device()
)

quartz_device()
```

## Arguments

- file:

  Output `.pdf` path.

- width, height:

  Size of the page, inches.

- family:

  Font family of the text.

- cairo, quartz:

  Functions that open the devices; `quartz` is `NULL` where there is no
  Quartz.

## Value

`NULL`, invisibly; stops with `error.pdf_device` when no device could be
opened.
