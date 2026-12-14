# PDF report drawn with grid: fonts, page layout, paragraphs and tables, pagination of the report blocks.
# Key: write_report_pdf(). Same blocks as the Word report (report_blocks(), report.R).

#' Fonts of the PDF Report
#'
#' The Word report names Aptos and Aptos Narrow, which Word supplies; a PDF is
#' drawn with fonts installed on the computer, so the first family found of
#' each list is used (the same metrics measure and draw the text). The marks
#' of acceptance (see [pdf_symbols()]), missing from most text fonts, are
#' drawn with a font that has them.
#'
#' @return A list with `text` (the text and the parameters), `table` (the
#'   tables, a narrow family when there is one) and `symbol` (the marks).
#' @keywords internal
pdf_fonts <- function() {
    installed <- tryCatch(unique(systemfonts::system_fonts()$family), error = function(e) character(0))
    first <- function(candidates, fallback) {
        found <- intersect(candidates, installed)
        if (length(found) > 0) found[1] else fallback
    }
    text <- first(c('Aptos', 'Calibri', 'Arial', 'Liberation Sans', 'DejaVu Sans', 'Helvetica'), 'sans')
    list(text = text,
         table = first(c('Aptos Narrow', 'Arial Narrow', 'Liberation Sans Narrow', 'DejaVu Sans Condensed'), text),
         symbol = first(c('Segoe UI Symbol', 'DejaVu Sans', 'Noto Sans Symbols2', 'Symbola', 'Arial Unicode MS'),
                        text))
}


#' Marks Drawn with the Font of Symbols
#'
#' @return A regular expression matching the marks of acceptance.
#' @keywords internal
pdf_symbols <- function() '[\u2713\u2714\u2717\u2718]'


#' Layout of the PDF Report Page
#'
#' A4 with the margins of the Word report (see [write_report()]), in inches.
#'
#' @return A list of the page sizes, margins and the text width.
#' @keywords internal
pdf_page <- function() {
    cm <- function(x) x / 2.54
    page <- list(width = cm(21), height = cm(29.7), top = cm(2), bottom = cm(2.5), left = cm(1.5),
                 right = cm(1.5), header = cm(1.25), footer = cm(1.25))
    page$text_width <- page$width - page$left - page$right
    page$text_height <- page$height - page$top - page$bottom
    page
}


#' Column Widths of a PDF Table
#'
#' The widths the content asks for; a table wider than the text shares the
#' width: the columns narrower than an equal share keep their width and the
#' others share the rest in proportion, so that their text wraps, but none
#' gets narrower than its longest word. A preferred fraction of the text
#' width widens a narrower table to it.
#'
#' @param wanted Widths the content asks for, in inches.
#' @param available Width of the text, in inches.
#' @param fraction Preferred fraction of the text width; zero for none.
#' @param least Least widths of the columns (their longest word), in inches.
#'
#' @return The widths, in inches.
#' @keywords internal
pdf_column_widths <- function(wanted, available, fraction = 0, least = 0) {
    if (isTRUE(fraction > 0) && sum(wanted) < available * fraction) {
        return(wanted * available * fraction / sum(wanted))
    }
    if (sum(wanted) <= available) return(wanted)
    least <- pmin(rep_len(least, length(wanted)), wanted)
    fixed <- rep(FALSE, length(wanted))
    widths <- wanted
    repeat {
        share <- (available - sum(widths[fixed])) / sum(!fixed)
        keep <- !fixed & wanted <= share
        if (!any(keep) || all(fixed | keep)) {
            fixed <- fixed | keep
            break
        }
        fixed <- fixed | keep
    }
    free <- !fixed
    repeat {
        if (!any(free)) break
        widths[free] <- wanted[free] * (available - sum(widths[!free])) / sum(wanted[free])
        short <- free & widths < least
        if (!any(short)) break
        widths[short] <- least[short]
        free <- free & !short
    }
    widths
}


#' A Paragraph of the PDF Report
#'
#' Runs of text set word by word in lines as wide as the text (a line breaks
#' at a space, or at a line break of the text), each line aligned; the marks
#' of acceptance in the font of symbols. Measured on the open device.
#'
#' @param runs List of runs, each a list with `text` and `props` (an
#'   [officer::fp_text()]).
#' @param width Width of the text, in inches.
#' @param align `"left"`, `"center"` or `"right"`.
#' @param top,bottom Space above and under the text, in points.
#' @param symbol Font family of the marks (see [pdf_fonts()]).
#'
#' @return A piece: a list with `grob`, `width`, `height` and `just`.
#' @keywords internal
pdf_paragraph <- function(runs, width, align = 'left', top = 0, bottom = 2, symbol = NULL) {
    gp_of <- function(p, family = p$font.family) {
        face <- 1 + isTRUE(p$bold) + 2 * isTRUE(p$italic)
        grid::gpar(fontfamily = family, fontface = face, fontsize = p$font.size,
                   col = if (is.null(p$color)) 'black' else p$color)
    }
    measure <- function(text, gp) grid::convertWidth(grid::grobWidth(grid::textGrob(text, gp = gp)), 'in', TRUE)
    # Words with the spaces after them; a line break of the text as a token of its own
    tokens <- list()
    for (r in runs) {
        pieces <- regmatches(r$text, gregexpr('\n|[^ \n]+ *| +', r$text))[[1]]
        for (p in pieces) {
            if (p == '\n') {
                tokens[[length(tokens) + 1]] <- list(newline = TRUE)
                next
            }
            word <- sub(' +$', '', p)
            spaces <- nchar(p) - nchar(word)
            family <- if (!is.null(symbol) && grepl(pdf_symbols(), word)) symbol else r$props$font.family
            tokens[[length(tokens) + 1]] <- list(word = word, spaces = spaces, gp = gp_of(r$props, family),
                                                 size = r$props$font.size, underline = isTRUE(r$props$underlined),
                                                 newline = FALSE)
        }
    }
    space_width <- list()
    for (i in seq_along(tokens)) {
        tk <- tokens[[i]]
        if (tk$newline) next
        key <- paste(tk$gp$fontfamily, tk$gp$fontface, tk$gp$fontsize)
        if (is.null(space_width[[key]])) space_width[[key]] <- measure('a a', tk$gp) - measure('aa', tk$gp)
        tokens[[i]]$width <- if (nzchar(tk$word)) measure(tk$word, tk$gp) else 0
        tokens[[i]]$space <- tk$spaces * space_width[[key]]
    }

    # Lines: tokens with their position from the left of the line
    lines <- list(list())
    x <- 0
    for (tk in tokens) {
        current <- lines[[length(lines)]]
        if (tk$newline) {
            lines[[length(lines) + 1]] <- list()
            x <- 0
            next
        }
        if (length(current) > 0 && nzchar(tk$word) && x + tk$width > width + 1e-6) {
            lines[[length(lines) + 1]] <- list()
            x <- 0
        }
        tk$x <- x
        lines[[length(lines)]][[length(lines[[length(lines)]]) + 1]] <- tk
        x <- x + tk$width + tk$space
    }
    base_size <- max(c(vapply(Filter(function(t) !t$newline, tokens), `[[`, 0, 'size'), 10))
    line_height <- function(line) {
        sizes <- vapply(line, `[[`, 0, 'size')
        (if (length(sizes) > 0) max(sizes) else base_size) * 1.22 / 72
    }
    heights <- vapply(lines, line_height, 0)
    height <- top / 72 + sum(heights) + bottom / 72

    grobs <- list()
    y <- height - top / 72
    for (k in seq_along(lines)) {
        line <- lines[[k]]
        mid <- y - heights[k] / 2
        y <- y - heights[k]
        if (length(line) == 0) next
        last <- line[[length(line)]]
        used <- last$x + last$width
        offset <- switch(align, center = (width - used) / 2, right = width - used, 0)
        for (tk in line) {
            if (!nzchar(tk$word)) next
            left <- offset + tk$x
            grobs[[length(grobs) + 1]] <- grid::textGrob(tk$word, x = grid::unit(left, 'in'), y = grid::unit(mid, 'in'),
                                                         just = c('left', 'centre'), gp = tk$gp)
            if (tk$underline) {
                low <- mid - tk$size * 0.55 / 72
                grobs[[length(grobs) + 1]] <- grid::segmentsGrob(grid::unit(left, 'in'), grid::unit(low, 'in'),
                                                                 grid::unit(left + tk$width, 'in'),
                                                                 grid::unit(low, 'in'),
                                                                 gp = grid::gpar(lwd = 0.6, col = tk$gp$col))
            }
        }
    }
    list(grob = grid::gTree(children = do.call(grid::gList, grobs)), width = width, height = height, just = 'left')
}


#' A Table of the PDF Report
#'
#' The table of the Word report (see [report_flextable()]) with widths that
#' fit the text (see [pdf_column_widths()]; a table whose longest words do
#' not fit is set in 9 or 8 pt), drawn once; it is split between
#' pages by rows, the header repeated on each part (see [pdf_table_rows()];
#' a table with merged cells is drawn again for each part).
#' The marks of acceptance are drawn in the font of symbols.
#'
#' @param block A `table` block (see [report_blocks()]).
#' @param width Width of the text, in inches.
#' @param fonts Fonts (see [pdf_fonts()]).
#'
#' @return A list with `make` (a function of the first and the last row
#'   giving the piece of these rows), `header` (height of the header),
#'   `rows` (heights of the rows) and `just`.
#' @keywords internal
pdf_table <- function(block, width, fonts) {
    data <- block$data
    # The least width of a column: its longest word, in the header and in the body
    longest <- function(x) {
        x <- report_table_text(data.frame(x = x, stringsAsFactors = FALSE))$x
        vapply(strsplit(x, '[[:space:]]+'), function(w) if (length(w) == 0) '' else w[which.max(nchar(w))], '')
    }
    words <- as.data.frame(lapply(data, longest), stringsAsFactors = FALSE)
    names(words) <- make.unique(longest(names(data)))
    # A table whose longest words do not fit the width at 10 pt is set smaller
    for (size in c(10, 9, 8)) {
        sized <- function(x) {
            flextable::fontsize(report_flextable(x, block$merge, 0, fonts$table), size = size, part = 'all')
        }
        ft <- sized(data)
        least <- flextable::dim_pretty(sized(words))$widths
        if (sum(least) <= width) break
    }
    # The marks in the font of symbols, the rest of the cell as it is; set before the widths are measured,
    # because the two fonts differ in width
    marks <- which(vapply(data, function(x) any(grepl(pdf_symbols(), as.character(x))), TRUE))
    for (j in marks) {
        values <- as.character(data[[j]])
        for (i in which(grepl(pdf_symbols(), values))) {
            pattern <- paste0(pdf_symbols(), '|[^', substring(pdf_symbols(), 2), '+')
            parts <- regmatches(values[i], gregexpr(pattern, values[i]))[[1]]
            chunks <- lapply(parts, function(p) {
                family <- if (grepl(pdf_symbols(), p)) fonts$symbol else fonts$table
                flextable::as_chunk(p, props = officer::fp_text(font.family = family, font.size = size))
            })
            ft <- flextable::compose(ft, i = i, j = j, value = do.call(flextable::as_paragraph, chunks))
        }
    }
    widths <- pdf_column_widths(flextable::dim_pretty(ft)$widths, width,
                                if (is.null(block$width)) 0 else block$width, least)
    ft <- flextable::width(ft, width = widths)
    ft <- flextable::set_table_properties(ft, layout = 'fixed')
    just <- if (identical(block$align, 'center')) 'center' else 'left'
    grob <- flextable::gen_grob(ft, fit = 'fixed', just = 'left', wrapping = TRUE)
    heights <- grob$ftpar$heights
    make <- function(from, to) {
        part <- if (from == 1 && to == nrow(data)) {
            grob
        } else if (length(block$merge) > 0) {
            # Merged cells are merged again within the part
            sub <- sized(data[seq.int(from, to), , drop = FALSE])
            flextable::gen_grob(flextable::width(sub, width = widths), fit = 'fixed', just = 'left', wrapping = TRUE)
        } else {
            pdf_table_rows(grob, from, to)
        }
        list(grob = part, width = sum(widths), height = sum(part$ftpar$heights), just = just)
    }
    list(make = make, header = heights[1], rows = heights[-1], just = just)
}


#' Rows of a Drawn Table
#'
#' The header and the rows `from` to `to` of the body of a table drawn by
#' [flextable::gen_grob()] (with one header row and no merged cells across
#' the rows chosen), as a table of their own: the cells are not drawn again.
#'
#' @param grob A `flextableGrob` with `fit = "fixed"`.
#' @param from,to First and last row of the body.
#'
#' @return A `flextableGrob`.
#' @keywords internal
pdf_table_rows <- function(grob, from, to) {
    rows <- c(1L, seq.int(from, to) + 1L)
    dat <- as.data.frame(grob$ftdat)
    kept <- dat$row_index %in% rows
    names <- paste('cell', dat$row_index[kept], dat$col_index[kept], sep = '_')
    cells <- lapply(seq_along(names), function(k) {
        cell <- grob$children[[names[k]]]
        span <- dat$rowspan[kept][k]
        row <- match(dat$row_index[kept][k], rows)
        cell$vp$layout.pos.row <- cell$vp$valid.pos.row <- as.integer(c(row, row + max(span, 1L) - 1L))
        cell
    })
    out <- grid::setChildren(grob, do.call(grid::gList, cells))
    out$ftpar$heights <- grob$ftpar$heights[rows]
    sub <- dat[kept, , drop = FALSE]
    sub$row_index <- match(sub$row_index, rows)
    out$ftdat <- sub
    out
}


#' Pieces of a Report Block in the PDF
#'
#' @param block A block of [report_blocks()].
#' @param page Page layout (see [pdf_page()]).
#' @param fonts Fonts (see [pdf_fonts()]).
#' @param plot Plot for the `plot` block.
#'
#' @return A list of items: `piece` (a piece of [pdf_paragraph()]), `table`
#'   (see [pdf_table()]), `plot` (with `plot`, `width`, `height`) or
#'   `break`; each with `keep` when it stays with the next item.
#' @keywords internal
pdf_block_items <- function(block, page, fonts, plot) {
    w <- page$text_width
    font <- function(size, ...) officer::fp_text(font.size = size, font.family = fonts$text, ...)
    run <- function(text, props) list(text = text, props = props)
    para <- function(runs, align = 'left', top = 0, bottom = 2, keep = FALSE) {
        list(list(kind = 'piece', piece = pdf_paragraph(runs, w, align, top, bottom, fonts$symbol), keep = keep))
    }
    normal <- font(11)
    bold <- font(11, bold = TRUE)
    switch(
        block$type,
        date = para(list(run(block$text, font(11, underlined = TRUE))), bottom = 10),
        title = para(list(run(paste(strsplit(block$text, '\r?\n')[[1]], collapse = '\n'), font(12, bold = TRUE))),
                     align = 'center', top = 8, bottom = 8),
        heading = para(list(run(block$text, bold)), top = if (isTRUE(block$compact)) 6 else 12,
                       bottom = if (isTRUE(block$compact)) 2 else 4, keep = TRUE),
        subheading = para(list(run(block$text, font(11, bold = TRUE, italic = TRUE))), top = 8, bottom = 4,
                          keep = TRUE),
        caption = para(list(run(block$text, font(11, italic = TRUE))), align = 'center', top = 10, bottom = 3,
                       keep = TRUE),
        line = para(list(run(block$label, normal), run(block$value, bold)), top = if (isTRUE(block$space)) 6 else 0),
        strong = para(list(run(block$text, bold)), top = if (isTRUE(block$space)) 6 else 0),
        text = para(list(run(block$text, normal))),
        legend = para(list(run(block$text, font(10))), top = 6),
        metrics = para(list(run(block$text, font(11.5))), align = 'center', top = 4),
        list = unlist(lapply(block$items, function(item) para(list(run(paste('-', item), normal)))),
                      recursive = FALSE),
        page_break = list(list(kind = 'break')),
        plot = list(list(kind = 'plot', plot = plot, width = 7,
                         height = if (is.null(block$height)) 3.2 else block$height)),
        params = {
            ft <- report_params_flextable(block$items, block$status, fonts$text)
            # The values take the rest of the text width and wrap when longer
            widths <- flextable::dim_pretty(ft)$widths
            widths <- if (isTRUE(block$status)) c(1.65, w - 1.65) else c(widths[1], min(widths[2], w - widths[1]))
            ft <- flextable::width(ft, j = 1:2, width = widths)
            grob <- flextable::gen_grob(ft, fit = 'fixed', just = 'left', wrapping = TRUE)
            list(list(kind = 'piece', piece = list(grob = grob, width = sum(widths),
                                                   height = sum(grob$ftpar$heights), just = 'left')))
        },
        table = if (!is.null(block$data) && nrow(block$data) > 0) {
            list(list(kind = 'table', table = pdf_table(block, w, fonts)))
        },
        NULL
    )
}


#' Lay the Report Out on Pages
#'
#' The items follow each other down the page; an item that does not fit goes
#' to the next page, a table is split by rows (a table of up to 10 rows that
#' fits on a page is kept whole, and a break leaves at least two rows on each
#' side), a heading or a caption stays with what follows it, and an empty line
#' goes before a table (not after a caption, nor at the top of a page).
#'
#' @param items Items of [pdf_block_items()], in order, and `gap` items
#'   (space in inches, kept with the next item).
#' @param height Height of the text on a page, in inches.
#'
#' @return A list of pages, each a list of placed items (`item` with `y`, the
#'   distance of its top from the top of the text).
#' @keywords internal
pdf_layout <- function(items, height) {
    item_height <- function(item) {
        switch(item$kind, piece = item$piece$height, plot = item$height, gap = item$height,
               table = item$table$header + sum(item$table$rows), 0)
    }
    # A short table that fits on a page is not split
    whole <- function(tab) length(tab$rows) <= 10 && tab$header + sum(tab$rows) <= height
    # The least height an item can start with: a table its header and first two rows, a short one all of it
    least <- function(item) {
        if (item$kind != 'table') return(item_height(item))
        tab <- item$table
        if (whole(tab)) item_height(item) else tab$header + sum(utils::head(tab$rows, 2))
    }
    # What must fit with an item kept with the next ones: these items and the start of the first one not kept
    needed <- function(i) {
        total <- 0
        while (i <= length(items) && isTRUE(items[[i]]$keep)) {
            total <- total + item_height(items[[i]])
            i <- i + 1
        }
        if (i <= length(items) && items[[i]]$kind != 'break') total + least(items[[i]]) else total
    }

    # The pages laid out, the page being filled and the height used on it
    state <- new.env()
    state$pages <- list()
    state$current <- list()
    state$y <- 0
    new_page <- function() {
        state$pages[[length(state$pages) + 1]] <- state$current
        state$current <- list()
        state$y <- 0
    }
    place <- function(item, h) {
        state$current[[length(state$current) + 1]] <- list(item = item, y = state$y)
        state$y <- state$y + h
    }
    for (i in seq_along(items)) {
        item <- items[[i]]
        if (item$kind == 'break') {
            new_page()
            next
        }
        if (state$y > 0 && isTRUE(item$keep) && state$y + needed(i) > height + 1e-9) new_page()
        if (item$kind == 'gap') {
            # No space at the top of a page
            if (state$y > 0) state$y <- state$y + item$height
            next
        }
        if (item$kind == 'table') {
            tab <- item$table
            n <- length(tab$rows)
            from <- 1
            while (from <= n) {
                room <- height - state$y - tab$header
                fit <- sum(cumsum(tab$rows[from:n]) <= room + 1e-9)
                left <- n - from + 1
                # No part of one row on either side of a break; a short table goes whole to the next page
                if (fit < left && fit >= 3 && left - fit == 1) fit <- fit - 1
                short <- from == 1 && whole(tab) && fit < left
                if ((fit == 0 || (fit == 1 && left > 1) || short) && state$y > 0) {
                    new_page()
                    next
                }
                # A row taller than a page goes on a page of its own
                fit <- max(fit, 1)
                to <- from + fit - 1
                piece <- tab$make(from, to)
                place(list(kind = 'piece', piece = piece), piece$height)
                from <- to + 1
                if (from <= n) new_page()
            }
            next
        }
        if (!isTRUE(item$keep) && state$y > 0 && state$y + item_height(item) > height + 1e-9) new_page()
        place(item, item_height(item))
    }
    if (length(state$current) > 0) new_page()
    state$pages
}


#' Open the Device of the PDF Report
#'
#' Cairo draws with the fonts installed on the computer. On macOS it needs
#' XQuartz: without it `cairo_pdf()` only warns and opens no device, and the
#' report would be drawn on the default device, which has no such fonts. The
#' PDF is then written by Quartz, which is part of macOS.
#'
#' @param file Output `.pdf` path.
#' @param width,height Size of the page, inches.
#' @param family Font family of the text.
#' @param cairo,quartz Functions that open the devices; `quartz` is `NULL`
#'   where there is no Quartz.
#'
#' @return `NULL`, invisibly; stops with `error.pdf_device` when no device
#'   could be opened.
#' @keywords internal
open_pdf_device <- function(file, width, height, family, cairo = grDevices::cairo_pdf, quartz = quartz_device()) {
    open <- length(grDevices::dev.list())
    opened <- function() length(grDevices::dev.list()) > open
    # The warning of a device that cannot be loaded; whether it opened is checked instead
    suppressWarnings(cairo(file, width = width, height = height, onefile = TRUE, family = family))
    if (!opened() && !is.null(quartz)) {
        quartz(type = 'pdf', file = file, width = width, height = height, family = family)
    }
    if (!opened()) lin_abort('error.pdf_device')
    invisible(NULL)
}

#' @rdname open_pdf_device
quartz_device <- function() {
    # Exported by grDevices on macOS only
    if (Sys.info()[['sysname']] == 'Darwin') getExportedValue('grDevices', 'quartz')
}


#' Write the Report to PDF
#'
#' The blocks of the Word report (see [report_blocks()]) drawn on A4 pages
#' with the margins of the Word report: the tables as in Word (see
#' [report_flextable()]), split between pages by rows with the header
#' repeated; the operator and the plate in the page header, the page and the
#' number of pages in the footer. The fonts are those installed (see
#' [pdf_fonts()]).
#'
#' @inheritParams write_report
#' @param file Output `.pdf` path.
#'
#' @return The path, invisibly.
#' @keywords internal
write_report_pdf <- function(blocks, file, plot) {
    page <- pdf_page()
    fonts <- pdf_fonts()
    open_pdf_device(file, page$width, page$height, fonts$text)
    on.exit(grDevices::dev.off(), add = TRUE)
    # The text is measured on the first page, which is then drawn
    grid::grid.newpage()

    previous <- ''
    items <- list()
    for (block in blocks) {
        # An empty line before a table, but not right under its caption
        if (block$type == 'table' && previous != 'caption') {
            items <- c(items, list(list(kind = 'gap', height = 13 / 72, keep = TRUE)))
        }
        if (block$type != 'page_header') items <- c(items, pdf_block_items(block, page, fonts, plot))
        previous <- block$type
    }
    pages <- pdf_layout(items, page$text_height)

    small <- officer::fp_text(font.size = 10, font.family = fonts$text)
    header_items <- unlist(lapply(Filter(function(b) b$type == 'page_header', blocks), `[[`, 'items'),
                           recursive = FALSE)
    header <- if (length(header_items) > 0) {
        runs <- unlist(lapply(seq_along(header_items), function(i) {
            item <- header_items[[i]]
            c(if (i > 1) list(list(text = '    ', props = small)),
              list(list(text = item$label, props = small),
                   list(text = item$value, props = officer::fp_text(font.size = 10, font.family = fonts$text,
                                                                    bold = TRUE))))
        }), recursive = FALSE)
        pdf_paragraph(runs, page$text_width, 'right', 0, 0)
    }
    draw <- function(piece, top) {
        x <- if (identical(piece$just, 'center')) page$left + (page$text_width - piece$width) / 2 else page$left
        grid::pushViewport(grid::viewport(x = grid::unit(x, 'in'), y = grid::unit(page$height - top, 'in'),
                                          width = grid::unit(piece$width, 'in'),
                                          height = grid::unit(piece$height, 'in'), just = c('left', 'top')))
        grid::grid.draw(piece$grob)
        grid::popViewport()
    }
    for (k in seq_along(pages)) {
        if (k > 1) grid::grid.newpage()
        if (!is.null(header)) draw(header, page$header)
        footer <- pdf_paragraph(list(list(text = paste0(k, '/', length(pages)), props = small)),
                                page$text_width, 'right', 0, 0)
        draw(footer, page$height - page$footer - footer$height)
        for (placed in pages[[k]]) {
            item <- placed$item
            top <- page$top + placed$y
            if (item$kind == 'piece') {
                draw(item$piece, top)
            } else if (item$kind == 'plot') {
                vp <- grid::viewport(x = grid::unit(page$left + (page$text_width - item$width) / 2, 'in'),
                                     y = grid::unit(page$height - top, 'in'), width = grid::unit(item$width, 'in'),
                                     height = grid::unit(item$height, 'in'), just = c('left', 'top'))
                print(item$plot, vp = vp, newpage = FALSE)
            }
        }
    }
    invisible(file)
}
