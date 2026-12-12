# Analysis file (JSON): the imported data and all the settings of the app in one file, to save a run and to
# restore it. Key: write_analysis(), read_analysis(), collect_analysis(), demo_analyses(); the settings of the
# steps as arguments of calculate(): curve_settings(), quant_options(), analysis_result(); the check of a
# restored run: analysis_check(), analysis_differences(). Used by app_server.R, mod_import.R, mod_report.R.

#' Analysis File
#'
#' A run saved from the Report step and restored on the Data import step: a
#' JSON file with the wells as imported (so that the source file is not
#' needed), the problems found in the source file, the type of analysis with
#' its custom criteria, the analyte, the background, the curve, the
#' exclusions with their reasons, the handling outside the range, the
#' rounding, the fields of the report and the comments. The template is not a
#' part of it.
#'
#' Nothing in the file depends on the language of the app: the choices are
#' stored as codes, the default titles of the axes are left out (`null`), and
#' a standard reason of an exclusion is stored by its code.
#'
#' The file comes from the user: JSON holds no code (unlike an `.rds` file),
#' every choice is checked against its codes and the wells are validated as
#' those of a data file. A value that is missing takes its default.
#'
#' The `check` of the file holds the main results of the run (see
#' [analysis_check()]): a version of the app that calculates otherwise is
#' noticed when the file is read.
#'
#' @param state The run: a list as returned by `read_analysis()` (see
#'   [collect_analysis()]).
#' @param file,path Path of the file.
#' @param lang Language of the app: of the reasons of the exclusions given to
#'   or returned by these functions.
#'
#' @return `read_analysis()` returns a list with `app_version`, `saved`,
#'   `source` (`name` and `md5` of the source file), `data` (validated, with
#'   the attribute `problems`), `type`, `criteria` (a `lin_criteria` object
#'   for a custom type, otherwise `NULL`), `analyte`, `background`, `curve`,
#'   `options`, `rounding`, `view`, `report` and `check`; it stops with a
#'   `lin_error` when the file is not a valid analysis.
#' @name analysis_file
#' @keywords internal
NULL

#' @rdname analysis_file
analysis_format <- function() list(name = 'LinearityApp analysis', version = 1L)

#' @rdname analysis_file
write_analysis <- function(state, file, lang = 'en') {
    exclusions <- function(x) encode_exclusions(x, lang)
    curve <- state$curve
    curve$exclusions <- exclusions(curve$exclusions)
    out <- list(
        format = analysis_format()$name,
        format_version = analysis_format()$version,
        app_version = as.character(utils::packageVersion('LinearityApp')),
        saved = format(Sys.time(), '%Y-%m-%dT%H:%M:%S%z'),
        source = state$source,
        analyte = state$analyte,
        type = state$type,
        criteria = if (!is.null(state$criteria)) unclass(state$criteria),
        background = list(mode = state$background$mode,
                          roles = I(as.character(state$background$roles)),
                          exclusions = exclusions(state$background$exclusions)),
        curve = curve,
        options = state$options,
        rounding = state$rounding,
        view = list(by = state$view$by,
                    results_hidden = I(as.character(state$view$results_hidden)),
                    summary_hidden = I(as.character(state$view$summary_hidden))),
        report = state$report,
        problems = lapply(attr(state$data, 'problems'), function(p) {
            list(severity = p$severity, location = encode_message(p$location), message = encode_message(p$message))
        }),
        data = encode_wells(state$data),
        check = state$check
    )
    json <- jsonlite::toJSON(out, auto_unbox = TRUE, digits = NA, null = 'null', na = 'null', pretty = TRUE)
    con <- file(file, open = 'wb')
    on.exit(close(con))
    writeLines(enc2utf8(as.character(json)), con, useBytes = TRUE)
    invisible(file)
}

#' @rdname analysis_file
read_analysis <- function(path, lang = 'en') {
    x <- tryCatch(
        # Not fromJSON(), which would open a text that is an address
        jsonlite::parse_json(paste(readLines(path, encoding = 'UTF-8', warn = FALSE), collapse = '\n')),
        error = function(e) NULL
    )
    if (!is.list(x) || !identical(x[['format']], analysis_format()$name)) lin_abort('analysis.error_format')
    version <- json_number(x, 'format_version', NA)
    if (is.na(version)) lin_abort('analysis.error_format')
    if (version > analysis_format()$version) {
        lin_abort('analysis.error_newer', version = json_text(x, 'app_version', '?'))
    }

    type <- json_choice(x, 'type', setdiff(analysis_types(), 'none'), NULL)
    if (is.null(type)) lin_abort('analysis.error_field', field = 'type')
    data <- decode_wells(x[['data']])
    attr(data, 'problems') <- lapply(x[['problems']], function(p) {
        list(severity = 'warning', location = decode_message(p[['location']]), message = decode_message(p[['message']]))
    })

    bg <- json_list(x, 'background')
    curve <- json_list(x, 'curve')
    options <- json_list(x, 'options')
    rounding <- json_list(x, 'rounding')
    view <- json_list(x, 'view')
    report <- json_list(x, 'report')
    fun <- json_choice(rounding, 'fun', c('signif', 'round'), 'signif')
    date <- suppressWarnings(as.Date(json_text(report, 'date', NA_character_), format = '%Y-%m-%d'))
    list(
        app_version = json_text(x, 'app_version', '?'),
        saved = json_text(x, 'saved', ''),
        source = list(name = json_text(json_list(x, 'source'), 'name', ''),
                      md5 = json_text(json_list(x, 'source'), 'md5', '')),
        data = data,
        type = type,
        criteria = if (type == 'custom') decode_criteria(json_list(x, 'criteria')),
        analyte = clean_analyte(json_text(x, 'analyte', '')),
        background = list(mode = json_choice(bg, 'mode', c('subtract', 'none'), 'subtract'),
                          roles = intersect(json_strings(bg, 'roles'), background_roles()),
                          exclusions = decode_exclusions(bg[['exclusions']], lang)),
        curve = list(model = json_choice(curve, 'model', calibration_models(), 'LRM'),
                     weights = json_choice(curve, 'weights', weighting_schemes(), 'none'),
                     at_blank = json_choice(curve, 'at_blank', blank_rules(), 'range'),
                     use_interval = json_flag(curve, 'use_interval'),
                     interval_from = json_number(curve, 'interval_from', NA_real_),
                     interval_to = json_number(curve, 'interval_to', NA_real_),
                     xtitle = json_text(curve, 'xtitle', NULL),
                     units = json_choice(curve, 'units', unname(unit_choices('en')), ''),
                     ytitle = json_text(curve, 'ytitle', NULL),
                     exclusions = decode_exclusions(curve[['exclusions']], lang)),
        options = list(explore = json_flag(options, 'explore'),
                       above = json_flag(options, 'above'),
                       below = json_flag(options, 'below'),
                       nondetects = json_flag(options, 'nondetects'),
                       nd_method = json_choice(options, 'nd_method', c('fixed', 'lod'), 'fixed'),
                       fixed_value = json_number(options, 'fixed_value', 0),
                       lod_source = json_choice(options, 'lod_source', c('blank', 'manual'), 'blank'),
                       lod_value = json_number(options, 'lod_value', NA_real_),
                       lod_divisor = json_choice(options, 'lod_divisor', c('lod_sqrt2', 'lod_half'), 'lod_sqrt2')),
        rounding = list(fun = fun, par = json_number(rounding, 'par', if (fun == 'round') 2 else 3)),
        view = list(by = json_choice(view, 'by', c('column', 'row'), 'column'),
                    results_hidden = json_strings(view, 'results_hidden'),
                    summary_hidden = json_strings(view, 'summary_hidden')),
        report = list(date = if (is.na(date)) NULL else format(date, '%Y-%m-%d'),
                      title = json_text(report, 'title', ''),
                      operator = json_text(report, 'operator', ''),
                      plate = json_text(report, 'plate', ''),
                      type = json_choice(report, 'type', c('short', 'detailed'), 'short'),
                      comments = json_text(report, 'comments', ''),
                      comments_in_report = json_flag(report, 'comments_in_report')),
        check = decode_check(x[['check']])
    )
}


#' Values of a Parsed Analysis File
#'
#' Each returns the default when the value is missing (or `null`) and stops
#' with a `lin_error` naming the field when it is not of the kind expected.
#'
#' @param x A list read from JSON.
#' @param name Name of the field.
#' @param default Value of a missing field.
#' @param choices Codes allowed.
#'
#' @name json_values
#' @keywords internal
NULL

#' @rdname json_values
json_field <- function(x, name, default, valid) {
    value <- x[[name]]
    if (is.null(value)) return(default)
    if (!valid(value)) lin_abort('analysis.error_field', field = name)
    value
}

#' @rdname json_values
json_text <- function(x, name, default) {
    json_field(x, name, default, function(v) is.character(v) && length(v) == 1)
}

#' @rdname json_values
json_number <- function(x, name, default) {
    as.numeric(json_field(x, name, default, function(v) is.numeric(v) && length(v) == 1))
}

#' @rdname json_values
json_flag <- function(x, name) {
    json_field(x, name, FALSE, function(v) is.logical(v) && length(v) == 1)
}

#' @rdname json_values
json_choice <- function(x, name, choices, default) {
    json_field(x, name, default, function(v) is.character(v) && length(v) == 1 && v %in% choices)
}

#' @rdname json_values
json_strings <- function(x, name) {
    text <- function(v) is.character(v) && length(v) == 1
    value <- json_field(x, name, list(), function(v) is.list(v) && all(vapply(v, text, logical(1))))
    as.character(unlist(value))
}

#' @rdname json_values
json_list <- function(x, name) json_field(x, name, list(), is.list)


#' Wells, Exclusions, Criteria and Messages of an Analysis File
#'
#' The wells are stored by columns with their type, so that an empty column
#' of numbers stays numeric; the exclusions as the well with the code of the
#' reason (`"other"` with a `text` for a reason typed by the user); the
#' messages (problems of the source file) as their key and parameters (see
#' [lin_message()]), to be shown in any language.
#'
#' @param data Data of the wells.
#' @param x The parsed or the encoded value.
#' @param ex Exclusions (`key` and `reason`, the text in the language of the
#'   app).
#' @param lang Language code.
#' @param m A `lin_message`, or `NULL`.
#'
#' @name analysis_parts
#' @keywords internal
NULL

#' @rdname analysis_parts
encode_wells <- function(data) {
    lapply(names(data), function(name) {
        col <- data[[name]]
        type <- if (is.numeric(col)) 'number' else if (is.logical(col)) 'logical' else 'text'
        list(column = name, type = type, values = I(if (type == 'text') as.character(col) else as.vector(col)))
    })
}

#' @rdname analysis_parts
decode_wells <- function(x) {
    invalid <- function() lin_abort('analysis.error_field', field = 'data')
    if (!is.list(x) || length(x) == 0) invalid()
    columns <- lapply(x, function(col) {
        if (!is.list(col) || !is.character(col[['column']]) || !is.list(col[['values']])) invalid()
        kind <- switch(json_choice(col, 'type', c('number', 'logical', 'text'), 'text'),
                       number = list(is.numeric, as.numeric), logical = list(is.logical, as.logical),
                       list(is.character, as.character))
        if (!all(vapply(col[['values']], function(v) is.null(v) || (kind[[1]](v) && length(v) == 1), logical(1)))) {
            invalid()
        }
        kind[[2]](unlist(lapply(col[['values']], function(v) if (is.null(v)) NA else v)))
    })
    names(columns) <- vapply(x, `[[`, '', 'column')
    if (length(unique(lengths(columns))) != 1 || length(columns[[1]]) == 0 || anyDuplicated(names(columns))) invalid()
    data <- as.data.frame(columns, check.names = FALSE, optional = TRUE)
    names(data) <- names(columns)
    # The wells are used by the same calculation as those of a data file: the same validation
    errors <- Filter(function(p) p$severity == 'error', validate_assay(data))
    if (length(errors) > 0) lin_abort('analysis.error_data', message = problem_message(errors[[1]]))
    data
}

#' @rdname analysis_parts
encode_exclusions <- function(ex, lang = 'en') {
    labels <- exclusion_reasons(lang)
    lapply(seq_len(nrow(ex)), function(i) {
        code <- names(labels)[match(ex$reason[i], labels)]
        if (is.na(code)) return(list(well = ex$key[i], reason = 'other', text = ex$reason[i]))
        list(well = ex$key[i], reason = code)
    })
}

#' @rdname analysis_parts
decode_exclusions <- function(x, lang = 'en') {
    labels <- exclusion_reasons(lang)
    rows <- lapply(x, function(e) {
        key <- json_text(e, 'well', NULL)
        if (is.null(key)) lin_abort('analysis.error_field', field = 'exclusions')
        code <- json_choice(e, 'reason', c(names(labels), 'other'), 'other')
        data.frame(key = key, reason = if (code == 'other') json_text(e, 'text', '') else labels[[code]])
    })
    if (length(rows) == 0) return(data.frame(key = character(0), reason = character(0)))
    do.call(rbind, rows)
}

#' @rdname analysis_parts
decode_criteria <- function(x) {
    known <- intersect(names(x), names(formals(qc_criteria)))
    do.call(qc_criteria, x[known])
}

#' @rdname analysis_parts
encode_message <- function(m) {
    if (is.null(m)) return(NULL)
    param <- function(p) {
        if (inherits(p, 'lin_message')) return(encode_message(p))
        if (is.list(p)) return(lapply(p, param))
        I(as.vector(p))
    }
    list(key = m$key, params = lapply(m$params, param))
}

#' @rdname analysis_parts
decode_message <- function(x) {
    if (is.null(x)) return(NULL)
    is_message <- function(p) is.list(p) && is.character(p[['key']])
    if (!is_message(x)) lin_abort('analysis.error_field', field = 'problems')
    param <- function(p) {
        if (is_message(p)) return(decode_message(p))
        if (is.list(p) && length(p) > 0 && all(vapply(p, is_message, logical(1)))) return(lapply(p, decode_message))
        unlist(p)
    }
    params <- x[['params']]
    params <- params[!names(params) %in% c('key', 'lang')]
    do.call(lin_message, c(list(x[['key']]), lapply(params, param)))
}


#' A Value or Its Default
#'
#' @param x A value.
#' @param default Returned in place of `NULL`.
#'
#' @keywords internal
or <- function(x, default) if (is.null(x)) default else x


#' Settings of the Steps as Arguments of calculate()
#'
#' The choices of the standard curve step (`curve_settings()`) and of the
#' values outside the range (`quant_options()`) as the arguments of
#' [calculate()]. The modules and the check of an analysis file (see
#' [analysis_result()]) use the same functions, so that a restored run is
#' checked with what the app calculates.
#'
#' @param x The values of the inputs: the input of the module or the part
#'   (`curve`, `options`) of an analysis file.
#' @param mode `"subtract"` or `"none"`.
#' @param roles Background roles chosen.
#'
#' @return Lists: `model`, `background`, `subtract`, `at_blank`, `weights` and
#'   `interval`; `explore`, `extrapolate`, `lod`, `substitution`,
#'   `fixed_value` and `inputs` (the values of the inputs, for the file).
#' @name analysis_settings
#' @keywords internal
NULL

#' @rdname analysis_settings
curve_settings <- function(x, mode, roles) {
    quadratic <- poly_degree(x[['model']]) == 2
    subtract <- !identical(mode, 'none')
    list(model = x[['model']],
         background = if (subtract) roles else character(0),
         subtract = subtract,
         at_blank = or(x[['at_blank']], 'range'),
         weights = or(x[['weights']], 'none'),
         interval = if (quadratic && isTRUE(x[['use_interval']])) {
             as.numeric(c(x[['interval_from']], x[['interval_to']]))
         })
}

#' @rdname analysis_settings
quant_options <- function(x) {
    number <- function(x, positive) {
        is.numeric(x) && length(x) == 1 && is.finite(x) && (if (positive) x > 0 else x >= 0)
    }
    explore <- isTRUE(x[['explore']])
    method <- if (!explore || !isTRUE(x[['nondetects']])) {
        'none'
    } else if (!identical(x[['nd_method']], 'lod')) {
        'fixed'
    } else if (identical(x[['lod_divisor']], 'lod_half')) {
        'lod_half'
    } else {
        'lod_sqrt2'
    }
    if (method == 'fixed' && !number(x[['fixed_value']], FALSE)) method <- 'none'
    lod <- if (method %in% c('lod_sqrt2', 'lod_half')) {
        if (!identical(x[['lod_source']], 'manual')) {
            'blank'
        } else if (number(x[['lod_value']], TRUE)) {
            x[['lod_value']]
        }
    }
    fields <- c('explore', 'above', 'below', 'nondetects', 'nd_method', 'fixed_value', 'lod_source', 'lod_value',
                'lod_divisor')
    list(explore = explore,
         extrapolate = as.character(c(if (explore && isTRUE(x[['below']])) 'below',
                                      if (explore && isTRUE(x[['above']])) 'above')),
         lod = lod,
         substitution = method,
         fixed_value = if (method == 'fixed') x[['fixed_value']] else 0,
         inputs = stats::setNames(lapply(fields, function(f) x[[f]]), fields))
}


#' Collect the State of the Steps
#'
#' @param parts A list of functions (reactives), each returning a named list
#'   of sections of the analysis (see [analysis_file]); the sections of the
#'   same name are joined.
#'
#' @return The state of the run for [write_analysis()], without `check`.
#' @keywords internal
collect_analysis <- function(parts) {
    out <- list()
    for (part in parts) {
        sections <- part()
        for (name in names(sections)) {
            joined <- name %in% names(out) && name %in% c('view', 'curve', 'report')
            out[[name]] <- if (joined) c(out[[name]], sections[[name]]) else sections[[name]]
        }
    }
    out
}


#' Calculate and Check a Saved Analysis
#'
#' `analysis_result()` calculates the run of an analysis file without the
#' app. `analysis_check()` takes the main results of a run: the status of the
#' calibration, its range, the coefficients of the model and the
#' concentrations of the sample wells within the range. They are saved in the
#' file and compared with those calculated when it is read
#' (`analysis_differences()`): a difference of more than 0.1 % means that
#' this version of the app calculates otherwise than the one that saved the
#' file.
#'
#' @param state See [read_analysis()].
#' @param result Output of [calculate()].
#' @param x The parsed `check` of the file.
#'
#' @return `analysis_check()`: a list with `accepted`, `range`,
#'   `coefficients` and `conc`; `NULL` without a result.
#'   `analysis_differences()`: a list of `lin_message`, empty when the results
#'   are the same or the file has no check.
#' @name analysis_check
#' @keywords internal
NULL

#' @rdname analysis_check
analysis_result <- function(state) {
    s <- curve_settings(state$curve, state$background$mode, state$background$roles)
    o <- quant_options(state$options)
    criteria <- if (state$type == 'custom') state$criteria else preset_criteria(state$type)
    calculate(state$data, model = s$model, weights = s$weights, interval = s$interval, background = s$background,
              subtract_background = s$subtract, at_blank = s$at_blank, exclude = state$curve$exclusions,
              exclude_background = state$background$exclusions, criteria = criteria, explore = o$explore,
              extrapolate = o$extrapolate, lod = o$lod, substitution = o$substitution, fixed_value = o$fixed_value)
}

#' @rdname analysis_check
analysis_check <- function(result) {
    if (is.null(result)) return(NULL)
    par <- result$fit$par
    list(accepted = isTRUE(result$quality$accepted),
         range = I(as.numeric(result$calibration_range)),
         coefficients = I(as.numeric(par)),
         conc = I(as.numeric(result$result$conc)))
}

#' @rdname analysis_check
decode_check <- function(x) {
    if (!is.list(x) || length(x) == 0) return(NULL)
    numbers <- function(name) {
        as.numeric(unlist(lapply(json_list(x, name), function(v) if (is.numeric(v)) v else NA_real_)))
    }
    list(accepted = json_flag(x, 'accepted'), range = numbers('range'), coefficients = numbers('coefficients'),
         conc = numbers('conc'))
}

#' @rdname analysis_check
analysis_differences <- function(state) {
    saved <- state$check
    if (is.null(saved)) return(list())
    now <- tryCatch(analysis_check(analysis_result(state)), error = function(e) NULL)
    if (is.null(now)) return(list(lin_message('analysis.diff_no_result')))
    differs <- function(a, b) {
        if (length(a) != length(b)) return(rep(TRUE, max(length(a), length(b), 1)))
        one_missing <- is.na(a) != is.na(b)
        off <- !is.na(a) & !is.na(b) & abs(a - b) > 1e-3 * pmax(abs(a), abs(b))
        one_missing | off
    }
    wells <- differs(saved$conc, now$conc)
    c(if (!identical(saved$accepted, now$accepted)) list(lin_message('analysis.diff_status')),
      if (any(differs(saved$range, now$range))) list(lin_message('analysis.diff_range')),
      if (any(differs(saved$coefficients, now$coefficients))) list(lin_message('analysis.diff_coefficients')),
      if (any(wells)) list(lin_message('analysis.diff_conc', n = sum(wells), total = length(wells))))
}


#' Example Analyses
#'
#' The analyses offered in the menu of the Data import step, listed in
#' `inst/examples/demos.yml`: a new example needs its file in `inst/examples` and an
#' entry with its `id`, `file` and `title` in each language.
#'
#' @param lang Language code.
#'
#' @return A list, each element with `id`, `path` and `title`.
#' @keywords internal
demo_analyses <- function(lang = 'en') {
    list_file <- system.file('examples', 'demos.yml', package = 'LinearityApp')
    if (!nzchar(list_file)) return(list())
    lapply(yaml::read_yaml(list_file, fileEncoding = 'UTF-8'), function(d) {
        list(id = d$id, path = system.file('examples', d$file, package = 'LinearityApp'),
             title = or(d$title[[match_lang(lang)]], d$title$en))
    })
}
