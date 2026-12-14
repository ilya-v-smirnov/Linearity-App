# Application UI: one bslib nav_panel per step (template, data, curve, results, summary, report),
# step navigation, theme, language selector, link to the user guide and about tab.

#' Application User Interface
#'
#' Every step of the analysis is a tab with its own sidebar of parameters
#' (left) and the results of these parameters (right).
#'
#' @param request A shiny request.
#' @param default_lang Language used when the URL has no `lang` parameter.
#'
#' @return A shiny UI.
#' @keywords internal
app_ui <- function(request, default_lang = 'en') {
    lang <- request_lang(request, default_lang)
    t <- function(key) tr(key, lang)

    shiny::addResourcePath('linapp', system.file('app', 'www', package = 'LinearityApp'))

    # A hash of the content in the URL makes browsers reload changed files
    asset <- function(file) {
        hash <- unname(tools::md5sum(system.file('app', 'www', file, package = 'LinearityApp')))
        paste0('linapp/', file, '?v=', substr(hash, 1, 8))
    }

    # Steps that are not redesigned yet keep their content without a sidebar
    plain <- function(...) shiny::div(class = 'step-plain', ...)

    bslib::page_navbar(
        title = app_brand(t('app.title'), asset('logo.svg')),
        window_title = t('app.title'),
        id = 'tabs',
        theme = app_theme(),
        fillable = c('template', 'data', 'curve', 'results', 'summary', 'report'),
        header = shiny::tags$head(shiny::tags$link(rel = 'stylesheet', href = asset('linapp.css')),
                                  shiny::tags$link(rel = 'icon', type = 'image/svg+xml', href = asset('logo.svg')),
                                  shiny::tags$script(src = asset('plate-editor.js')),
                                  shiny::tags$script(src = asset('layer-list.js')),
                                  shiny::tags$script(src = asset('plate-highlight.js')),
                                  shiny::tags$script(src = asset('table-actions.js')),
                                  shiny::tags$script(src = asset('step-nav.js')),
                                  shiny::tags$script(src = asset('analysis-file.js')),
                                  shiny::tags$script(src = asset('sidebar-toggle.js'),
                                                     `data-label` = t('sidebar.label'),
                                                     `data-hide` = t('sidebar.hide'),
                                                     `data-show` = t('sidebar.show'))),
        footer = step_nav_ui(lang),
        bslib::nav_panel(t('tab.template'), value = 'template',
                         mod_template_ui('template', lang)),
        bslib::nav_panel(t('tab.data'), value = 'data',
                         mod_import_ui('import', lang)),
        bslib::nav_panel(t('tab.curve'), value = 'curve',
                         mod_curve_ui('curve', lang)),
        bslib::nav_panel(t('tab.results'), value = 'results',
                         mod_results_ui('results', lang)),
        bslib::nav_panel(t('tab.summary'), value = 'summary',
                         mod_summary_ui('summary', lang)),
        bslib::nav_panel(t('tab.report'), value = 'report',
                         mod_report_ui('report', lang)),
        bslib::nav_spacer(),
        bslib::nav_menu(
            t('tab.help'), icon = shiny::icon('circle-question'), align = 'right',
            bslib::nav_item(guide_link(lang)),
            bslib::nav_panel(t('tab.about'), value = 'about', icon = shiny::icon('circle-info'),
                             plain(about_ui(lang)))
        ),
        bslib::nav_item(language_selector(lang))
    )
}


#' Buttons Leading Through the Steps
#'
#' A bar under the steps with the buttons Back and Next (also Alt+Left and
#' Alt+Right). They go through the tabs of the steps and their sub-tabs, at
#' any depth, in order, skipping the sub-tabs hidden by the design of the
#' experiment; the order is read from the page at each click (see
#' `step-nav.js`), so that it follows the sub-tabs shown and hidden by the
#' server. Help is not a step.
#'
#' @param lang Language code.
#'
#' @return A shiny tag.
#' @keywords internal
step_nav_ui <- function(lang) {
    t <- function(key) tr(key, lang)
    button <- function(dir, ...) {
        shiny::tags$button(type = 'button', class = 'btn btn-sm btn-outline-primary step-nav-btn',
                           `data-dir` = dir, disabled = NA, ...)
    }
    shiny::div(
        class = 'step-nav', role = 'navigation', `aria-label` = t('stepnav.label'),
        `data-back-to` = t('stepnav.back_to'), `data-next-to` = t('stepnav.next_to'),
        `data-first` = t('stepnav.first'), `data-last` = t('stepnav.last'),
        button('back', shiny::icon('arrow-left'), ' ', t('stepnav.back')),
        button('next', t('stepnav.next'), ' ', shiny::icon('arrow-right'))
    )
}


#' Name of the Application in the Navbar
#'
#' The logo (a well of a plate divided by a calibration curve, also the icon
#' of the browser tab) and the name.
#'
#' @param name Name of the application.
#' @param logo URL of the logo.
#'
#' @return A shiny tag.
#' @keywords internal
app_brand <- function(name, logo) {
    shiny::span(class = 'app-brand', shiny::tags$img(class = 'app-mark', src = logo, alt = ''), name)
}


#' Application Theme
#'
#' A calm green theme; the green is that of the curves of the plots (see
#' [brand_green()]). The details are in `inst/app/www/linapp.css`.
#'
#' @return A [bslib::bs_theme()].
#' @keywords internal
app_theme <- function() {
    bslib::bs_theme(version = 5, preset = 'shiny', primary = brand_green(), fg = '#1c2b21', bg = '#ffffff',
                    `border-color` = '#d6e2d9', `link-color` = '#126b23')
}


#' Language Selector
#'
#' A drop-down that reloads the page with the `lang` URL parameter.
#'
#' @param lang Current language.
#'
#' @return A shiny tag.
#' @keywords internal
language_selector <- function(lang) {
    options <- lapply(supported_languages(), function(l) {
        shiny::tags$option(value = l, selected = if (l == lang) NA else NULL,
                           tr('language.name', l))
    })
    shiny::tags$select(
        id = 'language_selector',
        class = 'form-select form-select-sm',
        `aria-label` = tr('common.language', lang),
        title = tr('common.language', lang),
        onchange = paste0("var p = new URLSearchParams(window.location.search);",
                          "p.set('lang', this.value);",
                          "window.location.search = p.toString();"),
        options
    )
}


#' Link to the User Guide
#'
#' The item of the menu Help that opens the guide of the documentation site
#' (`vignettes/user-guide.Rmd`, published by pkgdown) in a new browser tab, so
#' that the analysis on the page is kept.
#'
#' @param lang Language code.
#'
#' @return A shiny tag.
#' @keywords internal
guide_link <- function(lang) {
    shiny::a(class = 'dropdown-item', target = '_blank', rel = 'noopener',
             href = 'https://ilya-v-smirnov.github.io/Linearity-App/articles/user-guide.html',
             shiny::icon('book-open', class = 'fa-fw'), tr('tab.manual', lang))
}


#' About Tab
#' @keywords internal
about_ui <- function(lang) {
    repo <- 'https://github.com/ilya-v-smirnov/Linearity-App'
    email <- 'smirnov.iv.mail@gmail.com'
    shiny::tagList(
        shiny::h4(tr('about.designed', lang)), shiny::br(),
        shiny::h4(tr('about.source', lang)),
        shiny::h4(shiny::a(repo, href = repo)), shiny::br(),
        shiny::h4(tr('about.contact', lang)),
        shiny::h4(shiny::a(email, href = paste0('mailto:', email))),
        shiny::br(),
        shiny::p(paste('LinearityApp', utils::packageVersion('LinearityApp')))
    )
}
