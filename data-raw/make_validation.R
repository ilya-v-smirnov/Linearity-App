# Simulates the coverage of the 95 % confidence intervals of back-calculated concentrations for the article
# "Validation" of the documentation site. Run from the package root after a change of the fit or of the intervals:
#   Rscript data-raw/make_validation.R
#
# vignettes/interval-coverage.csv: the share of simulated runs whose interval holds the true concentration. Every run
# has new standards (8 levels in duplicate) and one new well at each test concentration. The comparison with drc and
# nls is calculated by the article itself (vignettes/validation.Rmd).

pkgload::load_all(quiet = TRUE)
set.seed(20261214)

n_runs <- 2000
levels <- rep(1000 / 2^(0:7), each = 2)     # pg/mL, the lowest level is 7.8
test <- c(15, 60, 250, 700)

# The asymmetry g of the true curve and the model fitted
curves <- list('4PL' = 1, '5PL' = 0.6)
response <- function(conc, g) 3 + (0.02 - 3) / (1 + (conc / 150)^1.2)^g

# The measurement error and the weighting that matches it
errors <- list(
    'Constant CV (4 %)' = list(weights = '1/y2', fun = function(od) od * (1 + rnorm(length(od), sd = 0.04))),
    'Constant SD (0.02 OD)' = list(weights = 'none', fun = function(od) od + rnorm(length(od), sd = 0.02))
)

covered <- function(model, error) {
    g <- curves[[model]]
    standards <- data.frame(conc = levels, OD = error$fun(response(levels, g)))
    od <- error$fun(response(test, g))
    tryCatch({
        fit <- suppressWarnings(fit_curve(standards, model, weights = error$weights))
        ci <- inverse_predict_ci(fit, od)
        ci$lower <= test & test <= ci$upper
    }, error = function(e) rep(NA, length(test)))
}

out <- NULL
for (model in names(curves)) {
    for (name in names(errors)) {
        runs <- t(replicate(n_runs, covered(model, errors[[name]])))
        out <- rbind(out, data.frame(model = model, error = name, weights = errors[[name]]$weights, conc = test,
                                     runs = n_runs, no_interval = colSums(is.na(runs)),
                                     coverage = round(100 * colMeans(runs, na.rm = TRUE), 1)))
    }
}
print(out)
write.csv(out, 'vignettes/interval-coverage.csv', row.names = FALSE, quote = FALSE)
