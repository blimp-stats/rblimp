# Copyright Brian Keller 2024, all rights reserved

# Set bygroup class
setOldClass("blimp_bygroup")

#' Wrapper function to run multiple instances of [`rblimp`] based on grouping variable
#' @description
#' `rblimp` will generate the input, run the script, and load most the saved data into an R object. `rblimp_fcs`
#' is used to specify the FCS command in Blimp. `rblimp_syntax` will generate the Blimp syntax file only.
#' @param expr a call to [`rblimp`] or [`rblimp_fcs`].
#' @param group a character vector or index pointing to grouping variable in data set
#' @details
#' Separates by grouping to run blimp command on each individual sub data set.
#' @returns a list of all blimp runs by group with class of `blimp_bygroup`. If Blimp reports an
#' error for a group, the other groups are still run, the element for that group is a [`blimp_failed`]
#' object, and a warning names the groups that did not run.
#' @seealso [`as.mitml`]
#' @examplesIf has_blimp()
#' # Generate Data
#' mydata <- rblimp_sim(
#'     c(
#'         'x ~ normal(0, 1)',
#'         'y ~ normal(0, 1)',
#'         'group = uniform(0, 1) < 0.5'
#'     ),
#'     n = 1000,
#'     seed = 10972
#' )
#'
#' # Nonsensical model
#' mdl <- rblimp_fcs(
#'     c('x', 'y'),
#'     mydata,
#'     seed = 3927,
#'     nimps = 2,
#' ) |> by_group('group')
#'
#' # Analyze each imputation
#' results <- with(mdl, lm(y ~ x))
#' # use `mitml` package to pool results
#'
#' @export
by_group <- function(expr, group) {
    func_call <- substitute(expr)
    fn <- func_call[[1]]
    func_call <- match.call(eval(fn), func_call)
    dataset <- eval(func_call$data, parent.frame())
    if (NROW(group) == 1)  group <- dataset[,group]
    fits <- split(dataset, group) |> lapply(\(x) {
        func_call$data <- x
        eval(func_call)
    })
    # Warn which groups Blimp did not finish
    failed <- names(fits)[vapply(fits, inherits, logical(1), what = "blimp_failed")]
    if (length(failed) > 0) cli::cli_warn(c(
        "Blimp did not finish the model for {cli::qty(length(failed))}group{?s} {.val {failed}}.",
        "i" = "Print {cli::qty(length(failed))}{?that element/those elements} of the returned object to see Blimp's error."
    ), call = NULL)
    structure(
        fits,
        class = 'blimp_bygroup',
        group = group,
        nimps = func_call$nimps
    )
}

#' Fit Model across imputations with `mitml` package using [`by_group`]
#' @param data A `blimp_bygroup` object
#' @param expr An expression to evaluate on each imputation
#' @param ... Additional arguments (unused)
#' @return A list of class `"mitml.result"` containing the results of
#'   evaluating `expr` on each imputed data set.
#' @export
setMethod(
    "with", "blimp_bygroup",
    function(data, expr, ...) {
        expr <- substitute(expr)
        pf <- parent.frame()
        imps <- as.mitml(data)
        data |>
            as.mitml() |>
            lapply(eval, expr = expr, enclos = pf) |>
            structure(
                class = c("mitml.result", "list")
            )
    }
)
