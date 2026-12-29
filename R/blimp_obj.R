## Blimp output object
# Copyright Brian Keller 2022, all rights reserved

# Set S3 class generated from blimp_source
setOldClass("blimp_out")
setOldClass("blimp_syntax")

#' @export
print.blimp_out <- function(x, ...) {
    cat(x, sep = "\n")
    invisible(x)
}

#' @export
`[.blimp_out` <- function(x, i, ...) {
    structure(
        as.character(x)[i, ...],
        class = "blimp_out",
        exitcode = attr(x, "exitcode")
    )
}

#' S4 class for Blimp model results
#'
#' @description
#' The main result object containing Blimp model estimates, iterations, and output.
#'
#' @name blimp_obj
#' @aliases blimp_obj-class
#'
#' @slot call The function call that created the object
#' @slot estimates Matrix of parameter estimates
#' @slot burn List of burn-in information for each chain
#' @slot iterations Data frame of MCMC iterations
#' @slot psr Data frame of Potential Scale Reduction values
#' @slot imputations List of imputed datasets
#' @slot average_imp Data frame of average imputations
#' @slot variance_imp Data frame of imputation variances
#' @slot waldtest Data frame of Wald test results
#' @slot simple Data frame for simple slopes analysis
#' @slot syntax The blimp_syntax object used to run the model
#' @slot output The blimp_out object containing raw output text
#'
#' @export
setClass("blimp_obj", slots = list(
    call = "language", estimates = "matrix", burn = "list", iterations = "data.frame",
    psr = "data.frame", imputations = "list", average_imp = "data.frame",
    variance_imp = "data.frame", waldtest = "data.frame", simple = "data.frame",
    syntax = "blimp_syntax", output = "blimp_out"
))

#' S4 class for a Blimp model that did not run
#'
#' @description
#' Returned by [`rblimp()`] in place of a [`blimp_obj`] when Blimp reports an error or stops
#' before writing its results. It holds what is needed to see what went wrong: Blimp's printed
#' output and the syntax it was given. Printing the object shows Blimp's error.
#'
#' @details
#' Use [`is_failed()`] to test if a model did not run. [`output()`] returns
#' Blimp's full output and the `syntax` slot holds the input. A `blimp_failed` object has no
#' results, so functions that need a fitted model stop with an error.
#'
#' @name blimp_failed
#' @aliases blimp_failed-class
#'
#' @slot call The function call that created the object
#' @slot syntax The blimp_syntax object used to run the model
#' @slot output The blimp_out object containing raw output text, including Blimp's error
#' @slot error Character vector with the lines of Blimp's error message. Empty if Blimp
#'   stopped without reporting one
#' @slot exitcode The exit code returned by Blimp
#'
#' @seealso [`rblimp()`], [`is_failed()`]
#' @export
setClass("blimp_failed", slots = list(
    call = "language", syntax = "blimp_syntax", output = "blimp_out",
    error = "character", exitcode = "numeric"
))

#' Test if a Blimp model did not run
#'
#' @description
#' Tests if an object returned by [`rblimp()`] is a [`blimp_failed`] object. That is what
#' [`rblimp()`] returns, with a warning, when Blimp reports an error or stops before writing
#' its results.
#'
#' @param x an object returned by [`rblimp()`], [`rblimp_fcs()`], or [`by_group()`]
#' @returns `TRUE` if Blimp did not fit the model and `FALSE` otherwise. For the result of
#' [`by_group()`], a named logical vector with one value for each group.
#' @seealso [`blimp_failed`], [`rblimp()`]
#' @examplesIf has_blimp()
#' # Generate Data
#' mydata <- rblimp_sim(
#'     c(
#'         'x ~ normal(0, 1)',
#'         'y ~ normal(0, 1)'
#'     ),
#'     n = 100,
#'     seed = 10972
#' )
#'
#' # `z` is not in the data, so Blimp reports an error
#' model <- suppressWarnings(rblimp(
#'     'y ~ z',
#'     mydata,
#'     seed = 3927,
#'     burn = 1000,
#'     iter = 1000
#' ))
#'
#' # Test if the model did not run
#' is_failed(model)
#' @export
is_failed <- function(x) {
    if (inherits(x, "blimp_bygroup")) return(vapply(x, inherits, logical(1), what = "blimp_failed"))
    inherits(x, "blimp_failed")
}

#' Internal function to describe why Blimp did not finish a model
#' Blimp's error message as one line, or a statement that none was reported.
#' @noRd
blimp_failed_reason <- function(error, exitcode) {
    if (length(error) > 0) return(paste(trimws(sub("^ERROR:", "", error)), collapse = " "))
    if (isTRUE(exitcode == 1)) return("Blimp exited with an error, but its message was not captured.")
    paste0("Blimp stopped before finishing and reported no error (exit status ", exitcode, ").")
}

#' Internal function to create a `blimp_failed` and warn with Blimp's error
#' @noRd
blimp_failure <- function(call, syntax, output) {
    exitcode <- suppressWarnings(as.numeric(attr(output, "exitcode")))
    if (length(exitcode) != 1) exitcode <- NA_real_
    error <- blimp_error_block(output)
    reason <- blimp_failed_reason(error, exitcode)
    cli::cli_warn(c(
        if (length(error) > 0) "Blimp reported an error, so the model was not fitted." else "Blimp did not fit the model.",
        "x" = "{reason}",
        "i" = "The returned object holds Blimp's output and the syntax. Print it to see them."
    ), class = "blimp_failed_warning", call = NULL)
    new("blimp_failed", call = call, syntax = syntax, output = output, error = error, exitcode = exitcode)
}

#' Show method for blimp_failed
#' @param object A `blimp_failed` object
#' @return No return value, called for the side effect of printing Blimp's
#'   error to the console.
#' @export
setMethod(
    "show", "blimp_failed",
    function(object) {
        cli::cli_h1("Blimp did not fit this model")
        if (length(object@error) > 0) {
            cat(object@error, sep = "\n")
        } else {
            cat(blimp_failed_reason(object@error, object@exitcode), "\n")
        }
        cat("\n")
        cli::cli_alert_info("Use {.code output()} on this object to see Blimp's full output.")
        cli::cli_alert_info("Use the {.code @syntax} slot to see the input given to Blimp.")
    }
)

#' Summary method for blimp_failed
#' @param object A `blimp_failed` object
#' @param ... Additional arguments (unused)
#' @return The `blimp_failed` object (invisibly). Called for the side effect of
#'   printing Blimp's error to the console.
#' @export
setMethod(
    "summary", "blimp_failed",
    function(object, ...) {
        show(object)
        invisible(object)
    }
)

#' Convert blimp_obj to data.frame
#' @param x A `blimp_obj` object
#' @param row.names NULL or a character vector giving row names
#' @param optional Logical. If TRUE, setting row names is optional
#' @param ... Additional arguments passed to as.data.frame
#' @return A `data.frame` containing the MCMC iterations from the model.
#' @export
setMethod(
    "as.data.frame", "blimp_obj",
    function(x, row.names = NULL, optional = FALSE, ...) {
        return(as.data.frame(x@iterations, row.names = NULL, optional = FALSE, ...))
    }
)

#' Convert blimp_obj to matrix
#' @param x A `blimp_obj` object
#' @param ... Additional arguments (unused)
#' @return A numeric matrix containing the MCMC iterations from the model.
#' @export
setMethod(
    "as.matrix", "blimp_obj",
    function(x, ...) {
        return(as.matrix(x@iterations))
    }
)

#' Round and column-format a numeric estimates matrix for aligned display.
#' @description Shared by the `summary` method and `print.blimp_std` so the two
#'   stay consistent. `apply(2, format, ...)` aligns decimals within each column.
#' @param est A numeric estimates matrix.
#' @param digits Number of decimal places to round to.
#' @return A character matrix of formatted values with `est`'s dimnames.
#' @noRd
format_estimates <- function(est, digits) {
    vals <- est |>
        round(digits = digits) |>
        apply(2, format, width = max(nchar(colnames(est)), 4 + digits))
    if (is.null(dim(vals))) dim(vals) <- c(1, length(vals))  # 1-row guard
    dimnames(vals) <- dimnames(est)
    vals
}

#' Summary method for blimp_obj
#'
#' @description
#' Provides formatted summary output for blimp_obj, optionally allowing
#' selection by variable name or block. Offers cleaner presentation than the
#' raw estimates matrix.
#'
#' @param object A [`blimp_obj`] object containing model results.
#' @param selector Optional character string specifying the variable name or block to extract.
#'   If missing, shows all estimates. Can be a variable name (e.g., "y1") or a block name (e.g., "between").
#' @param digits Integer specifying the number of decimal places for rounding. Default is 3.
#' @param ... Additional arguments (for S4 method compatibility).
#'
#' @return
#' If selector is provided: invisibly returns a matrix or list of estimates for the selected variable/block.
#' If no selector: returns the full estimates matrix with improved formatting.
#'
#' @export
setMethod(
    "summary", "blimp_obj",
    function(object, selector, digits = 3, ...) {

        # Extract parameter width from ellipsis (used for alignment in multivariate models)
        passed_par_width <- list(...)$.par_width

        # If no selector provided, show formatted output for all variables
        if (missing(selector)) {
            # Get model attributes for processing all variables
            oname <- attr(object@iterations, "outcome_name")
            if (is.null(oname)) {
                # Fallback to basic output if no outcome names
                niter <- nrow(object@iterations)
                nchain <- length(object@burn)
                cli::cli_h1('Model Summary')
                cli::cli_alert_info("Model fitted with {niter} iterations using {nchain} chains.")
                if (any(colnames(object@estimates) == "Estimate")) {
                    cli::cli_alert_info("Estimate column based on posterior median.")
                }
                cli::cli_h1('')
                return(object@estimates)
            }

            # Show formatted output for all unique variables
            # Include single variables and multivariate models, but exclude blocks
            all_variables <- unique(tolower(oname))

            # Get block information for filtering
            block_info <- attr(object@iterations, "block")
            if (!is.null(block_info)) {
                unique_variables <- all_variables[!all_variables %in% tolower(block_info)]
            } else {
                unique_variables <- all_variables
            }

            # Print header
            niter <- nrow(object@iterations)
            nchain <- length(object@burn)
            cli::cli_h1('Model Summary')
            cli::cli_alert_info("Model fitted with {niter} iterations using {nchain} chains.")
            if (any(colnames(object@estimates) == "Estimate")) {
                cli::cli_alert_info("Estimate column based on posterior median.")
            }
            cat("\n")

            # Process each variable with dividers
            result_list <- vector("list", length(unique_variables))
            names(result_list) <- unique_variables

            # Calculate maximum parameter name width for consistent alignment
            max_par_width <- if (!is.null(passed_par_width)) {
                passed_par_width  # Use passed width if available (from parent call)
            } else {
                calculate_max_par_width(object, unique_variables)  # Calculate for all variables
            }

            for (i in seq_along(unique_variables)) {
                var_name <- unique_variables[i]

                # Add newline between variables (except before first)
                if (i > 1) {
                    cat("\n")
                }

                # Get estimates for this variable
                result_list[[i]] <- summary(object, var_name, digits = digits, .header_level = 2, .par_width = max_par_width)
            }

            # Append conditional (simple) effects from the SIMPLE command, if any.
            if (NROW(object@simple) > 0) {
                ce <- conditional_effects_table(object, ci = 0.95)
                if (length(ce) > 0) {
                    cat("\n")
                    render_conditional_effects(ce, digits)
                }
            }

            cli::cli_h1('')
            return(invisible(result_list))
        }

        # Input validation for selector
        if (length(selector) != 1) {
            throw_error("Argument {.arg selector} must be a single character string.")
        }

        if (!is.character(selector)) {
            throw_error("Argument {.arg selector} must be a character string.")
        }

        if (!is.numeric(digits) || length(digits) != 1 || digits < 0) {
            throw_error("Argument {.arg digits} must be a non-negative integer.")
        }

        # Extract header level from ellipsis (controls header hierarchy)
        header_level <- list(...)$.header_level %||% 1

        # Extract model attributes
        oname <- attr(object@iterations, "outcome_name")
        if (is.null(oname)) {
            throw_error("Model object does not contain outcome name information.")
        }
        oname <- tolower(oname)

        ptype <- attr(object@iterations, "parameter_type")
        if (is.null(ptype)) {
            throw_error("Model object does not contain parameter type information.")
        }

        block <- attr(object@iterations, "block")
        if (is.null(block)) {
            throw_error("Model object does not contain block information.")
        }
        block <- tolower(block)

        # Check if requesting block FIRST (before variable check)
        if (selector %in% block) {
            cli::cli_h1('Estimates Summary for {selector} block')

            # Get unique outcome names in this block
            unique_outcomes <- unique(oname[block %in% selector])

            if (length(unique_outcomes) == 0) {
                throw_error("No variables found in block {.val {selector}}.")
            }

            # Create named list and process each outcome
            result <- stats::setNames(vector("list", length(unique_outcomes)), unique_outcomes)
            for (i in seq_along(unique_outcomes)) {

                # Calculate maximum parameter name width for consistent alignment across block outcomes
                max_par_width <- if (!is.null(passed_par_width)) {
                    passed_par_width  # Use passed width if available
                } else {
                    calculate_max_par_width(object, unique_outcomes)  # Calculate for block outcomes
                }

                outcome <- unique_outcomes[i]

                # Add newline between variables (except before first)
                if (i > 1) {
                    cat("\n")
                }

                result[[outcome]] <- summary(object, outcome, digits = digits, .header_level = 2, .par_width = max_par_width)
            }

            cli::cli_h1('')
            return(invisible(result))
        }

        # Process as variable name
        variable <- tolower(selector)

        # Get parameter selection for the main variable
        sel <- which(oname == variable)

        # Check for associated correlation models early
        correlation_models <- unique(oname[outcome_includes(oname, variable) &
                                          grepl(" ", oname) & oname != variable])

        # If we have correlation models and this is a direct call, handle specially
        if (length(correlation_models) > 0 && header_level == 1) {
            # Calculate max parameter name width across all related models
            all_models <- c(variable, correlation_models)

            # Calculate maximum parameter name width across all related models for consistent alignment
            max_par_width <- if (!is.null(passed_par_width)) {
                passed_par_width  # Use passed width if available
            } else {
                calculate_max_par_width(object, all_models)  # Calculate for main + correlation models
            }

            # Print main header with info once
            cli::cli_h1('Estimates Summary for {selector}')
            niter <- nrow(object@iterations)
            nchain <- length(object@burn)
            cli::cli_alert_info("Summaries based on {niter} iterations using {nchain} chains.")
            if (any(colnames(object@estimates) == "Estimate")) {
                cli::cli_alert_info("Estimate column based on posterior median.")
            }

            # Create result list
            result_list <- list()

            # Process main variable with level 2 header and shared parameter width
            if (length(sel) > 0) {
                result_list[[variable]] <- summary(object, selector, digits = digits, .header_level = 2, .par_width = max_par_width)
            }

            # Process correlation models with level 2 headers and shared parameter width
            for (corr_model in correlation_models) {
                cat("\n")
                result_list[[corr_model]] <- summary(object, corr_model, digits = digits, .header_level = 2, .par_width = max_par_width)
            }

            cli::cli_h1('')
            return(invisible(result_list))
        }

        if (length(sel) == 0) {
            available_vars <- unique(oname)
            available_blocks <- unique(block)
            available_vars <- available_vars[available_vars != '#parameter']
            throw_error(c(
                "Variable {.val {selector}} not found in model.",
                "i" = "Available variables: {.val {available_vars}}",
                "i" = "Available blocks: {.val {available_blocks}}"
            ))
        }

        # Subset estimates
        est <- object@estimates[sel, , drop = FALSE]

        # Clean up row names
        rownames(est) <- gsub(paste0(variable, ' '), '   ', rownames(est))
        rownames(est) <- gsub(' ~', '', rownames(est))
        rownames(est) <- gsub(' R2:', '', rownames(est))
        rownames(est) <- gsub('\\(standardized\\)', '', rownames(est))
        rownames(est) <- gsub('residual variance', 'Residual Var.', rownames(est))
        rownames(est) <- gsub('residual SD', 'Residual SD', rownames(est))

        # Add extra prefix spacing for correlation/covariance models to align with main variables
        # This ensures "Cov( x, z )" aligns with "   Intercept" from main models
        if (any(grepl("^(Cov|Cor)\\(", rownames(est)))) {
            rownames(est) <- paste0("   ", rownames(est))
        }

        # Determine parameter name width for consistent alignment
        # Use shared width in multivariate models, otherwise calculate locally
        if (!is.null(passed_par_width)) {
            nw <- passed_par_width  # Use shared width from multivariate calculation
        } else {
            nw <- max(nchar(rownames(est)))  # Calculate width for this model only
        }

        # Use paste0 to append spaces to row names until they match max width
        rname <- sapply(rownames(est), function(name) {
            current_length <- nchar(name)
            if (current_length < nw) {
                paste0(name, strrep(" ", nw - current_length))
            } else {
                name
            }
        }, USE.NAMES = FALSE)

        # Format values (shared recipe; see format_estimates)
        values <- format_estimates(est, digits)

        # Update selector name
        sel_name <- if (selector == '#_parameter') "Parameters" else selector

        # Print output header
        if (header_level == 1) {
            cli::cli_h1('Estimates Summary for {sel_name}')

            # Only show iteration/chain info for direct calls (level 1 headers)
            niter <- nrow(object@iterations)
            nchain <- length(object@burn)
            cli::cli_alert_info("Summaries based on {niter} iterations using {nchain} chains.")

            # Check if Estimate column is used
            if (any(colnames(est) == "Estimate")) {
                cli::cli_alert_info("Estimate column based on posterior median.")
            }
        } else {
            cli::cli_h2('Estimates Summary for {sel_name}')
        }

        # Print column headers
        cat("\n")
        cname <- colnames(object@estimates)

        # Format column names to align with values
        cname_formatted <- sapply(seq_along(cname), function(i) {
            format(
                cname[i],
                width = max(nchar(values[, i])),
                justify = 'right'
            )
        })

        # Print header row - use the actual row width (nw) not max(nchar(rname))
        cat(c(strrep(' ', nw), cname_formatted), fill = TRUE)

        # Print estimates by parameter type
        for (param_level in levels(ptype[sel])) {
            param_indices <- which(ptype[sel] == param_level)
            if (length(param_indices) > 0) {
                # Handle parameters
                if (param_level != 'Other' | selector != '#_parameter') {
                    cli::cli_h3(paste0(param_level, ':'))
                }
                for (j in param_indices) {
                    cat(paste0(rname[j], ' '))
                    cat(values[j, , drop = FALSE], fill = TRUE)
                }
            }
        }

        # End with empty header only for direct calls (not recursive calls)
        if (header_level == 1) {
            cli::cli_h1('')
        }

        # Return subset of estimates invisibly
        invisible(nw)
    }
)


#' Show method for blimp_obj
#' @param object A `blimp_obj` object
#' @return No return value, called for the side effect of printing the
#'   model estimates to the console.
#' @export
setMethod(
    "show", "blimp_obj",
    function(object) {
        print(object@estimates, max = length(object@estimates))
    }
)

#' Internal validate `blimp_obj`
#' Stops when given a `blimp_failed`, because a model Blimp did not finish has no results.
#' @noRd
is_blimp_obj <- function(x) {
    if (inherits(x, 'blimp_failed')) throw_error(c(
        "Blimp did not finish this model, so it has no results.",
        "i" = "Print the object to see Blimp's error."
    ))
    inherits(x, 'blimp_obj')
}

#' Internal validate `blimp_out`
#' @noRd
is_blimp_out <- function(x) {
    inherits(x, 'blimp_out')
}

#' Extract output from blimp_obj
#'
#' @description
#' Extracts the raw Blimp output text from a blimp_obj. For a model that did not
#' run ([`blimp_failed`]) the output includes Blimp's error.
#'
#' @param object A `blimp_obj` or `blimp_failed` object
#' @return A `blimp_out` object containing the raw Blimp output text
#' @export
output <- function(object) {
    if (inherits(object, "blimp_failed")) return(object@output)
    if (!is_blimp_obj(object)) throw_error(
        "Object is not a {.cls blimp_obj}."
    )
    object@output
}

#' Extract Potential Scale Reduction (PSR) output
#'
#' @description
#' Extracts the PSR convergence diagnostic section from Blimp output.
#'
#' @param object A `blimp_obj` or `blimp_out` object
#' @return A `blimp_out` object containing PSR output
#' @export
psr <- function(object) {
    if (is_blimp_obj(object)) output <- output(object)
    else if (is_blimp_out(object)) output <- object
    else throw_error(
        "Object is not a {.cls blimp_obj} or {.cls blimp_out}."
    )
    if (length(output) == 1) throw_error(c(
        "Output was not saved",
        "i" = "Set {.arg print = FALSE}.")
    )
    strt <- which(output %in% "BURN-IN POTENTIAL SCALE REDUCTION (PSR) OUTPUT:")
    stop <- which(output %in% "DATA INFORMATION:")
    if (length(strt) == 0) throw_error("Could not find PSR. Make sure it was requested.")
    if (length(stop) == 0) {
        stop <- which(output %in% "ANALYSIS MODEL ESTIMATES:")
    }
    if (length(stop) == 0) {
        stop <- which(output %in% "COVARIATE MODEL ESTIMATES:")
    }
    if (length(stop) == 0) throw_error("Could not find end of PSR.")
    if (strt >= stop) throw_error("Could not parse PSR.")
    return(output[strt:stop - 1])
}


#' Extract algorithmic options from Blimp output
#'
#' @description
#' Extracts the algorithmic options section from Blimp output.
#'
#' @param object A `blimp_obj` or `blimp_out` object
#' @return A `blimp_out` object containing algorithmic options
#' @export
algorithm <- function(object) {
    if (is_blimp_obj(object)) output <- output(object)
    else if (is_blimp_out(object)) output <- object
    else throw_error(
        "Object is not a {.cls blimp_obj} or {.cls blimp_out}."
    )
    if (length(output) == 1) throw_error(c(
        "Output was not saved",
        "i" = "Set {.arg print = FALSE}.")
    )
    strt <- which(output %in% "ALGORITHMIC OPTIONS SPECIFIED:")
    stop <- which(output %in% "BURN-IN POTENTIAL SCALE REDUCTION (PSR) OUTPUT:")
    if (length(strt) == 0) throw_error("Could not find Algorithm options.")
    if (length(stop) == 0) throw_error("Could not find end of Algorithm options.")
    if (strt >= stop) throw_error("Could not parse Algorithm options.")
    return(output[strt:stop - 1])
}

#' Extract data information from Blimp output
#'
#' @description
#' Extracts the data information section from Blimp output.
#'
#' @param object A `blimp_obj` or `blimp_out` object
#' @return A `blimp_out` object containing data information
#' @export
datainfo <- function(object) {
    if (is_blimp_obj(object)) output <- output(object)
    else if (is_blimp_out(object)) output <- object
    else throw_error(
        "Object is not a {.cls blimp_obj} or {.cls blimp_out}."
    )
    if (length(output) == 1) throw_error(c(
        "Output was not saved",
        "i" = "Set {.arg print = FALSE}.")
    )
    strt <- which(output %in% "DATA INFORMATION:")
    stop <- which(output %in% "MODEL INFORMATION:")
    if (length(strt) == 0) throw_error("Could not find Data Information.")
    if (length(stop) == 0) throw_error("Could not find end of Data Information.")
    if (strt >= stop) throw_error("Could not parse Data Information.")
    return(output[strt:stop - 1])
}

#' Extract model information from Blimp output
#'
#' @description
#' Extracts the model information section from Blimp output.
#'
#' @param object A `blimp_obj` or `blimp_out` object
#' @return A `blimp_out` object containing model information
#' @export
modelinfo <- function(object) {
    if (is_blimp_obj(object)) output <- output(object)
    else if (is_blimp_out(object)) output <- object
    else throw_error(
        "Object is not a {.cls blimp_obj} or {.cls blimp_out}."
    )
    if (length(output) == 1) throw_error(c(
        "Output was not saved",
        "i" = "Set {.arg print = FALSE}.")
    )
    strt <- which(output %in% "MODEL INFORMATION:")
    stop <- which((output %in% " WARNING MESSAGES:") | (output %in% "WARNING MESSAGES:"))
    if (length(strt) == 0) throw_error("Could not find Model Information.")
    if (length(stop) == 0) throw_error("Could not find end of Model Information.")
    if (strt >= stop) throw_error("Could not parse Model Information.")
    return(output[strt:stop - 1])
}

#' Extract model fit from Blimp output
#'
#' @description
#' Extracts the model fit section from Blimp output.
#'
#' @param object A `blimp_obj` or `blimp_out` object
#' @return A `blimp_out` object containing model fit information
#' @export
modelfit <- function(object) {
    if (is_blimp_obj(object)) output <- output(object)
    else if (is_blimp_out(object)) output <- object
    else throw_error(
        "Object is not a {.cls blimp_obj} or {.cls blimp_out}."
    )
    if (length(output) == 1) throw_error(c(
        "Output was not saved",
        "i" = "Set {.arg print = FALSE}.")
    )
    strt <- which(output %in% "MODEL FIT:")
    stop <- which(output %in% "OUTCOME MODEL ESTIMATES:")
    if (length(strt) == 0) throw_error("Could not find MODEL FIT")
    if (length(stop) == 0) stop <- length(output)
    if (strt >= stop) throw_error("Could not parse MODEL FIT")
    return(output[strt:stop - 1])
}

#' Extract model estimates from Blimp output
#'
#' @description
#' Extracts the model estimates section from Blimp output.
#'
#' @param object A `blimp_obj` or `blimp_out` object
#' @return A `blimp_out` object containing model estimates
#' @export
estimates <- function(object) {
    if (is_blimp_obj(object)) output <- output(object)
    else if (is_blimp_out(object)) output <- object
    else throw_error(
        "Object is not a {.cls blimp_obj} or {.cls blimp_out}."
    )
    if (length(output) == 1) throw_error(c(
        "Output was not saved",
        "i" = "Set {.arg print = FALSE}.")
    )
    strt <- which(output %in% "OUTCOME MODEL ESTIMATES:")
    if (length(strt) == 0) strt <- which(output %in% "PREDICTOR MODEL ESTIMATES:")
    if (length(strt) == 0) throw_error("Could not find Analysis model.")
    stop <- which(output %in% "VARIABLE ORDER IN IMPUTED DATA:")
    if (length(stop) == 0) {
        stop <- which(output %in% "VARIABLE ORDER IN IMPUTED DATA:")
    }
    if (length(stop) == 0) stop <- length(output)
    if (strt >= stop) throw_error("Could not parse Analysis Model output.")
    return(output[strt:stop - 1])
}

#' Extract standardized solutions from Blimp
#'
#' @description
#' Extracts the standardized parameter estimates (and standardized
#' correlations) from a fitted Blimp model.
#'
#' @param object A `blimp_obj` object
#' @return A [`base::matrix`] of class `blimp_std` containing the standardized
#'   solutions. The matrix retains full precision for computation; see
#'   [print.blimp_std()] for its rounded, aligned display.
#' @seealso [print.blimp_std()]
#' @export
standardized <- function(object) {
    if (!is_blimp_obj(object)) throw_error(
        "Object is not a {.cls blimp_obj}."
    )
    ptype <- attr(object@iterations, 'parameter_type')
    pname <- rownames(object@estimates)
    sel <- c(
        which(ptype == 'Standardized'),
        which(ptype == 'Var/Cov/Cor' & startsWith(pname, 'Cor('))
    )
    m <- object@estimates[sel, , drop = FALSE]
    class(m) <- c("blimp_std", "matrix", "array")
    return(m)
}

#' Print standardized solutions
#'
#' @description
#' Prints the standardized solutions matrix returned by [standardized()] as an
#' aligned table, rounded for readability. The underlying object retains full
#' precision; only the displayed values are rounded.
#'
#' @param x A `blimp_std` object, as returned by [standardized()].
#' @param digits Integer specifying the number of decimal places to display.
#'   Default is 3.
#' @param ... Additional arguments passed to [print()].
#' @return The `blimp_std` object `x` (invisibly). Called for its side effect of
#'   printing the rounded, aligned table to the console.
#' @export
print.blimp_std <- function(x, digits = 3, ...) {
    # right = TRUE so column headers right-align over the right-aligned values
    print(noquote(format_estimates(unclass(x), digits)), right = TRUE, ...)
    invisible(x)
}

#' Residuals scores from `blimp_obj`
#' @param object A `blimp_obj` object
#' @param ... Additional arguments (unused)
#' @return A list of data frames, one per imputation, each containing the
#'   residual columns from the model. In a multilevel model these include the
#'   random intercept (`y[id]`) and random slope (`y$x[id]`) residuals.
#' @export
setMethod(
    "residuals", "blimp_obj",
    function(object, ...) {
        if (length(object@imputations) == 0) return(list())
        # Level-2 residuals (`y[id]`, `y$x[id]`) are named as Blimp saves them
        outcomes <- diag_outcomes(object)
        level2 <- names(outcomes)[vapply(outcomes, \(o) o$level == 2L, TRUE)]
        lapply(object@imputations, \(x) {
            x[, endsWith(names(x), ".residual") | names(x) %in% level2, drop = FALSE]
        })
    }
)

#' Residuals scores from `blimp_obj`
#' @param object A `blimp_obj` object
#' @param ... Additional arguments passed to residuals
#' @return A list of data frames, one per imputation, each containing the
#'   residual columns from the model. In a multilevel model these include the
#'   random intercept (`y[id]`) and random slope (`y$x[id]`) residuals.
#' @export
setMethod(
    "resid", "blimp_obj",
    function(object, ...) {
        residuals(object, ...)
    }
)

#' Predicted scores from `blimp_obj`
#' @param object A `blimp_obj` object
#' @param ... Additional arguments (unused)
#' @return A list of data frames, one per imputation, each containing the
#'   predicted values and probability columns from the model.
#' @export
setMethod(
    "predict", "blimp_obj",
    function(object, ...) {
        lapply(object@imputations, \(x) {
            x[, endsWith(names(x), ".predicted") |
                  endsWith(names(x), ".probability"), drop = FALSE]
        })
    }
)

#' Internal function to obtain Blimp's influence values from a `blimp_obj`
#' @noRd
get_influence <- function(object) {
    inf <- attr(object@average_imp, "influence")
    if (is.null(inf)) throw_error(c(
        "{.arg model} does not contain influence values.",
        "i" = "Values are only computed for single-level continuous and ordinal probit outcomes.",
        "i" = "They require Blimp {influence_min_version} or later."
    ))
    inf
}

#' Influence values from `blimp_obj`
#' @param model A `blimp_obj` object
#' @param ... Additional arguments (unused)
#' @return A data frame with one row per case and three columns per eligible outcome:
#'   `<dv>.leverage` (posterior-averaged leverage), `<dv>.cooks` (Cook's distance),
#'   and `<dv>.variance` (posterior-averaged residual variance).
#' @details
#' Values are computed by Blimp and averaged over every post burn-in iteration.
#' Only single-level continuous and ordinal probit outcomes are included.
#' @importFrom stats influence
#' @export
setMethod(
    "influence", "blimp_obj",
    function(model, ...) {
        get_influence(model)
    }
)

#' Cook's distance from `blimp_obj`
#' @param model A `blimp_obj` object
#' @param ... Additional arguments (unused)
#' @return A data frame with one row per case and a `<dv>.cooks` column for each eligible outcome.
#' @details
#' Values are computed by Blimp and averaged over every post burn-in iteration.
#' Only single-level continuous and ordinal probit outcomes are included.
#' @importFrom stats cooks.distance
#' @export
setMethod(
    "cooks.distance", "blimp_obj",
    function(model, ...) {
        inf <- get_influence(model)
        inf[, endsWith(names(inf), ".cooks"), drop = FALSE]
    }
)


#' Coerces a [`blimp_obj`] or `blimp_bygroup` to a `mitml.list`
#' @param object [`blimp_obj`] or `blimp_bygroup` object
#' @return A list of class `"mitml.list"` containing the imputed data sets,
#'   suitable for use with functions from the 'mitml' package.
#' @export
as.mitml <- function(object) {
    if (object |> inherits("blimp_bygroup")) {
        # Create un_split function
        un_split <- function (value, f, drop = FALSE) {
            x <- matrix(nrow = NROW(f), ncol = NCOL(value[[1L]])) |> data.frame()
            names(x) <- names(value[[1L]])
            split(x, f, drop = drop) <- value
            x
        }
        # Stop if Blimp did not finish a group
        failed <- names(object)[vapply(object, inherits, logical(1), what = "blimp_failed")]
        if (length(failed) > 0) throw_error(c(
            "Blimp did not finish the model for {cli::qty(length(failed))}group{?s} {.val {failed}}.",
            "i" = "Print {cli::qty(length(failed))}{?that element/those elements} of the object to see Blimp's error."
        ))
        # Run on each imputation
        o <- lapply(seq_len(attr(object, "nimps")), \(i) {
            lapply(object, \(x) x@imputations[[i]]) |> un_split(attr(object, "group"))
        })
    } else if (!is_blimp_obj(object)) {
        throw_error("Object is not a {.cls blimp_obj}.")
    } else {
        o <- object@imputations
    }
    if (length(o) == 0) throw_error("No imputations were requested.")
    class(o) <- c("mitml.list", "list")
    return(o)
}


#' Fit Model across imputations with `mitml` package
#' @param data A `blimp_obj` object
#' @param expr An expression to evaluate on each imputation
#' @param ... Additional arguments (unused)
#' @return A list of class `"mitml.result"` containing the results of
#'   evaluating `expr` on each imputed data set.
#' @export
setMethod(
    "with", "blimp_obj",
    function(data, expr, ...) {
        expr <- substitute(expr)
        pf <- parent.frame()
        out <- lapply(data@imputations, eval, expr = expr, enclos = pf)
        class(out) <- c("mitml.result", "list")
        return(out)
    }
)


## Write blimp files
#' A function to write out blimp input and output from a model
#' @param object A [`blimp_obj`].
#' @param folder a location to a folder to write input and output
#' @return No return value, called for its side effect of writing 'Blimp'
#'   input and output files to disk.
#' @examplesIf has_blimp()
#' # Generate Data with `rblimp_sim`
#' mydata <- rblimp_sim(
#'     c(
#'         'f ~ normal(0, 1)',
#'         'x1:x5 ~ normal(f, 1)',
#'         'y ~ normal(10 + 0.3*f, 1 - .3^2)'
#'      ),
#'      n = 500,
#'      seed = 19723,
#'      variables = c('y', 'x1:x5')
#' )
#'
#' # Fit SEM Model
#' model <- rblimp(
#'     list(
#'         structure = 'y ~ f',
#'         measurement = 'f -> x1:x5'
#'     ),
#'     mydata,
#'     seed = 3927,
#'     latent = ~ f
#' )
#'
#' # Write out input and output
#' \dontrun{
#' write.blimp(model, "folder_location")
#' }
#' @export
setGeneric("write.blimp", function(object, folder = "") {
    throw_error("Does not work with class {.cls {class(object)}}")
})

#' @describeIn write.blimp Write blimp_syntax to file
setMethod("write.blimp", "blimp_syntax",
    function(object, folder = "") {
        fileConn <- base::file(file.path(folder))
        writeLines(as.character(object), fileConn)
        close(fileConn)
    }
)

#' @describeIn write.blimp Write blimp_out to file
setMethod("write.blimp", "blimp_out",
    function(object, folder = "") {
        fileConn <- base::file(file.path(folder))
        writeLines(as.character(object), fileConn)
        close(fileConn)
    }
)

#' @describeIn write.blimp Write blimp_obj files to folder
#' @export
setMethod("write.blimp", "blimp_obj",
    function(object, folder = "") {
        nm <- deparse(substitute(object))
        write.blimp(object@syntax, file.path(folder, paste0(nm, ".imp")))
        write.blimp(object@output, file.path(folder, paste0(nm, ".blimp-out")))
    }
)


#' Return variable names from `blimp_obj` object
#' @param x A `blimp_obj` object
#' @return A character vector of variable names from the average imputation
#'   data.
#' @export
setMethod("names", "blimp_obj",function(x) {names(x@average_imp)})
