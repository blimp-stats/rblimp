## Shared internals for the diagnostic plots
# Copyright Brian Keller 2026, all rights reserved

# Design notes ================================================================
#
# These helpers back `distribution_plot()`, `qq_plot()`, `residual_plot()`,
# `influence_plot()`, `probability_plot()` and the two "check everything"
# functions. Statistical rules shared by all of them:
#
#   * Every quantity is computed WITHIN each imputed data set and then pooled;
#     nothing is computed on an average of the imputations, because averaging an
#     imputed predictor and the residual together induces a spurious association.
#       - point clouds stack all M imputations (alpha scaled by M^(-1/3));
#       - smoothers and binned summaries are fit within each imputation and the
#         M results are averaged;
#       - leverage and Cook's D come from Blimp (`--influence`), averaged
#         over every post burn-in iteration.
#   * One pooled residual scale per outcome: sqrt of the average of the
#     per-imputation residual variances, or the per-case model-implied SD when a
#     variance model is fit.
#   * No uncertainty bands, except the opt-in `se = TRUE` loess bands in
#     `residual_plot()`, pooled with Rubin's rules.
#
# Model information comes from Blimp, never from re-parsing the MODEL syntax:
# outcomes and model-implied quantities from the imputation columns, and each
# outcome's terms from the `<outcome> ~ <term>` rows of `@estimates`. Variable
# types, cluster identifiers, level-2 latents, and centering come from the
# information header of Blimp's output (see `info_lines()`). The syntax is read only
# for the declared type of a variable Blimp's output gives no type for.
#
# Blimp's naming of saved columns:
#   level-1  <dv>.residual  <dv>.predicted  <dv>.probability  <dv>.<k>.probability
#            <dv>.<k>.residual (nominal)  <var>.latent  <var>.yjt  var.<dv>.predicted
#   level-2  <dv>[cluster]      the DV's random-intercept residual
#            <x>.mean[cluster]  a latent group mean
#            <dv>$<x>[cluster]  the DV's random-slope residual for <x>

utils::globalVariables(c(
    "x", "y", "z", "case", "cluster", "rank", "value", "type", "weight",
    "lower", "upper", "theoretical", "sample", "prob", "category", "predictor",
    "x_mean", "resid_mean", "pred_mean", "measure", "label",
    "accent", "density", "fontsize", "pointsize", "linewidth", "family", "slope", "intercept",
    "yintercept", "ymin", "ymax", "status", "imp", "series", "panel"
))

# Fixed design constants ======================================================

# Size of the summary markers (category means) drawn over a point cloud
summary_point_size <- 3
# Point transparency when the theme does not set `blimp.point.alpha`; a stacked
# cloud of M imputations is drawn at this value / M^(1/3)
point_alpha_base <- 0.7
# Width of dashed reference lines (thresholds, cutoffs, Q-Q diagonal) as a fraction
# of the theme's line width; zero lines use the full width
ref_line_ratio <- 0.5
# Width of smooth curves as a multiple of the theme's line width
curve_line_ratio <- 2
# Observed values marked by `scale_imputed()` (while no colour scale is added) are drawn
# this far from the theme's ink toward its paper: grey35 for black on white
observed_ink_mix <- 0.35
# Share of the imputations covered by a case's bar when `bars = TRUE`
bar_level_default <- 0.95
# Loess curves are fit with this span and evaluated at this many of each imputation's own
# x values, evenly spaced in rank from its smallest to its largest
loess_span <- 0.75
loess_grid_size <- 200
# An imputation gets a loess curve only with at least this many cases and distinct x values
loess_min_cases <- 10
loess_min_x_values <- 4
# Binned residuals need at least this many cases; the number of bins is the square root of the cases
binned_min_cases <- 16
# A discrete axis gets a tick at each value when it has at most this many values
max_axis_ticks <- 12

# Model checks ================================================================

#' Internal function to check a model for the diagnostic plots
#' @noRd
check_diagnostic_model <- function(model) {
    if (!is(model, 'blimp_obj')) throw_error(
        "{.arg model} is not a `blimp_obj`"
    )
    if (length(model@imputations) == 0) throw_error(c(
        "{.arg model} does not contain imputations.",
        "i" = "Set {.arg nimps} to a positive number and rerun {.cli rblimp}."
    ))
    invisible(model)
}

#' Internal function to check a single name argument
#' @noRd
check_variable_arg <- function(variable, plural) {
    if (missing(variable) || is.null(variable)) throw_error(c(
        "{.arg variable} is required.",
        "i" = "To plot everything applicable, use {.fn {plural}}."
    ))
    if (!is.character(variable) || length(variable) != 1) throw_error(
        "{.arg variable} must be a single character string"
    )
    invisible(variable)
}

# Model information ===========================================================

#' Internal function to obtain the ordinal, nominal, count, or time variables
#' Predictor types, nominal variables, and the time identifier are those Blimp lists
#' in its information header. Blimp does not list an outcome's type there, so an
#' ordinal outcome (a DROPOUT indicator included) is one with threshold parameters or
#' saved category probabilities (`<dv>.<k>.probability`; a logit outcome has no
#' thresholds) and a count outcome is one with a dispersion parameter. A category code
#' that is not a whole number is saved with six decimals. Blimp gives no type for a
#' predictor it treats as fixed or for a variable outside the model; only for those is
#' the declared type taken from the syntax ([diag_declared_vars()]).
#' @noRd
diag_discrete_vars <- function(model, types = c("ordinal", "nominal", "count", "timeid")) {
    lines <- info_lines(model)
    cols <- names(model@average_imp)
    nominal <- names(info_nominal(lines))
    typed <- paste(c("Complete", "Incomplete"), rep(c("continuous", "ordinal", "nominal"), each = 2))
    untyped <- setdiff(cols, c(nominal, unlist(lapply(typed, \(label) info_names(lines, label)))))
    out <- character(0)
    if ("ordinal" %in% types) {
        has_probabilities <- vapply(cols, \(v) {
            k <- cols[startsWith(cols, paste0(v, ".")) & endsWith(cols, ".probability")]
            k <- substring(k, nchar(v) + 2, nchar(k) - nchar(".probability"))
            any(grepl("^-?[0-9]+(\\.[0-9]{6})?$", k))
        }, logical(1))
        has_thresholds <- vapply(cols, \(v) any(startsWith(rownames(model@estimates), paste0(v, " Threshold "))), logical(1))
        out <- c(
            out, info_names(lines, "Complete ordinal"), info_names(lines, "Incomplete ordinal"),
            setdiff(cols[has_probabilities | has_thresholds], nominal),
            diag_declared_vars(model, "ordinal", untyped)
        )
    }
    if ("nominal" %in% types) out <- c(out, nominal, diag_declared_vars(model, "nominal", untyped))
    if ("count" %in% types) {
        out <- c(
            out, cols[paste(cols, "Variance Dispersion Parameter") %in% rownames(model@estimates)],
            diag_declared_vars(model, "count", untyped)
        )
    }
    if ("timeid" %in% types) out <- c(out, info_names(lines, "Time identifier"))
    unique(out)
}

#' Internal function to obtain which of `among` are named in a type command of the syntax
#' The fallback for variables whose type Blimp's output does not give. It only looks
#' the names in `among` up in the `command` text (`"ordinal"`, `"nominal"`, `"count"`),
#' ignoring case as Blimp does, so it can never return a name that is not in `among`.
#' Ranges are expanded with [expand_range()].
#' @noRd
diag_declared_vars <- function(model, command, among) {
    text <- unlist(strsplit(paste(as.character(model@syntax[[command]]), collapse = "\n"), "\n", fixed = TRUE))
    named <- unlist(strsplit(paste(sub("#.*$", "", text), collapse = " "), "[[:space:];,()|]+"))
    named <- unlist(lapply(named[nzchar(named)], expand_range))
    among[tolower(among) %in% tolower(named)]
}

#' Internal function to expand a `first:last` range of variable names as Blimp does
#' Blimp steps the right-most number that differs between the two names
#' (`dep1:dep7`, `t1x1:t1x3`, `phq9_1:phq9_7`, `x1a:x4a`); the text before and after
#' that number must be the same in both. Anything else is returned unchanged.
#' @noRd
expand_range <- function(name) {
    ends <- strsplit(name, ":", fixed = TRUE)[[1]]
    if (length(ends) != 2 || !all(nzchar(ends))) return(name)
    runs <- gregexpr("[0-9]+", ends)
    numbers <- lapply(regmatches(ends, runs), as.numeric)
    if (!length(numbers[[1]]) || length(numbers[[1]]) != length(numbers[[2]])) return(name)
    differ <- which(numbers[[1]] != numbers[[2]])
    if (!length(differ)) return(name)
    k <- max(differ)
    start <- vapply(runs, \(r) r[k], integer(1))
    width <- vapply(runs, \(r) attr(r, "match.length")[k], integer(1))
    prefix <- substring(ends, 1, start - 1)
    suffix <- substring(ends, start + width)
    first <- numbers[[1]][k]
    last <- numbers[[2]][k]
    if (prefix[1] != prefix[2] || suffix[1] != suffix[2] || first >= last) return(name)
    paste0(prefix[1], seq(first, last), suffix[1])
}

#' Internal function to obtain the cluster identifier(s), level 2 first
#' Returns a vector named by level (`"2"`, `"3"`).
#' @noRd
diag_clusterids <- function(model) {
    lines <- info_lines(model)
    levels <- c("2", "3")
    ids <- lapply(levels, \(k) info_names(lines, paste0("Level-", k, " identifier")))
    stats::setNames(unlist(ids), rep(levels, lengths(ids)))
}

#' Internal function to obtain level-2 latent random effects
#' A latent is level-2 (or level-3) when Blimp lists it as a factor of that level.
#' Returns a named vector latent -> cluster id.
#' @noRd
diag_level2_latents <- function(model) {
    clusterids <- diag_clusterids(model)
    factors <- info_section(info_lines(model), "  FACTORS")
    out <- character(0)
    for (k in names(clusterids)) {
        for (v in info_names(factors, paste0("Level-", k))) out[v] <- clusterids[[k]]
    }
    out
}

#' Internal function to obtain predictors centered at their latent group mean
#' @noRd
diag_groupmean_vars <- function(model) center_vars(model, "groupmean")

# Fitted terms from @estimates ================================================

#' Internal function to map Blimp's outcome label to the base name of its saved columns
#' `yjt(y-6)` and `ln(y)` map to `y`; `var(y)` is the variance submodel of `y`.
#' @noRd
diag_outcome_base <- function(label) {
    first_ident <- function(s) regmatches(s, regexpr("[A-Za-z_][A-Za-z0-9_.]*(\\[[^]]*\\])?", s))
    v <- regmatches(label, regexec("^var\\((.+)\\)$", label))[[1]]
    if (length(v) == 2L) return(list(base = first_ident(v[2]), kind = "variance"))
    inner <- regmatches(label, regexec("^[A-Za-z_][A-Za-z0-9_]*\\((.+)\\)$", label))[[1]]
    if (length(inner) == 2L) return(list(base = first_ident(inner[2]), kind = "mean"))
    list(base = label, kind = "mean")
}

#' Internal function to obtain the fitted terms of every outcome
#' One row per `<outcome> ~ <term>` coefficient of a user-specified model block.
#' Standardized and odds-ratio re-expressions and Blimp's auto-generated
#' predictor models are dropped.
#' @noRd
diag_term_table <- function(model) {
    rn <- rownames(model@estimates)
    empty <- data.frame(base = character(), kind = character(), term = character())
    if (!length(rn)) return(empty)
    block <- attr(model@iterations, "block_name")
    if (is.null(block) || length(block) != length(rn)) block <- rep("model", length(rn))
    m <- regmatches(rn, regexec("^(.+?) ~ (.+)$", rn))
    is_coef <- lengths(m) == 3L
    if (!any(is_coef)) return(empty)
    out <- data.frame(
        outcome = vapply(m[is_coef], `[`, "", 2L),
        term = vapply(m[is_coef], `[`, "", 3L),
        block = block[is_coef]
    )
    out <- out[!startsWith(out$block, "#"), , drop = FALSE]
    out <- out[!grepl(" \\((standardized|odds ratio)\\)$", out$term), , drop = FALSE]
    ob <- lapply(out$outcome, diag_outcome_base)
    out$base <- vapply(ob, `[[`, "", "base")
    out$kind <- vapply(ob, `[[`, "", "kind")
    out[, c("base", "kind", "term")]
}

#' Internal function to parse a term label as an R expression
#' Bracketed names are backticked and Blimp's `ln(` becomes `log(`.
#' @noRd
diag_term_expr <- function(term) {
    s <- gsub("([A-Za-z_][A-Za-z0-9_.]*\\[[^]]*\\])", "`\\1`", term)
    s <- gsub("\\bln\\(", "log(", s)
    tryCatch(parse(text = s, keep.source = FALSE)[[1]], error = \(e) NULL)
}

#' Internal function to list the predicted probability columns
#' Blimp names them after the outcome: `<dv>.<category>.probability` (ordinal),
#' `<dummy code>.probability` (nominal), and `<dv>.missing.probability` (a missingness
#' model). A category that is not a whole number is written with six decimals. A variable
#' in the data can end in `.probability` too, so the exact names are looked up.
#' @noRd
probability_columns <- function(model) {
    data <- model@imputations[[1]]
    ordinal <- unlist(lapply(intersect(diag_discrete_vars(model, "ordinal"), names(data)), \(v) {
        k <- category_values(list(as_codes(data[[v]], column_levels(model, v))))
        paste0(v, ".", ifelse(k == round(k), sprintf("%.0f", k), sprintf("%.6f", k)))
    }))
    outcomes <- attr(model@iterations, "outcome_name")
    outcomes <- c(ordinal, nominal_dummies(model)$name, outcomes[endsWith(outcomes, ".missing")])
    intersect(names(data), paste0(outcomes, ".probability"))
}

#' Internal function to list the columns of quantities the model implies
#' Residuals, latent variables, predicted probabilities, and Yeo-Johnson transformed
#' outcomes. Blimp allows no variable name to end in `.residual` or `.latent`.
#' @noRd
implied_columns <- function(model) {
    cols <- names(model@imputations[[1]])
    outcomes <- unique(attr(model@iterations, "outcome_name"))
    transformed <- vapply(outcomes[startsWith(outcomes, "yjt(")], \(x) diag_outcome_base(x)$base, "")
    cols[endsWith(cols, ".residual") | endsWith(cols, ".latent") |
             cols %in% c(probability_columns(model), paste0(transformed, ".yjt"))]
}

#' Internal function to resolve a variable name from a term to a data column
#' In order: an exact column; a dummy code in `dummies` ([nominal_dummies()], maps to its
#' variable); `<name>.latent`.
#' @noRd
diag_resolve_column <- function(name, data, dummies) {
    if (name %in% names(data)) return(name)
    variable <- dummies$variable[match(name, dummies$name)]
    if (variable %in% names(data)) return(variable)
    lat <- paste0(name, ".latent")
    if (lat %in% names(data)) return(lat)
    NA_character_
}

#' Internal function to obtain the predictors to plot residuals against
#' The distinct variables in an outcome's fitted terms, resolved to data columns,
#' in first-appearance order (`x1*m` gives `x1` and `m`; `ln(x)` gives `x`;
#' `educ.2` gives `educ`). Returns a named character vector: names are the
#' variables as they appear in the terms; values are the columns (NA when a
#' variable has no saved column).
#' @noRd
diag_plot_predictors <- function(model, outcome_bases, data = model@imputations[[1]], exclude = character()) {
    tt <- diag_term_table(model)
    terms <- tt$term[tt$base %in% outcome_bases & tt$kind == "mean"]
    terms <- setdiff(terms, "Intercept")
    vars <- unique(unlist(lapply(terms, \(t) {
        ex <- diag_term_expr(t)
        if (is.null(ex)) t else all.vars(ex)
    }), use.names = FALSE))
    vars <- setdiff(vars, exclude)
    cols <- vapply(vars, diag_resolve_column, "", data = data, dummies = nominal_dummies(model))
    # A nominal dummy (`educ.2`) is named by its parent variable (`educ`)
    is_dummy <- !is.na(cols) & cols != vars & !endsWith(cols, ".latent")
    names(cols)[is_dummy] <- cols[is_dummy]
    keep <- !duplicated(cols) | is.na(cols)
    cols[keep]
}

# Outcomes ====================================================================

#' Internal function to list the outcomes that can be diagnosed
#' Returns a list of outcome descriptions keyed by the name a user passes.
#' @noRd
diag_outcomes <- function(model) {
    cols <- names(model@imputations[[1]])
    ordinal <- diag_discrete_vars(model, "ordinal")
    count <- diag_discrete_vars(model, "count")
    clusterids <- diag_clusterids(model)
    l2_latents <- diag_level2_latents(model)
    out <- list()

    # Level-1 outcomes with <dv>.residual and <dv>.predicted
    bases <- sub("\\.residual$", "", grep("\\.residual$", cols, value = TRUE))
    for (b in bases) {
        if (b %in% names(l2_latents)) next
        if (!paste0(b, ".predicted") %in% cols) next
        type <- if (b %in% ordinal) "ordinal" else if (b %in% count) "count" else "continuous"
        out[[b]] <- list(
            name = b, level = 1L, type = type, residual = paste0(b, ".residual"),
            predicted = paste0(b, ".predicted"), terms = b
        )
    }

    # Nominal outcomes with <dv>.<k>.residual and <dv>.<k>.probability
    dummies <- nominal_dummies(model)
    for (b in unique(dummies$variable)) {
        ks <- sort(as.integer(dummies$category[dummies$variable == b]))
        ks <- ks[paste0(b, ".", ks, ".residual") %in% cols & paste0(b, ".", ks, ".probability") %in% cols]
        if (!length(ks)) next
        out[[b]] <- list(
            name = b, level = 1L, type = "nominal", categories = ks,
            terms = paste0(b, ".", ks)
        )
        # Each non-reference category is also an outcome, named as Blimp names it
        for (k in ks) {
            out[[paste0(b, ".", k)]] <- list(
                name = paste0(b, ".", k), level = 1L, type = "nominal", categories = k,
                terms = paste0(b, ".", k), parent = b, category_of = b
            )
        }
    }

    # A `logit(<dv>)` outcome has a predicted probability, <dv>.1.probability, and no predicted value
    labels <- unique(attr(model@iterations, "outcome_name"))
    for (b in vapply(labels[startsWith(labels, "logit(")], \(x) diag_outcome_base(x)$base, "")) {
        if (!paste0(b, ".1.probability") %in% cols) next
        out[[b]] <- list(name = b, level = 1L, type = "logit", terms = b)
    }

    # Cluster information for level-1 outcomes. A nominal outcome's level-2
    # residuals are named by category (`<dv>.<k>[cluster]`).
    for (b in names(out)) {
        bases <- gsub(".", "\\.", out[[b]]$terms, fixed = TRUE)
        l2 <- grep(paste0("^(", paste(bases, collapse = "|"), ")\\[.+\\]$"), cols, value = TRUE)
        out[[b]]$level2_residuals <- l2
        cl <- intersect(c(sub("^.+\\[(.+)\\]$", "\\1", l2), clusterids), cols)
        out[[b]]$cluster <- if (length(cl)) cl[1] else NA_character_
    }

    # Level-2 random-intercept residuals <dv>[cluster] of a level-1 outcome
    for (b in names(out)) {
        for (v in out[[b]]$level2_residuals) {
            out[[v]] <- list(
                name = v, level = 2L, type = "continuous", residual = v, parent = b,
                parent_type = out[[b]]$type, cluster = sub("^.+\\[(.+)\\]$", "\\1", v),
                terms = out[[b]]$terms
            )
        }
    }

    # Level-2 random-slope residuals <dv>$<predictor>[cluster] of a level-1 outcome
    for (b in names(out)) {
        if (out[[b]]$level != 1L) next
        bases <- gsub(".", "\\.", out[[b]]$terms, fixed = TRUE)
        rx <- paste0("^(", paste(bases, collapse = "|"), ")\\$(.+)\\[(.+)\\]$")
        for (v in grep(rx, cols, value = TRUE)) {
            out[[v]] <- list(
                name = v, level = 2L, type = "continuous", residual = v, parent = b,
                parent_type = out[[b]]$type, cluster = sub(rx, "\\3", v),
                terms = out[[b]]$terms, slope_of = sub(rx, "\\2", v)
            )
        }
    }

    # Level-2 latent random effects (the factors Blimp lists at a cluster level)
    for (v in names(l2_latents)) {
        rc <- paste0(v, ".residual")
        if (!rc %in% cols || !l2_latents[[v]] %in% cols) next
        out[[v]] <- list(
            name = v, level = 2L, type = "continuous", residual = rc,
            predicted = if (paste0(v, ".predicted") %in% cols) paste0(v, ".predicted"),
            parent = v, parent_type = "continuous", cluster = l2_latents[[v]], terms = v
        )
    }
    out
}

#' Internal function to find one outcome or error with the available names
#' @noRd
diag_outcome <- function(model, variable) {
    outcomes <- diag_outcomes(model)
    if (!variable %in% names(outcomes)) {
        if (!length(outcomes)) throw_error(c(
            "{.arg model} has no outcomes with saved residuals.",
            "i" = "Residuals are saved by default; check {.arg add_save} in {.fn rblimp}."
        ))
        throw_error(c(
            "{.val {variable}} is not an outcome with saved residuals.",
            "i" = "Available outcomes: {.val {names(outcomes)}}."
        ))
    }
    outcomes[[variable]]
}

#' Internal function to obtain an outcome's predictors split by level
#' Returns the level-1 (within-cluster) and level-2 (cluster-constant) predictor columns.
#' Level-2 latent random effects are left out unless `latents = TRUE` (residual plots
#' leave them out; predicted probabilities can be plotted against them).
#' @noRd
diag_outcome_predictors <- function(model, outcome, latents = FALSE) {
    d <- model@imputations[[1]]
    exclude <- if (latents) character() else names(diag_level2_latents(model))
    preds <- diag_plot_predictors(model, outcome$terms, d, exclude = exclude)
    missing_cols <- names(preds)[is.na(preds)]
    if (length(missing_cols)) cli::cli_inform(c(
        "!" = "No saved column for {.val {missing_cols}}; not plotted for {.val {outcome$name}}."
    ))
    preds <- preds[!is.na(preds)]
    cl <- outcome$cluster
    if (is.null(cl) || is.na(cl) || !cl %in% names(d)) {
        return(list(level1 = preds, level2 = character(0)))
    }
    is_l2 <- vapply(preds, \(p) is_cluster_constant(d[[p]], d[[cl]]), TRUE)
    # A random slope's predictors are the level-2 variables that interact with its predictor
    if (!is.null(outcome$slope_of)) {
        partners <- vapply(diag_slope_partners(model, outcome), diag_resolve_column, "", data = d, dummies = nominal_dummies(model))
        return(list(level1 = character(0), level2 = preds[is_l2 & preds %in% partners]))
    }
    # Cluster-constant predictors are plotted only against the outcome's level-2
    # residual when it has one, so they never appear twice
    drop_l2 <- outcome$level == 1L && length(outcome$level2_residuals) > 0
    list(level1 = if (drop_l2) preds[!is_l2] else preds, level2 = preds[is_l2])
}

#' Internal function to find the variables that interact with a random slope's predictor
#' The other variables in the parent outcome's product terms that contain the slope's
#' predictor (`x*m` gives `m` for the slope of `x`).
#' @noRd
diag_slope_partners <- function(model, outcome) {
    tt <- diag_term_table(model)
    terms <- tt$term[tt$base %in% outcome$terms & tt$kind == "mean"]
    vars <- lapply(terms, \(t) {
        ex <- diag_term_expr(t)
        if (is.null(ex)) character(0) else all.vars(ex)
    })
    vars <- vars[vapply(vars, \(v) length(v) > 1L && outcome$slope_of %in% v, TRUE)]
    setdiff(unique(unlist(vars, use.names = FALSE)), outcome$slope_of)
}

#' Internal function to check whether a column is constant within every cluster
#' @noRd
is_cluster_constant <- function(x, g) {
    if (!is.numeric(x)) return(FALSE)
    all(vapply(split(x, g), \(v) {
        v <- v[is.finite(v)]
        length(v) == 0L || diff(range(v)) < 1e-8
    }, TRUE))
}

# Pooling =====================================================================

#' Internal function for the pooled residual scale
#' The square root of the average per-imputation residual variance, or the per-case
#' model-implied SD averaged over imputations when a variance model is fit.
#' @noRd
pooled_sigma <- function(imp_list, residual, variance_col = NULL) {
    n <- nrow(imp_list[[1]])
    if (!is.null(variance_col) && variance_col %in% names(imp_list[[1]])) {
        return(sqrt(rowMeans(vapply(imp_list, \(d) exp(d[[variance_col]]), numeric(n)))))
    }
    rep(sqrt(mean(vapply(imp_list, \(d) stats::var(d[[residual]], na.rm = TRUE), 0), na.rm = TRUE)), n)
}

#' Internal function for a point layer whose transparency follows `blimp.point.alpha`
#' When the theme does not set it, a stacked cloud of `n_imps` imputations is drawn
#' at `point_alpha_base` / n_imps^(1/3), and points that are not stacked at
#' `point_alpha_base`. `alpha` replaces that default.
#' @noRd
geom_point_mi <- function(..., n_imps = 1, alpha = point_alpha_base / max(n_imps, 1)^(1 / 3)) {
    themed(
        ggplot2::geom_point(...),
        alpha = list(point.alpha = alpha),
        colour = list(data.color = NULL)
    )
}

# Observed vs imputed outcomes ================================================

#' Internal function to mark each row's plotted value as observed or imputed
#' A residual is observed when the case's outcome was observed. Level-2 outcomes are
#' random effects, which are never observed, so every cluster counts as imputed.
#' @noRd
outcome_status <- function(model, outcome, n) {
    imputed <- if (outcome$level == 2L) {
        rep(TRUE, n)
    } else {
        # A nominal category's missing values are those of its parent variable
        variable <- outcome$category_of %||% outcome$name
        vimp <- if (NROW(model@variance_imp)) model@variance_imp[[variable]]
        if (is.null(vimp)) rep(FALSE, n) else is.finite(vimp) & vimp != 0
    }
    factor(ifelse(imputed, "Imputed", "Observed"), levels = c("Observed", "Imputed"))
}

#' Internal function to tag a layer whose data has a `status` column, for [scale_imputed()]
#' @noRd
status_tag <- function(layer) {
    layer$rblimp_status <- TRUE
    layer
}

#' Internal function to mark a plot as an rblimp diagnostic plot, for [scale_imputed()]
#' @noRd
as_diagnostic_plot <- function(p) {
    p@meta$rblimp <- TRUE
    p
}

#' Internal function to check a `bars` argument
#' Returns the share of imputations a bar covers, or NULL for no bars. `TRUE` is
#' `bar_level_default`; `1` is the full range.
#' @noRd
check_bars <- function(bars) {
    if (is.logical(bars) && length(bars) == 1 && !is.na(bars)) return(if (bars) bar_level_default)
    if (is.numeric(bars) && length(bars) == 1 && !is.na(bars) && bars > 0 && bars <= 1) return(bars)
    throw_error("{.arg bars} must be {.code TRUE}, {.code FALSE}, or a single number in (0, 1].")
}

#' Internal function for the message when requested bars cannot be drawn
#' @noRd
inform_no_bars <- function(why, .envir = parent.frame()) {
    cli::cli_inform(
        c("No bars on this plot; the imputations are shown as points.", "i" = why),
        class = "rblimp_no_bars", .envir = .envir
    )
}

#' Internal function to summarize each case across imputations for bars
#' `df` stacks the imputations with columns `key` (the case), `x`, and `y`. Returns one
#' row per case: its x, the mean y, and the middle `level` share of its y values.
#' @noRd
bar_summary <- function(df, level) {
    p <- (1 - level) / 2
    g <- factor(df$key, levels = unique(df$key))
    out <- data.frame(
        key = levels(g),
        x = as.numeric(tapply(df$x, g, `[`, 1)),
        status = if (!is.null(df$status)) df$status[match(levels(g), df$key)],
        y = as.numeric(tapply(df$y, g, mean)),
        ymin = as.numeric(tapply(df$y, g, stats::quantile, p, names = FALSE)),
        ymax = as.numeric(tapply(df$y, g, stats::quantile, 1 - p, names = FALSE))
    )
    out[is.finite(out$y), , drop = FALSE]
}

#' Internal function for the bar layers: one point per case at its mean and a vertical bar
#' Points are not stacked, so they use the unstacked transparency; bars match the points.
#' @noRd
bar_layers <- function(s, x = "x", y = "y") {
    list(
        status_tag(themed(
            ggplot2::geom_linerange(
                data = s,
                ggplot2::aes(x = .data[[x]], ymin = ymin, ymax = ymax,
                             linewidth = ggplot2::from_theme(linewidth * ref_line_ratio)),
                inherit.aes = FALSE
            ),
            alpha = list(point.alpha = point_alpha_base),
            colour = list(data.color = NULL)
        )),
        status_points(data = s, mapping = ggplot2::aes(x = .data[[x]], y = .data[[y]]), inherit.aes = FALSE)
    )
}

#' Internal function for a point layer that [scale_imputed()] can colour and shape by status
#' @noRd
status_points <- function(..., n_imps = 1) {
    status_tag(geom_point_mi(..., n_imps = n_imps))
}

#' Internal function for summary markers (category means) drawn over a point cloud
#' `shape` is the default marker shape; NULL keeps the theme's point shape.
#' @noRd
summary_points <- function(layer, shape = NULL) {
    themed(layer, size = list(summary.size = summary_point_size), shape = list(summary.shape = shape))
}

#' Internal function for a fit-then-pool loess curve
#' Fits a loess within each imputation and evaluates it at that imputation's own x values,
#' evenly spaced in rank, so no curve is evaluated in a gap where its imputation has no
#' data. The curves are averaged point by point (the k-th point of every curve together),
#' so every imputation counts along the whole curve even when x shifts between imputations.
#' With `se = TRUE`, adds 95% pointwise bands pooled with Rubin's rules. The `n_imps`
#' attribute is the number of imputations averaged.
#' @noRd
pooled_loess <- function(xy_list, se = FALSE) {
    fits <- lapply(xy_list, \(d) {
        d <- d[is.finite(d$x) & is.finite(d$y), ]
        if (nrow(d) < loess_min_cases || length(unique(d$x)) < loess_min_x_values) return(NULL)
        grid <- sort(d$x)[round(seq(1, nrow(d), length.out = loess_grid_size))]
        # An imputation whose loess fails to fit or to evaluate is skipped
        p <- tryCatch(suppressWarnings(stats::predict(
            stats::loess(y ~ x, d, span = loess_span), newdata = data.frame(x = grid), se = se
        )), error = \(e) NULL)
        if (is.null(p)) return(NULL)
        if (se) list(x = grid, fit = p$fit, se = p$se.fit) else list(x = grid, fit = p)
    })
    fits <- Filter(Negate(is.null), fits)
    if (!length(fits)) {
        return(structure(data.frame(x = numeric(0), y = numeric(0), lower = numeric(0), upper = numeric(0)), n_imps = 0L))
    }
    by_point <- \(part) vapply(fits, \(p) p[[part]], numeric(loess_grid_size))
    f <- by_point("fit")
    out <- data.frame(x = rowMeans(by_point("x")), y = rowMeans(f), lower = NA_real_, upper = NA_real_)
    if (se) {
        M <- ncol(f)
        W <- rowMeans(by_point("se")^2)
        B <- if (M > 1) apply(f, 1, stats::var) else 0
        total <- W + B + B / M
        out$lower <- out$y - 1.96 * sqrt(total)
        out$upper <- out$y + 1.96 * sqrt(total)
    }
    # Drops any point where a fit returned NaN
    structure(out[is.finite(out$y), , drop = FALSE], n_imps = length(fits))
}

#' Internal function for pooled bin means of a continuous x
#' About sqrt(n) bins with equal-count edges fixed from the pooled x values; within each
#' imputation the bin means of x and y are taken, then averaged across imputations.
#' Returns a data frame with `x` and `y`, or NULL when there are too few cases or
#' distinct values to bin.
#' @noRd
pooled_bins <- function(xy_list) {
    n_keep <- nrow(xy_list[[1]])
    if (n_keep < binned_min_cases) return(NULL)
    allx <- unlist(lapply(xy_list, \(d) d$x), use.names = FALSE)
    edges <- unique(stats::quantile(allx, probs = seq(0, 1, length.out = max(1L, floor(sqrt(n_keep))) + 1)))
    if (length(edges) < 3) return(NULL)
    per_imp <- lapply(xy_list, \(d) {
        b <- cut(d$x, breaks = edges, include.lowest = TRUE, labels = FALSE)
        data.frame(bin = sort(unique(b)), x = as.numeric(tapply(d$x, b, mean)), y = as.numeric(tapply(d$y, b, mean)))
    })
    all_b <- do.call(rbind, per_imp)
    stats::aggregate(cbind(x, y) ~ bin, data = all_b, FUN = mean)[, c("x", "y")]
}

#' Internal function for the subtitle of a plot with pooled loess curves
#' `curves` is a list of `pooled_loess()` results (NULL entries are ignored). Returns
#' "Averaged over M imputations", with M the number the drawn curves average (a range if
#' they differ), or NULL when no curve is drawn.
#' @noRd
curve_subtitle <- function(curves) {
    n <- unlist(lapply(curves, \(cv) if (NROW(cv)) attr(cv, "n_imps")))
    if (!length(n)) return(NULL)
    count <- if (min(n) == max(n)) min(n) else paste(min(n), "to", max(n))
    paste("Averaged over", count, if (max(n) == 1) "imputation" else "imputations")
}

# Plot pieces =================================================================

#' Internal function for a reference line
#' `yintercept` is a vector, or a data frame with a `yintercept` column and the
#' facet columns, so each panel gets its own lines. A solid line (the zero line)
#' uses the theme's line color and width; dashed lines are grey and thinner, and
#' guide lines lighter still.
#' @noRd
ref_hline <- function(yintercept, dashed = FALSE, guide = FALSE) {
    data <- if (is.data.frame(yintercept)) yintercept else data.frame(yintercept = yintercept)
    ratio <- if (dashed) ref_line_ratio else 1
    themed(
        ggplot2::geom_hline(
            data = data, ggplot2::aes(yintercept = yintercept, linewidth = ggplot2::from_theme(linewidth * ratio)),
            linetype = if (dashed) "dashed" else "solid", inherit.aes = FALSE, show.legend = FALSE
        ),
        colour = if (guide) list(guide.color = "grey70")
                 else list(reference.color = if (dashed) "grey50")
    )
}

#' Internal function for a pooled loess curve layer (and optional bands)
#' @noRd
curve_layers <- function(curve, se = FALSE) {
    if (!nrow(curve)) return(list())
    layers <- list()
    # The band's edges are dashed lines, as in the Johnson-Neyman plots, so the band
    # stays visible over a dense point cloud
    if (se) layers <- c(layers, list(themed(
        ggplot2::geom_ribbon(
            data = curve, ggplot2::aes(x = x, ymin = lower, ymax = upper, fill = ggplot2::from_theme(accent)),
            colour = NA, inherit.aes = FALSE, show.legend = FALSE
        ),
        alpha = list(ribbon.alpha = 0.2)
    )), ggplot2::geom_line(
        data = curve,
        ggplot2::aes(x = x, y = lower, colour = ggplot2::from_theme(accent), linewidth = ggplot2::from_theme(linewidth)),
        linetype = "dashed", inherit.aes = FALSE, na.rm = TRUE, show.legend = FALSE
    ), ggplot2::geom_line(
        data = curve,
        ggplot2::aes(x = x, y = upper, colour = ggplot2::from_theme(accent), linewidth = ggplot2::from_theme(linewidth)),
        linetype = "dashed", inherit.aes = FALSE, na.rm = TRUE, show.legend = FALSE
    ))
    c(layers, list(ggplot2::geom_line(
        data = curve,
        ggplot2::aes(x = x, y = y, colour = ggplot2::from_theme(accent),
                     linewidth = ggplot2::from_theme(linewidth * curve_line_ratio)),
        inherit.aes = FALSE, na.rm = TRUE, show.legend = FALSE
    )))
}

#' Internal function for integer-only axis breaks
#' @noRd
integer_breaks <- function(limits) {
    if (any(!is.finite(limits))) return(numeric(0))
    rng <- ceiling(limits[1]):floor(limits[2])
    if (length(rng) <= max_axis_ticks) return(rng)
    seq(ceiling(limits[1]), floor(limits[2]), by = ceiling(length(rng) / 7))
}

#' Internal function to label the most extreme cases
#' Uses ggrepel when it is installed.
#' @noRd
outlier_labels <- function(df, value_col, threshold, max_labels, two_sided = FALSE) {
    v <- df[[value_col]]
    out <- df[if (two_sided) abs(v) >= abs(threshold) else v >= threshold, , drop = FALSE]
    out <- out[is.finite(out[[value_col]]), , drop = FALSE]
    if (!nrow(out)) return(list())
    key <- if (two_sided) abs(out[[value_col]]) else out[[value_col]]
    out <- out[order(key, decreasing = TRUE)[seq_len(min(nrow(out), max_labels))], , drop = FALSE]
    # Size and font follow the theme
    mapping <- ggplot2::aes(
        x = .data[["case"]], y = .data[[value_col]], label = .data[["label"]],
        size = ggplot2::from_theme(fontsize * 0.8), family = ggplot2::from_theme(family)
    )
    layer <- if (requireNamespace("ggrepel", quietly = TRUE)) {
        ggrepel::geom_text_repel(
            data = out, mapping = mapping, max.overlaps = Inf,
            seed = 42, min.segment.length = 0.2, inherit.aes = FALSE, show.legend = FALSE
        )
    } else {
        ggplot2::geom_text(data = out, mapping = mapping, vjust = -0.7, inherit.aes = FALSE, show.legend = FALSE)
    }
    themed(layer, colour = list(label.color = "black"))
}

#' Internal function for reader-friendly variable labels
#' @noRd
var_label <- function(var, model) {
    if (grepl("\\[.+\\]$", var)) {
        if (grepl("\\$", var)) return(paste(sub("^(.+)\\$(.+)\\[.+\\]$", "\\1 ~ \\2", var), "Random Slope"))
        if (grepl("\\.mean\\[.+\\]$", var)) return(paste(sub("\\.mean\\[.+\\]$", "", var), "Latent Mean"))
        return(paste(sub("\\[.+\\]$", "", var), "Random Intercept"))
    }
    suffix_map <- c(
        residual = "Residual", latent = "Latent Variable",
        probability = "Predicted Probability", yjt = "Yeo-Johnson Transformed"
    )
    suffix <- sub("^.*\\.", "", var)
    if (!suffix %in% names(suffix_map) || !var %in% implied_columns(model)) return(var)
    paste(sub("\\.[^.]*$", "", var), suffix_map[[suffix]])
}

#' Internal function to decide whether a variable is discrete
#' Discrete when `declared` (ORDINAL, NOMINAL, or COUNT in the model), stored as an R
#' factor, or with `max_unique` or fewer distinct finite values. Pass the values of one
#' completed dataset, so the count does not grow with the number of imputations.
#' @noRd
is_discrete <- function(x, declared = FALSE, max_unique) {
    if (declared || is.factor(x) || is.character(x) || is.logical(x)) return(TRUE)
    x <- as_codes(x)
    x <- x[is.finite(x)]
    length(x) > 0L && length(unique(x)) <= max_unique
}

#' Internal function for the numeric codes of a column
#' Factors become their level codes, characters their position in `levels`, and
#' logicals 0/1.
#' @noRd
as_codes <- function(x, levels = NULL) {
    if (is.factor(x)) return(as.numeric(unclass(x)))
    if (is.character(x)) return(as.numeric(match(x, levels %||% sort(unique(x)))))
    if (is.logical(x)) return(as.numeric(x))
    x
}

#' Internal function for the category labels of a factor or character column (else NULL)
#' Character values are sorted across every completed dataset, so codes agree between them.
#' @noRd
column_levels <- function(model, col) {
    x <- model@imputations[[1]][[col]]
    if (is.factor(x)) return(levels(x))
    if (is.character(x)) return(sort(unique(stats::na.omit(unlist(lapply(model@imputations, \(d) d[[col]]), use.names = FALSE)))))
    NULL
}

#' Internal function for the completed datasets as data frames, with categories as codes
#' @noRd
imputation_frames <- function(model) {
    d1 <- model@imputations[[1]]
    conv <- names(d1)[vapply(d1, \(x) is.factor(x) || is.character(x) || is.logical(x), TRUE)]
    lv <- lapply(conv, \(col) column_levels(model, col))
    names(lv) <- conv
    lapply(model@imputations, \(d) {
        d <- as.data.frame(d)
        for (col in conv) d[[col]] <- as_codes(d[[col]], lv[[col]])
        d
    })
}

#' Internal function for the categories of a discrete variable: the values found in every
#' completed dataset in `x_list`. Imputed values between the categories differ across
#' imputations, so they drop out.
#' @noRd
category_values <- function(x_list) {
    sort(unique(Reduce(intersect, lapply(x_list, \(x) x[is.finite(x)]))))
}

#' Internal function for the x scale of a discrete axis
#' Factor labels when there are levels; a tick at each of the `categories` when they are not
#' all whole numbers (and there are at most `max_axis_ticks`); else integer breaks.
#' @noRd
discrete_x_scale <- function(levels = NULL, categories = NULL) {
    if (length(levels)) {
        ggplot2::scale_x_continuous(breaks = seq_along(levels), labels = levels)
    } else if (any(categories != round(categories)) && length(categories) <= max_axis_ticks) {
        ggplot2::scale_x_continuous(breaks = categories)
    } else {
        ggplot2::scale_x_continuous(breaks = integer_breaks)
    }
}

#' Internal function to check a `discrete_max_unique` argument
#' @noRd
check_max_unique <- function(x) {
    if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < 0) throw_error(
        "{.arg discrete_max_unique} must be a single non-negative number."
    )
}
