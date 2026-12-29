# Copyright Brian Keller 2026, all rights reserved

#' R-square decomposition
#'
#' @description
#' Decomposes the model-implied variance of a continuous, binary, or ordinal outcome into the
#' proportions attributable to fixed slopes and residual variation and, in a
#' two- or three-level random coefficient model, random intercept variation
#' and random slope variation. In a multilevel model the proportions are
#' reported relative to the total variance and to the outcome variance at each
#' level (for two-level models, the within-cluster and between-cluster
#' variance of Rights & Sterba, 2019). A single-level model has the total
#' variance only.
#'
#' Random intercepts and slopes can be specified either way Blimp allows: with
#' the `|` operator (e.g., `y ~ x w | x`), or with the latent variable
#' specification, where they are cluster-level latent variables declared in
#' `LATENT` and labeled in the level-1 equation with their coefficients fixed
#' at 1 (e.g., `latent = 'team = b0c b1c'` and `y ~ intercept@b0c x@b1c`). In
#' a three-level model, a level-2 latent variable can take a level-3 latent
#' variable as its intercept (e.g., `b0j ~ intercept@b0k`), and the function
#' follows these chains to assign each random effect to its level. Supported
#' features:
#' \itemize{
#'   \item two- and three-level models with properly nested cluster identifiers;
#'   \item one random intercept and any number of random slopes at each level,
#'     with the covariances among the random effects at a level;
#'   \item predictors of the random intercepts and observed products;
#'   \item cross-level interactions specified as predictors of a random slope
#'     (e.g., `b1c ~ w`), which enter the fixed part as products;
#'   \item cluster-level latent variables as predictors (any latent variable
#'     whose coefficient is not fixed at 1, such as a latent group mean
#'     `xb0` from `x ~ intercept@xb0`);
#'   \item other modeled variables, such as a level-1 predictor with its own
#'     equation;
#'   \item ordinal and nominal predictors (dummy codes such as `x.2`);
#'   \item predictors centered in the equation or in a definition variable;
#'   \item binary and ordinal outcomes (probit link, `ORDINAL`) and binary
#'     logistic outcomes (`NOMINAL`), decomposing the latent response variance,
#'     whose residual variance is fixed at 1 (probit) or \eqn{\pi^2/3} (logit);
#'   \item heterogeneous level-1 residual variance (a variance model such as
#'     `var(y) ~ intercept@lnvar`, or `options = 'hev'`), using Blimp's average
#'     residual variance (`Mean Residual Var.` in the output).
#' }
#'
#' Models outside this scope stop with an error: count and multicategorical
#' nominal outcomes, transformed outcomes (e.g., `ln(y)` or `logit(y)`, which
#' Blimp fits as a linear model for the transformed variable), the outcome's own lag as a predictor (autoregressive models), a
#' latent predictor that covaries with a random effect, a random effect that
#' is also a predictor (e.g., `b0 ~ b1`), a random slope at a level with no
#' random intercept at that level, and more than one random intercept at a
#' level. These restrictions follow from the
#' decomposition's assumption that the random effects are independent of the
#' predictors.
#'
#' @section Total variance:
#' The total variance follows Snijders and Bosker (2012, eq. 7.9), applied at
#' each level:
#' \deqn{\gamma'\Sigma\gamma + \sum_{l}\left[(\tau_{00} + 2\mu'T_{10} +
#'   \mu'T_{11}\mu) + tr(T_{11}\Sigma_s)\right]_l + \sigma^2}
#' At each higher level \eqn{l}, random intercept variation is the intercept
#' variance after subtracting the means (\eqn{\mu}) of the variables with
#' random slopes at that level, which absorbs the intercept-slope covariances
#' (eq. 7.10), and random slope variation is \eqn{tr(T_{11}\Sigma_s)}. In the
#' total table, the fixed part \eqn{\gamma'\Sigma\gamma} is allocated to the
#' predictors at each level (the level at which each term varies), with the
#' covariances among predictors at different levels in a separate row. These
#' rows describe predictors, not outcome variance at a level.
#'
#' @section Variance at each level:
#' The level tables follow Rights and Sterba (2019) and Blimp's level-specific
#' R-square statistics: each term is counted at the level at which its
#' predictor is measured. Level-1 variance is the fixed slopes of level-1
#' predictors, the random slope variation \eqn{tr(T_{11}\Sigma)} of level-1
#' slope predictors (at every higher level), and \eqn{\sigma^2}. Level-2
#' variance is the fixed slopes of level-2 predictors, the random slope
#' variation of level-2 slope predictors, and the level-2 random intercept
#' variation, and so on. Covariances between predictors at different levels
#' enter the total only, so the level variances need not add exactly to the
#' total. A predictor's level is the highest cluster level within which it is
#' constant. With level-1 predictors centered within clusters, this is Rights
#' and Sterba's within and between decomposition. A level-1 predictor that is
#' not centered within clusters keeps its full variance at level 1, including
#' any variation in its cluster means, and the printed output lists such
#' predictors in a note. A predictor counts as centered within clusters when it
#' is centered at its latent group means (`CENTER: groupmean`, an expression
#' such as `x - b0` or `x - x.mean[team]`, or a definition variable built that
#' way) or when its cluster means are all equal in every imputed data set
#' (e.g., centered before fitting, or a time variable with the same occasions
#' in every cluster).
#'
#' @section Imputations:
#' The covariance matrices and means of the predictor terms are computed from
#' the saved imputations when the model was fit with `nimps`, because latent
#' group means and missing values change across iterations. Blimp computes an
#' iteration's R-square statistics from the grand means, latent group means,
#' and imputed values of the previous iteration, so each iteration is paired
#' with the imputation saved closest to the previous iteration in its chain,
#' and grand mean centered predictors are centered at the previous iteration's
#' grand means. With one imputation saved per iteration (`nimps` equal to
#' `iter`) the total variance proportions reproduce Blimp's R-square
#' statistics for a model specified with `|`, except in the first iteration of
#' each chain, whose previous iteration is not saved; with fewer, an iteration
#' borrows the latent group means and imputed values of a nearby iteration, so
#' the result is an approximation. The first line of the printed output says
#' whether the result is approximated; setting `nimps` equal to `iter` removes
#' the approximation.
#' Covariance matrices use all level-1 records with finite values
#' on every term (divisor N - 1), with higher-level variables repeated for each
#' record, as in Blimp's variance functions. Group mean centered predictors
#' enter as deviations from their latent group means, grand mean centered
#' predictors as deviations from Blimp's grand means (their means in each
#' imputed data set when Blimp treats them as fixed or they are categorical),
#' and other predictors as they are. The latent group means of an ordinal or
#' nominal predictor are first put on its observed scale (its expected value or
#' category probabilities), as Blimp does.
#'
#' Without saved imputations, the moments come from the average imputation,
#' and the variance of each record's values across imputations is added back
#' from the variance of the imputations. This recovers the variances of the
#' terms and the covariances among terms that share an imputed or latent
#' value (such as a group mean centered predictor and its cluster mean), but
#' not the covariance, within a record, between the imputed or latent values
#' of different variables, so the function warns that the result
#' is an approximation (no warning when nothing varies across imputations, as
#' with complete predictors that are not group mean centered). A term that
#' multiplies or otherwise combines imputed or latent values, or uses the
#' latent group means of an ordinal or nominal predictor, stops with an error
#' asking for `nimps`.
#'
#' @param model a [`blimp_obj`] for a single-, two-, or three-level model.
#' @param outcome a single character string naming the outcome (a level-1
#'   variable in a multilevel model).
#' @param ci a value between 0 and 1 specifying the credible-interval size.
#'   Default `0.95`.
#' @param digits integer number of decimal places used when the result is
#'   printed. Default `3`.
#' @returns an object of class `blimp_rsquare`: a named list of numeric
#'   matrices, one for the total variance (`Total`) and, in a multilevel model, one for each level
#'   (`Within` and `Between` for two-level models; `Level1`, `Level2`, and
#'   `Level3` for three-level models), whose rows are the variance sources and
#'   whose columns are the posterior summaries. The per-iteration variance
#'   components are stored in the `variances` attribute.
#' @references Rights, J. D., & Sterba, S. K. (2019). Quantifying explained
#'   variance in multilevel models: An integrative framework for defining
#'   R-squared measures. *Psychological Methods, 24*(3), 309--338.
#'
#'   Snijders, T. A. B., & Bosker, R. J. (2012). *Multilevel analysis: An
#'   introduction to basic and advanced multilevel modeling* (2nd ed.). Sage.
#' @seealso [`simple_effects`], [`summary`]
#' @examplesIf has_blimp()
#' \dontrun{
#' mydata <- rblimp_sim(
#'     model = list(
#'         team = c(
#'             'u0 = normal(0, 1)',
#'             'u1 = normal(0, 0.2)',
#'             'w = normal(0, 1)'
#'         ),
#'         obs = c(
#'             'x = normal(0, 1)',
#'             'y = normal(u0 + 0.5*w + (0.5 + u1)*x, 1)'
#'         )
#'     ),
#'     n = list(obs = 1000, team = 100),
#'     seed = 981273
#' )
#' m1 <- rblimp(
#'     data = mydata,
#'     clusterid = 'team',
#'     latent = 'team = b0 b1',
#'     center = 'groupmean = x; grandmean = w',
#'     model = '
#'         b0 ~ intercept w;
#'         b1 ~ intercept;
#'         b0 ~~ b1;
#'         y ~ intercept@b0 x@b1;',
#'     seed = 10972,
#'     burn = 2000,
#'     iter = 2000,
#'     nimps = 20
#' )
#' rsquare(m1, 'y')
#'
#' # The same model with the `|` operator
#' m2 <- rblimp(
#'     data = mydata,
#'     clusterid = 'team',
#'     center = 'groupmean = x; grandmean = w',
#'     model = 'y ~ x w | x',
#'     seed = 10972,
#'     burn = 2000,
#'     iter = 2000
#' )
#' rsquare(m2, 'y')
#' }
#' @importFrom methods is
#' @importFrom stats median sd quantile
#' @export
rsquare <- function(model, outcome, ci = 0.95, digits = 3) {
    if (!is(model, 'blimp_obj')) throw_error(
        "{.arg model} is not a `blimp_obj`"
    )
    if (!is.character(outcome) || length(outcome) != 1 || is.na(outcome)) throw_error(
        "{.arg outcome} must be a single character string"
    )
    if (!is.numeric(ci) || length(ci) != 1 || is.na(ci) || ci >= 1.0 || ci <= 0.0) throw_error(
        "The {.arg ci} must be between 0 and 1"
    )
    if (length(model@imputations) == 0 && NROW(model@variance_imp) == 0) throw_error(c(
        "The model has no saved imputations.",
        "i" = "Refit the model with {.arg nimps}."
    ))

    parts <- rsquare_structure(model, outcome)
    v <- rsquare_components(model, parts)
    if (attr(v, "approximate")) cli::cli_warn(c(
        "The model has no saved imputations, so the predictor variances and covariances are approximated from the average imputation.",
        "i" = "Refit the model with {.arg nimps} for a better approximation."
    ))

    ci_p  <- (1 - ci) / 2
    probs <- c(ci_p, 1 - ci_p)
    fmt_pct <- function(p) paste0(formatC(100 * p, format = "g", digits = 4), "%")
    stat_names <- c("Estimate", "StdDev", fmt_pct(ci_p), fmt_pct(1 - ci_p))
    col_stats <- function(x) {
        q <- unname(quantile(x, probs, na.rm = TRUE))
        c(median(x, na.rm = TRUE), sd(x, na.rm = TRUE), q[1], q[2])
    }
    block <- function(rows) {
        rows <- rows[!vapply(rows, is.null, TRUE)]
        mat <- do.call(rbind, lapply(rows, col_stats))
        colnames(mat) <- stat_names
        mat
    }
    has <- function(x) any(abs(x) > 0)

    L <- parts$nlevels
    total <- v$total
    sfx <- function(l) if (L == 2) "" else paste0(" (level-", l, ")")

    # Total variance (Snijders & Bosker, eq. 7.9)
    rows <- list()
    for (l in seq_len(L)) {
        f <- v[[paste0("fixed_pred", l)]]
        if (l == 1 || has(f)) rows[[if (L == 1) "Fixed slopes" else paste0("Fixed slopes (level-", l, " predictors)")]] <- f / total
    }
    if (has(v$fixed_pred_cov)) rows[["Fixed slopes (cross-level covariance)"]] <- v$fixed_pred_cov / total
    for (l in seq_len(L)[-1]) {
        s <- v[[paste0("slope", l)]]
        if (has(s)) rows[[paste0("Random slope variation", sfx(l))]] <- s / total
        rows[[paste0("Random intercept variation", sfx(l))]] <- v[[paste0("icept", l)]] / total
    }
    rows[[if (L == 1) "Residual" else "Level-1 residual"]] <- v$sigma2 / total
    out <- list(Total = block(rows))

    # Outcome variance at each level
    for (l in if (L > 1) seq_len(L)) {
        f <- v[[paste0("fixed_var", l)]]
        s <- v[[paste0("slope_var", l)]]
        ic <- if (l == 1) v$sigma2 else v[[paste0("icept", l)]]
        den <- f + s + ic
        if (!has(den)) next
        rows <- list()
        rows[["Fixed slopes"]] <- f / den
        if (has(s)) {
            rows[["Random slope variation"]] <- s / den
            rows[["Fixed and random slopes"]] <- (f + s) / den
        }
        rows[[if (l == 1) "Level-1 residual" else "Random intercept variation"]] <- ic / den
        nm <- if (L == 2) c("Within", "Between")[l] else paste0("Level", l)
        out[[nm]] <- block(rows)
    }

    structure(
        out,
        class = "blimp_rsquare",
        outcome = parts$outcome,
        structure = parts,
        variances = v,
        uncentered = attr(v, "uncentered"),
        approximate = attr(v, "approximate"),
        exact = attr(v, "exact"),
        nimps = length(model@imputations),
        nchain = max(1L, length(model@burn)),
        ci = ci,
        digits = digits
    )
}

# Structure ===================================================================

#' Coefficient terms of an equation (`<dv> ~ <term>`), without standardized or
#' odds ratio rows. Matches the label prefix literally, so `dv` can contain
#' parentheses (e.g., `var(y)`).
#' @noRd
rsquare_eq_terms <- function(est_names, dv) {
    pre <- paste0(dv, " ~ ")
    tt <- substring(est_names[startsWith(est_names, pre)], nchar(pre) + 1)
    tt[!grepl(" \\((standardized|odds ratio)\\)$", tt)]
}

#' TRUE when a coefficient is fixed at 1: estimate 1 with no posterior
#' variation, as Blimp reports parameters fixed with `@1`.
#' @noRd
rsquare_fixed_one <- function(model, label) {
    j <- match(label, rownames(model@estimates))
    if (is.na(j)) return(FALSE)
    draws <- model@iterations[[j]]
    est <- model@estimates[j, ]
    sdv <- if ("StdDev" %in% names(est)) est[["StdDev"]] else stats::sd(draws)
    isTRUE(all(abs(draws - 1) < 1e-12)) && isTRUE(abs(sdv) < 1e-12)
}

#' Split a term into its factors and the cluster-level latents among them
#' (`x*b1` and `(x*b1)` give predictor `x` and latent `b1`; `(x*z)*b1` gives
#' predictors `x` and `z`). Returns NULL when no factor is a latent.
#' @noRd
rsquare_split_latent <- function(term, latents) {
    f <- rsquare_factors(term)
    is_lat <- f %in% latents
    if (!any(is_lat)) return(NULL)
    list(latent = f[is_lat], pred = f[!is_lat])
}

#' Cluster identifiers ordered from level 2 up, after checking they are present,
#' complete, and nested (each level-2 cluster belongs to one level-3 cluster)
#' the same way in every imputation.
#' @noRd
rsquare_clusters <- function(model, frames) {
    ids <- diag_clusterids(model)
    ids <- as.character(ids)
    if (length(ids) > 2) throw_error(
        "{.fn rsquare} supports up to three levels ({.field CLUSTERID} with at most two identifiers)"
    )
    for (d in frames) {
        miss <- setdiff(ids, names(d))
        if (length(miss)) throw_error("The cluster identifier {.val {miss}} is not in the imputations")
        for (id in ids) if (anyNA(d[[id]])) throw_error(
            "The cluster identifier {.val {id}} has missing values"
        )
    }
    if (length(ids) == 2) {
        nested <- function(d, a, b) all(tapply(d[[b]], d[[a]], \(z) length(unique(z))) == 1)
        dirs <- vapply(frames, \(d) c(nested(d, ids[1], ids[2]), nested(d, ids[2], ids[1])), logical(2))
        if (any(dirs[1, ] != dirs[1, 1]) || any(dirs[2, ] != dirs[2, 1])) throw_error(
            "The cluster identifiers {.val {ids}} are nested differently across imputations"
        )
        ab <- dirs[1, 1]
        ba <- dirs[2, 1]
        if (ab && ba) throw_error(c(
            "The cluster identifiers {.val {ids}} have a one-to-one correspondence.",
            "i" = "The levels cannot be ordered; check {.field CLUSTERID}."
        ))
        if (!ab && !ba) throw_error(c(
            "The cluster identifiers {.val {ids}} are not nested.",
            "i" = "Each level-2 identifier must belong to a single level-3 cluster (use identifiers that are unique across level-3 clusters)."
        ))
        if (ba) ids <- rev(ids)
    }
    ids
}

#' Identify the fixed terms and the random effects at each level, after
#' checking that the model is within the supported scope.
#'
#' Starting from the outcome's equation, each latent variable whose
#' coefficient is fixed at 1 passes its predictor (1 for an intercept, x for a
#' slope) to its own equation. There, `Intercept` gives a fixed term (the
#' predictor with the intercept as its coefficient), another latent variable
#' with its coefficient fixed at 1 continues the chain, and any other observed
#' term gives a fixed product term (a cross-level interaction for a slope).
#' The latent variable's residual is a random effect at its cluster level,
#' multiplying the predictor.
#' @noRd
rsquare_structure <- function(model, outcome) {
    est_names <- rownames(model@estimates)
    frames <- rsquare_frames(model)
    # Blimp ignores case in variable names
    cols <- names(frames[[1]])
    if (!outcome %in% cols && sum(tolower(cols) == tolower(outcome)) == 1) {
        outcome <- cols[tolower(cols) == tolower(outcome)]
    }
    clusters <- rsquare_clusters(model, frames)
    lat_cluster <- diag_level2_latents(model)
    lat_cluster <- lat_cluster[lat_cluster %in% clusters]
    latents <- names(lat_cluster)
    lat_level <- stats::setNames(match(lat_cluster, clusters) + 1L, latents)

    # Outcome type and link: continuous (estimated residual variance), ordinal
    # (probit, latent response residual variance fixed at 1), or binary nominal
    # (logistic, residual variance fixed at pi^2/3)
    ob <- diag_outcome_base(outcome)
    if (ob$kind != "mean" || ob$base != outcome) throw_error(
        "{.fn rsquare} does not support transformed outcomes such as {.val {outcome}}"
    )
    if (tolower(outcome) %in% tolower(diag_discrete_vars(model, "count"))) throw_error(
        "{.fn rsquare} does not support count outcomes"
    )
    lhs <- unique(sub(" ~ .*$", "", grep(" ~ ", est_names, value = TRUE)))
    eq <- outcome
    link <- if (tolower(outcome) %in% tolower(diag_discrete_vars(model, "ordinal"))) "probit"
        else if (tolower(outcome) %in% tolower(diag_discrete_vars(model, "nominal"))) "logit"
        else "identity"
    if (link == "logit" && !(outcome %in% lhs)) {
        pre <- paste0(outcome, ".")
        cats <- lhs[startsWith(lhs, pre) & grepl("^[0-9]+$", substring(lhs, nchar(pre) + 1))]
        if (length(cats) > 1) throw_error(c(
            "{.fn rsquare} supports binary nominal outcomes only.",
            "i" = "{.val {outcome}} has {length(cats)} category equations ({.val {cats}})."
        ))
        if (length(cats) == 1) eq <- cats
    }
    terms <- rsquare_eq_terms(est_names, eq)
    if (length(terms) == 0) {
        base <- vapply(lhs, \(x) diag_outcome_base(x)$base, "")
        if (any(base == outcome & lhs != outcome)) throw_error(c(
            "{.fn rsquare} does not support transformed outcomes.",
            "i" = "{.val {outcome}} is modeled as {.val {lhs[base == outcome & lhs != outcome]}}."
        ))
        throw_error("No regression coefficients were found for {.val {outcome}}")
    }

    fixed <- list()    # each: list(expr = character vector of factors, coef = label)
    random <- list()   # each: list(expr = factors, level = integer, var = variance label, latent = name or NULL)
    add_fixed <- function(expr, coef) fixed[[length(fixed) + 1]] <<- list(expr = expr, coef = coef)
    # a latent whose coefficient is fixed at 1 is a random effect; any other latent is a predictor
    random_effect <- function(lab, sl) {
        if (is.null(sl) || !rsquare_fixed_one(model, lab)) return(FALSE)
        if (length(sl$latent) > 1) throw_error(
            "{.val {lab}} is a product of cluster-level latent variables with its coefficient fixed at 1, which is not supported"
        )
        TRUE
    }
    visited <- character(0)
    follow <- function(lat, x) {
        if (lat %in% visited) throw_error(
            "The random effect {.val {lat}} enters the model more than once, which is not supported"
        )
        visited <<- c(visited, lat)
        for (t in rsquare_eq_terms(est_names, lat)) {
            lab <- paste0(lat, " ~ ", t)
            sl <- rsquare_split_latent(t, latents)
            if (t == "Intercept") {
                add_fixed(x, lab)
            } else if (random_effect(lab, sl)) {
                if (length(sl$pred)) throw_error(
                    "{.val {lab}}: a random slope in a random effect's equation is not supported"
                )
                if (lat_level[[sl$latent]] <= lat_level[[lat]]) throw_error(
                    "{.val {lab}}: a random effect's intercept must be a random effect at a higher level"
                )
                follow(sl$latent, x)
            } else {
                add_fixed(c(x, t), lab)
            }
        }
        var <- paste0(lat, " residual variance")
        if (var %in% est_names) {
            random[[length(random) + 1]] <<- list(expr = x, level = lat_level[[lat]], var = var, latent = lat)
        }
    }

    for (t in terms) {
        lab <- paste0(eq, " ~ ", t)
        if (t == "Intercept") next
        sl <- rsquare_split_latent(t, latents)
        if (random_effect(lab, sl)) follow(sl$latent, sl$pred) else add_fixed(t, lab)
    }

    # Random effects of the `y ~ x | x` specification
    for (l in seq_along(clusters) + 1L) {
        pre <- paste0(eq, " level-", l, " ")
        var <- paste0(pre, "intercept variance")
        if (var %in% est_names) random[[length(random) + 1]] <- list(expr = character(0), level = l, var = var)
        for (var in est_names[startsWith(est_names, paste0(pre, "slope variance of "))]) {
            x <- substring(var, nchar(pre) + nchar("slope variance of ") + 1)
            random[[length(random) + 1]] <- list(expr = x, level = l, var = var)
        }
    }

    # One random intercept at each level that has random effects, and at least
    # one in the model
    for (l in unique(vapply(random, `[[`, 1L, "level"))) {
        n_icept <- sum(vapply(random, \(r) r$level == l && length(r$expr) == 0, TRUE))
        if (n_icept > 1) throw_error(
            "{.fn rsquare} supports one random intercept per level; level {l} has {n_icept}"
        )
        if (n_icept == 0) throw_error(c(
            "Level {l} ({.val {clusters[l - 1]}}) has a random slope but no random intercept, which is not supported.",
            "i" = "Random slope variation is taken around a random intercept at the same level."
        ))
    }
    if (length(clusters) && !any(vapply(random, \(r) length(r$expr) == 0, TRUE))) throw_error(c(
        "{.val {outcome}} must have a random intercept.",
        "i" = "Use {.code {outcome} ~ x | x} or label the intercept with a cluster-level latent (e.g., {.code {outcome} ~ intercept@b0})."
    ))

    parts <- list(
        outcome = outcome,
        eq = eq,
        link = link,
        clusters = clusters,
        nlevels = length(clusters) + 1L,
        latents = latents,
        lat_level = lat_level,
        fixed = fixed,
        random = random,
        groupmean = rsquare_groupmean(model, clusters, frames[[1]]),
        grandmean = rsquare_dummies(model, center_vars(model, "grandmean"), names(frames[[1]])),
        dummies = diag_discrete_vars(model, c("ordinal", "nominal")),
        defined = rsquare_definitions(model)
    )

    # No reachable predictor can depend on the outcome's own lag
    exprs <- as.character(c(
        unlist(lapply(fixed, `[[`, "expr")),
        unlist(lapply(random, `[[`, "expr"))
    ))
    vars <- as.character(unique(unlist(lapply(exprs, rsquare_term_vars, defined = parts$defined))))
    pre <- paste0(outcome, ".lag")
    own_lag <- startsWith(vars, pre) & grepl("^[0-9]*$", substring(vars, nchar(pre) + 1))
    if (any(own_lag)) throw_error(c(
        "{.fn rsquare} does not support a lagged outcome as a predictor.",
        "i" = "Autoregressive random slopes are not independent of the lagged predictor."
    ))

    # A random effect cannot also be a predictor, and a latent predictor cannot
    # covary with a random effect
    re <- unlist(lapply(random, `[[`, "latent"))
    if (length(intersect(vars, re))) throw_error(c(
        "The random effect {.val {intersect(vars, re)}} is also a predictor, which is not supported.",
        "i" = "The decomposition assumes the random effects are independent of the predictors; use a covariance between the random effects instead (e.g., {.code b0 ~~ b1})."
    ))
    for (a in re) for (b in setdiff(intersect(vars, latents), re)) {
        if (any(paste0("Cov( ", c(a, b), ", ", c(b, a), " )") %in% est_names)) throw_error(c(
            "The random effect {.val {a}} covaries with the predictor {.val {b}}.",
            "i" = "The decomposition assumes the random effects are independent of the predictors; regress {.val {a}} on {.val {b}} instead."
        ))
    }
    parts
}

#' Factors of a term: the operands of `*`, looking through parentheses
#' (`(x*z)*b1` gives `x`, `z`, and `b1`; `(y - b0)*w` gives `y - b0` and `w`;
#' `(lag_y)` gives `lag_y`). Uses R's parser, not text splitting.
#' @noRd
rsquare_factors <- function(term) {
    ex <- diag_term_expr(term)
    if (is.null(ex)) return(term)
    out <- character(0)
    walk <- function(e) {
        while (is.call(e) && identical(e[[1]], as.name("("))) e <- e[[2]]
        if (is.call(e) && identical(e[[1]], as.name("*")) && length(e) == 3) {
            walk(e[[2]])
            walk(e[[3]])
        } else {
            out <<- c(out, gsub("`", "", paste(deparse(e, width.cutoff = 500L), collapse = "")))
        }
    }
    walk(ex)
    out
}

#' Cluster level at which a factor is centered by construction (its population
#' cluster means are zero): a group mean centered variable (`CENTER:
#' groupmean`, at the level of the group means used), or an expression `v - b`
#' where `b` is a cluster-level latent variable or the latent group mean of the
#' same variable, `v.mean[cluster]`, directly or through definition variables.
#' NA otherwise.
#' @noRd
rsquare_center_level <- function(factor, parts, seen = character(0)) {
    ex <- diag_term_expr(factor)
    while (is.call(ex) && identical(ex[[1]], as.name("("))) ex <- ex[[2]]
    f <- if (is.name(ex)) as.character(ex) else gsub("`", "", factor)
    if (f %in% names(parts$groupmean)) return(parts$groupmean[[f]]$level)
    if (f %in% names(parts$defined) && !f %in% seen) {
        return(rsquare_center_level(parts$defined[[f]], parts, c(seen, f)))
    }
    if (!is.call(ex) || !identical(ex[[1]], as.name("-")) || length(ex) != 3) return(NA_integer_)
    b <- gsub("`", "", paste(deparse(ex[[3]]), collapse = ""))
    if (b %in% names(parts$lat_level)) return(as.integer(parts$lat_level[[b]]))
    # a latent group mean of the same variable: v - v.mean[cluster]
    m <- regmatches(b, regexec("^(.+)\\.mean\\[(.+)\\]$", b))[[1]]
    v <- if (is.name(ex[[2]])) gsub("`", "", as.character(ex[[2]])) else ""
    if (length(m) == 3L && m[2] == v && m[3] %in% parts$clusters) return(match(m[3], parts$clusters) + 1L)
    NA_integer_
}

#' Variables a term depends on, following definition variables recursively.
#' Errors on circular definitions.
#' @noRd
rsquare_term_vars <- function(term, defined, seen = character(0)) {
    ex <- diag_term_expr(term)
    vars <- if (is.null(ex)) term else all.vars(ex)
    out <- character(0)
    for (v in vars) {
        if (v %in% names(defined)) {
            if (v %in% seen) throw_error(
                "The definition variable {.val {v}} is defined in terms of itself"
            )
            out <- c(out, v, rsquare_term_vars(defined[[v]], defined, c(seen, v)))
        } else {
            out <- c(out, v)
        }
    }
    unique(out)
}

#' Group mean centered variables (`CENTER: groupmean`), named by their saved
#' column, each with the column of the latent group means it is centered at (the
#' lowest cluster level that has them) and that level. A cluster mean
#' (`x.mean`) is centered at the means of the next level. A variable Blimp
#' treats as fixed has no latent group means and is centered at its observed
#' level-2 cluster means (`mean = NA`).
#' @noRd
rsquare_groupmean <- function(model, clusters, data) {
    fixed <- info_names(info_lines(model), "Fixed variables")
    out <- list()
    for (x in rsquare_dummies(model, center_vars(model, "groupmean"), names(data))) {
        is_mean <- endsWith(x, ".mean")
        cols <- c(if (!is_mean) x, paste0(x, if (is_mean) "[" else ".mean[", clusters, "]"))
        level <- c(if (!is_mean) 1L, seq_along(clusters) + 1L)
        keep <- cols %in% names(data)
        # a dummy code is not a column itself
        if (!is_mean && any(keep[-1])) keep[1] <- TRUE
        if (sum(keep) > 1) {
            out[[cols[keep][1]]] <- list(mean = cols[keep][2], level = level[keep][2])
        } else if (!is_mean && keep[1] && x %in% fixed) {
            out[[x]] <- list(mean = NA_character_, level = 2L)
        } else throw_error(
            "Cannot find {.val {x}} and its latent group means in the imputations"
        )
    }
    out
}

#' Centered variables with a nominal variable (or its cluster mean) replaced by its dummy
#' codes, as Blimp names them in the model (`x.2`, `x.2.mean`).
#' @noRd
rsquare_dummies <- function(model, vars, cols) {
    nominal <- diag_discrete_vars(model, "nominal")
    unlist(lapply(vars, \(x) {
        base <- sub("\\.mean$", "", x)
        v <- nominal[tolower(nominal) == tolower(base)]
        if (!length(v)) return(x)
        code <- sub("\\.latent$", "", cols[startsWith(cols, paste0(v[1], ".")) & endsWith(cols, ".latent")])
        code <- code[grepl("^[0-9]+$", substring(code, nchar(v[1]) + 2L))]
        if (length(code)) paste0(code, if (endsWith(x, ".mean")) ".mean") else x
    }))
}

#' Definition variables Blimp lists under DEFINED VARIABLES (e.g.,
#' `lag_y = y.lag - b0`). Returns a named character vector of expressions.
#' @noRd
rsquare_definitions <- function(model) {
    lines <- info_section(info_lines(model), "  DEFINED VARIABLES")
    m <- regmatches(lines, regexec("^\\s*\\[[0-9]+\\]\\s+(\\S+)\\s*=\\s*(.+)$", lines))
    m <- m[lengths(m) == 3L]
    stats::setNames(vapply(m, `[`, "", 3L), vapply(m, `[`, "", 2L))
}

#' Completed data sets with categories as codes: the saved imputations, or the
#' average imputation when none were saved.
#' @noRd
rsquare_frames <- function(model) {
    if (length(model@imputations)) imputation_frames(model) else list(as.data.frame(model@average_imp))
}

#' Value of an expression of columns, or NULL when it cannot be computed. Every
#' variable must be a column, so a name missing from the data is not taken from
#' base R.
#' @noRd
rsquare_eval <- function(term, env) {
    ex <- diag_term_expr(term)
    if (is.null(ex) || !all(all.vars(ex) %in% names(env))) return(NULL)
    val <- tryCatch(eval(ex, env, baseenv()), error = \(e) NULL)
    if (is.numeric(val) || is.logical(val)) val
}

#' Residual variance label of the outcome: `<y> residual variance`, or, when
#' the level-1 residual variance differs across clusters (heterogeneous
#' variance or a variance model), Blimp's average residual variance
#' `<y> Variance Mean`.
#' @noRd
rsquare_resid_label <- function(est_names, outcome) {
    for (lab in paste(outcome, c("residual variance", "Variance Mean"))) {
        if (lab %in% est_names) return(lab)
    }
    throw_error("Cannot find the residual variance of {.val {outcome}}")
}

# Components ==================================================================

#' Compute the variance components for every iteration.
#'
#' Snijders and Bosker (2012, eq. 7.9) for the total, and a split of the
#' predictor covariance matrix into within- and between-cluster parts for the
#' outcome variance at each level. All quantities are linear in the random
#' effect covariance elements, so each imputation's moments give weight
#' vectors that are applied to its iterations at once ([rsquare_pairing()]).
#' When a term depends on where a grand mean centered variable is centered, the
#' moments are computed for each iteration ([rsquare_grand_draws()]).
#' @noRd
rsquare_components <- function(model, parts) {
    est_names <- rownames(model@estimates)
    iter <- model@iterations
    draws <- function(label) {
        j <- match(label, est_names)
        if (is.na(j)) throw_error("Cannot find the parameter {.val {label}} in the model")
        iter[[j]]
    }
    # covariance of two random effects at a level (`a` listed first); 0 when not estimated
    cov_draws <- function(a, b) {
        labs <- if (!is.null(a$latent) && !is.null(b$latent)) {
            paste0("Cov( ", c(a$latent, b$latent), ", ", c(b$latent, a$latent), " )")
        } else if (is.null(a$latent) && is.null(b$latent)) {
            pair <- c(key(a$expr), key(b$expr))
            pair <- if (!length(a$expr)) pair[2] else c(paste(pair, collapse = ", "), paste(rev(pair), collapse = ", "))
            paste0(parts$eq, " level-", a$level, " covariance between ", pair)
        }
        j <- match(labs, est_names)
        j <- j[!is.na(j)]
        if (length(j) == 0) return(rep(0, nd))
        iter[[j[1]]]
    }

    nd <- nrow(iter)
    L <- parts$nlevels
    key <- function(expr) paste(expr, collapse = "*")

    # Predictor terms (fixed terms and random slope predictors), keyed by expression
    exprs <- list()
    for (f in parts$fixed) if (length(f$expr)) exprs[[key(f$expr)]] <- f$expr
    for (r in parts$random) if (length(r$expr)) exprs[[key(r$expr)]] <- r$expr
    keys <- names(exprs)

    # Fixed coefficients (terms with the same expression are added)
    fkeys <- unique(unlist(lapply(parts$fixed, \(f) if (length(f$expr)) key(f$expr))))
    gamma <- matrix(0, nd, length(fkeys), dimnames = list(NULL, fkeys))
    for (f in parts$fixed) {
        if (!length(f$expr)) next
        k <- key(f$expr)
        gamma[, k] <- gamma[, k] + draws(f$coef)
    }

    # Random effects at each level: intercept first, then slopes
    rand <- list()
    for (l in seq_len(L)[-1]) {
        rl <- Filter(\(r) r$level == l, parts$random)
        if (!length(rl)) next
        ic <- Filter(\(r) length(r$expr) == 0, rl)
        sl <- Filter(\(r) length(r$expr) > 0, rl)
        ents <- c(ic, sl)
        K <- length(ents)
        Tm <- matrix(0, nd, K * K)
        for (a in seq_len(K)) for (b in seq_len(a)) {
            Tm[, (b - 1) * K + a] <- Tm[, (a - 1) * K + b] <-
                if (a == b) draws(ents[[a]]$var) else cov_draws(ents[[b]], ents[[a]])
        }
        rand[[as.character(l)]] <- list(
            level = l, has_icept = length(ic) == 1, K = K, T = Tm,
            slopes = vapply(sl, \(r) key(r$expr), "")
        )
    }

    sigma2 <- switch(parts$link,
        identity = draws(rsquare_resid_label(est_names, parts$eq)),
        probit = rep(1, nd),
        logit = rep(pi^2 / 3, nd)
    )

    # Predictor moments from each imputation, and the level of each term
    vimp <- if (length(model@imputations) == 0) model@variance_imp
    frames <- rsquare_frames(model)
    # latent group means of categorical predictors are saved on the latent response scale
    vars <- unlist(lapply(unlist(exprs), rsquare_term_vars, defined = parts$defined))
    means <- unlist(lapply(parts$groupmean[names(parts$groupmean) %in% vars], `[[`, "mean"))
    categorical <- unique(vapply(categorical_means(model, unique(c(vars, means))), `[[`, "", "variable"))
    if (length(categorical)) {
        if (!is.null(vimp)) throw_error(c(
            "The latent group means of the categorical predictor{?s} {.val {categorical}} require saved imputations.",
            "i" = "Refit the model with {.arg nimps}."
        ))
        frames <- observed_means(model, frames, categorical)
    }
    moments <- lapply(frames, rsquare_moments, parts = parts, exprs = exprs, vimp = vimp)
    # grand mean centered terms are centered at Blimp's grand mean in each iteration
    grand <- rsquare_grand_draws(parts, est_names, iter, exprs, unlist(lapply(rand, `[[`, "slopes")))
    term_level <- if (length(keys)) {
        apply(do.call(rbind, lapply(moments, `[[`, "level")), 2, min)
    } else integer(0)

    # Level-1 terms that are not centered within clusters (reported in a note)
    uncentered <- if (L > 1) keys[term_level[keys] == 1 &
        apply(do.call(rbind, lapply(moments, \(mo) is.na(mo$centered[keys]))), 2, any)]
    # the same term can be labeled with and without parentheses (`(x-2)` and `x-2`)
    uncentered <- uncentered[!duplicated(gsub("[() ]", "", uncentered))]

    # The imputation and the previous iteration paired with each iteration
    M <- length(moments)
    pair <- rsquare_pairing(model, nd, M)
    imp <- pair$imp

    out <- list()
    for (l in seq_len(L)) {
        out[[paste0("fixed_pred", l)]] <- numeric(nd)
        out[[paste0("fixed_var", l)]] <- numeric(nd)
        out[[paste0("slope_var", l)]] <- numeric(nd)
        if (l > 1) {
            out[[paste0("slope", l)]] <- numeric(nd)
            out[[paste0("icept", l)]] <- numeric(nd)
        }
    }
    out$fixed_pred_cov <- numeric(nd)
    quad <- function(G, S) rowSums((G %*% S) * G)

    for (mi in seq_len(M)) for (rows in if (is.null(grand)) list(which(imp == mi)) else as.list(which(imp == mi))) {
        if (!length(rows)) next
        mo <- if (is.null(grand)) moments[[mi]] else rsquare_moments(
            frames[[mi]], parts, exprs, vimp, stats::setNames(grand[pair$previous[rows], ], colnames(grand)), classify = FALSE
        )

        # Fixed part, allocated by the level of each predictor term
        if (length(fkeys)) {
            G <- gamma[rows, , drop = FALSE]
            S <- mo$cov[fkeys, fkeys, drop = FALSE]
            tot <- quad(G, S)
            alloc <- 0
            for (l in seq_len(L)) {
                k <- fkeys[term_level[fkeys] == l]
                if (length(k)) {
                    fl <- quad(G[, k, drop = FALSE], S[k, k, drop = FALSE])
                    out[[paste0("fixed_pred", l)]][rows] <- fl
                    out[[paste0("fixed_var", l)]][rows] <- fl
                    alloc <- alloc + fl
                }
            }
            out$fixed_pred_cov[rows] <- tot - alloc
        }

        # Random part at each higher level: weights on the vectorized covariance matrix
        for (r in rand) {
            K <- r$K
            hi <- as.integer(r$has_icept)
            si <- if (length(r$slopes)) hi + seq_along(r$slopes) else integer(0)
            mu <- numeric(K)
            if (length(si)) mu[si] <- mo$mean[r$slopes]
            if (hi) mu[1] <- 1
            # intercept piece: z' T z at the slope predictors' means, z = (1, mu)
            w_icept <- as.vector(outer(mu, mu))
            out[[paste0("icept", r$level)]][rows] <- drop(r$T[rows, , drop = FALSE] %*% w_icept)
            if (length(si)) {
                Sig <- matrix(0, K, K)
                Sig[si, si] <- mo$cov[r$slopes, r$slopes, drop = FALSE]
                out[[paste0("slope", r$level)]][rows] <- drop(r$T[rows, , drop = FALSE] %*% as.vector(Sig))
                # level tables: slope variation allocated by the level of the slope
                # predictors (pairs of predictors at different levels enter the total only)
                slev <- term_level[r$slopes]
                for (l in unique(slev)) {
                    idx <- si[slev == l]
                    Sl <- matrix(0, K, K)
                    Sl[idx, idx] <- Sig[idx, idx]
                    out[[paste0("slope_var", l)]][rows] <- out[[paste0("slope_var", l)]][rows] +
                        drop(r$T[rows, , drop = FALSE] %*% as.vector(Sl))
                }
            }
        }
    }

    out$sigma2 <- sigma2
    fixed_total <- Reduce(`+`, lapply(seq_len(L), \(l) out[[paste0("fixed_pred", l)]])) + out$fixed_pred_cov
    rand_total <- Reduce(`+`, lapply(seq_len(L)[-1], \(l) out[[paste0("slope", l)]] + out[[paste0("icept", l)]]), 0)
    out$total <- fixed_total + rand_total + sigma2
    # TRUE when the moments come from the average imputation and a term varies across imputations
    approximate <- isTRUE(moments[[1]]$varies)
    # TRUE when no iteration borrows moments that differ from its own: an imputation for
    # every iteration, or moments that are the same in every imputation
    exact <- if (length(model@imputations) == 0) !approximate else M >= nd || (M > 1 && all(vapply(
        moments[-1], \(mo) isTRUE(all.equal(mo[c("cov", "mean")], moments[[1]][c("cov", "mean")])), TRUE
    )))
    structure(as.data.frame(out), uncentered = uncentered, approximate = approximate, exact = exact)
}

#' Pair each iteration with the iteration before it and with a saved imputation.
#'
#' `model@iterations` stacks the chains. Blimp computes an iteration's R-square
#' statistics from the grand means, latent group means, and imputed values of
#' the previous iteration (a chain's first iteration keeps its own). So grand
#' mean centered terms are centered at the previous iteration's grand means,
#' and an iteration takes the imputation saved closest to the previous
#' iteration in its own chain ([imputation_draws()]), or an equal, consecutive
#' block of iterations for each imputation when the saved imputations do not
#' fit Blimp's schedule.
#' @noRd
rsquare_pairing <- function(model, nd, M) {
    nchain <- max(1L, length(model@burn))
    iters <- nd %/% nchain + (seq_len(nchain) <= nd %% nchain)
    chain <- rep(seq_len(nchain), iters)
    previous <- seq_len(nd) - 1L
    first <- c(0, cumsum(iters))[seq_len(nchain)] + 1
    previous[first] <- first
    draws <- imputation_draws(model)
    imp <- if (is.null(draws)) ((seq_len(nd) - 1) * M) %/% nd + 1 else vapply(seq_len(nd), \(t) {
        k <- which(chain[draws] == chain[t])
        if (!length(k)) k <- seq_along(draws)
        k[which.min(abs(draws[k] - previous[t]))]
    }, 1L)
    list(imp = imp, previous = previous)
}

# Data ========================================================================

#' Saved columns of a grand mean centered variable: the variable, or the latent
#' group means of a cluster mean (`x.mean`) at each level.
#' @noRd
rsquare_grand_cols <- function(x, clusters) {
    if (endsWith(x, ".mean")) paste0(x, "[", clusters, "]") else x
}

#' Draws of the grand means Blimp centers at (`<x> Grand Mean`), one column for
#' each grand mean centered variable that has the parameter. NULL when no term
#' depends on where a variable is centered: a term that is the variable itself
#' has the same variance wherever it is centered, unless it has a random slope,
#' whose intercept variation is taken at the term's mean.
#' @noRd
rsquare_grand_draws <- function(parts, est_names, iter, exprs, slopes) {
    vars <- parts$grandmean
    # Blimp prints the grand mean of a categorical variable on the latent response scale
    vars <- vars[!tolower(sub("(\\.[0-9]+)?(\\.mean)?$", "", vars)) %in% tolower(parts$dummies)]
    j <- match(paste(sub("\\.mean$", "", vars), "Grand Mean"), est_names)
    vars <- vars[!is.na(j)]
    cols <- unlist(lapply(vars, rsquare_grand_cols, clusters = parts$clusters))
    used <- vapply(names(exprs), \(k) {
        if (!any(cols %in% rsquare_term_vars(k, parts$defined))) return(FALSE)
        !(length(exprs[[k]]) == 1 && k %in% cols) || k %in% slopes
    }, TRUE)
    if (!any(used)) return(NULL)
    out <- as.matrix(iter[j[!is.na(j)]])
    colnames(out) <- vars
    out
}

#' Build the evaluation environment for one imputed data set (categories as
#' numeric codes, from `imputation_frames()`).
#'
#' Cluster-level latents are available by name (from `<latent>.latent`), lagged
#' variables as `<x>.lag` (Blimp saves them as `<x>.lag1`), group mean centered
#' variables as deviations from their latent group means
#' (`<x>.mean[<cluster>]`, at the lowest cluster level that has them), grand
#' mean centered variables as deviations from their means in the imputed data,
#' and definition variables by name (the saved column when Blimp saves one,
#' otherwise evaluated in the order Blimp lists them).
#' @noRd
rsquare_frame <- function(data, parts, grand = NULL) {
    env <- as.list(data)
    # a latent variable by its name; not the latent response Blimp saves for an
    # incomplete nominal variable (`n.2.latent`), whose name `n.2` is a dummy code
    for (col in grep("\\.latent$", names(data), value = TRUE)) {
        lat <- sub("\\.latent$", "", col)
        if (tolower(sub("\\.[0-9]+$", "", lat)) %in% tolower(parts$dummies)) next
        if (is.null(env[[lat]])) env[[lat]] <- data[[col]]
    }
    for (col in grep("\\.lag1$", names(data), value = TRUE)) {
        base <- sub("1$", "", col)
        if (is.null(env[[base]])) env[[base]] <- data[[col]]
    }
    for (x in names(parts$groupmean)) {
        mcol <- parts$groupmean[[x]]$mean
        value <- rsquare_value(x, data, parts$dummies)
        env[[x]] <- value - if (is.na(mcol)) {
            stats::ave(value, data[[parts$clusters[1]]], FUN = \(z) mean(z, na.rm = TRUE))
        } else data[[mcol]]
    }
    for (x in parts$grandmean) {
        cols <- rsquare_grand_cols(x, parts$clusters)
        if (!any(cols %in% names(data)) && !endsWith(x, ".mean")) data[[x]] <- rsquare_value(x, data, parts$dummies)
        cols <- cols[cols %in% names(data)]
        if (!length(cols)) throw_error(
            "Cannot find the grand mean centered variable {.val {x}} in the imputations"
        )
        for (col in cols) {
            env[[col]] <- data[[col]] - if (x %in% names(grand)) grand[[x]] else mean(data[[col]], na.rm = TRUE)
        }
    }
    for (d in names(parts$defined)) {
        if (d %in% names(data)) next
        val <- rsquare_eval(parts$defined[[d]], env)
        if (!is.null(val)) env[[d]] <- val
    }
    env
}

#' Values of one term in an evaluation environment. A term is a saved column,
#' a dummy code `<v>.<k>` of a declared ordinal or nominal variable (category
#' code k), or an R expression of columns.
#' @noRd
rsquare_value <- function(term, env, dummies = character(0)) {
    if (!is.null(env[[term]])) return(as.numeric(env[[term]]))
    m <- regmatches(term, regexec("^(.+)\\.([0-9]+)$", term))[[1]]
    if (length(m) == 3L && tolower(m[2]) %in% tolower(dummies)) {
        base <- names(env)[tolower(names(env)) == tolower(m[2])][1]
        if (!is.na(base)) return(as.numeric(env[[base]] == as.numeric(m[3])))
    }
    val <- rsquare_eval(term, env)
    if (is.null(val)) throw_error(
        "Cannot compute the term {.val {term}} from the saved imputations"
    )
    as.numeric(val)
}

#' Factors of a product of terms (a predictor times the predictors of its slope)
#' @noRd
rsquare_term_factors <- function(expr, env) {
    unlist(lapply(expr, \(e) if (!is.null(env[[e]])) e else rsquare_factors(e)))
}

#' Variance of a factor across imputations for each record, from the variance
#' of the imputations. A group mean centered variable varies as its deviation
#' does: `var(mean)` for an observed value and `var(x) - var(mean)` for an
#' imputed one, so `|var(x) - var(mean)|` (as `group_centered_values()`). Any
#' other expression or dummy code must be made of values that do not vary.
#' @noRd
rsquare_factor_var <- function(factor, vimp, parts) {
    col <- function(name) {
        name <- intersect(c(name, paste0(name, ".latent"), paste0(name, "1")), names(vimp))
        if (!length(name)) return(numeric(nrow(vimp)))
        v <- vimp[[name[1]]]
        replace(v, is.na(v), 0)
    }
    ex <- diag_term_expr(factor)
    while (is.call(ex) && identical(ex[[1]], as.name("("))) ex <- ex[[2]]
    f <- if (is.name(ex)) as.character(ex) else gsub("`", "", factor)
    g <- parts$groupmean[[f]]
    if (!is.null(g)) return(if (is.na(g$mean)) col("") else abs(col(f) - col(g$mean)))
    if (is.name(ex) && !f %in% names(parts$defined)) {
        m <- regmatches(f, regexec("^(.+)\\.([0-9]+)$", f))[[1]]
        if (length(m) != 3L || !tolower(m[2]) %in% tolower(parts$dummies)) return(col(f))
        f <- m[2]
    } else if (f %in% names(parts$defined)) {
        return(rsquare_factor_var(parts$defined[[f]], vimp, parts))
    } else if (!is.na(rsquare_center_level(factor, parts))) {
        return(abs(col(deparse(ex[[2]])) - col(gsub("`", "", deparse(ex[[3]])))))
    }
    vars <- if (is.name(ex)) f else rsquare_term_vars(factor, parts$defined)
    if (any(vapply(vars, \(v) any(col(v) > 0), TRUE))) throw_error(c(
        "{.val {factor}} is computed from imputed or latent values, so its variance cannot be taken from the average imputation.",
        "i" = "Refit the model with {.arg nimps}."
    ))
    col("")
}

#' Covariance of the terms across imputations, averaged over the records, from
#' the variance of the imputations. A term is a product of factors, at most
#' one of which varies across imputations; two terms covary when the same
#' factor varies in both, or when both contain the same latent group mean (a
#' group mean centered variable and its cluster mean).
#' @noRd
rsquare_imputation_cov <- function(fac, vals, vimp, parts, ok) {
    K <- length(fac)
    varying <- character(K)
    weight <- matrix(0, sum(ok), K)
    fvar <- list()
    for (k in seq_len(K)) {
        v <- lapply(fac[[k]], rsquare_factor_var, vimp = vimp, parts = parts)
        u <- which(vapply(v, \(z) any(z > 0), TRUE))
        if (length(u) > 1) throw_error(c(
            "The term {.val {names(fac)[k]}} is a product of imputed or latent values, so its variance cannot be taken from the average imputation.",
            "i" = "Refit the model with {.arg nimps}."
        ))
        if (!length(u)) next
        varying[k] <- fac[[k]][u]
        fvar[[varying[k]]] <- v[[u]]
        rest <- Reduce(`*`, vals[[k]][-u], 1)
        weight[, k] <- rep_len(rest, length(ok))[ok]
    }
    out <- matrix(0, K, K)
    for (f in unique(varying[nzchar(varying)])) {
        k <- which(varying == f)
        out[k, k] <- crossprod(weight[, k, drop = FALSE] * sqrt(fvar[[f]][ok])) / (sum(ok) - 1)
    }
    # the group mean in a term: a cluster mean, or the mean a variable is centered at, which
    # enters with a minus sign for an observed value and cancels for an imputed one
    mean_part <- lapply(varying, \(f) {
        g <- parts$groupmean[[f]]
        if (!is.null(g) && !is.na(g$mean)) {
            imputed <- !is.na(vimp[[f]]) & vimp[[f]] > 1e-12
            list(col = g$mean, sign = ifelse(imputed, 0, -1)[ok])
        } else if (grepl("\\.mean\\[.+\\]$", f) && f %in% names(vimp)) list(col = f, sign = 1)
    })
    for (a in seq_len(K)) for (b in seq_len(K)) {
        pa <- mean_part[[a]]
        pb <- mean_part[[b]]
        if (varying[a] == varying[b] || is.null(pa) || is.null(pb) || pa$col != pb$col) next
        out[a, b] <- sum(weight[, a] * weight[, b] * pa$sign * pb$sign * vimp[[pa$col]][ok]) / (sum(ok) - 1)
    }
    out
}

#' TRUE when a variable is constant within every cluster (finite values only)
#' @noRd
rsquare_constant <- function(x, cluster) {
    ok <- is.finite(x)
    if (!any(ok)) return(FALSE)
    s <- tapply(x[ok], cluster[ok], \(z) diff(range(z)))
    all(s < 1e-8, na.rm = TRUE)
}

#' Covariance matrix, means, term levels, and centering for one imputed data
#' set. Records with a missing value on any term are dropped (the same records
#' for every term); infinite values and fewer than two usable records are
#' errors.
#' @noRd
rsquare_moments <- function(data, parts, exprs, vimp = NULL, grand = NULL, classify = TRUE) {
    env <- rsquare_frame(data, parts, grand)
    n <- nrow(data)
    out <- list(n = n, cov = matrix(0, 0, 0), mean = numeric(0), level = integer(0))
    ids <- lapply(parts$clusters, \(id) data[[id]])

    if (length(exprs)) {
        fac <- lapply(exprs, rsquare_term_factors, env = env)
        vals <- lapply(fac, \(f) lapply(f, rsquare_value, env = env, dummies = parts$dummies))
        X <- do.call(cbind, lapply(names(exprs), \(k) {
            x <- Reduce(`*`, vals[[k]])
            if (length(x) == 1) x <- rep(x, n)
            if (length(x) != n) throw_error("The term {.val {k}} does not have one value per record")
            if (any(is.infinite(x))) throw_error("The term {.val {k}} has infinite values")
            if (!any(is.finite(x))) throw_error("The term {.val {k}} has no observed values in the imputations")
            x
        }))
        colnames(X) <- names(exprs)
        ok <- stats::complete.cases(X)
        if (sum(ok) < 2) throw_error("Fewer than two records have values on every predictor term")
        X <- X[ok, , drop = FALSE]
        idk <- lapply(ids, \(z) z[ok])
        N <- nrow(X)
        mu <- colMeans(X)
        out$mean <- mu
        out$cov <- crossprod(sweep(X, 2, mu)) / (N - 1)
        if (!is.null(vimp)) {
            between <- rsquare_imputation_cov(fac, vals, vimp, parts, ok)
            out$cov <- out$cov + between
            out$varies <- any(between != 0)
        }
        dimnames(out$cov) <- list(names(exprs), names(exprs))
        if (!classify) return(out)

        # Terms centered within clusters by construction: one factor centered at a
        # latent group mean, any other factors constant within those clusters
        cl <- vapply(names(exprs), \(k) {
            lev <- vapply(fac[[k]], rsquare_center_level, 1L, parts = parts)
            if (sum(!is.na(lev)) != 1) return(NA_integer_)
            c_lev <- lev[!is.na(lev)]
            rest <- fac[[k]][is.na(lev)]
            for (f in rest) {
                if (!rsquare_constant(rsquare_value(f, env, parts$dummies)[ok], idk[[c_lev - 1L]])) return(NA_integer_)
            }
            c_lev
        }, 1L)
        # terms whose cluster means are all equal in the data (no between-cluster
        # variation, e.g., centered before fitting or a balanced time variable)
        for (j in if (length(idk)) which(is.na(cl))) {
            cmj <- stats::ave(X[, j], idk[[1]])
            if (diff(range(cmj)) < 1e-8 * max(1, stats::sd(X[, j]))) cl[j] <- 2L
        }
        out$centered <- cl

        # Level of each term: the highest cluster level within which it is constant
        out$level <- vapply(colnames(X), \(k) {
            lev <- 1L
            for (l in seq_along(idk)) if (rsquare_constant(X[, k], idk[[l]])) lev <- l + 1L
            lev
        }, 1L)
        out$n <- N
    }
    out
}

# Printing ====================================================================

#' Render a `blimp_rsquare` object to the console, in the same house style as
#' [summary()] and [simple_effects()].
#' @noRd
render_rsquare <- function(x, digits = 3) {
    blocks <- names(x)
    all_mat <- do.call(rbind, unclass(x)[blocks])
    stat_names <- colnames(all_mat)
    values <- format_estimates(all_mat, digits)

    rnames <- paste0("   ", rownames(all_mat))
    nw <- max(nchar(rnames))
    rname_pad <- vapply(rnames, function(nm)
        paste0(nm, strrep(" ", max(0L, nw - nchar(nm)))), character(1), USE.NAMES = FALSE)

    parts <- attr(x, "structure")
    cli::cli_h2("R-Square Decomposition: {attr(x, 'outcome')}")
    niter <- nrow(attr(x, "variances"))
    nchain <- attr(x, "nchain")
    nimps <- attr(x, "nimps")
    if (attr(x, "exact")) cli::cli_alert_info(
        "Based on {niter} iterations using {nchain} chain{?s}."
    ) else if (nimps > 0) cli::cli_alert_info(
        "Approximated from {niter} iterations using {nimps} imputation{?s}."
    ) else cli::cli_alert_info(
        "Approximated from {niter} iterations using the average imputation."
    )
    if (identical(parts$link, "probit")) cli::cli_alert_info(
        "Probit model: the residual variance of the latent response is fixed at 1."
    )
    if (identical(parts$link, "logit")) cli::cli_alert_info(
        "Logistic model: the residual variance of the latent response is fixed at pi^2/3 = 3.29."
    )
    unc <- attr(x, "uncentered")
    if (length(unc)) cli::cli_alert_info(
        "Not centered within clusters: {unc}. {?Its/Their} full variance counts at level 1."
    )
    if (parts$nlevels > 1) cat("\n")
    for (l in seq_len(parts$nlevels)[-1]) {
        rl <- Filter(\(r) r$level == l, parts$random)
        desc <- vapply(rl, \(r) {
            x <- sub("^[(](.*)[)]$", "\\1", paste(r$expr, collapse = "*"))
            if (is.null(r$latent)) { if (length(r$expr)) paste("slope of", x) else "intercept" }
            else if (length(r$expr) == 0) paste(r$latent, "(intercept)")
            else paste(r$latent, "for", x)
        }, "")
        lab <- if (parts$nlevels == 2) "Random effects" else
            paste0("Level-", l, " random effects (", parts$clusters[l - 1], ")")
        if (length(desc)) cli::cli_text("{lab}: {.field {desc}}")
    }
    cat("\n")

    cname_fmt <- vapply(seq_along(stat_names), function(i)
        format(stat_names[i], width = max(nchar(values[, i])), justify = "right"),
        character(1))
    cat(c(strrep(" ", nw), cname_fmt), fill = TRUE)

    titles <- c(
        Total = "Proportion of Total Variance",
        Within = "Proportion of Within-Cluster Variance",
        Between = "Proportion of Between-Cluster Variance",
        Level1 = "Proportion of Level-1 Variance",
        Level2 = "Proportion of Level-2 Variance",
        Level3 = "Proportion of Level-3 Variance"
    )
    ri <- 0L
    for (nm in blocks) {
        cli::cli_h3(titles[[nm]])
        for (r in seq_len(nrow(x[[nm]]))) {
            ri <- ri + 1L
            cat(paste0(rname_pad[ri], " "))
            cat(values[ri, , drop = FALSE], fill = TRUE)
        }
    }
    invisible(x)
}

#' Print method for `blimp_rsquare`
#' @param x A `blimp_rsquare` object from [`rsquare`].
#' @param digits Integer number of decimal places. Defaults to the value stored
#'   on `x` (or 3).
#' @param ... Unused.
#' @return `x`, invisibly.
#' @exportS3Method print blimp_rsquare
print.blimp_rsquare <- function(x, digits = attr(x, "digits"), ...) {
    if (is.null(digits)) digits <- 3
    render_rsquare(x, digits)
    invisible(x)
}
