#' @importFrom utils combn
NULL

#' Internal error function
#' Wrapper for `cli_abort` to not specify the call
#' @importFrom cli cli_abort
#' @noRd
throw_error <- function(message, ..., .envir = parent.frame(), .frame = .envir) {
    cli::cli_abort(message, ..., .envir = .envir, .frame = .frame, call = NULL)
}


#' Internal function for checking strings are identical with case insensitive
#' @noRd
is_equal <- function(a, b) {
    tolower(a) == tolower(b)
}

#' Marker for fixing a moderator at specific SIMPLE evaluated values
#'
#' Used inside [`simple_plot`] and [`jn_plot`] formulas to restrict the SIMPLE
#' rows to those whose moderator was evaluated at the given label(s).
#'
#' If `at()` is the only term after `|`, the moderators it names are also the
#' ones plotted, so `y ~ x | at(m = c("-1 SD", "+1 SD"))` shows just those two
#' values of `m` without having to name `m` twice.
#'
#' @param ... named arguments where each name is a moderator in the SIMPLE
#'   command and each value is a single label or a vector of labels
#'   (e.g., `"Q25"`, `"+1 SD"`, `"0"`, or a parameter name) to keep.
#'   Each label must be one that SIMPLE evaluated the moderator at; a label that
#'   is not is an error that lists the moderator's labels.
#' @returns Calling `at()` outside a formula raises an error; the function only
#'   has meaning when it appears in a `simple_plot()` or `jn_plot()` formula.
#' @seealso [`simple_plot`], [`jn_plot`], [`jn_map`], [`join`]
#' @examples
#' \dontrun{
#' # Pin `m2` at the SIMPLE label "0", leaving `m1` to color the lines
#' simple_plot(y ~ x | m1 + at(m2 = "0"), model)
#'
#' # Pin to a subset (vector of labels) -- `m2` still faces over those values
#' simple_plot(y ~ x | m1 + at(m2 = c("Q25", "Q75")), model)
#'
#' # Show only some of a single moderator's values (no bare name needed)
#' simple_plot(y ~ x | at(m1 = c("Q25", "Q50", "Q75")), model)
#'
#' # Use inside `jn_plot()` the same way
#' jn_plot(y ~ x | m1 + at(m2 = "+1 SD"), model)
#'
#' # In a 4-way fit, pin one moderator and map the slope surface over the other two
#' jn_map(y ~ x | m1 + m2 + at(m3 = "0"), four_way_model)
#' }
#' @export
at <- function(...) {
    throw_error(c(
        "{.fn at} is only valid inside a formula passed to {.fn simple_plot} or {.fn jn_plot}.",
        "i" = "Example: {.code simple_plot(y ~ x | m1 + at(m2 = \"0\"), model)}"
    ))
}

#' Internal: apply an `at()` filter to parsed SIMPLE columns
#' `parsed` is a list of parsed SIMPLE column names (each with `mods` and `vals`),
#' `keep` the columns that already match the outcome, focal and moderators, and
#' `at_filter` a named list of moderator -> allowed value(s). Stops when `at()` names
#' a moderator that is not in SIMPLE, or a value that none of the `keep` columns has,
#' so a mistyped label is an error rather than an empty selection.
#' @returns `keep`, restricted to the columns that satisfy every `at()` entry
#' @noRd
apply_at_filter <- function(parsed, keep, at_filter) {
    if (length(at_filter) == 0) return(keep)
    all_mods <- unique(unlist(lapply(parsed, `[[`, "mods")))
    bad <- setdiff(tolower(names(at_filter)), tolower(all_mods))
    if (length(bad) > 0) throw_error(c(
        "Moderators inside {.fn at} are not in the SIMPLE output: {bad}",
        i = "Available SIMPLE moderators: {all_mods}"
    ))
    # Value of moderator `nm` in parsed column `p` (NA when it has none)
    mod_value <- function(p, nm) p$vals[which(tolower(p$mods) == tolower(nm))[1]]
    # Check each requested value against those of the matching columns
    if (any(keep)) for (nm in names(at_filter)) {
        avail <- unique(stats::na.omit(vapply(parsed[keep], mod_value, character(1), nm = nm)))
        if (length(avail) == 0) next
        missing <- setdiff(at_filter[[nm]], avail)
        if (length(missing) > 0) throw_error(c(
            "Not in the SIMPLE output for {.field {nm}} in {.fn at}: {.val {missing}}",
            i = "Values of {.field {nm}} in SIMPLE: {.val {avail}}"
        ))
    }
    keep & vapply(parsed, function(p) {
        for (nm in names(at_filter)) {
            v <- mod_value(p, nm)
            if (is.na(v) || !(v %in% at_filter[[nm]])) return(FALSE)
        }
        TRUE
    }, logical(1))
}

#' Marker for bundling multiple SIMPLE moderators into one compound moderator
#'
#' Used inside [`simple_plot`] and [`jn_plot`] formulas to treat a set of
#' SIMPLE moderators as a single conceptual moderator. Each row's color/legend
#' label combines every component's `"name @ value"` so that, e.g., the dummy
#' codes of a nominal predictor render as one set of colored lines instead of
#' a sparse facet grid.
#'
#' Only the first bare term on the right-hand side of `|` may use `join(...)`
#' (that is, the color / x-axis position). Facet positions must remain plain
#' moderator names or `at(...)` calls.
#'
#' @param ... bare moderator names (at least two) to bundle together.
#' @returns Calling `join()` outside a formula raises an error; it only has
#'   meaning inside `simple_plot()` / `jn_plot()` formulas.
#' @seealso [`simple_plot`], [`jn_plot`], [`jn_map`], [`at`]
#' @examples
#' \dontrun{
#' # Nominal predictor with dummy codes -- bundle them as one moderator
#' simple_plot(y ~ x | join(group.1, group.2), model)
#'
#' # Combine with `at()` to pin an unrelated moderator
#' simple_plot(y ~ x | join(group.1, group.2) + at(z = "0"), model)
#'
#' # In a 4-way fit, collapse the two facet moderators so the bound
#' #   annotation goes back into each strip of the JN plot
#' jn_plot(y ~ x | m1 + join(m2, m3), four_way_model)
#' }
#' @export
join <- function(...) {
    throw_error(c(
        "{.fn join} is only valid inside a formula passed to {.fn simple_plot} or {.fn jn_plot}.",
        "i" = "Example: {.code simple_plot(y ~ x | join(mod.1, mod.2), model)}"
    ))
}

#' Round a numeric range outward to the nearest "nice" step.
#'
#' Used by `simple_plot()`, `jn_plot()`, and `jn_map()` to convert a
#' trimmed (e.g. 1%/99% quantile) data range into tidy axis endpoints
#' without `pretty()`-style overshoot (`pretty(c(-4.6, 5.2))` returns
#' `c(-6, -4, ..., 6)`; this helper returns `c(-5, 6)`).
#'
#' Step = `10 ^ floor(log10(span / 2))`, so for a span of ~2-20 we round
#' to whole numbers; for ~0.2-2 we round to 0.1; for ~20-200 we round to
#' 10; etc. The low end is rounded down, the high end up. Dividing by 2
#' shifts the boundary so a span of 12 still rounds to integers instead
#' of jumping to multiples of 10.
#' @noRd
nice_outward <- function(r) {
    if (length(r) != 2 || any(!is.finite(r))) return(r)
    span <- diff(r)
    if (span <= 0) return(r)
    step <- 10 ^ floor(log10(span / 2))
    c(floor(r[1] / step) * step,
      ceiling(r[2] / step) * step)
}

#' Numeric sort key for a single SIMPLE moderator value label.
#'
#' Maps `"Q25"` -> `0.25`, `"+1 SD"` / `"-1 SD"` -> `+1` / `-1`,
#' `"Mean"` -> `0`, `"Mean +/- k SD"` -> `+/-k`, a plain number string ->
#' its numeric value, otherwise `NA_real_`. Used to lay out factor levels
#' in their natural numeric order rather than the order Blimp happened to
#' emit them in.
#' @noRd
mod_value_sort_key <- function(label) {
    if (is.na(label) || !nzchar(label)) return(NA_real_)
    lab <- trimws(label)
    # Expression values (`(...)` or `(...) sd`) get NA -- sort to end.
    if (grepl("^\\(.*\\)(?:\\s+sd)?$", lab, perl = TRUE)) return(NA_real_)
    if (grepl("^Q[0-9.]+$", lab))
        return(as.numeric(sub("^Q", "", lab)) / 100)
    mean_re <- "^Mean\\s*(?:([+-])\\s*([0-9.]+)\\s*SD)?$"
    if (grepl(mean_re, lab, perl = TRUE)) {
        parts <- regmatches(lab, regexec(mean_re, lab, perl = TRUE))[[1]]
        if (nzchar(parts[2]) && nzchar(parts[3]))
            return(as.numeric(paste0(parts[2], parts[3])))
        return(0)
    }
    if (grepl("\\s*SD\\s*$", lab)) {
        n_sd <- suppressWarnings(as.numeric(sub("\\s*SD\\s*$", "", lab)))
        if (!is.na(n_sd)) return(n_sd)
    }
    n <- suppressWarnings(as.numeric(lab))
    if (!is.na(n)) return(n)
    NA_real_
}

#' Order a vector of formatted moderator labels by the underlying numeric
#' value(s). Labels look like `"name @ value"` for plain moderators and
#' `"name @ value, name @ value"` for compound (`join()`) moderators.
#'
#' Strips any trailing bound annotation (after `\n`), splits a compound label
#' on `", "` so `join()`-style strings are sorted lexicographically across
#' their components, and falls back to insertion order for labels whose
#' value can't be parsed as numeric.
#' @noRd
order_by_mod_value <- function(labels) {
    if (length(labels) == 0) return(integer(0))
    raw_parts <- lapply(labels, function(lbl) {
        no_bound <- sub("\n.*$", "", as.character(lbl))
        parts <- strsplit(no_bound, ", ", fixed = TRUE)[[1]]
        vapply(parts, function(p) sub("^[^@]*@\\s*", "", p), character(1))
    })
    keys <- lapply(raw_parts, function(rv)
        vapply(rv, mod_value_sort_key, double(1)))
    max_len <- max(vapply(keys, length, integer(1)))
    if (max_len == 0) return(seq_along(labels))
    cols <- lapply(seq_len(max_len), function(j)
        vapply(keys, function(k) if (length(k) >= j) k[j] else NA_real_,
               double(1)))
    do.call(order, c(cols, list(na.last = TRUE)))
}

#' Resolve a formula moderator name against the SIMPLE moderator list.
#'
#' If the supplied name appears directly in `simple_mods`, it's returned as-is.
#' Otherwise, if the name is a nominal variable of the model, the function returns
#' its dummy codes ([nominal_dummies()]) that are in `simple_mods` as a character
#' vector so the caller can treat them as a compound moderator.
#' @noRd
resolve_mod_name <- function(name, simple_mods, model) {
    if (tolower(name) %in% tolower(simple_mods)) return(name)
    dummies <- nominal_dummies(model)
    codes <- dummies$name[tolower(dummies$variable) == tolower(name)]
    matches <- simple_mods[tolower(simple_mods) %in% tolower(codes)]
    if (length(matches) > 0) return(matches)
    name
}

#' The nominal variable whose dummy codes `names` are, or NULL
#'
#' Returns the variable name when every element of `names` is a dummy code of the
#' same nominal variable of the model ([nominal_dummies()]).
#' @noRd
nominal_dummy_base <- function(names, model) {
    dummies <- nominal_dummies(model)
    base <- unique(dummies$variable[match(tolower(names), tolower(dummies$name))])
    if (length(base) == 1 && !is.na(base)) base
}

#' Category labels for the dummy codes of a nominal variable
#'
#' `codes` names each dummy in `names` (lower case) with its category code, in
#' numeric order. The reference category is the code in the imputed data that has
#' none of the variable's dummies; it is "reference" when the data cannot tell it.
#' @noRd
nominal_categories <- function(names, base, model) {
    dummies <- nominal_dummies(model)
    dummies <- dummies[tolower(dummies$variable) == tolower(base), ]
    dummies <- dummies[order(dummies$category), ]
    used <- dummies[tolower(dummies$name) %in% tolower(names), ]
    ind <- tolower(names(model@average_imp)) == tolower(base)
    ref <- if (sum(ind) == 1) setdiff(sort(unique(model@average_imp[, ind])), dummies$category)
    list(
        reference = if (length(ref) == 1) as.character(ref) else "reference",
        codes = stats::setNames(as.character(used$category), tolower(used$name))
    )
}

#' Category of a nominal variable from the values of its dummy codes
#'
#' `dummies` and `vals` are a SIMPLE row's dummy codes and their values; `cats`
#' comes from `nominal_categories()`. Returns the code of the category whose
#' dummy is 1, the reference when all are 0, or NULL when the values are not
#' 0/1 dummy values.
#' @noRd
nominal_value <- function(dummies, vals, cats) {
    v <- suppressWarnings(as.numeric(vals))
    if (anyNA(v) || !all(v %in% c(0, 1)) || sum(v) > 1) return(NULL)
    if (sum(v) == 0) return(cats$reference)
    unname(cats$codes[tolower(dummies[v == 1])])
}

#' Drop the cluster identifier from latent group means in a two-level model
#'
#' Blimp labels a latent group mean `x.mean[<cluster>]`. With one cluster
#' identifier that is always the same mean, so it is named `x.mean`. With more
#' than one the identifier says which mean it is, and the names are unchanged.
#' @noRd
short_mean_names <- function(names, model) {
    if (length(names) == 0 || length(diag_clusterids(model)) != 1) return(names)
    gsub("\\.mean\\[[^]]*\\]", ".mean", names, ignore.case = TRUE)
}

#' Parse a plot formula, naming latent group means as [short_mean_names()] does
#' @noRd
parse_model_formula <- function(formula, model) {
    pf <- parse_plot_formula(formula)
    short <- function(x) short_mean_names(x, model)
    pf$focal          <- short(pf$focal)
    pf$bare_mods      <- short(pf$bare_mods)
    pf$mod_components <- lapply(pf$mod_components, short)
    names(pf$mod_components) <- short(names(pf$mod_components))
    names(pf$at_filter)      <- short(names(pf$at_filter))
    pf
}

#' Parse the RHS of a simple_plot / jn_plot formula
#'
#' Walks the formula's right-hand side language tree to extract the focal
#' predictor, the bare moderator symbols (in order), and any held-constant
#' filter values supplied via `at(...)`. The resulting `bare_mods` are
#' returned as a character vector; the first is treated as the color/legend
#' moderator and any extras are facets. `at_filter` is a named list whose
#' names are moderator names and values are character vectors of allowed
#' SIMPLE labels.
#' @noRd
parse_plot_formula <- function(formula) {
    if (!inherits(formula, "formula") || length(formula) != 3)
        throw_error(c(
            "The {.arg formula} was not correctly specified.",
            "Must have the form: `outcome ~ focal | moderator`"
        ))

    out_lang <- formula[[2]]
    rhs      <- formula[[3]]

    # The standard `outcome ~ focal | moderator` form always has a top-level `|`
    # on the RHS. Its absence marks the compound-parameter (PARAM) form, where
    # the focal is a parameter expression and the whole RHS names the
    # moderator(s). The focal label may be written unquoted (`b4 + b7*mod ~ mod`)
    # or quoted (`"b4 + b7*mod" ~ mod`); `deparse` recovers it either way, and
    # matching is whitespace/case-insensitive downstream.
    rhs_has_pipe <- is.call(rhs) && identical(rhs[[1]], as.name("|")) &&
        length(rhs) == 3

    if (!rhs_has_pipe) {
        label <- if (is.character(out_lang)) out_lang
                 else paste(deparse(out_lang), collapse = " ")
        parsed <- parse_mod_terms(rhs)
        return(list(
            is_param       = TRUE,
            outcome        = NA_character_,
            focal          = trimws(label),
            bare_mods      = parsed$bare_mods,
            mod_components = parsed$mod_components,
            at_filter      = parsed$at_filter
        ))
    }

    focal_lang <- rhs[[2]]
    mod_lang   <- rhs[[3]]

    parsed <- parse_mod_terms(mod_lang)
    list(
        is_param       = FALSE,
        outcome        = as.character(out_lang),
        # Blimp's labels have no spaces (`x*z`), but `deparse` adds them
        focal          = if (is.call(focal_lang)) gsub("\\s+", "", deparse1(focal_lang))
                         else as.character(focal_lang),
        bare_mods      = parsed$bare_mods,
        mod_components = parsed$mod_components,
        at_filter      = parsed$at_filter
    )
}

#' Walk the moderator side of a plot formula (the RHS of `|`, or the whole RHS
#' for a PARAM formula), collecting bare moderators, `join(...)` compounds, and
#' `at(...)` pins. Shared by both `parse_plot_formula` branches.
#' @noRd
parse_mod_terms <- function(mod_lang) {
    # Walk `+` tree to collect terms
    walk_plus <- function(e) {
        if (is.call(e) && length(e) == 3 && identical(e[[1]], as.name("+"))) {
            c(walk_plus(e[[2]]), walk_plus(e[[3]]))
        } else list(e)
    }
    terms <- walk_plus(mod_lang)

    # A moderator name: a symbol, a string, or a latent mean `x.mean[cluster]`
    is_mod_name <- function(e) is.name(e) || is.character(e) ||
        (is.call(e) && identical(e[[1]], as.name("[")))
    mod_name <- function(e) if (is.call(e)) deparse1(e) else as.character(e)

    bare_mods      <- character()       # display names (per logical moderator)
    mod_components <- list()            # display name -> char vec of SIMPLE mod names
    at_filter      <- list()

    for (t in terms) {
        if (is.call(t) && identical(t[[1]], as.name("at"))) {
            args <- as.list(t)[-1]
            if (length(args) == 0 || is.null(names(args)) || any(!nzchar(names(args))))
                throw_error("{.fn at} requires named arguments, e.g. {.code at(m2 = \"0\")}.")
            for (nm in names(args)) {
                val <- tryCatch(eval(args[[nm]], envir = baseenv()),
                                error = function(e) {
                                    throw_error(c(
                                        "Could not evaluate the value for {.field {nm}} inside {.fn at}.",
                                        i = "Values must be literal strings, numbers, or `c(...)` of those."
                                    ))
                                })
                at_filter[[nm]] <- as.character(val)
            }
        } else if (is.call(t) && identical(t[[1]], as.name("join"))) {
            args <- as.list(t)[-1]
            if (length(args) < 2)
                throw_error("{.fn join} requires at least 2 moderators.")
            comps <- vapply(args, function(a) {
                if (!is_mod_name(a))
                    throw_error("Arguments to {.fn join} must be bare moderator names.")
                mod_name(a)
            }, character(1))
            label <- paste(comps, collapse = ", ")
            bare_mods <- c(bare_mods, label)
            mod_components[[label]] <- comps
        } else if (is_mod_name(t)) {
            nm <- mod_name(t)
            bare_mods <- c(bare_mods, nm)
            mod_components[[nm]] <- nm
        } else {
            throw_error(c(
                "Unrecognized moderator term: {.code {deparse(t)}}",
                i = "Allowed: bare moderator names, {.fn at} calls, and {.fn join} calls."
            ))
        }
    }

    # `at()` only ever filters values. When it is the whole moderator side,
    # there is no bare name saying which moderator to plot, so take the
    # filtered ones: `focal | at(m = c(...))` reads as `focal | m + at(m = c(...))`.
    if (length(bare_mods) == 0 && length(at_filter) > 0) {
        bare_mods <- names(at_filter)
        for (nm in bare_mods) mod_components[[nm]] <- nm
    }

    list(
        bare_mods      = bare_mods,
        mod_components = mod_components,
        at_filter      = at_filter
    )
}

#' Parse the "<m1> @ <v1>{ <continuation> }*" tail of a SIMPLE effect label
#' into aligned `mods` / `vals` character vectors.
#'
#' Continuations are separated from the previous clause by either `", "`
#' (Blimp's soft-wrap, emitted when the label exceeds ~29 chars) or plain
#' whitespace. Values may be multi-token (`"Mean + 1 SD"`, etc.).
#' @noRd
parse_effect_clauses <- function(rest) {
    # Boundary between two "<mod> @ <value>" clauses: either ", " or plain
    # whitespace, with a zero-width lookahead for the next "<name> @ " token.
    boundary_re <- "(?:,\\s+|\\s+)(?=[^\\s,@]+\\s+@\\s+)"
    pair_re     <- "^\\s*([^\\s,@]+)\\s+@\\s+(.*?)\\s*$"

    clauses <- strsplit(rest, boundary_re, perl = TRUE)[[1]]
    if (length(clauses) == 0)
        return(list(mods = character(0), vals = character(0)))

    mods <- character(length(clauses))
    vals <- character(length(clauses))
    for (i in seq_along(clauses)) {
        p <- regmatches(clauses[i], regexec(pair_re, clauses[i], perl = TRUE))[[1]]
        if (length(p) == 3) {
            mods[i] <- p[2]
            vals[i] <- p[3]
        }
    }

    keep <- nzchar(mods)
    list(mods = mods[keep], vals = vals[keep])
}

#' Parse a vector of Blimp SIMPLE column names into structured pieces.
#'
#' Per the SIMPLE-output spec, each column name (with the `INTER:`/`SLOPE:`
#' KIND prefix already stripped) has the form
#'   `"<outcome> ~ <focal> | <m1> @ <v1>{ <continuation> }*"`
#' where each continuation is `"<m> @ <v>"` separated from the previous clause
#' by either `", "` (Blimp's soft-wrap, emitted when the label exceeds ~29
#' chars) or plain whitespace. `<outcome>` may itself contain spaces; we split
#' on the FIRST `" ~ "`. Values may be multi-token (`"Mean + 1 SD"`, etc.).
#'
#' Returns a list with one entry per input column, each a list with fields
#' `outcome`, `predictor`, `mods` (character vector), `vals` (character vector
#' aligned with `mods`).
#' @noRd
parse_simple_colnames <- function(col_names) {

    blank_result <- function(outcome = character(0), focal = character(0)) {
        list(outcome = outcome, predictor = focal,
             mods = character(0), vals = character(0))
    }

    lapply(col_names, function(col_name) {
        tilde_idx <- regexpr(" ~ ", col_name, fixed = TRUE)
        if (tilde_idx < 0) return(blank_result())
        outcome <- substr(col_name, 1, tilde_idx - 1)
        effect  <- substr(col_name, tilde_idx + 3L, nchar(col_name))

        # Effect_label is "<focal> | <mod> @ <value>{ <continuation> }*";
        # split off the focal at the FIRST " | ".
        pipe_idx <- regexpr(" | ", effect, fixed = TRUE)
        if (pipe_idx < 0) return(blank_result(outcome))
        focal <- trimws(substr(effect, 1, pipe_idx - 1))
        rest  <- substr(effect, pipe_idx + 3L, nchar(effect))

        cl <- parse_effect_clauses(rest)
        list(outcome = outcome, predictor = focal,
             mods = cl$mods, vals = cl$vals)
    })
}

#' Parse a vector of Blimp SIMPLE `PARAM:` column names into structured pieces.
#'
#' Compound-parameter conditional effects are saved with a different header
#' shape than `INTER:`/`SLOPE:`: there is no `<outcome> ~` prefix. With the
#' `PARAM: ` KIND prefix already stripped, each name has the form
#'   `"<label> | <m1> @ <v1>{ <continuation> }*"`
#' where `<label>` is the focal expression the user wrote in SIMPLE (e.g.
#' `"b4 + b7*mod"`). Returns a list with one entry per column, each a list
#' with fields `label`, `mods` (character vector), and `vals` (aligned with
#' `mods`).
#' @noRd
parse_param_colnames <- function(col_names) {
    lapply(col_names, function(col_name) {
        pipe_idx <- regexpr(" | ", col_name, fixed = TRUE)
        if (pipe_idx < 0)
            return(list(label = trimws(col_name),
                        mods = character(0), vals = character(0)))
        label <- trimws(substr(col_name, 1, pipe_idx - 1))
        rest  <- substr(col_name, pipe_idx + 3L, nchar(col_name))
        cl <- parse_effect_clauses(rest)
        list(label = label, mods = cl$mods, vals = cl$vals)
    })
}

#' Normalize a compound-parameter focal label for matching: drop all
#' whitespace and lowercase, so `"b4 + b7*mod"` and `"b4+b7*mod"` compare equal.
#' @noRd
normalize_param_label <- function(x) {
    tolower(gsub("\\s+", "", x))
}

#' Convert a SIMPLE moderator value label to a numeric point on the
#' moderator axis (relative to `mu`).
#'
#' Per the SIMPLE-output spec value table, recognised forms (precedence-
#' ordered so later forms cannot collide with earlier ones):
#'   1. `"(expr)"`, `"(expr) sd"`  -- runtime expression of model parameters;
#'                                    not yet evaluated. Returns `NA` with a
#'                                    one-time warning.
#'   2. `"Q<NN>"`                  -- empirical quantile of `mod_data`.
#'   3. `"Mean"`, `"Mean +/- k SD"`-- mean (+/- k * sd) of `mod_data`.
#'   4. `"+k SD"`, `"-k SD"`       -- centered SD offset (equivalent to the
#'                                    Mean +/- k form above).
#'   5. Numeric literal            -- taken at face value.
#'   6. Parameter name             -- posterior mean across `iterations`.
#'
#' `mod_data` may be `NULL` when the moderator is not present in
#' `model@average_imp`; data-dependent branches then return `NA_real_`.
#' @noRd
mod_label_to_numeric <- function(label, mod_data, iterations, mu = 0) {
    lab <- trimws(label)
    if (grepl("^\\(.*\\)(?:\\s+sd)?$", lab, perl = TRUE)) {
        warn_expr_simple_value(lab)
        return(NA_real_)
    }
    if (grepl("^Q[0-9.]+$", lab)) {
        if (is.null(mod_data)) return(NA_real_)
        q <- as.numeric(sub("^Q", "", lab)) / 100
        return(unname(quantile(mod_data, q, na.rm = TRUE)) - mu)
    }
    mean_re <- "^Mean\\s*(?:([+-])\\s*([0-9.]+)\\s*SD)?$"
    if (grepl(mean_re, lab, perl = TRUE)) {
        if (is.null(mod_data)) return(NA_real_)
        parts <- regmatches(lab, regexec(mean_re, lab, perl = TRUE))[[1]]
        k <- if (nzchar(parts[2]) && nzchar(parts[3])) {
            as.numeric(paste0(parts[2], parts[3]))
        } else 0
        return(mean(mod_data, na.rm = TRUE) +
               k * sd(mod_data, na.rm = TRUE) - mu)
    }
    if (grepl("\\s*SD\\s*$", lab)) {
        n_sd <- suppressWarnings(as.numeric(sub("\\s*SD\\s*$", "", lab)))
        if (!is.na(n_sd)) {
            if (is.null(mod_data)) return(NA_real_)
            # Blimp evaluates `+/-k SD` at `mean(data) + k * sd(data)` in the
            # raw metric. For centered moderators `mu == mean(data)`, so the
            # offset cancels and we get `k * sd(data)` (the previous behavior).
            # For uncentered moderators `mu == 0`, this returns the raw
            # `mean(data) + k * sd(data)` that Blimp actually used.
            return(n_sd * sd(mod_data, na.rm = TRUE) +
                   (mean(mod_data, na.rm = TRUE) - mu))
        }
    }
    # Numeric literals and parameter-name values are already expressed in the
    # moderator's *model* metric (centered when the moderator is centered, raw
    # otherwise) -- the same metric as the plot axis -- so they are taken
    # as-is. This differs from the `Q..`/`SD` branches above, which rebuild a
    # raw value from `mod_data` and therefore subtract `mu`. (Subtracting `mu`
    # here double-centered them, e.g. Blimp's "@ 0" landed at `-mean(data)`.)
    nval <- suppressWarnings(as.numeric(lab))
    if (!is.na(nval)) return(nval)
    ind <- param_column_index(lab, iterations)
    if (length(ind) == 1) return(mean(iterations[[ind]]))
    NA_real_
}

#' Locate the `iterations` column holding a named model parameter.
#'
#' Parameters declared in Blimp's `PARAMETERS:` block are stored with a
#' `"Parameter:."` tag in `model@iterations` (and `"Parameter: "` in the
#' estimates row names), so a bare SIMPLE value label such as `"w_low"` never
#' matches the stored column name directly. Try the name as-is first, then
#' again with that tag stripped.
#'
#' @return The single matching column index, or `integer(0)` when the name is
#'   unknown or ambiguous.
#' @noRd
param_column_index <- function(label, iterations) {
    if (NROW(iterations) == 0) return(integer(0))
    cn <- colnames(iterations)
    if (is.null(cn)) return(integer(0))
    lab <- tolower(trimws(label))
    ind <- which(tolower(cn) == lab)
    if (length(ind) == 1) return(ind)
    bare <- trimws(sub("^parameter:[.[:space:]]*", "", tolower(cn)))
    ind <- which(bare == lab)
    if (length(ind) == 1) return(ind)
    integer(0)
}

#' One-time warning for expression-valued SIMPLE points.
#' @noRd
warn_expr_simple_value <- local({
    seen <- character(0)
    function(label) {
        if (label %in% seen) return(invisible())
        seen <<- c(seen, label)
        cli::cli_alert_warning(c(
            "Expression-valued SIMPLE points (e.g. {.code {label}}) cannot ",
            "yet be placed numerically on a JN axis; affected rows will be ",
            "dropped from the fit."
        ))
    }
})

#' Parse CSV header line respecting parentheses and quotes
#'
#' @description
#' Splits a CSV header line on commas, but treats commas inside parentheses
#' or quotes as part of the field name rather than delimiters. This handles
#' variable names like "yjt(x,0)" or quoted names like "variable(x,0)".
#'
#' @param header_line Character string containing the CSV header line
#' @return Character vector of field names
#' @noRd
parse_csv_header <- function(header_line) {
    if (length(header_line) == 0 || header_line == "") {
        return(character(0))
    }

    chars <- strsplit(header_line, "")[[1]]
    fields <- character()
    current_field <- character()
    paren_depth <- 0
    in_quotes <- FALSE

    for (char in chars) {
        if (char == '"' && (length(current_field) == 0 ||
                           current_field[length(current_field)] != "\\")) {
            in_quotes <- !in_quotes
            current_field <- c(current_field, char)
        } else if (!in_quotes && char == "(") {
            paren_depth <- paren_depth + 1
            current_field <- c(current_field, char)
        } else if (!in_quotes && char == ")") {
            paren_depth <- paren_depth - 1
            current_field <- c(current_field, char)
        } else if (char == "," && paren_depth == 0 && !in_quotes) {
            fields <- c(fields, paste(current_field, collapse = ""))
            current_field <- character()
        } else {
            current_field <- c(current_field, char)
        }
    }

    if (length(current_field) > 0) {
        fields <- c(fields, paste(current_field, collapse = ""))
    }

    # Remove surrounding quotes from fields if present
    fields <- gsub('^"(.*)"$', '\\1', fields)

    return(fields)
}

#' Read Blimp's influence output
#'
#' @description
#' Reads the `influence.csv` file Blimp writes with `--influence`. The file has
#' one row per case and three columns per eligible outcome
#' (`<dv>.leverage`, `<dv>.cooks`, `<dv>.variance`). Non-finite values are
#' written as `nan`.
#'
#' @param file Path to `influence.csv`
#' @return A `data.frame`, empty if the file does not exist
#' @noRd
read_influence <- function(file) {
    if (!file.exists(file)) return(data.frame())
    out <- read.csv(
        file, skip = 1, header = FALSE,
        na.strings = c("NA", "nan", "NaN", "-nan")
    )
    names(out) <- file |> readLines(1) |> parse_csv_header()
    out[] <- lapply(out, as.numeric)
    out
}

#' Internal function for the names of a variable's parameters as `summary()` prints them
#' The variable at the start of each row name is replaced by an indent.
#' @noRd
parameter_labels <- function(names, variable) {
    own <- startsWith(tolower(names), paste0(tolower(variable), " "))
    names[own] <- paste0("   ", substring(names[own], nchar(variable) + 2L))
    names <- gsub(' ~', '', names)
    names <- gsub(' R2:', '', names)
    names <- gsub('\\(standardized\\)', '', names)
    names <- gsub('residual variance', 'Residual Var.', names)
    gsub('residual SD', 'Residual SD', names)
}

#' Calculate maximum parameter name width across multiple variables for alignment
#' 
#' @description
#' Calculates the maximum character width of parameter names across multiple 
#' variables to ensure consistent alignment in multivariate model output.
#' Applies the same parameter name cleaning logic as the summary method.
#' 
#' @details
#' This function processes parameter names for multiple variables and finds the
#' maximum width after applying standard cleaning operations:
#' - Remove variable prefixes and replace with standard spacing
#' - Clean special characters and standardize terminology  
#' - Add extra spacing for correlation/covariance parameters to align with main variables
#' 
#' Used internally to coordinate alignment between main variables and their
#' associated correlation models in multivariate output.
#'
#' @param object A blimp_obj containing model results
#' @param variables Character vector of variable names to process
#' @return Integer representing the maximum parameter name width in characters
#' @noRd
calculate_max_par_width <- function(object, variables) {
    # Extract outcome name information
    oname <- attr(object@iterations, "outcome_name")
    if (is.null(oname)) return(0)
    
    oname <- tolower(oname)
    max_width <- 0
    
    # Process each variable to find maximum parameter name width
    for (variable in variables) {
        # Find parameters for this variable
        sel <- which(oname == tolower(variable))
        if (length(sel) > 0) {
            est <- object@estimates[sel, , drop = FALSE]
            
            # Apply identical cleaning logic as summary method
            clean_names <- parameter_labels(rownames(est), variable)
            
            # Add extra prefix spacing for correlation/covariance models
            # This ensures alignment with main variable parameters like "   Intercept"
            if (any(grepl("^(Cov|Cor)\\(", clean_names))) {
                clean_names <- paste0("   ", clean_names)
            }
            
            # Update maximum width across all variables
            var_max_width <- max(nchar(clean_names))
            max_width <- max(max_width, var_max_width)
        }
    }
    
    return(max_width)
}


#' Find Boundaries in a Binary Function
#'
#' Locates all boundaries where a function transitions between 0 and 1 using
#' a hybrid approach: coarse grid search for detection followed by binary
#' search refinement.
#'
#' @param f A function that takes a single numeric input and returns 0 or 1.
#' @param lower Numeric. Lower bound of the search interval.
#' @param upper Numeric. Upper bound of the search interval.
#' @param n_initial Integer. Number of points in the initial coarse grid search
#'   used to locate approximate boundary positions. Higher values improve
#'   detection of closely-spaced boundaries but increase computation time.
#'   Default is 100.
#' @param refine_tol Numeric. Tolerance for binary search refinement. The
#'   algorithm refines each boundary until the interval width is smaller than
#'   this value. Smaller values give higher precision but require more function
#'   evaluations. Default is 1e-12.
#' @param max_iter Integer. Maximum number of iterations for binary search
#'   refinement per boundary. Prevents infinite loops if tolerance cannot be
#'   achieved. Default is 1000.
#' @param adaptive Logical. If TRUE, performs additional refinement in regions
#'   where boundaries are detected to be closely spaced (within 1/1000 of the
#'   total range). This helps resolve boundaries that may be missed by the
#'   initial coarse grid. Default is TRUE.
#'
#' @return Numeric vector of boundary locations where the function transitions
#'   from 0 to 1 or 1 to 0, sorted in ascending order. Returns `numeric(0)` if
#'   no boundaries are found.
#'
#' @examples
#' # Simple step function
#' f <- function(x) as.numeric(x > 0.5)
#' find_boundaries(f, 0, 1)
#'
#' # Multiple boundaries
#' f <- function(x) as.numeric((x > 0.2 & x < 0.4) | (x > 0.6 & x < 0.8))
#' find_boundaries(f, 0, 1, n_initial = 200)
#' @noRd
find_boundaries <- function(
        f, lower, upper,
        n_initial = 100,
        refine_tol = 1e-12,
        max_iter = 1000,
        adaptive = TRUE) {

    # Cache for function evaluations
    cache <- new.env(hash = TRUE)
    call_count <- 0

    # Cached wrapper
    f_cached <- function(x) {
        key <- sprintf("%.15f", x)  # More precise key
        if (exists(key, envir = cache)) {
            return(get(key, envir = cache))
        }
        call_count <<- call_count + 1
        val <- f(x)
        assign(key, val, envir = cache)
        return(val)
    }

    # Stage 1: Initial grid
    x_values <- seq(lower, upper, length.out = n_initial)
    results <- sapply(x_values, f_cached)
    transitions <- which(diff(results) != 0)

    # No boundaries found
    if (length(transitions) == 0) return(numeric(0))

    # Stage 2: Binary search refinement
    boundaries <- vapply(transitions, function(idx) {
        binary_search_boundary(
            f_cached,
            x_values[idx],
            x_values[idx + 1],
            results[idx],
            results[idx + 1],
            tol = refine_tol,
            max_iter = max_iter
        )
    }, FUN.VALUE = numeric(1))

    # Stage 3: Adaptive refinement if needed
    if (adaptive && length(boundaries) > 1) {
        boundaries <- refine_close_boundaries(
            f_cached, boundaries, lower, upper, refine_tol, n_initial
        )
    }
    return(boundaries)
}

# Binary search with cached function
binary_search_boundary <- function(f_cached,
                                   lower, upper,
                                   f_lower, f_upper,
                                   tol = 1e-12, max_iter = 100) {

    iter <- 0
    while ((upper - lower) > tol && iter < max_iter) {
        mid <- (lower + upper) / 2
        f_mid <- f_cached(mid)

        if (f_mid == f_lower) {
            lower <- mid
            f_lower <- f_mid
        } else {
            upper <- mid
            f_upper <- f_mid
        }
        iter <- iter + 1
    }

    return((lower + upper) / 2)
}

# Adaptive refinement for closely-spaced boundaries
refine_close_boundaries <- function(f_cached, boundaries, lower, upper,
                                           tol, n_initial) {

    sorted_b <- sort(boundaries)
    min_spacing <- (upper - lower) / (n_initial * 2)

    # Find regions with closely spaced boundaries
    if (length(sorted_b) > 1) {
        spacing <- diff(sorted_b)
        close_pairs <- which(spacing < min_spacing)

        if (length(close_pairs) > 0) {
            # Process each region with close boundaries
            for (idx in close_pairs) {
                region_lower <- max(lower, sorted_b[idx] - min_spacing * 2)
                region_upper <- min(upper, sorted_b[idx + 1] + min_spacing * 2)

                # Finer grid in this region
                n_fine <- min(200, n_initial * 3)
                x_fine <- seq(region_lower, region_upper, length.out = n_fine)
                results_fine <- sapply(x_fine, f_cached)
                transitions_fine <- which(diff(results_fine) != 0)

                if (length(transitions_fine) > 0) {
                    # Refine boundaries in this region
                    new_boundaries <- vapply(transitions_fine, function(i) {
                        binary_search_boundary(
                            f_cached,
                            x_fine[i],
                            x_fine[i + 1],
                            results_fine[i],
                            results_fine[i + 1],
                            tol = tol,
                            max_iter = 100
                        )
                    }, FUN.VALUE = numeric(1))

                    # Replace old boundaries with refined ones
                    boundaries <- c(
                        boundaries[boundaries < region_lower | boundaries > region_upper],
                        new_boundaries
                    )
                }
            }
        }
    }
    return(sort(unique(round(boundaries, digits = -log10(tol)))))
}

# Model information from Blimp's output ========================================
#
# Facts about the fitted model are read from the DATA INFORMATION and MODEL
# INFORMATION header Blimp prints, not from the user's syntax (the one exception
# is `diag_declared_vars()`, for types Blimp does not print). In that header
# a list of names is whitespace separated and may continue on following lines,
# which are indented deeper than the line holding the label. Blimp only breaks
# a line between names, never inside one.

#' Internal function to obtain the information header of Blimp's output
#' From `DATA INFORMATION:` up to the `MODELS` listing or, without one, the next
#' top-level heading (a line indented by at most one space; rblimp indents the
#' warnings heading by one). Trailing white space is dropped.
#' @noRd
info_lines <- function(model) {
    out <- sub("[[:space:]]+$", "", as.character(model@output))
    start <- match("DATA INFORMATION:", out)
    if (is.na(start)) {
        cli::cli_warn(
            c(
                "Blimp's output has no {.field DATA INFORMATION} section.",
                i = "Centering, predictor types, and cluster identifiers cannot be read from it."
            ),
            .frequency = "regularly", .frequency_id = "rblimp_no_information_header"
        )
        return(character(0))
    }
    out <- out[-seq_len(start)]
    inside <- c("MODEL INFORMATION:", "VARIABLES IN IMPUTATION MODEL:")
    end <- which(out == "  MODELS" | (grepl("^ ?[^[:space:]]", out) & !out %in% inside))[1]
    if (is.na(end)) out else out[seq_len(end - 1)]
}

#' Internal function to obtain one section of the information header
#' The lines under the heading line `heading`, up to the next blank line.
#' @noRd
info_section <- function(lines, heading) {
    i <- match(heading, lines)
    if (is.na(i)) return(character(0))
    body <- lines[-seq_len(i)]
    end <- which(!nzchar(body))[1]
    if (is.na(end)) body else body[seq_len(end - 1)]
}

#' Internal function to obtain the names listed after a label
#' Collects the names on every `label:` line of `lines` and on its continuation
#' lines (the following lines indented deeper than the label line).
#' @noRd
info_names <- function(lines, label) {
    indent <- attr(regexpr("^ *", lines), "match.length")
    text <- character(0)
    for (i in which(startsWith(substring(lines, indent + 1), paste0(label, ":")))) {
        text <- c(text, substring(lines[i], indent[i] + nchar(label) + 2))
        j <- i + 1
        while (j <= length(lines) && nzchar(lines[j]) && indent[j] > indent[i]) {
            text <- c(text, lines[j])
            j <- j + 1
        }
    }
    names <- unlist(strsplit(paste(text, collapse = " "), "[[:space:]]+"))
    unique(names[nzchar(names)])
}

#' Internal function to find the outcome names of a model that include a variable
#' An outcome name is a variable (`y`), a function of one (`var(y)`), or several separated
#' by spaces (`y1 y2`, their covariances). Case is ignored, as in Blimp.
#' @noRd
outcome_includes <- function(outcomes, variable) {
    vapply(tolower(outcomes), \(x) {
        tolower(variable) %in% c(x, diag_outcome_base(x)$base, strsplit(x, " ", fixed = TRUE)[[1]])
    }, TRUE, USE.NAMES = FALSE)
}

#' Internal function to find the parameters of a variable's model
#' A nominal variable selects the equations of its dummy codes. Returns no rows for a
#' parameter number or a name that is not an outcome.
#' @noRd
outcome_rows <- function(model, variable) {
    if (!is.character(variable)) return(integer(0))
    outcomes <- attr(model@iterations, "outcome_name")
    rows <- which(outcome_includes(outcomes, variable))
    if (length(rows)) return(rows)
    dummies <- nominal_dummies(model)
    which(outcomes %in% dummies$name[tolower(dummies$variable) == tolower(variable)])
}

#' Internal function to remove Blimp's own words from the parameter labels it saves
#' A label is a predictor's name with words around it: `L2 x`, `L2 x, Intercept`, or
#' `L2 (i), x`. The words are removed only where Blimp writes them, because a predictor's
#' name can contain them too (`HLM_L2`). No name contains a space.
#' @noRd
strip_label_words <- function(label) {
    # `L2 (standardized)` is a predictor named `L2`
    label <- sub("^L[23](:| \\(i\\),)? (?!\\(standardized\\)$)", "", label, perl = TRUE)
    label <- sub("^Grand Mean", "", label)
    label <- sub("(^| )Residual (Var\\.|SD)$", "", label)
    # a random intercept with its cluster identifier keeps the identifier (`Intercept[id]`)
    label <- gsub("(^|, )Intercept\\[", "[", label)
    sub("(^|, )Intercept( \\(i\\))?$", "", label)
}

#' Internal function to add the level to predictor model slopes that share a name
#' A predictor's own model has a slope at each level (`x ~ z (level-1)`, `x ~ z (level-2)`).
#' `level` is NA for other parameters.
#' @noRd
add_slope_level <- function(names, level) {
    shared <- !is.na(level) & (duplicated(names) | duplicated(names, fromLast = TRUE))
    names[shared] <- paste0(names[shared], " (", level[shared], ")")
    names
}

#' Internal function to obtain the nominal variables and their dummy codes
#' Reads the `Nominal Dummy Codes:` listing (`n = n.2 n.3`, one variable per entry,
#' continued on following lines). Returns a named list, variable -> dummy code names.
#' @noRd
info_nominal <- function(lines) {
    i <- match("  Nominal Dummy Codes:", lines)
    if (is.na(i)) return(list())
    body <- lines[-seq_len(i)]
    # The listing ends at the next entry of the header, which is indented as the heading is
    end <- which(nzchar(body) & attr(regexpr("^ *", body), "match.length") <= 2)[1]
    if (!is.na(end)) body <- body[seq_len(end - 1)]
    body <- body[nzchar(body)]
    starts <- grepl("^ *[^[:space:]]+ =( |$)", body)
    if (!any(starts)) return(list())
    entries <- split(body, cumsum(starts))[as.character(seq_len(sum(starts)))]
    out <- lapply(entries, \(e) {
        names <- unlist(strsplit(trimws(paste(e, collapse = " ")), "[[:space:]]+"))
        names[-(1:2)]
    })
    names(out) <- vapply(entries, \(e) sub("^ *([^[:space:]]+) =.*$", "\\1", e[1]), "")
    out
}

#' Internal function to look up the dummy codes Blimp lists for the nominal variables
#' One row for each dummy code: its name, its variable, and the category it stands for.
#' @noRd
nominal_dummies <- function(model) {
    nominal <- info_nominal(info_lines(model))
    name <- as.character(unlist(nominal, use.names = FALSE))
    variable <- as.character(rep(names(nominal), lengths(nominal)))
    data.frame(name = name, variable = variable, category = as.numeric(substring(name, nchar(variable) + 2L)))
}

#' Internal function to obtain the centered variables of the model
#' `type` keeps only the `"grandmean"` or `"groupmean"` centered ones. A centered
#' latent cluster mean of `x` is returned as `x.mean`.
#' @noRd
center_vars <- function(model, type = c("grandmean", "groupmean")) {
    lines <- info_lines(model)
    labels <- c(grandmean = "Grand Mean Centered", groupmean = "Group Mean Centered")[type]
    predictors <- info_section(lines, "  CENTERED PREDICTORS")
    means <- info_section(lines, "  LATENT CLUSTER MEANS")
    out <- character(0)
    for (label in labels) {
        cluster_means <- info_names(means, label)
        if (length(cluster_means)) cluster_means <- paste0(cluster_means, ".mean")
        out <- c(out, info_names(predictors, label), cluster_means)
    }
    unique(out)
}

#' Internal function to select one row per unit of the level a variable is measured at
#' A variable that is constant within a cluster identifier (a level-2 or level-3
#' variable) counts once per cluster, as Blimp counts it; any other variable counts
#' once per row. `values` is a column of the average imputation.
#' @noRd
variable_rows <- function(model, values) {
    rows <- rep(TRUE, length(values))
    for (id in unname(diag_clusterids(model))) {
        cluster <- model@average_imp[[id]]
        lowest <- stats::ave(values, cluster, FUN = min)
        highest <- stats::ave(values, cluster, FUN = max)
        if (is.null(cluster) || !isTRUE(all(lowest == highest))) break
        rows <- !duplicated(cluster)
    }
    rows
}

#' Internal function to spread each case around its average over the imputations
#' An average over imputations varies less than the imputations do. That variation
#' is put back from the variance of the imputations: each case becomes 25 equally
#' likely values around its average (normal scores with unit variance).
#' @noRd
spread_values <- function(average, variance) {
    if (length(variance) != length(average) || anyNA(variance)) return(average)
    z <- stats::qnorm(stats::ppoints(25))
    z <- z / sqrt(mean(z^2))
    rep(average, each = length(z)) + rep(sqrt(variance), each = length(z)) * z
}

#' Internal function to obtain a variable's values over the imputations
#' The values of `column` stacked over the saved imputations, which is the
#' distribution Blimp's SIMPLE command takes its SD and quantile values from. When only
#' the average imputation is saved, a continuous variable is rebuilt from it and the
#' variance of the imputations ([spread_values()]); an ordinal, nominal, or count
#' variable is left as its average. A higher-level variable counts once per cluster.
#' @noRd
imputed_values <- function(model, column) {
    average <- model@average_imp[[column]]
    rows <- variable_rows(model, average)
    if (length(model@imputations) && is.numeric(model@imputations[[1]][[column]])) {
        return(unlist(lapply(model@imputations, \(d) d[[column]][rows]), use.names = FALSE))
    }
    discrete <- tolower(column) %in% tolower(diag_discrete_vars(model, c("ordinal", "nominal", "count")))
    if (discrete || !methods::.hasSlot(model, "variance_imp")) return(average[rows])
    spread_values(average[rows], model@variance_imp[[column]][rows])
}

#' Internal function to list the latent group means of the categorical variables in `cols`
#' One element for each variable and cluster level: the columns of its means and of its
#' latent responses. A nominal variable has one of each for every dummy code
#' (`x.2.mean[cluster]`, `x.2.latent`).
#' @noRd
categorical_means <- function(model, cols) {
    means <- grep("\\.mean\\[.+\\]$", cols, value = TRUE)
    base <- sub("\\.mean\\[.+\\]$", "", means)
    level <- substring(means, nchar(base) + 1L)
    out <- lapply(which(base %in% diag_discrete_vars(model, "ordinal")), \(i) {
        list(variable = base[i], nominal = FALSE, mean = means[i], latent = paste0(base[i], ".latent"))
    })
    dummies <- nominal_dummies(model)
    for (v in unique(dummies$variable)) {
        own <- base %in% dummies$name[dummies$variable == v]
        for (l in unique(level[own])) {
            use <- own & level == l
            out[[length(out) + 1L]] <- list(
                variable = v, nominal = TRUE, mean = means[use], latent = paste0(base[use], ".latent")
            )
        }
    }
    out
}

#' Internal function to put the latent group means of categorical variables on the observed scale
#' Blimp saves these means on the latent response scale, but centers at, and predicts from,
#' the expected value (ordinal) or category probabilities (nominal) given the latent mean.
#' The responses vary around the mean with everything below its level, so their variance is
#' taken from the saved latent responses, not from the residual variance.
#'
#' Each data set in `frames` is converted at the thresholds of its iteration in `draws`, or at
#' the threshold estimates without `draws` (the average imputation).
#' @noRd
observed_means <- function(model, frames, variables, draws = NULL) {
    estimate <- model@estimates[, "Estimate"]
    for (set in categorical_means(model, names(frames[[1]]))) {
        v <- set$variable
        if (!v %in% variables) next
        values <- sort(unique(frames[[1]][[v]]))
        labels <- paste(v, "Threshold", seq_len(length(values) - 1))
        # listed twice, with the same values, when the variable has its own equation
        thresholds <- unique(names(estimate)[startsWith(names(estimate), paste0(v, " Threshold "))])
        if (!all(set$latent %in% names(frames[[1]])) || !(set$nominal || setequal(thresholds, labels))) throw_error(c(
            "Cannot put the latent group means of {.val {v}} on the observed scale.",
            "i" = "This needs its saved latent responses and one set of thresholds."
        ))
        if (length(set$mean) > 25) throw_error(
            "The latent group means of {.val {v}} are not supported, because it has more than 26 categories."
        )
        for (m in seq_along(frames)) {
            mean <- as.matrix(frames[[m]][set$mean])
            variance <- crossprod(as.matrix(frames[[m]][set$latent]) - mean) / nrow(mean)
            frames[[m]][set$mean] <- if (set$nominal) nominal_expected(mean, variance) else {
                tau <- if (is.null(draws)) estimate[labels] else unlist(model@iterations[draws[m], match(labels, names(estimate))])
                ordinal_expected(mean, variance, unname(tau), values)
            }
        }
    }
    frames
}

#' Internal function for the expected value of an ordinal variable given its latent mean
#' `c[K] - sum((c[k + 1] - c[k]) * pnorm((tau[k] - mean) / sd))`, with the category values
#' `c` and the thresholds `tau`.
#' @noRd
ordinal_expected <- function(mean, variance, tau, values) {
    out <- matrix(values[length(values)], nrow(mean), 1)
    for (k in seq_along(tau)) {
        out <- out - (values[k + 1] - values[k]) * stats::pnorm((tau[k] - mean) / sqrt(variance[1]))
    }
    out
}

#' Internal function for the category probabilities of a nominal variable given its latent means
#' A category is chosen when its latent response is above zero (the reference category) and
#' above the other responses. One column for each dummy code.
#' @noRd
nominal_expected <- function(mean, variance) {
    key <- do.call(paste, as.data.frame(mean))
    first <- !duplicated(key)
    d <- ncol(mean)
    out <- vapply(seq_len(d), \(k) {
        contrast <- -diag(d)
        contrast[, k] <- 1
        contrast[k, -k] <- 0
        normal_orthant(mean[first, , drop = FALSE] %*% t(contrast), contrast %*% variance %*% t(contrast))
    }, numeric(sum(first)))
    matrix(out, ncol = d)[match(key, key[first]), , drop = FALSE]
}

#' Internal function for the probability that every column of a multivariate normal is positive
#' `mean` has one row for each distribution. Conditions on one variable at a time (the
#' Geweke-Hajivassiliou-Keane method) at `n` evenly spread points instead of random draws.
#' @noRd
normal_orthant <- function(mean, variance, n = 199L) {
    d <- ncol(mean)
    if (d == 1L) return(stats::pnorm(mean[, 1] / sqrt(variance[1])))
    L <- t(chol(variance))
    u <- even_points(n, d - 1L)
    out <- numeric(nrow(mean))
    for (i in seq_len(n)) {
        e <- matrix(0, nrow(mean), d - 1L)
        p <- 1
        for (j in seq_len(d)) {
            before <- seq_len(j - 1L)
            pj <- stats::pnorm((mean[, j] - drop(e[, before, drop = FALSE] %*% L[j, before])) / L[j, j])
            p <- p * pj
            if (j < d) e[, j] <- stats::qnorm(pmax(pj * u[i, j], 1e-300))
        }
        out <- out + p
    }
    out / n
}

#' Internal function for `n` evenly spread points in the unit cube of dimension `d`
#' (evenly spaced in the first dimension, van der Corput sequences in the others)
#' @noRd
even_points <- function(n, d) {
    prime <- c(3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79, 83, 89, 97)
    out <- matrix((seq_len(n) - 0.5) / n, n, d)
    for (j in seq_len(d)[-1]) {
        i <- seq_len(n)
        x <- numeric(n)
        f <- 1
        while (any(i > 0)) {
            f <- f / prime[j - 1L]
            x <- x + f * (i %% prime[j - 1L])
            i <- i %/% prime[j - 1L]
        }
        out[, j] <- x
    }
    out
}

#' Internal function to obtain a group-mean centered variable as the model uses it
#' Returns the variable's deviations from its cluster mean, the scale on which Blimp's
#' SIMPLE command takes its SD, quantile, and typed values (0 is the cluster mean), or
#' `NULL` when `name` is not a group-mean centered variable this can be done for
#' (a nominal variable, or an ordinal one above level 1).
#'
#' The cluster mean is the latent mean Blimp saves (`x.mean[cluster]`, the lowest level
#' that has one), put on the variable's own scale for an ordinal variable
#' ([observed_means()]), or the observed mean for a variable Blimp treats as fixed.
#' The deviations are taken within each saved imputation and stacked. When only the
#' average imputation is saved, a continuous variable's deviations are rebuilt with
#' [spread_values()], from the variance of each case's deviation across imputations:
#' `var(mean)` for an observed value and `var(x) - var(mean)` for an imputed one, so
#' `|var(x) - var(mean)|`.
#' @noRd
group_centered_values <- function(model, name) {
    if (!tolower(name) %in% tolower(center_vars(model, "groupmean"))) return(NULL)
    ids <- unname(diag_clusterids(model))
    average <- model@average_imp
    cols <- names(average)
    x <- cols[tolower(cols) == tolower(name)]
    if (length(x) != 1 || !is.numeric(average[[x]]) || !length(ids) || !all(ids %in% cols)) return(NULL)
    if (x %in% diag_discrete_vars(model, "nominal")) return(NULL)
    ordinal <- x %in% diag_discrete_vars(model, "ordinal")

    # The level the variable is centered at, and its cluster mean in a data set
    fixed <- tolower(x) %in% tolower(info_names(info_lines(model), "Fixed variables"))
    mean_cols <- paste0(x, ".mean[", ids, "]")
    cluster_mean <- function(d, level) {
        if (fixed) stats::ave(d[[x]], d[[ids[level]]]) else d[[mean_cols[level]]]
    }
    has_mean <- if (fixed) {
        vapply(seq_along(ids), \(level) any(average[[x]] != cluster_mean(average, level)), logical(1))
    } else mean_cols %in% cols
    if (!any(has_mean)) {
        cli::cli_alert_warning(c(
            "The latent cluster mean of {.field {name}} was not saved, ",
            "so it is placed by its deviations from the grand mean."
        ))
        return(NULL)
    }
    level <- which(has_mean)[1]
    if (ordinal && !fixed && level != 1) return(NULL)
    rows <- variable_rows(model, average[[x]])

    stacked <- !fixed && length(model@imputations) > 0 && is.numeric(model@imputations[[1]][[x]])
    data <- if (stacked) model@imputations else list(average)
    if (ordinal && !fixed) {
        data <- tryCatch(
            observed_means(model, lapply(data, as.data.frame), x, if (stacked) imputation_draws(model)),
            error = \(e) NULL
        )
        if (is.null(data)) return(NULL)
    }
    deviation <- unlist(lapply(data, \(d) (d[[x]] - cluster_mean(d, level))[rows]), use.names = FALSE)
    if (fixed || stacked || ordinal || !methods::.hasSlot(model, "variance_imp")) return(deviation)
    spread_values(deviation, abs(model@variance_imp[[x]] - model@variance_imp[[mean_cols[level]]])[rows])
}
