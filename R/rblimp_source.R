#' Runs an 'imp' file with Blimp
#' @description
#' This function runs 'imp' file with Blimp and captures the output only.
#' @param file a character string to the 'imp' file's location
#' @param plots a logical. Setting to `TRUE` will generate the data required for plotting by Blimp
#' @param output The type of output printed to the console.
#' `'iteration'` or logical `TRUE` is only iteration history, `'none'` or logical `FALSE`
#' suppresses all output to console, and `'all'` prints all output to console.
#' @param nopowershell Windows only. Uses cmd.exe with some limited functions (instead of powershell).
#' @returns a `blimp_out` object. If Blimp reports an error, its error message is included in the output.
#' @details
#' If the installed version of Blimp supports it, Blimp also writes `influence.csv` (leverage,
#' Cook's distance, and residual variance) into the folder containing `file`.
#'
#' Running `rblimp_source` will also run a check to see if Blimp is up to date.
#' If Blimp is not up to date, it will prompt the user if it would like to update or not.
#' This check will only be performed on the first run in a session and then every ten hours.
#' This behavior can be disabled by setting the `check_blimp_update` option to FALSE using [`options`],
#' or by setting the `R_BLIMP_NO_UPDATE_CHECK` environment variable to `"true"`.
#' This check is not performed if R is not being run with an interactive session. See [`interactive`] for more information.
#' @examplesIf has_blimp()
#' # Run blimp script
#' \dontrun{output <- rblimp_source("filepath/to/syntax")}
#' @export
rblimp_source <- function(
        file,
        plots = FALSE,
        output = TRUE,
        nopowershell = FALSE) {

    # Check blimp update (gated by option AND env var)
    if (update_check_enabled()) {
        if (check_blimp_update()) throw_error(c(
            "Updating Blimp",
            i = "Rerun previous model once updated."
        ))
    }

    # Establish blimp exec
    blimp_path <- detect_blimp()

    # Write influence values when Blimp supports them
    influence <- influence_supported()

    # Use full paths: Blimp takes the plot and influence paths from the folder of the file
    if (!file.exists(file) || dir.exists(file)) throw_error("Unable to find the file {.file {file}}.")
    folder <- normalizePath(dirname(file))
    file <- file.path(folder, basename(file))
    output_file <- file.path(folder, "output.blimp-out")
    blimp_path <- path.expand(blimp_path)

    # On Windows, PowerShell prints Blimp's output and keeps a copy of it; cmd.exe cannot do both
    powershell <- .Platform$OS.type != "unix" && !nopowershell && output != "none" &&
        (output == "all" || nzchar(Sys.which("powershell")))

    # Quote a path for the shell that runs the command
    quote_path <- if (.Platform$OS.type == "unix") {
        shQuote
    } else if (powershell) {
        \(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
    } else {
        \(x) shQuote(x, type = "cmd")
    }

    # Set up exit code
    exitcode <- 0

    # Remove the output of an earlier run, so it is not read when Blimp does not start
    unlink(output_file)

    # Make plot dir
    if (plots) dir.create(file.path(folder, "plots"), showWarnings = FALSE)

    # Make Command
    cmd <- paste(
        quote_path(blimp_path), quote_path(file),
        if (plots) paste("--traceplot", quote_path(file.path(folder, "plots"))),
        if (influence) paste("--influence", quote_path(file.path(folder, "influence.csv"))),
        "--truncate 100"
    )
    save_output <- paste("--output", quote_path(output_file))
    read_output <- \(...) if (file.exists(output_file)) readLines(output_file, ...) else character(0)

    # Run command
    # With `--output` Blimp prints an ERROR block to the console only, so the console text is kept too
    console <- character(0)
    if (.Platform$OS.type == "unix") {
        # Blimp's exit code is written to a file, because a pipe returns the exit code of `tee`
        # and a captured run does not report a crash. The file is missing if the run was cut short.
        exit_file <- tempfile("blimp_exit")
        console_file <- tempfile("blimp_console")
        on.exit(unlink(c(exit_file, console_file)), add = TRUE)
        run <- if (output == "all") cmd else paste(cmd, save_output)
        run <- paste0("{ ", run, "; echo $? > ", shQuote(exit_file), "; }")
        if (output == "none") {
            console <- system(run, intern = TRUE)
        } else {
            tee_file <- if (output == "all") output_file else console_file
            system(paste(run, "| tee", shQuote(tee_file)))
            if (output != "all") console <- readLines(tee_file)
        }
        exitcode <- if (file.exists(exit_file)) {
            suppressWarnings(as.integer(readLines(exit_file, warn = FALSE))[1])
        } else NA_integer_
        result <- read_output()
    } else {
        # cmd.exe removes the first and last quote of a command, so it is quoted once more
        cmd_exe <- \(...) paste0('"', paste(...), '"')
        if (nopowershell) {
            result <- shell(cmd_exe(cmd), intern = output == "none")
        } else {
            if (output == "all") {
                exitcode <- system(paste0('powershell -command \" & ', cmd, " | tee ", quote_path(output_file), '\"'))
                result <- read_output(skipNul = TRUE)[-1] # Remove NULL
                result <- result[c(1, seq(0, length(result), 2))]
            } else if (output == "none") {
                console <- suppressWarnings(
                    shell(cmd_exe(cmd, save_output), intern = TRUE)
                )
                if (!is.null(attr(console, "status"))) exitcode <- attr(console, "status")
                result <- read_output()
            } else if (powershell) {
                console_file <- tempfile("blimp_console")
                on.exit(unlink(console_file), add = TRUE)
                exitcode <- system(paste0(
                    'powershell -command \" & ', cmd, " ", save_output, " | tee ", quote_path(console_file), '; exit $LASTEXITCODE\"'
                ))
                # PowerShell writes the copy as UTF-16
                if (file.exists(console_file)) {
                    copy <- file(console_file, encoding = "UCS-2LE")
                    console <- readLines(copy, warn = FALSE)
                    close(copy)
                }
                result <- read_output()
            } else {
                exitcode <- shell(cmd_exe(cmd, save_output))
                result <- read_output()
            }
        }
    }
    # Blimp prints its header first, so a run without any output did not get that far
    if (!any(grepl("[^[:space:]]", c(result, console), useBytes = TRUE))) throw_error(c(
        "Blimp did not start, or it stopped before writing any output.",
        "i" = "rblimp tried to run {.file {blimp_path}}.",
        "i" = "Use {.fn set_blimp} to set the location of Blimp or {.fn install_blimp} to install it."
    ))

    # Remove variable order (a run without one keeps everything but its trailing blank lines)
    sel <- which(result == "VARIABLE ORDER IN IMPUTED DATA:")
    if (length(sel) == 0) sel <- max(which(nzchar(result)), 0) + 2

    # Add space on warning message because of Rstudio
    sel_warn <- which(result == "WARNING MESSAGES:")
    if (length(sel) != 0) {
        result[sel_warn] = " WARNING MESSAGES:"
    }

    # Keep output and add Blimp's ERROR block when it only went to the console
    result <- result[seq_len(sel - 2)]
    if (length(blimp_error_block(result)) == 0) {
        # Console text may not be in the session's encoding
        error <- blimp_error_block(iconv(console, to = "UTF-8", sub = "byte"))
        if (length(error) > 0) result <- c(result, if (!identical(result[length(result)], "")) "", error)
    }

    # Return output
    return(
        structure(
            result,
            class = "blimp_out",
            exitcode = exitcode
        )
    )
}

#' Internal function to extract Blimp's error message from its output
#' The block is the line starting with `ERROR:` and the indented lines that continue it.
#' Returns `character(0)` when Blimp did not report an error.
#' @noRd
blimp_error_block <- function(x) {
    x <- as.character(x)
    strt <- which(startsWith(x, "ERROR:"))
    if (length(strt) == 0) return(character(0))
    stop <- strt[1]
    while (stop < length(x) && grepl("^\\s+\\S", x[stop + 1])) stop <- stop + 1
    x[strt[1]:stop]
}
