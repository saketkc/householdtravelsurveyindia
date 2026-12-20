#' Path to the nhts command-line script
#'
#' Returns the file path to the `nhts` command-line executable shipped with the
#' package.
#'
#' @return A character string with the executable path.
#' @seealso [nhts_install_cli()]
#' @examples
#' nhts_cli_path()
#' @export
nhts_cli_path <- function() {
  system.file("bin", "nhts", package = "householdtravelsurveyindia")
}


#' Install the nhts command-line tool
#'
#' Writes a small launcher, `nhts` (`nhts.cmd` on Windows), into `dir`. The
#' launcher runs the command-line tool of the package with `Rscript`. `dir`
#' must be on your `PATH`.
#'
#' @param dir Directory for the launcher, for example `"~/.local/bin"`. The
#'   function makes the directory if it does not exist. If `NULL`, an
#'   interactive session asks before it writes to `"~/.local/bin"` (on Windows,
#'   to `nhts/bin` in `LOCALAPPDATA`). A script must give `dir`.
#' @param overwrite If `TRUE`, the function replaces a launcher that is
#'   already in `dir`.
#' @return The path of the launcher, invisibly.
#' @seealso [nhts_cli()], [nhts_cli_path()]
#' @examples
#' \donttest{
#' nhts_install_cli(tempdir())
#' }
#' @export
nhts_install_cli <- function(dir = NULL, overwrite = FALSE) {
  .nhts_cli_write_launcher(dir, overwrite)
}


#' Command-line interface
#'
#' Runs the `nhts` command-line tool from R. To type `nhts` in a terminal, use
#' [nhts_install_cli()] one time. For the full list of commands and options,
#' use `nhts help`:
#'
#' ```sh
#' nhts indicators commute              # list or search the indicators
#' nhts download ~/data/nhts            # the data file from the MoSPI portal
#' nhts estimate worker_mode_share --by state --category bus --top 10
#' nhts factsheet worker_mean_minutes   # the published values
#' ```
#'
#' The data is `--path`, else the `NHTS_PATH` environment variable, else the
#' file that `nhts download` puts in
#' `tools::R_user_dir("householdtravelsurveyindia", "data")`.
#'
#' The API key is read from the `MOSPI_KEY` environment variable only, so it
#' never appears in the process list or shell history.
#'
#' @param args Character vector of command-line arguments.
#' @return Exit status (`0L` on success, `1L` on error), invisibly.
#' @seealso [nhts_install_cli()], [nhts_indicators()]
#' @export
#' @examples
#' nhts_cli("help")
#' nhts_cli(c("indicators", "commute"))
#' nhts_cli(c("estimate", "worker_mean_minutes", "--by", "sector", "--path", nhts_example()))
nhts_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  invisible(.nhts_cli_run(args))
}


`%||%` <- function(x, y) if (is.null(x)) y else x

# options without a value
.NHTS_CLI_FLAGS <- c("fuzzy", "append", "no-bar")

.nhts_cli_default_dir <- function() tools::R_user_dir("householdtravelsurveyindia", "data")

# a path from the user never falls back to other data
.nhts_cli_data_path <- function(path = NULL) {
  env <- Sys.getenv("NHTS_PATH")
  for (p in path.expand(path %||% c(if (nzchar(env)) env, .nhts_cli_default_dir()))) {
    if (file.exists(file.path(p, .NHTS_ZIP))) {
      return(file.path(p, .NHTS_ZIP))
    }
    if (file.exists(p) && (!dir.exists(p) || length(list.files(p, "^NHTS80.*\\.TXT$", ignore.case = TRUE, recursive = TRUE)))) {
      return(p)
    }
  }
  cli::cli_abort(c(
    "x" = if (is.null(path)) "Cannot find the survey data." else "{.path {path}} has no NHTS data.",
    "i" = "Pass {.code --path FILE}, set {.envvar NHTS_PATH}, or run {.code nhts download}."
  ))
}

# values offered by shell completion
.nhts_cli_choices <- function() {
  list(format = .NHTS_CLI_FORMATS, by = c("state", "district", "sector", "gender", "age_group"), table = .tables)
}

# read by both the parser and the shell completions
.nhts_cli_commands <- function() {
  out <- c("format", "out", "table", "append")
  # args: maximum number of positional arguments
  cmd <- function(desc, ..., args = 0) list(desc = desc, opts = c(...), args = args)
  list(
    indicators = cmd("List or search the indicators", "topic", "fuzzy", "threshold", "limit", out, args = Inf),
    explain    = cmd("Explain an indicator", args = 1),
    factsheet  = cmd("Show the published factsheet values", "limit", out, args = Inf),
    tables     = cmd("List the survey tables", out),
    vars       = cmd("Search the variables", "limit", out, args = Inf),
    labels     = cmd("Show the coded values of a variable", "limit", setdiff(out, "table"), args = 1),
    estimate   = cmd("Compute weighted estimates", "by", "state", "category", "top", "sort", "no-bar", "path", out, args = 1),
    download   = cmd("Download the data file", args = 1),
    status     = cmd("Show the data files", "path", out, args = 1),
    completion = cmd("Print shell tab completion", args = 1)
  )
}


.nhts_cli_usage <- function() {
  dot <- paste0("  ", .nhts_ui_sym("bullet"), "  ")
  cmd_row <- function(cmd, desc) {
    paste0("  ", cli::col_cyan(formatC(cmd, width = 42L, flag = "-")), " ", desc)
  }
  site <- "householdtravelsurveyindia.saketlab.org"
  paste(
    c(
      .nhts_ui_banner(
        paste0("nhts ", .nhts_cli_version(), dot, "National Household Travel Survey CLI"),
        paste0(
          "Docs: ", cli::style_hyperlink(site, paste0("https://", site)), dot,
          "Data: ", cli::style_hyperlink("microdata.gov.in", "https://microdata.gov.in")
        )
      ),
      "",
      paste0(cli::style_bold("Usage: "), "nhts ", cli::col_cyan("<command>"), " [arguments] ", cli::col_silver("[options]")),
      "",
      .nhts_ui_rule("Search & Discovery", "no data needed"),
      cmd_row("indicators [query] [--topic T] [--fuzzy]", "List or search the indicators"),
      cmd_row("explain <indicator>", "Explain an indicator"),
      cmd_row("factsheet [query]", "Show the published values of the NSO factsheet"),
      cmd_row("tables", "List the seven survey tables"),
      cmd_row("vars <query> [--table T]", "Search variable names and labels"),
      cmd_row("labels <variable>", "Show the coded values of a variable"),
      "",
      .nhts_ui_rule("Quick Analysis"),
      cmd_row("estimate <indicator> [--by state,sector]", "Compute weighted estimates (--state, --top, --sort)"),
      cmd_row("  --category bus", "Keep one mode, purpose, time band or vehicle"),
      "",
      .nhts_ui_rule("Data Setup", "download needs MOSPI_KEY"),
      cmd_row("download [dir]", "Download the survey files from the MoSPI portal"),
      cmd_row("status [path]", "Show the data files"),
      "",
      .nhts_ui_rule("Output & Shell Options"),
      cmd_row("--path FILE_OR_DIR", paste0(.NHTS_ZIP, " or its folder (or set NHTS_PATH)")),
      cmd_row(paste0("--format ", paste(.NHTS_CLI_FORMATS, collapse = "|")), "Output format (auto-inferred from --out extension)"),
      cmd_row("--out FILE [--table NAME] [--append]", "Export query results to CSV, TSV, JSON, Parquet, or DuckDB"),
      cmd_row("completion <bash|zsh> | --no-color", "Shell tab completion or plain output (--version for version)"),
      "",
      cli::col_silver(paste0("Default data directory: ", .nhts_ui_shorten_home(.nhts_cli_default_dir())))
    ),
    collapse = "\n"
  )
}


.nhts_cli_indicator <- function(name) {
  if (!name %in% .NHTS_INDICATORS$name) {
    close <- .NHTS_INDICATORS$name[which.min(utils::adist(tolower(name), .NHTS_INDICATORS$name))]
    cli::cli_abort(c(
      "x" = "Unknown indicator {.val {name}}.",
      "i" = "Did you mean {.val {close}}? Refer to {.code nhts indicators}."
    ))
  }
  .NHTS_INDICATORS[.NHTS_INDICATORS$name == name, ]
}

# NSO labels of the states that match the text, in the NSO or the usual spelling
.nhts_cli_states <- function(text) {
  nso <- unname(.state_names())
  official <- c(
    "D & N. Haveli & Daman & Diu" = "Dadra and Nagar Haveli and Daman and Diu",
    "Andaman & N. Island" = "Andaman and Nicobar Islands"
  )[nso]
  spellings <- list(nso, clean_state_name(nso), ifelse(is.na(official), nso, official))
  hit <- nso[Reduce(`|`, lapply(spellings, .nhts_cli_match_state, state = text))]
  if (!length(hit)) cli::cli_abort("No state matches {.val {text}}.")
  hit
}

# an exact match wins over substring matches
.nhts_cli_filter_category <- function(df, text) {
  if (is.null(text)) {
    return(df)
  }
  values <- unique(df$category)
  hit <- values[tolower(values) == tolower(text)]
  if (!length(hit)) hit <- values[grepl(tolower(text), tolower(values), fixed = TRUE)]
  if (!length(hit)) cli::cli_abort(c("x" = "No category matches {.val {text}}.", "i" = "Categories: {.val {values}}"))
  df[df$category %in% hit, , drop = FALSE]
}


# ctx comes from .nhts_cli_context()
.nhts_cli_command <- function(cmd, pos, ctx) {
  opt <- ctx$opt
  emit <- ctx$emit
  query <- if (length(pos)) paste(pos, collapse = " ")
  need <- function(n, usage) if (length(pos) < n) cli::cli_abort("Usage: nhts {usage}")
  heading <- function(left, right) cat(.nhts_ui_rule(left, right), "\n", sep = "")
  matches <- function(df) df[grepl(tolower(query %||% ""), tolower(do.call(paste, df)), fixed = TRUE), , drop = FALSE]

  if (cmd == "indicators") {
    lim <- ctx$int("limit", Inf)
    res <- nhts_indicators(query, topic = opt("topic"), fuzzy = isTRUE(opt("fuzzy")), fuzzy_threshold = ctx$threshold)
    if (ctx$to_screen) {
      res <- res[, intersect(c("name", "topic", "label", "unit", "similarity"), names(res))]
      if (nrow(res) == 0L && !isTRUE(opt("fuzzy"))) {
        cli::cli_alert_info("No indicator matches. Try {.code --fuzzy}, or {.code nhts indicators} for the full list.")
      }
    }
    return(emit(res, lim))
  }

  if (cmd == "explain") {
    need(1L, "explain <indicator>")
    ind <- .nhts_cli_indicator(pos[1L])
    n_pub <- sum(pib_factsheet()$indicator == ind$name)
    by <- if (nzchar(ind$category)) paste("one row for each", gsub("_", " ", ind$category)) else "-"
    cat(.nhts_ui_banner(ind$name, cli::col_silver(ind$topic)), "\n", sep = "")
    cat(paste(.nhts_ui_kv(
      c("Definition", "Unit", "Categories", "Weight", "Published", "In R", "Shell"),
      c(
        ind$label, ind$unit, by, "weight (Multiplier / 100)",
        if (n_pub) paste0(n_pub, " factsheet values (nhts factsheet ", ind$name, ")") else "-",
        cli::col_cyan(deparse(as.call(c(as.name(ind$fun), .nhts_indicator_args(ind))))),
        cli::col_cyan(paste0("nhts estimate ", ind$name, " --by state"))
      )
    ), collapse = "\n"), "\n", sep = "")
    return(0L)
  }

  if (cmd == "factsheet") {
    res <- matches(pib_factsheet())
    if (nrow(res) == 0L) cli::cli_abort("No factsheet value matches {.val {query}}.")
    if (ctx$to_screen) res <- res[, vapply(res, function(x) any(x != ""), logical(1)), drop = FALSE]
    return(emit(res, ctx$int("limit", Inf)))
  }

  if (cmd == "tables") {
    lay <- .extdata("nhts_layout.csv")
    return(emit(data.frame(
      table = .tables, file = lay$file[match(.tables, lay$table)],
      variables = as.integer(table(lay$table)[.tables]),
      contents = unname(.NHTS_TABLE_LABELS[.tables])
    )))
  }

  if (cmd == "vars") {
    need(1L, "vars <query> [--table TABLE]")
    lay <- .extdata("nhts_layout.csv")
    tbl <- opt("table")
    if (!is.null(tbl)) {
      if (!tbl %in% .tables) cli::cli_abort("Unknown table {.val {tbl}}. Choose {.or {.val {(.tables)}}}.")
      lay <- lay[lay$table == tbl, ]
    }
    return(emit(matches(stats::setNames(lay[c("name", "table", "label")], c("variable", "table", "label"))), ctx$int("limit", 50L)))
  }

  if (cmd == "labels") {
    need(1L, "labels <variable>")
    codes <- .extdata("nhts_codes.csv")
    # rural and urban households have different type codes
    var <- if (pos[1L] == "hh_type") c("hh_type_rural", "hh_type_urban") else .code_var(pos[1L])
    if (!any(var %in% codes$var)) {
      cli::cli_abort(c("x" = "{.val {pos[1L]}} has no coded values.", "i" = "Coded variables: {.val {unique(codes$var)}}"))
    }
    return(emit(codes[codes$var %in% var, c(if (length(var) > 1L) "var", "code", "label")], ctx$int("limit", Inf)))
  }

  if (cmd == "estimate") {
    need(1L, "estimate <indicator> [--by state,sector,...] [--state NAME] [--category TEXT] [--top N] [--sort desc|asc]")
    ind <- .nhts_cli_indicator(pos[1L])
    if (!is.null(opt("category")) && !nzchar(ind$category)) {
      cli::cli_abort("This indicator has no categories. Do not use {.code --category}.")
    }
    by <- if (!is.null(opt("by"))) trimws(strsplit(opt("by"), ",", fixed = TRUE)[[1L]])
    if (!is.null(opt("state"))) {
      states <- .nhts_cli_states(opt("state"))
      by <- unique(c("state", by))
    }
    res <- .nhts_indicator_estimate(ind$name, by, .nhts_cli_data_path(opt("path")))
    res <- .nhts_cli_filter_category(res, opt("category"))
    if (!is.null(opt("state"))) res <- res[res$state %in% states, , drop = FALSE]
    res <- .nhts_cli_filter_rows(res, "value", ctx$sort, ctx$top)
    if (!ctx$to_screen) {
      return(emit(cbind(indicator = ind$name, res)))
    }
    if ("district_name" %in% names(res)) res <- res[setdiff(names(res), c("state_code", "district"))]
    heading(paste0("NHTS 2025-26: ", ind$name), paste0(ind$label, " (", ind$unit, ")"))
    if (any(res$n < 30)) {
      if (ind$category %in% c("", "vehicle")) {
        cli::cli_alert_warning("Rows with n below 30 are not reliable.")
      } else {
        cli::cli_alert_warning("Some rows have n below 30. Here n counts the sample records in the category, not in the whole group.")
      }
    }
    if (nrow(res) > 1L && !isTRUE(opt("no-bar"))) {
      res$bar <- .nhts_ui_hbar(res$value, max_val = if (ind$unit == "percent") 100)
    }
    return(emit(res))
  }

  if (cmd == "status") {
    path <- .nhts_cli_data_path(if (length(pos)) pos[1L] else opt("path"))
    inside <- .data_files(path)
    lay <- .extdata("nhts_layout.csv")
    file <- lay$file[match(.tables, lay$table)]
    hit <- match(tolower(file), tolower(basename(inside$Name)))
    if (ctx$to_screen) heading("NHTS data", .nhts_ui_shorten_home(path))
    return(emit(data.frame(
      table = .tables, file = file, found = ifelse(is.na(hit), "no", "yes"),
      mb = round(inside$Length[hit] / 1e6, 1)
    )))
  }

  # only download reaches this point
  dir <- path.expand(if (length(pos)) pos[1L] else .nhts_cli_default_dir())
  t0 <- Sys.time()
  cli::cli_h1("nhts download")
  zip <- nhts_download(dir)
  if (is.null(zip)) cli::cli_abort("The data file is not downloaded.")
  cli::cli_rule()
  cli::cli_alert_success("Finished in {format(round(Sys.time() - t0, 1))}: {.path {zip}}")
  if (length(pos)) cli::cli_alert_info("Set {.code NHTS_PATH={zip}}, or pass {.code --path}.")
  0L
}
