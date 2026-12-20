# survey-independent CLI parts

.nhts_cli_version <- function() {
  tryCatch(as.character(utils::packageVersion("householdtravelsurveyindia")), error = function(e) "dev")
}


.NHTS_CLI_FORMATS <- c("table", "csv", "tsv", "json", "parquet", "duckdb")


.nhts_cli_write_launcher <- function(dir, overwrite) {
  script <- system.file("bin", "nhts", package = "householdtravelsurveyindia", mustWork = TRUE)
  windows <- .Platform$OS.type == "windows"
  if (is.null(dir)) {
    dir <- if (windows) {
      base_app <- Sys.getenv("LOCALAPPDATA", unset = "")
      if (nzchar(base_app)) file.path(base_app, "nhts", "bin") else "~/.local/bin"
    } else {
      "~/.local/bin"
    }
    # CRAN policy: ask before writing to the home directory
    if (!interactive() ||
      !isTRUE(utils::askYesNo(sprintf("Write the nhts launcher to %s?", dir)))) {
      cli::cli_abort(c(
        "x" = "No launcher directory.",
        "i" = "Give one, for example {.code nhts_install_cli({.str {dir}})}."
      ))
    }
  }
  dir <- path.expand(dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir <- normalizePath(dir)
  path <- file.path(dir, if (windows) "nhts.cmd" else "nhts")
  if (file.exists(path) && !overwrite) {
    cli::cli_abort("{.path {path}} exists. Use {.code overwrite = TRUE} to replace it.")
  }
  if (windows) {
    rscript <- normalizePath(file.path(R.home("bin"), "Rscript.exe"), winslash = "\\", mustWork = FALSE)
    rscript_cmd <- gsub("%", "%%", rscript, fixed = TRUE)
    writeLines(c(
      "@echo off",
      paste0(
        '"', rscript_cmd,
        '" --no-init-file --no-restore --no-save -e "quit(save=\'no\',status=householdtravelsurveyindia:::.nhts_cli_run())" -- %*'
      )
    ), path)
  } else {
    rscript <- file.path(R.home("bin"), "Rscript")
    writeLines(c(
      "#!/bin/sh",
      sprintf('exec "%s" --no-init-file --no-restore --no-save "%s" -- "$@"', rscript, script)
    ), path)
    Sys.chmod(path, "755")
  }
  cli::cli_inform("Installed {.path {path}}.")
  on_path <- suppressWarnings(normalizePath(
    strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1L]],
    mustWork = FALSE
  ))
  if (!dir %in% on_path) {
    cli::cli_inform(c("!" = "{.path {dir}} is not on your {.envvar PATH}. Add it, then open a new terminal."))
  }
  invisible(path)
}


.nhts_cli_parse_args <- function(args, cmd, allowed) {
  opts <- list()
  pos <- character(0)
  i <- 1L
  n <- length(args)
  while (i <= n) {
    arg <- args[i]
    i <- i + 1L
    if (arg == "--") {
      pos <- c(pos, args[seq_len(n) >= i])
      break
    }
    if (!startsWith(arg, "--") && arg != "-v") {
      pos <- c(pos, arg)
      next
    }
    key <- sub("^--?([^=]*).*$", "\\1", arg)
    val <- if (grepl("=", arg, fixed = TRUE)) sub("^[^=]*=", "", arg) else NULL
    if (!key %in% allowed) {
      cli::cli_abort("Unknown option {.code {arg}} for {.code nhts {cmd}}. Run {.code nhts help}.")
    }
    if (key %in% .NHTS_CLI_FLAGS) {
      on <- tolower(trimws(val %||% "true"))
      if (!on %in% c("true", "1", "yes", "", "false", "0", "no")) {
        cli::cli_abort("Option {.code --{key}} expects true or false, got {.val {val}}.")
      }
      opts[[key]] <- on %in% c("true", "1", "yes", "")
    } else {
      if (is.null(val)) {
        if (i > n || startsWith(args[i], "--")) {
          cli::cli_abort("Option {.code --{key}} requires a value.")
        }
        val <- args[i]
        i <- i + 1L
      }
      if (!nzchar(trimws(val))) cli::cli_abort("Option {.code --{key}} requires a value.")
      opts[[key]] <- val
    }
  }
  list(positional = pos, options = opts)
}


.nhts_cli_infer_format <- function(format = NULL, out = NULL) {
  aliases <- c(pq = "parquet", ddb = "duckdb")
  if (.is_scalar_string(format)) {
    f <- tolower(trimws(format))
    return(if (f %in% names(aliases)) aliases[[f]] else f)
  }
  if (.is_scalar_string(out)) {
    ext <- tolower(tools::file_ext(out))
    if (ext %in% names(aliases)) ext <- aliases[[ext]]
    if (ext %in% .NHTS_CLI_FORMATS) {
      return(ext)
    }
    if (!ext %in% c("", "txt")) {
      cli::cli_abort("Unknown output type {.file .{ext}}. Give {.code --format}: {.or {(.NHTS_CLI_FORMATS)}}.")
    }
  }
  "table"
}


.nhts_cli_export_duckdb <- function(df, path, format, table = "nhts_result", append = FALSE) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), dbdir = if (format == "duckdb") path else ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  out_df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (format == "duckdb") {
    DBI::dbWriteTable(
      con,
      name = DBI::Id(table = table),
      value = out_df,
      overwrite = !isTRUE(append),
      append = isTRUE(append)
    )
    return(invisible(path))
  }

  tmp <- tempfile(pattern = ".nhts-export-", tmpdir = dirname(path), fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  duckdb::duckdb_register(con, "nhts_cli_tmp", out_df)
  q_path <- DBI::dbQuoteString(con, normalizePath(tmp, winslash = "/", mustWork = FALSE))
  sql <- if (format == "parquet") {
    paste0("COPY nhts_cli_tmp TO ", q_path, " (FORMAT PARQUET, COMPRESSION ZSTD)")
  } else {
    paste0("COPY nhts_cli_tmp TO ", q_path, " (FORMAT JSON, ARRAY true)")
  }
  DBI::dbExecute(con, sql)
  .nhts_swap_file(tmp, path)
  invisible(path)
}


# returns the output format, or stops if the output options cannot work
.nhts_cli_check_output <- function(format, out, append) {
  fmt <- .nhts_cli_infer_format(format, out)
  if (!fmt %in% .NHTS_CLI_FORMATS) {
    cli::cli_abort("Unsupported {.code --format} {.val {fmt}}. Choose {.or {(.NHTS_CLI_FORMATS)}}.")
  }
  if (isTRUE(append) && fmt != "duckdb") {
    cli::cli_abort("{.code --append} is supported only with DuckDB output.")
  }
  has_out <- .is_scalar_string(out)
  if (fmt %in% c("parquet", "duckdb") && !has_out) {
    cli::cli_abort("{.code --format {fmt}} requires {.code --out FILE}.")
  }
  if (has_out && dir.exists(out)) {
    cli::cli_abort("Output path is an existing directory: {.path {out}}.")
  }
  if (fmt %in% c("json", "parquet", "duckdb") &&
    (!requireNamespace("duckdb", quietly = TRUE) || !requireNamespace("DBI", quietly = TRUE))) {
    cli::cli_abort("Install {.pkg duckdb} and {.pkg DBI} to write {fmt} files, or use csv or tsv.")
  }
  fmt
}


# fmt comes from .nhts_cli_check_output()
.nhts_cli_emit <- function(df, fmt, out = NULL,
                           table = "nhts_result", append = FALSE,
                           max_rows = Inf) {
  has_out <- .is_scalar_string(out)

  wrote <- function() {
    cli::cli_alert_success("Wrote {nrow(df)} row{?s} to {.path {out}} ({fmt}).")
    0L
  }
  if (has_out && fmt %in% c("json", "parquet", "duckdb")) {
    .nhts_cli_export_duckdb(df, out, format = fmt, table = table, append = append)
    return(wrote())
  }
  if (fmt == "json") {
    tmp_j <- tempfile(fileext = ".json")
    on.exit(unlink(tmp_j), add = TRUE)
    .nhts_cli_export_duckdb(df, tmp_j, format = "json")
    cat(paste(readLines(tmp_j, warn = FALSE), collapse = "\n"), "\n", sep = "")
    return(0L)
  }

  dest <- stdout()
  enc <- ""
  if (has_out) {
    dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
    dest <- tempfile(pattern = ".nhts-export-", tmpdir = dirname(out), fileext = ".tmp")
    enc <- "UTF-8"
    on.exit(unlink(dest), add = TRUE)
  }
  out_df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (fmt == "csv") {
    utils::write.csv(out_df, file = dest, row.names = FALSE, fileEncoding = enc)
  } else if (fmt == "tsv") {
    is_chr <- vapply(out_df, is.character, logical(1))
    out_df[is_chr] <- lapply(out_df[is_chr], gsub, pattern = "[\t\r\n]+", replacement = " ")
    utils::write.table(out_df, file = dest, sep = "\t", row.names = FALSE, quote = FALSE, fileEncoding = enc)
  } else {
    txt <- .nhts_ui_table(df, max_rows = max_rows)
    if (has_out) {
      writeLines(enc2utf8(as.character(cli::ansi_strip(txt))), dest, useBytes = TRUE)
    } else {
      cat(txt, "\n", sep = "")
    }
  }
  if (!has_out) {
    return(0L)
  }
  .nhts_swap_file(dest, out)
  wrote()
}


# "Tamil Nadu" = "Tamilnadu", "Jammu and Kashmir" = "Jammu & Kashmir"
.nhts_cli_match_state <- function(state, names) {
  key <- function(x) gsub("[^a-z0-9]", "", gsub("&", "and", tolower(x), fixed = TRUE))
  nzchar(key(state)) & grepl(key(state), key(names), fixed = TRUE)
}


# --top without --sort gives the largest values
.nhts_cli_filter_rows <- function(df, value_col, sort = NULL, top = NULL) {
  if (nrow(df) == 0L) cli::cli_abort("No estimates for these options.")
  if (is.null(sort) && !is.null(top)) sort <- "desc"
  if (!is.null(sort)) {
    df <- df[order(df[[value_col]], decreasing = sort == "desc", na.last = TRUE), , drop = FALSE]
  }
  if (!is.null(top)) df <- utils::head(df, top)
  df
}


.nhts_cli_completion <- function(shell) {
  cmds <- .nhts_cli_commands()
  choices <- .nhts_cli_choices()
  if (shell == "bash") {
    values <- unlist(lapply(names(choices), function(opt) {
      c(
        paste0("  elif [[ $prev == --", opt, " ]]; then"),
        paste0("    COMPREPLY=($(compgen -W \"", paste(choices[[opt]], collapse = " "), "\" -- \"$cur\"))")
      )
    }))
    cat(paste(c(
      "_nhts_completions() {",
      "  local cur prev cmds",
      "  cur=\"${COMP_WORDS[COMP_CWORD]}\"",
      "  prev=\"${COMP_WORDS[COMP_CWORD-1]}\"",
      paste0("  cmds=\"", paste(c(names(cmds), "help", "version"), collapse = " "), "\""),
      "  if [[ $COMP_CWORD -eq 1 ]]; then",
      "    COMPREPLY=($(compgen -W \"$cmds\" -- \"$cur\"))",
      values,
      "  fi",
      "}",
      "complete -F _nhts_completions nhts"
    ), collapse = "\n"), "\n", sep = "")
    return(0L)
  }
  if (shell == "zsh") {
    cat(paste(c(
      "#compdef nhts",
      "_nhts() {",
      "  local -a cmds",
      paste0("  cmds=(", paste0("'", names(cmds), ":", vapply(cmds, `[[`, "", "desc"), "'", collapse = " "), ")"),
      "  if (( CURRENT == 2 )); then _describe 'command' cmds; fi",
      "}",
      "compdef _nhts nhts"
    ), collapse = "\n"), "\n", sep = "")
    return(0L)
  }
  cli::cli_abort("Usage: {.code nhts completion <bash|zsh>}")
}


# launcher entry point; returns the exit status
.nhts_cli_run <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (length(args) > 0L && args[1L] == "--") args <- args[-1L]
  tryCatch(
    .nhts_cli_main(args),
    error = function(e) {
      cross <- .nhts_ui_sym("cross")
      msg <- cli::ansi_strip(conditionMessage(e))
      if (startsWith(msg, cross)) msg <- trimws(substring(msg, nchar(cross) + 1L))
      message(cli::col_red(cross), " ", msg)
      1L
    }
  )
}


# validates shared options before any query runs
.nhts_cli_context <- function(cmd, opts) {
  opt <- function(name, default = NULL) opts[[name]] %||% default
  int <- function(name, default = NULL) {
    if (is.null(opts[[name]])) {
      return(default)
    }
    n <- suppressWarnings(as.integer(opts[[name]]))
    if (is.na(n) || n < 1L) cli::cli_abort("{.code --{name}} must be a positive integer.")
    n
  }
  sort <- if (!is.null(opt("sort"))) tolower(opt("sort"))
  if (!is.null(sort) && !sort %in% c("desc", "asc")) {
    cli::cli_abort("{.code --sort} must be desc or asc.")
  }
  threshold <- suppressWarnings(as.numeric(opt("threshold", 0.75)))
  if (is.na(threshold) || threshold < 0 || threshold > 1) {
    cli::cli_abort("{.code --threshold} must be a number between 0 and 1.")
  }
  limit <- int("limit")
  # in vars, --table selects a survey table, not the output table
  out_table <- paste0("nhts_", cmd)
  if (cmd != "vars") out_table <- opt("table", out_table)
  append <- isTRUE(opt("append"))
  fmt <- .nhts_cli_check_output(opt("format"), opt("out"), append)
  to_screen <- is.null(opt("out")) && fmt == "table"
  list(
    opt = opt, int = int, top = int("top"), sort = sort, threshold = threshold,
    to_screen = to_screen,
    emit = function(df, max_rows = Inf) {
      if (!to_screen && !is.null(limit)) df <- utils::head(df, limit)
      .nhts_cli_emit(
        df, fmt,
        out = opt("out"), table = out_table,
        append = append, max_rows = max_rows
      )
    }
  )
}


.nhts_cli_main <- function(args = commandArgs(trailingOnly = TRUE)) {
  if ("--no-color" %in% args) {
    old_colors <- options(cli.num_colors = 1L)
    on.exit(options(old_colors), add = TRUE)
    args <- args[args != "--no-color"]
  }
  if (length(args) == 0L || args[1L] == "help" || any(c("--help", "-h") %in% args)) {
    cat(.nhts_cli_usage(), "\n", sep = "")
    return(0L)
  }
  if (args[1L] %in% c("version", "--version", "-v")) {
    cat("nhts", .nhts_cli_version(), "\n")
    return(0L)
  }
  cmd <- tolower(args[1L])
  commands <- .nhts_cli_commands()
  if (!cmd %in% names(commands)) {
    cli::cli_abort("Unknown command {.val {cmd}}. Run {.code nhts help}.")
  }
  parsed <- .nhts_cli_parse_args(args[-1L], cmd, commands[[cmd]]$opts)
  if (length(parsed$positional) > commands[[cmd]]$args) {
    extra <- parsed$positional[commands[[cmd]]$args + 1L]
    cli::cli_abort("Unexpected argument {.val {extra}} for {.code nhts {cmd}}. Run {.code nhts help}.")
  }
  if (cmd == "completion") {
    return(.nhts_cli_completion(tolower(c(parsed$positional, "")[1L])))
  }
  .nhts_cli_command(cmd, parsed$positional, .nhts_cli_context(cmd, parsed$options))
}


# the old file survives a failed swap
.nhts_swap_file <- function(staged, final) {
  if (file.rename(staged, final)) {
    return(invisible(TRUE))
  }
  # file.rename() cannot always overwrite on Windows
  if (!file.exists(final)) {
    cli::cli_abort("Cannot write {.path {final}}.")
  }
  backup <- sprintf("%s.bak.%d", final, Sys.getpid())
  if (file.exists(backup)) unlink(backup)
  if (!file.rename(final, backup)) {
    cli::cli_abort("Cannot make a backup of {.path {final}} before the replacement.")
  }
  if (!file.rename(staged, final)) {
    file.rename(backup, final)
    cli::cli_abort("Cannot install the new file at {.path {final}}. The function put back the previous file.")
  }
  unlink(backup)
  invisible(TRUE)
}


.is_scalar_string <- function(x) length(x) == 1L && is.character(x) && !is.na(x) && nzchar(x)
