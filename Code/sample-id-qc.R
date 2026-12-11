# Preflight inspection is separate from analytical data: no measurement columns
# are added or edited, and a flag is evidence for review, not a confirmed typo.
awqp_qc_context <- function(df, source_file, source_kind) {
  source_context <- attr(df, "awqp_source_context")
  if (!is.null(source_context)) df <- source_context
  normalized <- toupper(gsub("[^A-Za-z0-9]+", ".", names(df)))
  value <- function(aliases) {
    index <- match(aliases, normalized)
    index <- index[!is.na(index)]
    if (!length(index)) return(rep(NA_character_, nrow(df)))
    result <- rep(NA_character_, nrow(df))
    for (i in index) {
      x <- df[[i]]
      # Preserve source wall-clock text; converting readxl's UTC-stamped Excel
      # dates to Denver here could incorrectly move midnight to the prior day.
      x <- as.character(x)
      use <- is.na(result) | !nzchar(trimws(result))
      result[use] <- x[use]
    }
    result
  }
  file_order <- regmatches(basename(source_file), regexpr("(?i)HS[0-9]+", basename(source_file), perl = TRUE))
  if (!length(file_order)) file_order <- regmatches(basename(source_file),
    regexpr("(?i)K[0-9]{5,}", basename(source_file), perl = TRUE))
  if (!length(file_order)) file_order <- NA_character_
  order <- value(c("WORK.ORDER", "WORKORDER", "ALS.WORKORDER"))
  if (source_kind == "Kelso results") {
    project <- value("PROJECT")
    use <- is.na(order) & !is.na(project) & grepl("^HS[0-9]+$", project, ignore.case = TRUE)
    order[use] <- project[use]
  }
  # Metadata LAB ID values such as -01 are sample suffixes, not work orders.
  if (source_kind != "metadata") {
    lab_id <- value(c("LAB.ID.X", "LAB.ID"))
    use <- is.na(order) & !is.na(lab_id) & grepl("^HS[0-9]+$", lab_id, ignore.case = TRUE)
    order[use] <- lab_id[use]
  }
  from_column <- !is.na(order) & nzchar(trimws(order))
  order[!from_column] <- file_order
  date <- value(c("COLLECTED", "DATE.COLLECTED", "COLLECTION.DATE", "COLLECTION.DATE.", "COLLECTED.DATE"))
  context <- data.frame(
    sample_id = value(c("SAMPLE.ID", "SAMPLE.ID.", "SAMPLEID", "SAMPLE")),
    collection_date = date,
    collection_date_source = ifelse(is.na(date) | !nzchar(trimws(date)), NA_character_, "input column"),
    work_order = order,
    work_order_source = ifelse(from_column, "input column", ifelse(is.na(file_order), NA, "filename")),
    filename_work_order = rep(file_order, nrow(df)), source_file = rep(source_file, nrow(df)),
    source_kind = rep(source_kind, nrow(df)), metadata_file = rep(NA_character_, nrow(df)), stringsAsFactors = FALSE
  )
  context$lab_sample_id <- value(c("LAB.CODE", "LAB.ID", "LAB.ID.X"))
  context$subcontract_work_order <- if (source_kind == "Kelso results") value("SERVICE.REQUEST") else rep(NA_character_, nrow(df))
  # Match the cleaning pipeline's exclusion of ALS table separator rows.
  context <- context[is.na(context$sample_id) | !grepl("Sample:", context$sample_id), , drop = FALSE]
  unique(context)
}

awqp_qc_enrich_metadata <- function(context) {
  metadata <- context[context$source_kind == "metadata", , drop = FALSE]
  output <- list()
  for (i in seq_len(nrow(context))) {
    row <- context[i, , drop = FALSE]
    hits <- !is.na(metadata$sample_id) & !is.na(row$sample_id) & metadata$sample_id == row$sample_id
    # Never attach another work order's date to a reused sample ID. If the result
    # has no work order, retain every matching metadata row for manual review.
    if (!is.na(row$work_order)) hits <- hits & !is.na(metadata$work_order) & toupper(metadata$work_order) == toupper(row$work_order)
    matches <- metadata[which(hits), , drop = FALSE]
    if (row$source_kind != "metadata" && nrow(matches)) {
      for (j in seq_len(nrow(matches))) {
        enriched <- row
        if (is.na(row$collection_date) || !nzchar(trimws(row$collection_date))) {
          enriched$collection_date <- matches$collection_date[[j]]
          enriched$collection_date_source <- if (!is.na(enriched$collection_date)) "paired metadata" else NA_character_
        }
        enriched$metadata_file <- matches$source_file[[j]]
        output[[length(output) + 1L]] <- enriched
      }
    } else output[[length(output) + 1L]] <- row
  }
  if (!length(output)) return(context)
  unique(do.call(rbind, output))
}

awqp_qc_html <- function(report, sample_ids = NULL) {
  escape <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- "Not available"
    for (pair in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c('"', "&quot;"))) {
      x <- gsub(pair[[1L]], pair[[2L]], x, fixed = TRUE)
    }
    x
  }
  if (is.null(report)) return("<p>No preflight inspection report is attached to these data.</p>")
  decision <- if (identical(report$decision, "proceed_with_exclusions")) paste0(
    '<div role="alert" style="border:2px solid #976700;padding:12px;background:#fff6db">',
    '<strong>This batch proceeded with documented exclusions.</strong> ',
    'Some input files or unresolved sample IDs were omitted after the user chose to proceed. ',
    'Full-run inspection CSV: <code>', escape(report$csv_file), '</code></div>') else ""
  issues <- report$issues
  if (!is.null(sample_ids) && nrow(issues)) issues <- issues[issues$sample_id %in% sample_ids, , drop = FALSE]
  if (!nrow(issues)) return(paste0(decision, "<p>No sample-ID or collection-date review flags for these data.</p>"))
  columns <- c("severity", "sample_id", "collection_date", "collection_date_source", "work_order", "work_order_source",
               "issue", "source_file", "metadata_file")
  headings <- c("Severity", "Sample ID", "Collection date", "Date source", "Work order", "Work-order source",
                "Reason for inspection", "Source file", "Paired metadata file")
  if ("disposition" %in% names(issues)) {
    columns <- append(columns, "disposition", after = 1L)
    headings <- append(headings, "Run disposition", after = 1L)
  }
  for (name in c("subcontract_work_order", "lab_sample_id")) {
    if (name %in% names(issues) && any(!is.na(issues[[name]]) & nzchar(issues[[name]]))) {
      columns <- c(columns, name)
      headings <- c(headings, if (name == "subcontract_work_order") "Subcontract work order" else "Lab sample identifier")
    }
  }
  table <- issues[, columns, drop = FALSE]
  rows <- apply(table, 1L, function(row) paste0("<tr><td>", paste(escape(row), collapse = "</td><td>"), "</td></tr>"))
  paste0(decision, '<div role="alert" style="border:2px solid #976700;padding:12px;background:#fff6db">',
    "<strong>Manual inspection required: ", length(unique(issues$sample_id)), " sample ID(s).</strong> ",
    "These flags identify possible transcription errors, missing context, or annotations requiring confirmation; ",
    "they do not establish that the source data are wrong. Original IDs are preserved.</div>",
    "<p>Dictionary commit: <code>", escape(issues$upstream_commit[[1L]]),
    "</code><br>Catalog revision: <code>", escape(issues$catalog_git_blob_sha[[1L]]), "</code></p>",
    "<p>Full-run inspection CSV: <code>", escape(report$csv_file), "</code></p>",
    '<div style="overflow-x:auto"><table style="border-collapse:collapse" border="1" cellpadding="6">',
    "<thead><tr><th>", paste(escape(headings), collapse = "</th><th>"), "</th></tr></thead><tbody>",
    paste(rows, collapse = "\n"), "</tbody></table></div>")
}

awqp_cached_import <- function(reader) {
  force(reader)
  imported <- new.env(parent = emptyenv())
  function(file_path) {
    key <- normalizePath(file_path, winslash = "/", mustWork = FALSE)
    if (!exists(key, envir = imported, inherits = FALSE)) assign(key, reader(file_path), envir = imported)
    get(key, envir = imported, inherits = FALSE)
  }
}

awqp_qc_write <- function(report, provenance) {
  utils::write.csv(report$issues, report$csv_file, row.names = FALSE, na = "")
  write_awqp_provenance(provenance, report$csv_file)
  writeLines(paste0('<!doctype html><html><head><meta charset="utf-8"><title>Sample-ID inspection</title>',
    '<style>body{font-family:Arial,sans-serif;margin:24px}td,th{text-align:left;vertical-align:top}</style>',
    '</head><body><h1>Sample-ID inspection</h1>', awqp_qc_html(report), '</body></html>'), report$html_file, useBytes = TRUE)
  if (!is.null(report$decision)) write.dcf(as.data.frame(list(
    decision = report$decision, decision_mode = if (is.null(report$decision_mode)) "not_required" else report$decision_mode,
    decision_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))),
    file.path(dirname(report$csv_file), "decision.dcf"))
}

awqp_qc_windows_confirm <- function(question) {
  # RStudio Knit can run in a noninteractive R child where readline()/winDialog()
  # cannot prompt. A native Windows dialog still permits an explicit decision.
  powershell <- file.path(Sys.getenv("SystemRoot"), "System32", "WindowsPowerShell", "v1.0", "powershell.exe")
  if (!file.exists(powershell)) stop("Windows dialog helper is unavailable.")
  message_file <- tempfile(fileext = ".txt")
  writeLines(enc2utf8(question), message_file, useBytes = TRUE)
  previous <- Sys.getenv("AWQP_QC_MESSAGE_FILE", unset = NA_character_)
  on.exit({
    unlink(message_file)
    if (is.na(previous)) Sys.unsetenv("AWQP_QC_MESSAGE_FILE") else Sys.setenv(AWQP_QC_MESSAGE_FILE = previous)
  }, add = TRUE)
  Sys.setenv(AWQP_QC_MESSAGE_FILE = message_file)
  # The question is read as data, never interpolated into shell code. Default
  # button is No; the system-modal flag keeps the choice visible during knitting.
  script <- paste(
    "$text = [IO.File]::ReadAllText($env:AWQP_QC_MESSAGE_FILE, [Text.Encoding]::UTF8)",
    "$shell = New-Object -ComObject WScript.Shell",
    "$answer = $shell.Popup($text, 0, 'AWQP sample-ID inspection', 4 + 48 + 256 + 4096)",
    "if ($answer -eq 6) { exit 0 } elseif ($answer -eq 7) { exit 1 } else { exit 2 }", sep = "\n")
  encoded <- jsonlite::base64_enc(iconv(script, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1L]])
  encoded <- gsub("[\r\n]", "", encoded)
  status <- system2(powershell, c("-NoLogo", "-NoProfile", "-NonInteractive", "-WindowStyle", "Hidden",
                                 "-EncodedCommand", encoded), stdout = FALSE, stderr = FALSE)
  if (!status %in% c(0L, 1L)) stop("Windows confirmation dialog failed; choose awqp.qc.action explicitly.")
  status == 0L
}

awqp_qc_confirm <- function(report, action = getOption("awqp.qc.action", "ask")) {
  action <- match.arg(action, c("ask", "proceed", "stop"))
  if (action != "ask") return(action == "proceed")
  question <- paste0("Some inputs or sample IDs need inspection.\n\nReport: ", report$html_file,
    "\n\nProceed with interpretable records and exclude unresolved IDs/unreadable files?\n",
    "Exclusions will be logged; original files will remain unchanged.")
  confirm <- getOption("awqp.qc.confirm", NULL)
  if (is.function(confirm)) return(isTRUE(confirm(question, report)))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable(child_ok = TRUE)) {
    return(isTRUE(rstudioapi::showQuestion("Sample-ID inspection", question,
                                          ok = "Proceed", cancel = "Stop", timeout = 3600)))
  }
  if (.Platform$OS.type == "windows") return(awqp_qc_windows_confirm(question))
  if (interactive()) return(isTRUE(utils::askYesNo(question, default = FALSE)))
  stop("No interactive prompt is available. Review the inspection report, then set ",
       "options(awqp.qc.action = 'proceed') or options(awqp.qc.action = 'stop') before rerunning. ",
       "RStudio's interactive console can also call render_site_selector() directly.", call. = FALSE)
}

awqp_qc_excluded_file <- function(path, excluded) {
  if (is.null(path) || !length(path) || !length(excluded)) return(rep(FALSE, length(path)))
  normalizePath(path, winslash = "/", mustWork = FALSE) %in%
    normalizePath(excluded, winslash = "/", mustWork = FALSE)
}

awqp_qc_filter_reader <- function(reader, bad_ids) {
  force(reader)
  force(bad_ids)
  function(file_path) {
    df <- reader(file_path)
    names_normalized <- toupper(gsub("[^A-Za-z0-9]+", ".", names(df)))
    index <- which(names_normalized %in% c("SAMPLE.ID", "SAMPLE.ID.", "SAMPLEID", "SAMPLE"))
    if (!length(index)) return(df)
    ids <- as.character(df[[index[[1L]]]])
    keep <- !ids %in% bad_ids
    df <- df[keep, , drop = FALSE]
    source_context <- attr(df, "awqp_source_context")
    if (!is.null(source_context)) attr(df, "awqp_source_context") <- source_context[keep, , drop = FALSE]
    df
  }
}

awqp_qc_apply_exclusions <- function(run, report, context) {
  errors <- report$issues[report$issues$severity == "error", , drop = FALSE]
  bad_ids <- unique(errors$sample_id[!grepl("^Input could not be inspected:", errors$issue)])
  excluded_files <- unique(errors$source_file[grepl("^Input could not be inspected:", errors$issue)])
  for (path in unique(context$source_file)) {
    ids <- context$sample_id[context$source_file == path]
    if (length(ids) && all(ids %in% bad_ids)) excluded_files <- c(excluded_files, path)
  }
  run$.awqp_excluded_files <- unique(excluded_files)
  for (name in c("importData", "importDataXls", "importDataKelso", "importTssData")) {
    if (exists(name, envir = run)) assign(name, awqp_qc_filter_reader(get(name, run), bad_ids), envir = run)
  }
  excluded <- errors
  excluded$disposition <- "Excluded from this run after proceed decision"
  utils::write.csv(unique(excluded), file.path(dirname(report$csv_file), "exclusions.csv"), row.names = FALSE, na = "")
  invisible(run)
}

awqp_preflight_inputs <- function(run, files, kinds, qc_dir, tss_file = NULL) {
  # Reuse the exact imported frames during subsequent processing, so the audit
  # neither doubles file I/O nor inspects a different version of an input file.
  for (name in c("importData", "importDataXls", "importDataKelso", "importTssData")) {
    if (exists(name, envir = run)) assign(name, awqp_cached_import(get(name, run)), envir = run)
  }
  contexts <- list()
  import_issues <- list()
  read_context <- function(path, kind) {
    tryCatch({
      reader <- switch(kind, metadata = "importDataXls", `ALS results` = "importData",
                       `Kelso results` = "importDataKelso", TSS = "importTssData")
      df <- get(reader, envir = run)(path)
      contexts[[length(contexts) + 1L]] <<- awqp_qc_context(df, path, kind)
    }, error = function(e) {
      row <- awqp_qc_context(data.frame(SAMPLE.ID = NA_character_), path, kind)
      row$severity <- "error"
      row$issue <- paste0("Input could not be inspected: ", conditionMessage(e))
      import_issues[[length(import_issues) + 1L]] <<- row
    })
  }
  for (i in seq_along(files)) read_context(files[[i]], kinds[[i]])
  if (!is.null(tss_file) && file.exists(tss_file)) read_context(tss_file, "TSS")
  issues <- list()
  context <- data.frame()
  if (length(contexts)) {
    context <- awqp_qc_enrich_metadata(do.call(rbind, contexts))
    parsed_dates <- suppressWarnings(lubridate::parse_date_time(context$collection_date,
      orders = c("d b Y H:M", "Y-m-d H:M:S", "m/d/Y H:M", "Y-m-d", "m/d/Y", "m/d/y", "d b Y"),
      tz = "America/Denver", quiet = TRUE))
    date_keys <- paste(context$sample_id, context$work_order, sep = "\r")
    conflicting_dates <- vapply(split(as.character(as.Date(parsed_dates, tz = "America/Denver")), date_keys),
      function(x) length(unique(x[!is.na(x)])) > 1L, logical(1))
    findings <- awqp_find_sample_id_issues(context$sample_id,
      list(run$location.dict, run$trt.dict, get("method.dict", run),
           get("eventType.dict", run), get("eventCount.dict", run)),
      list(run$.location_rx, run$.trt_rx))
    # Check only interpretable IDs with the existing parser; no new corrections.
    valid_ids <- unique(context$sample_id[!is.na(context$sample_id) &
                                          !context$sample_id %in% findings$sample_id[findings$severity == "error"]])
    if (length(valid_ids)) {
      parsed <- run$processData(data.frame(SAMPLE.ID = valid_ids))
      for (i in seq_len(nrow(parsed))) {
        notes <- character()
        if (isTRUE(parsed$event.count.auto_corrected[[i]])) {
          notes <- c(notes, paste0("Event-count correction applied: ", parsed$event.count.correction[[i]], "; verify against field records"))
        }
        qc <- grepl("^BK(?:-|$)", valid_ids[[i]], perl = TRUE) ||
          parsed$location.name[[i]] %in% c("Lab Blank", "Method Blank", "Lab Control Sample")
        if (!qc) {
          if (is.na(parsed$method.name[[i]])) notes <- c(notes, "Missing/unmapped collection method")
          if (is.na(parsed$event.count[[i]])) notes <- c(notes, "Missing/unmapped event number")
        }
        for (note in notes) findings[nrow(findings) + 1L, ] <- list(valid_ids[[i]], "review", note)
      }
    }
    for (i in seq_len(nrow(context))) {
      row <- context[i, , drop = FALSE]
      matched <- findings[is.na(findings$sample_id) & is.na(row$sample_id) |
                            !is.na(findings$sample_id) & !is.na(row$sample_id) & findings$sample_id == row$sample_id, , drop = FALSE]
      date_text <- row$collection_date
      date_issue <- if (is.na(date_text) || !nzchar(trimws(date_text))) "Collection date unavailable; inspect source or paired metadata" else {
        if (is.na(parsed_dates[[i]])) "Collection date could not be parsed; inspect original value" else NULL
      }
      if (!is.null(date_issue)) matched[nrow(matched) + 1L, ] <- list(row$sample_id, "review", date_issue)
      if (isTRUE(conflicting_dates[[date_keys[[i]]]])) {
        matched[nrow(matched) + 1L, ] <- list(row$sample_id, "review", "Conflicting collection dates for this sample ID and work order; verify source records")
      }
      if (!is.na(row$work_order) && !is.na(row$filename_work_order) &&
          toupper(row$work_order) != toupper(row$filename_work_order)) {
        matched[nrow(matched) + 1L, ] <- list(row$sample_id, "review", "Input work order differs from filename work order; verify linkage")
      }
      for (j in seq_len(nrow(matched))) {
        record <- row
        record$severity <- matched$severity[[j]]
        record$issue <- matched$issue[[j]]
        issues[[length(issues) + 1L]] <- record
      }
    }
  }
  issues <- c(issues, import_issues)
  result <- list(issues = data.frame(), csv_file = NULL, html_file = NULL, decision = "not_required")
  if (!length(issues)) return(result)
  result$issues <- unique(do.call(rbind, issues))
  result$issues$upstream_commit <- run$provenance$upstream_commit
  result$issues$catalog_git_blob_sha <- run$provenance$catalog_git_blob_sha
  dir.create(qc_dir, recursive = TRUE, showWarnings = FALSE)
  folder <- tempfile(paste0("sample-id-review-", format(Sys.time(), "%Y%m%d-%H%M%S", tz = "America/Denver"), "-"), tmpdir = qc_dir)
  if (!dir.create(folder)) stop("Cannot create the QC inspection directory: ", folder)
  folder <- normalizePath(folder, winslash = "/", mustWork = TRUE)
  result$csv_file <- file.path(folder, "inspection.csv")
  result$html_file <- file.path(folder, "inspection.html")
  if (any(result$issues$severity == "error")) result$decision <- "pending"
  awqp_qc_write(result, run$provenance)
  signalCondition(structure(list(message = "Sample inspection report saved.", call = NULL,
    report = result), class = c("awqp_sample_id_notice", "condition")))
  preview <- head(unique(result$issues[, c("sample_id", "collection_date", "work_order", "issue")]), 8L)
  warning("Manual inspection required (possible issues, not confirmed typos):\n",
          paste(apply(preview, 1L, function(x) paste(x, collapse = " | ")), collapse = "\n"),
          "\nComplete inspection CSV: ", result$csv_file, "\nInspection HTML: ", result$html_file,
          immediate. = TRUE, call. = FALSE)
  if (any(result$issues$severity == "error")) {
    result$decision_mode <- getOption("awqp.qc.action", "ask")
    prompt_error <- NULL
    proceed <- tryCatch(awqp_qc_confirm(result), error = function(e) {
      prompt_error <<- conditionMessage(e)
      FALSE
    })
    result$decision <- if (proceed) "proceed_with_exclusions" else "stopped"
    result$issues$disposition <- ifelse(result$issues$severity == "error",
      if (proceed) "Excluded after proceed decision" else "Not processed; run stopped", "Retained; review requested")
    awqp_qc_write(result, run$provenance)
    if (proceed) {
      awqp_qc_apply_exclusions(run, result, context)
      message("Proceeding with interpretable records; exclusions are logged alongside ", result$csv_file)
    } else stop(structure(list(message = paste0("Processing paused: some sample IDs or inputs cannot be interpreted safely. ",
      "Inspect ", result$html_file, " (CSV: ", result$csv_file, "). No analytical output was exported.",
      if (!is.null(prompt_error)) paste0("\n", prompt_error) else ""),
      call = NULL, issues = result$issues, qc_report = result),
      class = c("awqp_sample_id_error", "error", "condition")))
  }
  result
}
