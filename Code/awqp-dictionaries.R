# Shared AWQP dictionaries. Network access is anonymous; only literal data is read.
awqp_repository <- "CSU-Agricultural-Water-Quality-Program/awqp-label-maker"
awqp_dictionary_path <- "config/als_data_cleaning_tool_dicts.R"

# Same escaping convention used by the existing merger parser.
escape_regex <- function(x) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
}

# Preserve the merger's rule: a case/whitespace-normalized code cannot name
# multiple labels. Additional structural checks reject incomplete downloads.
validate_dictionary <- function(dict, dictionary_name) {
  if (!is.list(dict) || !length(dict) || is.null(names(dict)) ||
      anyNA(names(dict)) || any(!nzchar(trimws(names(dict)))) ||
      anyDuplicated(names(dict)) ||
      !all(vapply(dict, function(x) is.character(x) && length(x) > 0L &&
                    !anyNA(x) && all(nzchar(trimws(x))), logical(1)))) {
    stop(dictionary_name, " must be a nonempty named list of nonempty character codes.",
         call. = FALSE)
  }
  keys <- rep(names(dict), lengths(dict))
  codes <- unname(unlist(dict, use.names = FALSE))
  normalized <- toupper(trimws(codes))
  conflicting <- vapply(split(keys, normalized), function(x) length(unique(x)) > 1L,
                        logical(1))
  if (any(conflicting)) {
    bad <- normalized %in% names(conflicting)[conflicting]
    stop(dictionary_name, " assigns the same code to multiple labels:\n",
         paste(unique(paste0("  ", codes[bad], " -> ", keys[bad])), collapse = "\n"),
         call. = FALSE)
  }
  invisible(dict)
}

awqp_is_sha <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    grepl("^[0-9a-f]{40}$", x)
}

awqp_read_dictionary <- function(path) {
  # Do not source downloaded R code: accept exactly three literal assignments.
  # This deliberately matches the upstream generator's list()/c() format.
  required <- c("location.dict", "trt.dict", "awqp.catalog.git_blob_sha")
  expressions <- parse(path, keep.source = FALSE, encoding = "UTF-8")
  literal <- function(x) {
    if (is.character(x)) return(TRUE)
    is.call(x) && is.symbol(x[[1L]]) && as.character(x[[1L]]) %in% c("list", "c") &&
      all(vapply(as.list(x)[-1L], literal, logical(1)))
  }
  assigned <- character()
  for (expr in expressions) {
    if (!is.call(expr) || length(expr) != 3L ||
        !identical(expr[[1L]], as.name("<-")) || !is.symbol(expr[[2L]]) ||
        !as.character(expr[[2L]]) %in% required || !literal(expr[[3L]])) {
      stop("Dictionary contains unsupported code; expected literal dictionary assignments.",
           call. = FALSE)
    }
    assigned <- c(assigned, as.character(expr[[2L]]))
  }
  if (length(assigned) != 3L || !setequal(assigned, required)) {
    stop("Dictionary must define location.dict, trt.dict and awqp.catalog.git_blob_sha exactly once.",
         call. = FALSE)
  }
  env <- new.env(parent = baseenv())
  for (expr in expressions) eval(expr, envir = env)
  validate_dictionary(env$location.dict, "location.dict")
  validate_dictionary(env$trt.dict, "trt.dict")
  if (!awqp_is_sha(env$awqp.catalog.git_blob_sha)) {
    stop("awqp.catalog.git_blob_sha must be a full 40-character Git blob SHA.", call. = FALSE)
  }
  as.list(env)[required]
}

awqp_download <- function(url, destfile, timeout_seconds) {
  previous <- options(timeout = timeout_seconds)
  on.exit(options(previous), add = TRUE)
  status <- utils::download.file(url, destfile, method = "libcurl", mode = "wb",
                                 quiet = TRUE, headers = c("User-Agent" = "ALS-AWQP-dictionaries"))
  if (!identical(status, 0L)) stop("Download failed: ", url, call. = FALSE)
  invisible(destfile)
}

awqp_resolve_commit <- function(ref, timeout_seconds, download) {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  download(paste0("https://api.github.com/repos/", awqp_repository, "/commits/", ref),
           path, timeout_seconds)
  commit <- jsonlite::fromJSON(path)$sha
  if (!awqp_is_sha(commit)) stop("GitHub did not return a full upstream commit SHA.", call. = FALSE)
  commit
}

awqp_read_copy <- function(directory, expected_commit = NULL) {
  dict_path <- file.path(directory, "als_data_cleaning_tool_dicts.R")
  meta <- as.list(read.dcf(file.path(directory, "revision.dcf"))[1L, ])
  if (!identical(meta$repository, awqp_repository) ||
      !identical(meta$dictionary_path, awqp_dictionary_path) ||
      !awqp_is_sha(meta$upstream_commit) ||
      (!is.null(expected_commit) && !identical(meta$upstream_commit, expected_commit)) ||
      !identical(meta$dictionary_md5, unname(tools::md5sum(dict_path)))) {
    stop("Dictionary provenance or checksum does not match: ", directory, call. = FALSE)
  }
  dict <- awqp_read_dictionary(dict_path)
  if (!identical(meta$catalog_git_blob_sha, dict$awqp.catalog.git_blob_sha)) {
    stop("Catalog revision does not match dictionary metadata.", call. = FALSE)
  }
  list(dictionaries = dict, provenance = meta)
}

awqp_write_copy <- function(path, directory, commit, dict) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  target <- file.path(directory, "als_data_cleaning_tool_dicts.R")
  if (!file.copy(path, target, overwrite = FALSE)) stop("Cannot write dictionary cache.")
  meta <- c(repository = awqp_repository, dictionary_path = awqp_dictionary_path,
            upstream_commit = commit, catalog_git_blob_sha = dict$awqp.catalog.git_blob_sha,
            dictionary_md5 = unname(tools::md5sum(target)),
            validated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  write.dcf(as.data.frame(as.list(meta), stringsAsFactors = FALSE),
            file.path(directory, "revision.dcf"))
  awqp_read_copy(directory, commit)
}

load_awqp_dictionaries <- function(offline = getOption("awqp.dictionaries.offline", FALSE),
                                  commit = getOption("awqp.dictionaries.commit", NULL),
                                  timeout_seconds = getOption("awqp.dictionaries.timeout", 5),
                                  cache_dir = getOption("awqp.dictionaries.cache_dir", "./cache/awqp-dictionaries"),
                                  bundle_dir = "./config/awqp-dictionaries",
                                  download = awqp_download,
                                  resolve = awqp_resolve_commit) {
  if (!is.logical(offline) || length(offline) != 1L || is.na(offline)) stop("offline must be TRUE or FALSE.")
  if (!is.null(commit) && !awqp_is_sha(commit)) {
    stop("Pin awqp.dictionaries.commit to a full lowercase 40-character upstream Git commit SHA.", call. = FALSE)
  }
  if (!is.numeric(timeout_seconds) || length(timeout_seconds) != 1L ||
      !is.finite(timeout_seconds) || timeout_seconds < 1) stop("Dictionary timeout must be at least one second.")
  safe_read <- function(path, expected = NULL) {
    tryCatch(awqp_read_copy(path, expected), error = function(e) {
      message("AWQP copy unavailable at ", path, ": ", conditionMessage(e))
      NULL
    })
  }
  # Only complete, validated directories participate in fallback. Staging
  # directories are outside this pattern and cannot replace a previous copy.
  cached <- list.dirs(cache_dir, recursive = FALSE, full.names = TRUE)
  cached <- cached[grepl("^[0-9a-f]{40}$", basename(cached))]
  cached <- cached[order(file.info(cached)$mtime, decreasing = TRUE)]
  selected <- NULL
  source <- NULL
  if (!offline) {
    selected <- tryCatch({
      resolved <- if (is.null(commit)) resolve("main", timeout_seconds, download) else commit
      if (!awqp_is_sha(resolved)) stop("Invalid resolved upstream commit.")
      existing <- file.path(cache_dir, resolved)
      copy <- if (dir.exists(existing)) safe_read(existing, resolved) else NULL
      from_cache <- !is.null(copy)
      if (is.null(copy)) {
        temporary <- tempfile(fileext = ".R")
        on.exit(unlink(temporary), add = TRUE)
        download(paste0("https://raw.githubusercontent.com/", awqp_repository, "/",
                        resolved, "/", awqp_dictionary_path), temporary, timeout_seconds)
        dict <- awqp_read_dictionary(temporary)
        # Validate before any cache mutation. A failed save leaves prior copies intact.
        copy <- list(dictionaries = dict, provenance = list(
          repository = awqp_repository, dictionary_path = awqp_dictionary_path,
          upstream_commit = resolved, catalog_git_blob_sha = dict$awqp.catalog.git_blob_sha,
          dictionary_md5 = unname(tools::md5sum(temporary))))
        tryCatch({
          dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
          staging <- tempfile(".staging-", tmpdir = cache_dir)
          on.exit(unlink(staging, recursive = TRUE), add = TRUE)
          awqp_write_copy(temporary, staging, resolved, dict)
          if (!file.rename(staging, existing)) stop("Cannot promote dictionary cache (existing copy retained).")
        }, error = function(e) warning("AWQP cache was not saved: ", conditionMessage(e), call. = FALSE))
      }
      if (from_cache) Sys.setFileTime(existing, Sys.time())
      source <- if (from_cache) "upstream commit check; validated cache" else
        if (dir.exists(existing)) "upstream download" else "upstream download (memory only)"
      copy
    }, error = function(e) {
      message("AWQP update unavailable: ", conditionMessage(e))
      NULL
    })
  }
  if (is.null(selected)) {
    for (path in cached) {
      if (!is.null(commit) && basename(path) != commit) next
      selected <- safe_read(path, commit)
      if (!is.null(selected)) { source <- "validated cache"; break }
    }
  }
  if (is.null(selected)) {
    selected <- safe_read(bundle_dir, commit)
    source <- "bundled snapshot"
  }
  if (is.null(selected)) {
    if (!is.null(commit)) stop("Pinned AWQP commit ", commit,
      " is unavailable or invalid. Obtain this exact revision online before running offline; no other revision was substituted.", call. = FALSE)
    stop("No validated AWQP dictionary is available in the cache or bundled snapshot.", call. = FALSE)
  }
  selected$provenance$source <- source
  selected$provenance$offline <- as.character(offline)
  selected$provenance$pinned <- as.character(!is.null(commit))
  selected$provenance$run_started_at_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  message("AWQP dictionaries: ", source, "\n  Upstream commit: ", selected$provenance$upstream_commit,
          "\n  Catalog Git blob: ", selected$provenance$catalog_git_blob_sha)
  selected
}

write_awqp_provenance <- function(provenance, output_file) {
  if (is.null(provenance) || !awqp_is_sha(provenance$upstream_commit) ||
      !awqp_is_sha(provenance$catalog_git_blob_sha)) stop("Missing AWQP output provenance.", call. = FALSE)
  path <- paste0(output_file, ".awqp-dictionaries.dcf")
  write.dcf(as.data.frame(provenance, stringsAsFactors = FALSE), path)
  invisible(path)
}

# Guard the existing parser without changing its matching/normalization rules.
# Unknown site prefixes can otherwise inherit a known treatment's location.
awqp_find_sample_id_issues <- function(ids, dictionaries, regex_tables) {
  ids <- unique(as.character(ids))
  all_codes <- unique(unlist(dictionaries, use.names = FALSE))
  all_codes <- all_codes[order(nchar(all_codes), decreasing = TRUE)]
  problems <- data.frame(sample_id = character(), severity = character(), issue = character(),
                         stringsAsFactors = FALSE)
  add_issue <- function(id, severity, issue) {
    problems[nrow(problems) + 1L, ] <<- list(id, severity, issue)
  }
  for (id in ids) {
    if (is.na(id) || !nzchar(trimws(id))) {
      add_issue(id, "error", "Missing sample ID")
      next
    }
    # Historical exports can attach D to the final numeric analyte suffix
    # (e.g. -10D). Ignore that suffix D for dictionary validation only; the
    # original ID and existing duplicate-classification rules remain unchanged.
    remaining <- sub("(?<![A-Za-z0-9])([0-9]+)D[[:space:]]*$", "\\1", id, perl = TRUE)
    for (code in all_codes) {
      # Use the merger's literal-code boundary convention.
      rx <- paste0("(?<![A-Za-z0-9])", escape_regex(code), "(?![A-Za-z0-9])")
      remaining <- gsub(rx, " ", remaining, perl = TRUE)
    }
    # Numeric event/date/fraction tokens, duplicate D, and existing O1-O8
    # event-count corrections are not new location/treatment codes.
    tokens <- unlist(strsplit(remaining, "[^A-Za-z0-9]+"))
    unknown <- tokens[grepl("[A-Za-z]", tokens) & !grepl("^(D|O[1-8])$", tokens)]
    matches <- lapply(regex_tables, function(tbl) {
      spans <- lapply(seq_len(nrow(tbl)), function(i) {
        positions <- stringr::str_locate_all(id, tbl$rx[[i]])[[1L]]
        data.frame(key = rep(tbl$key[[i]], nrow(positions)),
                   start = positions[, "start"], end = positions[, "end"])
      })
      spans <- do.call(rbind, spans)
      if (!nrow(spans)) return(character())
      # A shorter code nested within a recognized composite alias is not a
      # conflicting site (e.g. NSC's F inside Fruita's historical F-BR).
      nested <- vapply(seq_len(nrow(spans)), function(i) any(
        spans$start <= spans$start[[i]] & spans$end >= spans$end[[i]] &
          (spans$end - spans$start) > (spans$end[[i]] - spans$start[[i]])
      ), logical(1))
      unique(spans$key[!nested])
    })
    # BK is a QC marker, and site-qualified blanks also contain their research
    # location (e.g. BK-NHC-01-GB-10). Allow that combination, while continuing
    # to reject unknown codes or two different research sites in one blank.
    location_candidates <- matches[[1L]]
    qc_labels <- c("Lab Blank", "Method Blank", "Lab Control Sample")
    if ("Lab Blank" %in% location_candidates &&
        any(!location_candidates %in% qc_labels) &&
        grepl("(?<![A-Za-z0-9])BK(?![A-Za-z0-9])", id, perl = TRUE)) {
      location_candidates <- setdiff(location_candidates, "Lab Blank")
    }
    # Distinct research locations/treatments still indicate conflicting
    # interpretations even when one token is longer than another.
    if (length(unknown) || !length(location_candidates) ||
        length(location_candidates) > 1L || length(matches[[2L]]) > 1L) {
      add_issue(id, "error", paste0("Unresolved dictionary interpretation [unknown tokens: ", paste(unknown, collapse = ", "),
        "; locations: ", paste(matches[[1L]], collapse = ", "),
        "; treatments: ", paste(matches[[2L]], collapse = ", "), "]"))
    }
    if (grepl("(?<![A-Za-z0-9])[0-9]+D[[:space:]]*$", id, perl = TRUE)) {
      add_issue(id, "review", paste0("Attached terminal D suffix: confirm intended annotation. ",
        "The existing duplicate flag recognizes -D, so this form is not automatically flagged as a duplicate."))
    }
  }
  problems
}

awqp_check_sample_ids <- function(ids, dictionaries, regex_tables) {
  problems <- awqp_find_sample_id_issues(ids, dictionaries, regex_tables)
  problems <- problems[problems$severity == "error", , drop = FALSE]
  if (nrow(problems)) stop(structure(list(message = paste0(
    "Selected AWQP dictionary cannot unambiguously interpret these sample IDs:\n",
    paste(head(paste(problems$sample_id, problems$issue), 20L), collapse = "\n"),
    if (nrow(problems) > 20L) paste0("\n... and ", nrow(problems) - 20L, " more.") else "",
    "\nCheck the IDs and reported dictionary revision; update online or select the required pinned revision."),
    call = NULL, issues = problems), class = c("awqp_sample_id_error", "error", "condition")))
  invisible(ids)
}
