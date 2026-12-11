# Run from repository root: Rscript --vanilla tests/test-awqp-dictionaries.R
# Add --live to include one anonymous GitHub smoke test in a temporary cache.
source("Code/awqp-dictionaries.R")
source("Code/sample-id-qc.R")
options(awqp.qc.action = "stop") # never display a real user prompt in tests
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tidyr))
root <- tempfile("awqp-tests-")
dir.create(root)
failures <- character()
checks <- 0L
test <- function(name, code) {
  checks <<- checks + 1L
  tryCatch({ force(code); cat("PASS:", name, "\n") }, error = function(e) {
    failures <<- c(failures, paste(name, conditionMessage(e), sep = ": "))
    cat("FAIL:", name, "-", conditionMessage(e), "\n")
  })
}
expect_error <- function(code, pattern) {
  result <- tryCatch({ force(code); NULL }, error = identity)
  if (!inherits(result, "error") || !grepl(pattern, conditionMessage(result))) {
    stop("Expected error matching: ", pattern)
  }
  invisible(result)
}
sha1 <- paste(rep("a", 40), collapse = "")
sha2 <- paste(rep("b", 40), collapse = "")
v1 <- "tests/fixtures/dictionaries-v1.R"
v2 <- "tests/fixtures/dictionaries-v2.R"
fixture_copy <- function(fixture, directory, commit) {
  awqp_write_copy(fixture, directory, commit, awqp_read_dictionary(fixture))
}
bundle <- file.path(root, "bundle")
invisible(fixture_copy(v1, bundle, sha1))
cache <- function(name) file.path(root, name)
never <- function(...) stop("unexpected network call")
fetch_calls <- 0L
resolve_calls <- 0L
fetch_v2 <- function(url, destfile, timeout_seconds) {
  fetch_calls <<- fetch_calls + 1L
  stopifnot(grepl(paste0("/", sha2, "/config/als_data_cleaning_tool_dicts.R$"), url),
            identical(timeout_seconds, 2))
  stopifnot(file.copy(v2, destfile, overwrite = TRUE))
}
resolve_v2 <- function(ref, timeout_seconds, download) {
  resolve_calls <<- resolve_calls + 1L
  stopifnot(identical(ref, "main"), identical(timeout_seconds, 2))
  sha2
}
load_fixture <- function(cache_dir, ...) {
  load_awqp_dictionaries(cache_dir = cache_dir, bundle_dir = bundle,
                         timeout_seconds = 2, ...)
}

test("offline first use selects bundled revision with no network/cache creation", {
  selected <- load_fixture(cache("first"), offline = TRUE, download = never, resolve = never)
  stopifnot(selected$provenance$source == "bundled snapshot",
            selected$provenance$upstream_commit == sha1, !dir.exists(cache("first")))
})
test("anonymous online update selects immutable revision and saves validated cache", {
  selected <- load_fixture(cache("online"), download = fetch_v2, resolve = resolve_v2)
  stopifnot(selected$provenance$upstream_commit == sha2,
            selected$provenance$catalog_git_blob_sha == paste(rep("2", 40), collapse = ""),
            fetch_calls == 1L, resolve_calls == 1L,
            identical(awqp_read_copy(file.path(cache("online"), sha2))$dictionaries,
                      awqp_read_dictionary(v2)))
})
test("default branch resolver reads the commit from anonymous GitHub JSON", {
  resolve_json <- function(url, destfile, timeout_seconds) {
    stopifnot(url == paste0("https://api.github.com/repos/", awqp_repository, "/commits/main"))
    writeLines(paste0('{"sha":"', sha2, '"}'), destfile)
  }
  stopifnot(awqp_resolve_commit("main", 2, resolve_json) == sha2)
})
test("unchanged upstream is checked once and uses its validated cache", {
  selected <- load_fixture(cache("online"), download = never, resolve = resolve_v2)
  stopifnot(selected$provenance$upstream_commit == sha2, fetch_calls == 1L, resolve_calls == 2L)
})
test("network failure uses last validated cache", {
  selected <- load_fixture(cache("online"), download = never, resolve = never)
  stopifnot(selected$provenance$source == "validated cache", selected$provenance$upstream_commit == sha2)
})
test("network failure before first update uses bundle", {
  selected <- load_fixture(cache("unreachable"), download = never, resolve = never)
  stopifnot(selected$provenance$upstream_commit == sha1)
})
test("malformed and unsafe downloads preserve the old cache byte for byte", {
  path <- file.path(cache("online"), sha2, "als_data_cleaning_tool_dicts.R")
  previous <- unname(tools::md5sum(path))
  marker <- file.path(root, "unsafe-code-executed")
  bad_text <- c(
    "<html>not a dictionary</html>",
    'location.dict <- list("Only" = "JY")',
    paste(readLines(v2), collapse = "\n"),
    paste0('file.create("', gsub("\\\\", "/", marker), '")')
  )
  # Third fixture is valid text made invalid by duplicate assignments below.
  bad_text[[3L]] <- paste0(bad_text[[3L]], '\nlocation.dict <- list("A"="X", "B"=" x ")')
  for (bad in bad_text) {
    bad_download <- function(url, destfile, timeout_seconds) writeLines(bad, destfile)
    selected <- load_fixture(cache("online"), download = bad_download,
                              resolve = function(...) sha1)
    stopifnot(selected$provenance$upstream_commit == sha2,
              identical(unname(tools::md5sum(path)), previous), !file.exists(marker),
              !dir.exists(file.path(cache("online"), sha1)))
  }
})
test("dictionary conflicts preserve existing case/whitespace normalization", {
  expect_error(validate_dictionary(list(A = "X", B = " x "), "test"), "multiple labels")
  validate_dictionary(list(A = c("X", " x ")), "test")
  expect_error(validate_dictionary(list(A = character()), "test"), "nonempty")
  expect_error(validate_dictionary(list(A = NA_character_), "test"), "nonempty")
  expect_error(validate_dictionary(list(A = 1), "test"), "nonempty")
})
test("invalid content and invalid catalog SHA fail before promotion", {
  for (text in c('location.dict <- list(A="X"); trt.dict <- list(B="Y"); awqp.catalog.git_blob_sha <- "bad"',
                 'location.dict <- list(A="X", B=" x "); trt.dict <- list(C="Y"); awqp.catalog.git_blob_sha <- "1111111111111111111111111111111111111111"')) {
    path <- tempfile(tmpdir = root)
    writeLines(text, path)
    expect_error(awqp_read_dictionary(path), "SHA|multiple labels")
  }
})
test("corrupt newest cache falls back to previous validated cache", {
  directory <- cache("corrupt")
  fixture_copy(v1, file.path(directory, sha1), sha1)
  fixture_copy(v2, file.path(directory, sha2), sha2)
  writeLines("corrupt", file.path(directory, sha2, "als_data_cleaning_tool_dicts.R"))
  selected <- load_fixture(directory, offline = TRUE)
  stopifnot(selected$provenance$upstream_commit == sha1)
})
test("pinned online run bypasses branch resolution and downloads exact commit", {
  selected <- load_fixture(cache("pin"), commit = sha2, download = fetch_v2, resolve = never)
  stopifnot(selected$provenance$upstream_commit == sha2, selected$provenance$pinned == "TRUE")
})
test("pinned offline run uses exact cached or bundled commit only", {
  selected <- load_fixture(cache("pin"), commit = sha2, offline = TRUE, download = never, resolve = never)
  bundled <- load_fixture(cache("pin-first"), commit = sha1, offline = TRUE)
  stopifnot(selected$provenance$upstream_commit == sha2, bundled$provenance$upstream_commit == sha1)
  expect_error(load_fixture(cache("first"), commit = sha2, offline = TRUE), "Pinned AWQP commit")
})
test("failed pinned download never substitutes another cached or bundled version", {
  absent <- paste(rep("c", 40), collapse = "")
  expect_error(load_fixture(cache("online"), commit = absent, download = never, resolve = never),
               "Pinned AWQP commit")
  expect_error(load_fixture(cache("online"), commit = "main", offline = TRUE), "full lowercase")
  malformed <- function(url, destfile, timeout_seconds) writeLines("not R", destfile)
  expect_error(load_fixture(cache("online"), commit = absent, download = malformed), "Pinned AWQP commit")
})
test("unwritable cache retains previous copy and uses the validated download in memory", {
  blocked <- file.path(root, "blocked-cache")
  writeLines("a file blocks directory creation", blocked)
  warnings <- character()
  selected <- withCallingHandlers(
    load_fixture(blocked, download = fetch_v2, resolve = resolve_v2),
    warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  stopifnot(selected$provenance$upstream_commit == sha2,
            selected$provenance$source == "upstream download (memory only)",
            any(grepl("cache was not saved", warnings)),
            readLines(blocked) == "a file blocks directory creation")
})

# Evaluate only merger assignments, skipping package installation and config
# side effects. No observations or analysis output files are read or written.
merger <- new.env(parent = globalenv())
for (expr in parse("Code/file-merger.R", keep.source = FALSE)) {
  if (is.call(expr) && identical(expr[[1L]], as.name("<-"))) eval(expr, merger)
}
original_merge <- merger$mergeFiles
test("bundled current and historical aliases parse to current canonical labels", {
  ids <- paste0(c("JY", "BCR", "BRR"), "-JYN-01-GB-1")
  result <- merger$processData(data.frame(SAMPLE.ID = ids))
  stopifnot(all(result$location.name == "Bear River Ranch"),
            all(result$treatment.name == "Bear River Ranch Inflow"),
            all(result$event.count == "Irrigation 1"), identical(result$SAMPLE.ID, ids))
})
test("unknown site/treatment codes and conflicting locations stop with actionable IDs", {
  for (id in c("NEW-JYN-01-GB-1", "BRR-NEW-01-GB-1", "UNKNOWN-01-GB-1", "BRR-K-01-GB-1", NA)) {
    e <- expect_error(merger$processData(data.frame(SAMPLE.ID = id)), "cannot unambiguously interpret")
    stopifnot(inherits(e, "awqp_sample_id_error"))
  }
})
test("historical event corrections, treatment fallback and QC sample rules stay intact", {
  ids <- c("K-ST1-O4-GB-1", "K-ST1-6-GB-1", "K-INF-01-GB-1", "Method Blank", "Lab Control Sample", "BK")
  result <- merger$processData(data.frame(SAMPLE.ID = ids))
  stopifnot(identical(as.character(result$event.count[1:3]), c("Irrigation 4", "Irrigation 6", "Irrigation 1")),
            all(result$event.count.auto_corrected[1:2]),
            result$treatment.name[[3L]] == "Inflow", identical(result$SAMPLE.ID, ids))
})
test("longest composite aliases retain precedence over nested single-letter codes", {
  ids <- c("F-BR-01-GB-1", "F-B-01-GB-1", "F-ALF-01-GB-1", "SB-SCI-01-GB-1")
  result <- merger$processData(data.frame(SAMPLE.ID = ids))
  stopifnot(identical(result$location.name, c("Fruita B", "Fruita B", "Fruita A", "Stagecoach")),
            identical(result$SAMPLE.ID, ids))
})
test("Stagecoach site prefixes preserve specific treatments and standalone legacy ISCO", {
  prefixes <- c("SC-SCA", "SC-SCI", "SC-SCO", "SC-MOR", "SC-TR",
                "SC-SCISC", "SC", "SB", "SB-TR", "TR")
  ids <- paste0(prefixes, "-01-GB-10")
  result <- merger$processData(data.frame(SAMPLE.ID = ids))
  stopifnot(all(result$location.name == "Stagecoach"),
            identical(result$treatment.name, c("Stagecoach Above", "Stagecoach In",
              "Stagecoach Dam Outflow", "Morrison Creek", "The Ranch",
              rep("Stagecoach ISCO", 3L), "The Ranch", "The Ranch")),
            identical(result$SAMPLE.ID, ids))
  for (id in c("SC-MOR-TR-01-GB-10", "SC-MOR-FAKE-01-GB-10")) {
    expect_error(merger$processData(data.frame(SAMPLE.ID = id)), "cannot unambiguously interpret")
  }
})
test("historical numeric-D suffixes and site-qualified blanks retain existing mappings", {
  # Synthetic rows reproduce the ID formats reported during site-selector Knit.
  ids <- c("NHC-ELVYAM-01-GB-10D", "UYM-01-IN-GB-10D",
           "BK-NHC-01-GB-1,2", "BK-NHC-01-GB-10", "BK-BRR-01-GB-10",
           "NHC-ELVYAM-01-GB-10-D", "BK")
  input <- data.frame(SAMPLE.ID = ids)
  # The guard should admit these IDs without changing the established parser.
  original_parser <- merger$processData
  statements <- as.list(body(original_parser))
  body(original_parser) <- as.call(statements[-2L])
  result <- merger$processData(input)
  stopifnot(identical(result, original_parser(input)), identical(result$SAMPLE.ID, ids),
            identical(result$location.name[1:5], c("North Hunt Creek", "Upper Yampa",
                      "North Hunt Creek", "North Hunt Creek", "Bear River Ranch")),
            all(result$event.type[3:5] == "Lab Blank"))
})
test("legacy-format exceptions still reject unknown codes and multiple research sites", {
  for (id in c("NHC-ELVYAM-01-GB-10X", "NHC-ELVYAM-10D-GB-1",
               "NHC-ELVYAM-01-GB-10DD", "NEW-JYN-01-GB-10D",
               "BK-NEW-01-GB-10", "BK-NHC-BRR-01-GB-10", "BK-NHC-NEW-01-GB-10")) {
    expect_error(merger$processData(data.frame(SAMPLE.ID = id)), "cannot unambiguously interpret")
  }
})
test("one update per public run; dictionary stays fixed through nested processing", {
  opts <- options(awqp.dictionaries.offline = TRUE, awqp.dictionaries.cache_dir = cache("integration"))
  # Inject the loader and input functions; exercise the actual public wrappers.
  loads <- 0L
  merger$load_awqp_dictionaries <- function(...) {
    loads <<- loads + 1L
    load_fixture(cache("integration"), offline = TRUE)
  }
  merger$executeFxns <- function(file_path, kelso, geo_key) processData(data.frame(SAMPLE.ID = file_path))
  merger$mergeFiles <- function(directory, tss_fp) {
    first <- executeFxns("JY-JYN-01-GB-1", FALSE, NULL)
    # Simulate a newer validated cache arriving midway through a run.
    fixture_copy(v2, file.path(cache("integration"), sha2), sha2)
    second <- executeFxns("JY-JYN-02-GB-1", FALSE, NULL)
    bind_rows(first, second)
  }
  merger$report_dir <- file.path(root, "outputs")
  # This test isolates revision selection and processing. Preflight has its own
  # tests with synthetic import functions and files below.
  merger$awqp_preflight_inputs <- function(...) list(issues = data.frame(), csv_file = NULL, html_file = NULL)
  dir.create(merger$report_dir)
  result <- merger$returnAllFiles(d = "synthetic", tss_fp = NULL, export = TRUE)
  stopifnot(loads == 1L, all(result$location.name == "Synthetic Ranch"))
  single <- merger$returnSingleFile(path = "BRR-JYN-01-GB-1", export = TRUE)
  stopifnot(loads == 2L, single$location.name == "Synthetic River Ranch",
            attr(single, "awqp_dictionary_provenance")$upstream_commit == sha2)
  sidecars <- list.files(merger$report_dir, pattern = "dcf$", full.names = TRUE)
  csvs <- list.files(merger$report_dir, pattern = "csv$", full.names = TRUE)
  stopifnot(length(sidecars) == 2L, length(csvs) == 2L,
            all(vapply(csvs, function(p) identical(names(read.csv(p)), names(result)), logical(1))),
            length(unique(vapply(sidecars, function(p) read.dcf(p)[1L, "upstream_commit"], character(1)))) == 2L)
  options(opts)
})
test("TSS dictionary interpretation errors cannot be swallowed by import fallback", {
  inputs <- file.path(root, "tss-inputs")
  dir.create(inputs)
  file.create(file.path(inputs, c("Houston.xls", "Houston-Samples.xls", "tss.xlsx")))
  env <- new.env(parent = merger)
  env$executeFxns <- function(...) data.frame(SAMPLE.ID = "JY-JYN-01-GB-1", ANALYTE = "TSS")
  env$importDataXls <- function(...) data.frame(SAMPLE.ID = "JY-JYN-01-GB-1", COLLECTED = "2026-01-01")
  env$dfTss <- function(...) stop(structure(list(message = "Synthetic unmapped TSS ID", call = NULL),
                                           class = c("awqp_sample_id_error", "error", "condition")))
  fn <- original_merge
  environment(fn) <- env
  e <- expect_error(suppressWarnings(fn(inputs, file.path(inputs, "tss.xlsx"))), "Synthetic unmapped TSS ID")
  stopifnot(inherits(e, "awqp_sample_id_error"))
})
test("bundled snapshot is valid and tracks exact published revision", {
  bundled <- awqp_read_copy("config/awqp-dictionaries")
  stopifnot(awqp_is_sha(bundled$provenance$upstream_commit),
            all(c("JY", "BCR", "BRR") %in% bundled$dictionaries$location.dict[["Bear River Ranch"]]))
})
test("site CSV exports retain the batch RDS revision without another update", {
  # Exercise the actual export chunk from the site report, using synthetic data.
  selected <- load_fixture(cache("site-report"), offline = TRUE)
  dat <- data.frame(location.name = c("Synthetic Ranch", "Other site"), result = c(1, 2))
  attr(dat, "awqp_dictionary_provenance") <- selected$provenance
  names(dat) <- tolower(names(dat))
  rds <- file.path(root, "batch.rds")
  saveRDS(dat, rds)
  env <- new.env(parent = globalenv())
  env$dat <- readRDS(rds)
  env$dictionary_provenance <- attr(env$dat, "awqp_dictionary_provenance")
  env$filtered_df <- env$dat
  env$loc <- "Synthetic Ranch"
  env$report_run_date <- "2026-01-01"
  env$report_output_dir <- file.path(root, "site-output")
  dir.create(env$report_output_dir)
  lines <- readLines("Code/site_selector.Rmd")
  start <- which(lines == "# Export selected-site CSV")
  end <- which(seq_along(lines) > start & lines == "```")[[1L]]
  eval(parse(text = lines[seq.int(start + 1L, end - 1L)]), env)
  csv <- read.csv(env$file)
  meta <- read.dcf(paste0(env$file, ".awqp-dictionaries.dcf"))
  stopifnot(nrow(csv) == 1L, identical(names(csv), names(dat)),
            meta[1L, "upstream_commit"] == sha1,
            meta[1L, "catalog_git_blob_sha"] == selected$provenance$catalog_git_blob_sha)
})
# Each QC test supplies synthetic imports, never real laboratory observations.
qc_run <- function(tables) {
  run <- new.env(parent = merger)
  for (name in c("location.dict", "trt.dict", ".location_rx", ".trt_rx")) assign(name, get(name, merger), run)
  run$processData <- merger$processData
  environment(run$processData) <- run
  run$provenance <- awqp_read_copy("config/awqp-dictionaries")$provenance
  run$reads <- character()
  reader <- function(path) {
    run$reads <- c(run$reads, basename(path))
    value <- tables[[basename(path)]]
    if (is.null(value)) stop("Synthetic input cannot be read")
    value
  }
  for (name in c("importData", "importDataXls", "importDataKelso", "importTssData")) assign(name, reader, run)
  run
}
capture_qc <- function(code) {
  warnings <- character()
  value <- withCallingHandlers(tryCatch(force(code), error = identity), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}
test("QC retains source date text, filename work-order provenance and empty imports", {
  input <- data.frame(SAMPLE.ID = "NHC-ROAD-01-GB-1", COLLECTED = as.POSIXct("2026-01-01", tz = "UTC"))
  before <- input
  context <- awqp_qc_context(input, "Webtrieve-HS99900001.xls", "ALS results")
  stopifnot(grepl("^2026-01-01", context$collection_date), context$work_order == "HS99900001",
            context$work_order_source == "filename", identical(input, before),
            nrow(awqp_qc_context(input[FALSE, ], "empty.xls", "ALS results")) == 0L)
})
test("preflight reports every unresolved input with dates linked within work order", {
  tables <- list(
    `HS99900001.xls` = data.frame(SAMPLE.ID = "NEW-ROAD-01-GB-1"),
    `HS99900002.xls` = data.frame(SAMPLE.ID = "NEW-ROAD-01-GB-1"),
    `HS99900001-Samples.xls` = data.frame(SAMPLE.ID = "NEW-ROAD-01-GB-1", COLLECTED = "2026-01-01"),
    `HS99900002-Samples.xls` = data.frame(SAMPLE.ID = "NEW-ROAD-01-GB-1", COLLECTED = "2026-02-01")
  )
  run <- qc_run(tables)
  result <- capture_qc(awqp_preflight_inputs(run, names(tables), c("ALS results", "ALS results", "metadata", "metadata"), cache("qc-errors")))
  stopifnot(inherits(result$value, "awqp_sample_id_error"), length(run$reads) == 4L,
            length(result$warnings) == 1L, grepl("HS99900001", result$warnings), grepl("2026-01-01", result$warnings))
  report <- result$value$qc_report
  records <- read.csv(report$csv_file, stringsAsFactors = FALSE)
  stopifnot(file.exists(report$html_file), nrow(records) == 4L,
            all(records$collection_date[records$work_order == "HS99900001"] == "2026-01-01"),
            all(records$collection_date[records$work_order == "HS99900002"] == "2026-02-01"),
            file.exists(paste0(report$csv_file, ".awqp-dictionaries.dcf")))
})
test("uncertain annotations and automatic corrections warn, preserve IDs, and reuse imports", {
  id <- "NHC-ROAD-O4-GB-10D"
  tables <- list(`HS99900003.xls` = data.frame(SAMPLE.ID = id, COLLECTED = "2026-01-01"))
  run <- qc_run(tables)
  result <- capture_qc(awqp_preflight_inputs(run, names(tables), "ALS results", cache("qc-review")))
  stopifnot(!inherits(result$value, "error"), length(result$warnings) == 1L,
            all(result$value$issues$severity == "review"),
            any(grepl("Attached terminal D", result$value$issues$issue)),
            any(grepl("Event-count correction", result$value$issues$issue)))
  imported <- run$importData(names(tables))
  parsed <- run$processData(imported)
  stopifnot(length(run$reads) == 1L, imported$SAMPLE.ID == id, parsed$SAMPLE.ID == id,
            !parsed$duplicate, parsed$event.count == "Irrigation 4")
})
test("recognized site-qualified blanks do not produce spurious QC warnings", {
  tables <- list(`HS99900004.xls` = data.frame(SAMPLE.ID = "BK-NHC-01-GB-10", COLLECTED = "2026-01-01"))
  result <- capture_qc(awqp_preflight_inputs(qc_run(tables), names(tables), "ALS results", cache("qc-clean")))
  stopifnot(!inherits(result$value, "error"), length(result$warnings) == 0L,
            nrow(result$value$issues) == 0L, !dir.exists(cache("qc-clean")))
})
test("missing, invalid, conflicting dates and mismatched work orders require review", {
  tables <- list(`HS99900005.xls` = data.frame(
    SAMPLE.ID = c("NHC-ROAD-01-GB-1", "NHC-ROAD-02-GB-1", "NHC-ROAD-03-GB-1", "NHC-ROAD-03-GB-1"),
    COLLECTED = c(NA, "2026-02-31", "2026-01-01", "2026-01-02"),
    LAB.ID = c("HS99900005", "HS99900005", "HS99900006", "HS99900006")))
  result <- capture_qc(awqp_preflight_inputs(qc_run(tables), names(tables), "ALS results", cache("qc-dates")))
  stopifnot(!inherits(result$value, "error"),
            all(vapply(c("date unavailable", "could not be parsed", "Conflicting collection dates", "differs from filename"),
                       function(pattern) any(grepl(pattern, result$value$issues$issue)), logical(1))))
})
test("TSS and unreadable-input findings are retained in one safely escaped HTML report", {
  tss <- file.path(root, "synthetic-tss.xlsx")
  file.create(tss)
  tables <- list(`synthetic-tss.xlsx` = data.frame(SAMPLE.ID = "<script>-01-GB-1", COLLECTED = "2026-01-01"))
  result <- capture_qc(awqp_preflight_inputs(qc_run(tables), "missing-input.xls", "ALS results", cache("qc-tss"), tss))
  stopifnot(inherits(result$value, "error"))
  issues <- result$value$issues
  html <- paste(readLines(result$value$qc_report$html_file), collapse = "\n")
  stopifnot(all(c("TSS", "ALS results") %in% issues$source_kind), any(grepl("could not be inspected", issues$issue)),
            grepl("&lt;script&gt;", html, fixed = TRUE), !grepl("<script>", html, fixed = TRUE))
})
test("preflight blocks analytical exports only after saving complete inspection reports", {
  directory <- cache("qc-public-inputs")
  dir.create(directory)
  input <- file.path(directory, "HS99900007.xls")
  file.create(input)
  run <- qc_run(list(`HS99900007.xls` = data.frame(SAMPLE.ID = "NEW-ROAD-01-GB-1", COLLECTED = "2026-01-01")))
  run$mergeFiles <- function(...) stop("Processing should not start")
  env <- new.env(parent = merger)
  env$.awqp_processing_run <- function() run
  env$awqp_preflight_inputs <- awqp_preflight_inputs
  env$report_dir <- cache("qc-public-output")
  dir.create(env$report_dir)
  fn <- merger$returnAllFiles
  environment(fn) <- env
  result <- capture_qc(fn(d = directory, tss_fp = NULL, export = TRUE))
  stopifnot(inherits(result$value, "awqp_sample_id_error"), file.exists(result$value$qc_report$html_file),
            length(list.files(env$report_dir, pattern = "^all_files_.*csv$")) == 0L)
})
test("shared TSS import preserves filtering before both preflight and processing", {
  env <- new.env(parent = merger)
  env$read_excel <- function(...) data.frame(
    Sample_ID = c("NHC-ROAD-01-GB-1", "NHC-ROAD-02-GB-1", "Stock Solution", "DI", "NHC-ROAD-03-GB-1"),
    BAD_GOOD = c("GOOD", "BAD", "good", "good", NA),
    Collection_date = rep("2026-01-01", 5L), TSS_mg.L = c(1, 2, 3, 4, NA), pH = 7, EC_mS.cm = 1,
    check.names = FALSE)
  original_reader <- env$read_excel
  env$read_excel <- function(...) {
    df <- original_reader(...)
    names(df)[names(df) == "TSS_mg.L"] <- "TSS_mg/L"
    names(df)[names(df) == "EC_mS.cm"] <- "EC_mS/cm"
    df
  }
  reader <- merger$importTssData
  environment(reader) <- env
  df <- reader("synthetic.xlsx")
  stopifnot(nrow(df) == 1L, df$SAMPLE.ID == "NHC-ROAD-01-GB-1", df$COLLECTED == "2026-01-01")
})
test("review-only public runs export unchanged columns and carry inspection provenance", {
  directory <- cache("qc-success-inputs")
  dir.create(directory)
  input <- file.path(directory, "HS99900008.xls")
  file.create(input)
  id <- "NHC-ROAD-01-GB-10D"
  run <- qc_run(list(`HS99900008.xls` = data.frame(SAMPLE.ID = id, COLLECTED = "2026-01-01")))
  run$mergeFiles <- function(directory, tss_fp) run$processData(run$importData(input))
  env <- new.env(parent = merger)
  env$.awqp_processing_run <- function() run
  env$awqp_preflight_inputs <- awqp_preflight_inputs
  env$report_dir <- cache("qc-success-output")
  dir.create(env$report_dir)
  fn <- merger$returnAllFiles
  environment(fn) <- env
  result <- capture_qc(fn(d = directory, tss_fp = NULL, export = TRUE))
  stopifnot(is.data.frame(result$value), length(result$warnings) == 1L, length(run$reads) == 1L)
  qc <- attr(result$value, "awqp_qc_report")
  csv <- list.files(env$report_dir, pattern = "^all_files_.*csv$", full.names = TRUE)
  stopifnot(length(csv) == 1L, identical(names(read.csv(csv)), names(result$value)),
            file.exists(qc$html_file), nrow(qc$issues) > 0L,
            grepl("Manual inspection required", awqp_qc_html(qc)),
            !grepl("Manual inspection required", awqp_qc_html(qc, "a different site")),
            all(qc$issues$sample_id == id))
})
with_qc_options <- function(settings, code) {
  previous <- options(settings)
  on.exit(options(previous), add = TRUE)
  force(code)
}
test("metadata sample suffixes are distinct from filename work orders", {
  input <- data.frame(`SAMPLE ID` = "Y2-01-IN-GB-10", `LAB ID` = "-02", COLLECTED = "15 Apr 2026 12:00", check.names = FALSE)
  context <- awqp_qc_context(input, "Webtrieve-10-HS99900101-Samples.xls", "metadata")
  stopifnot(context$work_order == "HS99900101", context$work_order_source == "filename", context$lab_sample_id == "-02")
  tables <- list(`HS99900101.xls` = data.frame(SAMPLE.ID = "Y2-01-IN-GB-10"),
                 `Webtrieve-10-HS99900101-Samples.xls` = input)
  result <- capture_qc(awqp_preflight_inputs(qc_run(tables), names(tables), c("ALS results", "metadata"), cache("metadata-schema")))
  stopifnot(!inherits(result$value, "error"), !length(result$warnings), nrow(result$value$issues) == 0L)
})
test("Kelso audit retains Date Collected and separates Houston, subcontract and sample identifiers", {
  path <- file.path(root, "HS99900102 ALS Kelso K9991234.csv")
  raw <- data.frame(Project = "HS99900102", `Service Request` = "K9991234", Sample = "Y2-01-IN-GB-10",
    `Lab Code` = "K9991234-001", `Sample Type` = "SMPL", `Date Collected` = "4/15/2026",
    `Extraction Method` = "Extraction", Method = "Method", Result = 1, Units = "ug/L", Component = "Selenium, Total",
    `Dilution Factor` = 1, `Reporting Limit` = 1, `Detection Limit` = 0.2, check.names = FALSE)
  write.csv(raw, path, row.names = FALSE)
  env <- new.env(parent = merger)
  env$read_csv <- readr::read_csv
  reader <- merger$importDataKelso
  environment(reader) <- env
  imported <- reader(path)
  stopifnot(identical(names(imported), c("SAMPLE.ID", "RESULT", "UNITS", "ANALYTE", "DILUTION", "RL", "MDL", "METHOD",
    "LAB.ID", "CAS.NUMBER", "RESULT.REPORTED.TO", "REPORT.BASIS", "PERCENT.MOISTURE", "PERCENT.SOLID")))
  context <- awqp_qc_context(imported, path, "Kelso results")
  stopifnot(context$collection_date == "4/15/2026", context$collection_date_source == "input column",
            context$work_order == "HS99900102", context$subcontract_work_order == "K9991234",
            context$lab_sample_id == "K9991234-001", !"Date Collected" %in% names(imported))
  tables <- list(imported)
  names(tables) <- basename(path)
  result <- capture_qc(awqp_preflight_inputs(qc_run(tables), path, "Kelso results", cache("kelso-schema")))
  stopifnot(!inherits(result$value, "error"), !length(result$warnings))
})
test("a proceed response excludes only unresolved samples and unreadable files before real merging", {
  directory <- cache("proceed-inputs")
  dir.create(directory)
  files <- file.path(directory, c("HS99900103.xls", "HS99900103-Samples.xls", "HS99900104.xls"))
  file.create(files)
  good <- "NHC-ROAD-01-GB-1"
  bad <- "NEW-ROAD-01-GB-1"
  tables <- list(`HS99900103.xls` = data.frame(SAMPLE.ID = c(good, bad), RESULT = c(1, 99), ANALYTE = "TSS", LAB.ID = "HS99900103"),
    `HS99900103-Samples.xls` = data.frame(SAMPLE.ID = c(good, bad), COLLECTED = "2026-01-01", LAB.ID = c("-01", "-02")))
  run <- qc_run(tables)
  asked <- 0L
  result <- with_qc_options(list(awqp.qc.action = "ask", awqp.qc.confirm = function(question, report) {
    asked <<- asked + 1L
    stopifnot(file.exists(report$html_file), grepl("exclude unresolved", question))
    TRUE
  }), capture_qc(awqp_preflight_inputs(run, files, c("ALS results", "metadata", "ALS results"), cache("proceed-report"))))
  stopifnot(!inherits(result$value, "error"), asked == 1L, result$value$decision == "proceed_with_exclusions",
            file.exists(file.path(dirname(result$value$csv_file), "exclusions.csv")),
            read.dcf(file.path(dirname(result$value$csv_file), "decision.dcf"))[1L, "decision"] == "proceed_with_exclusions")
  stopifnot(identical(run$importData(files[[1L]])$SAMPLE.ID, good),
            identical(run$importDataXls(files[[2L]])$SAMPLE.ID, good),
            awqp_qc_excluded_file(files[[3L]], run$.awqp_excluded_files))
  run$executeFxns <- function(file_path, kelso, geo_key) run$processData(run$importData(file_path))
  fn <- original_merge
  environment(fn) <- run
  merged <- suppressWarnings(fn(directory, NULL))
  stopifnot(nrow(merged) == 1L, merged$SAMPLE.ID == good, merged$RESULT == 1,
            grepl("documented exclusions", awqp_qc_html(result$value, "unaffected site")))
})
test("a stop or unavailable prompt records the decision and retains unfiltered cached inputs", {
  tables <- list(`HS99900105.xls` = data.frame(SAMPLE.ID = c("NHC-ROAD-01-GB-1", "NEW-ROAD-01-GB-1")))
  run <- qc_run(tables)
  result <- with_qc_options(list(awqp.qc.action = "ask", awqp.qc.confirm = function(...) FALSE),
    capture_qc(awqp_preflight_inputs(run, names(tables), "ALS results", cache("declined-report"))))
  stopifnot(inherits(result$value, "awqp_sample_id_error"), result$value$qc_report$decision == "stopped",
            nrow(run$importData(names(tables))) == 2L)
  result <- with_qc_options(list(awqp.qc.action = "ask", awqp.qc.confirm = function(...) stop("Synthetic prompt unavailable")),
    capture_qc(awqp_preflight_inputs(qc_run(tables), names(tables), "ALS results", cache("unavailable-prompt"))))
  stopifnot(inherits(result$value, "error"), grepl("Synthetic prompt unavailable", conditionMessage(result$value)))
})
test("an approved batch with no remaining results stops with an explicit explanation", {
  directory <- cache("all-excluded-inputs")
  dir.create(directory)
  path <- file.path(directory, "HS99900106.xls")
  file.create(path)
  run <- qc_run(list(`HS99900106.xls` = data.frame(SAMPLE.ID = "NEW-ROAD-01-GB-1")))
  result <- with_qc_options(list(awqp.qc.action = "proceed"),
    capture_qc(awqp_preflight_inputs(run, path, "ALS results", cache("all-excluded-report"))))
  stopifnot(!inherits(result$value, "error"))
  fn <- original_merge
  environment(fn) <- run
  expect_error(suppressWarnings(fn(directory, NULL)), "No interpretable result records remain")
})
test("valid TSS results can survive exclusion of all ALS input records", {
  directory <- cache("tss-survives-inputs")
  dir.create(directory)
  paths <- file.path(directory, c("HS99900107.xls", "synthetic.xlsx"))
  file.create(paths)
  tables <- list(`HS99900107.xls` = data.frame(SAMPLE.ID = "NEW-ROAD-01-GB-1"),
    `synthetic.xlsx` = data.frame(SAMPLE.ID = "NHC-ROAD-01-GB-1", COLLECTED = "2026-01-01",
      `Suspended Solids (Residue, Non-Filterable)` = 2, pH = 7, `Specific Conductance` = 1, check.names = FALSE))
  run <- qc_run(tables)
  result <- with_qc_options(list(awqp.qc.action = "proceed"),
    capture_qc(awqp_preflight_inputs(run, paths[[1L]], "ALS results", cache("tss-survives-report"), paths[[2L]])))
  stopifnot(!inherits(result$value, "error"))
  run$dfTss <- merger$dfTss
  environment(run$dfTss) <- run
  fn <- original_merge
  environment(fn) <- run
  merged <- suppressWarnings(fn(directory, paths[[2L]]))
  stopifnot(nrow(merged) == 3L, all(merged$SAMPLE.ID == "NHC-ROAD-01-GB-1"),
            setequal(merged$ANALYTE, c("pH", "Specific Conductance", "Suspended Solids (Residue, Non-Filterable)")))
})
test("explicit unattended proceed/stop choices do not display a prompt", {
  report <- list(html_file = "synthetic.html")
  with_qc_options(list(awqp.qc.confirm = function(...) stop("Must not ask")), {
    stopifnot(awqp_qc_confirm(report, "proceed"), !awqp_qc_confirm(report, "stop"))
  })
})
test("Windows Knit dialog transport keeps message text out of executable code and restores environment", {
  env <- new.env(parent = environment(awqp_qc_windows_confirm))
  env$file.exists <- function(...) TRUE # permits this transport test on other OSes
  initial <- Sys.getenv("AWQP_QC_MESSAGE_FILE", unset = NA_character_)
  temporary_path <- NULL
  env$system2 <- function(command, args, stdout, stderr) {
    temporary_path <<- Sys.getenv("AWQP_QC_MESSAGE_FILE")
    stopifnot(base::file.exists(temporary_path), grepl("quoted", readLines(temporary_path)),
              "-EncodedCommand" %in% args, !any(grepl("quoted", args)),
              !grepl("[\r\n]", tail(args, 1L)), "Hidden" %in% args)
    0L
  }
  fn <- awqp_qc_windows_confirm
  environment(fn) <- env
  stopifnot(fn("A quoted 'sample' needs inspection"), !base::file.exists(temporary_path),
            identical(Sys.getenv("AWQP_QC_MESSAGE_FILE", unset = NA_character_), initial))
  env$system2 <- function(...) 1L
  stopifnot(!fn("No response"))
  env$system2 <- function(...) 2L
  expect_error(fn("Failed dialog"), "dialog failed")
  stopifnot(identical(Sys.getenv("AWQP_QC_MESSAGE_FILE", unset = NA_character_), initial))
})
test("a failed first site still returns another completed report and all failures remain explicit", {
  env <- new.env(parent = globalenv())
  source("Code/render_site_selector.R", local = env)
  summary <- data.frame(location = c("Failed site", "Valid site"), status = c("failed", "completed"),
                        html_file = c(NA, "valid-site.html"))
  result <- capture_qc(env$.site_selector_completed_report(summary, "summary.csv"))
  stopifnot(identical(result$value, "valid-site.html"), length(result$warnings) == 1L,
            grepl("Failed site", result$warnings))
  expect_error(env$.site_selector_completed_report(summary[1L, ], "summary.csv"), "No site report completed")
})
if ("--live" %in% commandArgs(trailingOnly = TRUE)) {
  test("live anonymous GitHub update works without credentials", {
    live <- load_awqp_dictionaries(cache_dir = cache("live"), timeout_seconds = 5)
    stopifnot(grepl("^upstream", live$provenance$source),
              awqp_is_sha(live$provenance$upstream_commit),
              dir.exists(file.path(cache("live"), live$provenance$upstream_commit)))
  })
}
unlink(root, recursive = TRUE)
if (length(failures)) stop(paste(failures, collapse = "\n"), call. = FALSE)
cat(checks, "tests passed.\n")
