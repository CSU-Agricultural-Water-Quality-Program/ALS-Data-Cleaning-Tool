# Maintainer utility: explicit immutable commit only; never called by processing.
# Run from the repository root after reviewing the selected upstream revision.
source("Code/awqp-dictionaries.R")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || !awqp_is_sha(args[[1L]])) stop("Supply one full upstream Git commit SHA.")
commit <- args[[1L]]
temporary <- tempfile(fileext = ".R")
tryCatch({
  awqp_download(paste0("https://raw.githubusercontent.com/", awqp_repository, "/",
                       commit, "/", awqp_dictionary_path), temporary, 5)
  dict <- awqp_read_dictionary(temporary)
  # This explicitly invoked maintainer operation updates only the tracked bundle.
  directory <- "config/awqp-dictionaries"
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  target <- file.path(directory, "als_data_cleaning_tool_dicts.R")
  stopifnot(file.copy(temporary, target, overwrite = TRUE))
  meta <- list(repository = awqp_repository, dictionary_path = awqp_dictionary_path,
               upstream_commit = commit, catalog_git_blob_sha = dict$awqp.catalog.git_blob_sha,
               dictionary_md5 = unname(tools::md5sum(target)))
  write.dcf(as.data.frame(meta), file.path(directory, "revision.dcf"))
  awqp_read_copy(directory, commit)
  message("Bundled snapshot updated and validated: ", commit)
}, finally = unlink(temporary))
