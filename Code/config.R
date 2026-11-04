# configuration file for ALS data cleaning tool
# AJ Brown
# Ansley.Brown@colostate.edu
# 3 Nov 2023
# last update: 6 Mar 2025

# How to:
# Define your file paths below to be used in this tool.  Please note that these
# variables are found in the file-merger.r script, which ultimately controls the
# file path for all other scripts.

# Definitions:
# directory = where ALS raw data is stored (xls and htm)
# tss_file_path = where TSS data excel file is stored (xlsx)

# Shared AWQP dictionaries (set these options BEFORE sourcing file-merger.R
# or knitting a report; defaults below apply when no options have been set).
# options(awqp.dictionaries.offline = TRUE)  # never contact GitHub
# options(awqp.dictionaries.commit = "<full 40-character upstream commit SHA>")
# options(awqp.dictionaries.commit = NULL)  # follow upstream main again
# options(awqp.dictionaries.timeout = 5)    # seconds per HTTP request
# options(awqp.dictionaries.cache_dir = "./cache/awqp-dictionaries")
# options(awqp.qc.dir = "C:/local-qc-reports") # optional inspection-report folder
# options(awqp.qc.action = "ask")     # default: ask before excluding unresolved inputs
# options(awqp.qc.action = "proceed") # explicit choice for noninteractive runs
# options(awqp.qc.action = "stop")    # always stop after saving inspection reports
# See Help Documents/Shared AWQP dictionaries.md for reproducible/offline runs.

# Function to create directory if it doesn't exist
create_directory_if_not_exists <- function(directory_path) {
  if (!file.exists(directory_path)) {
    dir.create(directory_path, recursive = TRUE)
    message("Created directory: ", directory_path)
  } else {
    message("Directory already exists: ", directory_path)
  }
}

# Native GitHub Repo Folders:
# directory <- "./Data"
# tss_file_path <- './TSS/TSS_Master_2023.xlsx'

# for real data in file that won't be uploaded to github repo:
# directory <- "{your file path to ALS data FOLDER here}"
# tss_file_path <- '{your file path to TSS data FILE here}'

# Example using real data files for and create folder function:
# directory <- "./Confidential Data/2022"
# tss_file_path <- './Confidential TSS/2022/TSS_Master_2022.xlsx'

# directory <- "./Confidential Data/2023"
# tss_file_path <- './Confidential TSS/2023/TSS_Master_2023.xlsx'

# directory <- "./Confidential Data/2024"
# tss_file_path <- './Confidential TSS/2024/TSS_Master_2024_Cleaned.xlsx'

# directory <- "./Confidential Data/2025"
# tss_file_path <- './Confidential TSS/2025/TSS_Master_2025.xlsx'

directory <- "./Confidential Data/2026"
tss_file_path <- './Confidential TSS/2026/TSS_Master_2026.xlsx'

# directory <- "./Confidential Data/FY25"
# tss_file_path <- './Confidential TSS/FY25/TSS_Master_2025-2026.xlsx'



report_dir <- file.path('.', "YTD Water Report")

create_directory_if_not_exists(directory)
create_directory_if_not_exists(dirname(tss_file_path))
create_directory_if_not_exists(report_dir)

# Getting the directory name for TSS file path
tss_directory <- dirname(tss_file_path)

# Creating site_selector_temporary_results directory
site_selector_dir <- file.path('.', "site_selector_temporary_results")
create_directory_if_not_exists(site_selector_dir)

