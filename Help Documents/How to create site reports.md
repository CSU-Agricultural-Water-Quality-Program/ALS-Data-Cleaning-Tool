# Create site reports

Use the Site Selector to create one HTML report, data CSV, and set of plots per
site. You can run all research sites in the configured inputs or choose one site.

## Prepare the inputs

1. Start with a local copy of the AWQP repository. Open
   [ALS_Data_Cleaning_Tool.Rproj](../ALS_Data_Cleaning_Tool.Rproj) in RStudio.
2. Download the ALS results `.xls` and matching `-Samples.xls` metadata for each
   work order. Include the Kelso subcontract results CSV when applicable.
   Keep the original filenames and place the files together in a local folder.
   Follow the [ALS download guide](How%20to%20download%20ALS%20data.md) for details.
3. In [Code/config.R](../Code/config.R), set `directory` to the ALS download
   folder and `tss_file_path` to the in-house TSS, pH, and conductivity workbook
   you want to include. Save the file and close the workbook in Excel before
   running a report. Use the files for the reporting period you intend to cover.

   For example, use these settings if your inputs are in the corresponding
   folders within the project. Replace the paths to match your files.

   ```r
   directory <- "./Confidential Data/2026"
   tss_file_path <- "./Confidential TSS/2026/TSS_Master_2026.xlsx"
   ```

If RStudio reports that `rmarkdown` or `here` is missing, install them from the
RStudio Console before knitting.

```r
install.packages(c("rmarkdown", "here"), repos = "https://cloud.r-project.org")
```

## Run all sites

1. Open [Code/render_site_selector.R](../Code/render_site_selector.R). Check that
   the run settings at the top match the defaults below. Save any changes.

   ```r
   site_selector_run_all_sites <- TRUE
   site_selector_single_site <- NULL
   ```

2. Open [Code/site_selector.Rmd](../Code/site_selector.Rmd) and click **Knit**.
   Follow the [prompt instructions](../README.md#run-a-report) if RStudio asks
   permission to run the custom command or if sample IDs need inspection.
3. Open `site_selector_temporary_results/site_selector_batch_summary_YYYY-MM-DD.csv`.
   Check the status for each site and use the `html_file` column to find its
   report. Batch mode includes research sites found in the processed data.

Each dated site folder in `site_selector_temporary_results/` contains the HTML
report, the site data CSV, the CSV's dictionary revision file, and plots. The
date in the folder and filenames is the run date. Archive any outputs you need
to keep before rerunning the batch on the same day.

## Run one site

1. In [Code/render_site_selector.R](../Code/render_site_selector.R), change the
   two active run settings. Replace `"Stagecoach"` with the exact site name from
   the data or a recent batch summary. Leave the other site choices commented
   out and save the file.

   ```r
   site_selector_run_all_sites <- FALSE
   site_selector_single_site <- "Stagecoach"
   ```

2. Open [Code/site_selector.Rmd](../Code/site_selector.Rmd) and click **Knit**.
   If the site is unavailable in the configured inputs, the error lists the
   locations found in those data.
3. Open `site_selector_temporary_results/site_selector.html`. The selected
   site's CSV and plots are in the same folder. A later single-site run replaces
   this HTML file. Restore the two batch settings before running all sites again.

## Review inspection findings and errors

- Use the paths printed in the console. Sample-ID findings are in
  `QC Inspection/<run folder>/inspection.html` and `inspection.csv`. If you opted
  to proceed with exclusions, review `exclusions.csv` in the same folder.
- Open the dated `site_selector_processing_*.log` for detailed input warnings,
  EPA mapping messages, or render errors. In batch mode, the summary CSV also
  shows which site reports failed.

For a single report covering all the configured sites, use the
[year-to-date water report guide](How%20to%20create%20the%20year-to-date%20water%20report.md).
