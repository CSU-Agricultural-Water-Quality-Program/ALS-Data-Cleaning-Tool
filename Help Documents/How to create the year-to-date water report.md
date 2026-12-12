# Create the year-to-date water report

Use `water_report.Rmd` to produce the **Water Sampling Status Report**, one
interactive HTML report covering the configured sites. It includes sampling
priorities and coverage, water-quality plots, sample quality checks, and a
searchable results table.

## Set the reporting period

1. Open [ALS_Data_Cleaning_Tool.Rproj](../ALS_Data_Cleaning_Tool.Rproj) in RStudio.
2. Follow the [input setup steps](How%20to%20create%20site%20reports.md#prepare-the-inputs).
   Set `directory` and `tss_file_path` in [Code/config.R](../Code/config.R) to
   the ALS files and in-house workbook for the reporting period you want.

The overview and coverage tables use the collection dates in the imported
records. For a single-year report, use inputs for that year. If the inputs span
multiple years, the overview and coverage span those records, while **Sampling
priorities** uses the latest year with valid collection dates.

## Knit and open the report

1. Open [Code/water_report.Rmd](../Code/water_report.Rmd) and click **Knit**.
   Follow the [prompt instructions](../README.md#run-a-report) if either
   confirmation appears. The report reads all configured sites independently
   of the single-site or batch settings in `render_site_selector.R`.
2. Open `YTD Water Report/water_report.html` in a browser. The same folder
   contains `all_files_YYYY-MM-DD.csv` with the merged results and an adjacent
   `.awqp-dictionaries.dcf` file with the dictionary revision.
3. Copy the HTML and CSV exports if you need to retain a version. Every run
   replaces the HTML, and reruns on the same date replace that day's CSV export.

## Check the report before using it

- In **Overview**, check the collection date range and any sample inspection
  notice. Review the inspection and exclusion files under
  `YTD Water Report/QC Inspection/` when findings are present.
- Use **Sampling priorities** and **Sampling coverage** to check which observed
  site and treatment combinations have been sampled. Check the sampling plan
  for combinations with zero samples and ALS Webtrieve for work still in progress.
- In **Explore WQ data**, select a site, then choose an analyte above the plot.
  Use **Quality control** for flagged records and **Raw data** to inspect the
  underlying results.
