[![AWQP Logo](./figures/AWQP_horizontal_rounded.png)](https://waterquality.colostate.edu)
# ALS Data Cleaning Tool
A coding tool developed in R to take water analysis results exported from the [ALS WEBTRIEVE™ data portal](https://webtrieveus.alsenviro.com/Login.aspx). Exported data are cleaned, merged, and exported into archiving (e.g., CSV) or visual (e.g., HTML) formats. The tool also merges data produced in-house (i.e., pH, Total Suspended Soilds, and Specific Electrical Conductivity) with the final exported data. **Before using, please see the [data disclosure statement](#data-disclosure-statement-for-als-data-cleaning-tool) below.**

The companion [AWQP Label Generator](https://awqp-label-maker.streamlit.app)
prepares standardized sample IDs, labels, event tables, and ALS chain-of-custody
tables before sampling. This R tool uses location and treatment dictionaries
published by the [label-maker repository](https://github.com/CSU-Agricultural-Water-Quality-Program/awqp-label-maker)
to interpret those IDs when laboratory results return. See the
[workflow](#workflow) and [shared-dictionary settings](#shared-awqp-dictionaries)
below.

## Run a report

- [Create site reports for all sites or one site](Help%20Documents/How%20to%20create%20site%20reports.md)
- [Create the year-to-date water report for all sites](Help%20Documents/How%20to%20create%20the%20year-to-date%20water%20report.md)

Open [ALS_Data_Cleaning_Tool.Rproj](ALS_Data_Cleaning_Tool.Rproj) in RStudio,
open `Code/site_selector.Rmd` or `Code/water_report.Rmd`, and click **Knit**.

**RStudio prompts.** **Run Custom Render Command?** asks permission to start
the report using the command defined in its header. Choose **Yes** if you trust
the copy of the AWQP repository you opened. RStudio may ask again in a new
session. If **Sample-ID inspection** appears afterward, open the saved inspection
report before deciding whether to stop and investigate or proceed with the
unresolved samples or files excluded.

__Created By:__

[**A.J. Brown**](https://sites.google.com/view/ansleyjbrown), **Molly "Caz" Bell**, [**Lauryn Howlett**](https://www.linkedin.com/in/laurynhowlett/), and **Abigail Coney**


---
## Table of Contents
- [Run a report](#run-a-report)
- [Repo Contents](#repo-contents)
- [Workflow](#workflow)
- [Shared AWQP dictionaries](#shared-awqp-dictionaries)
- [Some Helpful Troubleshooting Notes](#some-helpful-troubleshooting-notes)
- [Future Developments](#future-developments)
- [Data Disclosure Statement for ALS-Data-Cleaning-Tool](#data-disclosure-statement-for-als-data-cleaning-tool)
---

## <u>Repo Contents</u>
* **Code**
    * **config.R** - an R script that sets the input folder and TSS workbook used by both reports.
    * **file-merger.R** - a script that takes the raw files from ALS, cleans the data, and exports as a dataframe and/or CSV file for other uses
    * **awqp-dictionaries.R** - loads and validates shared location/treatment dictionaries, selects a fixed revision for each processing run, and writes dictionary provenance alongside CSV exports
    * **sample-id-qc.R** - audits input IDs and available dates/work orders before processing, and saves warnings plus inspection tables for manual review
    * **site_selector.Rmd** - a markdown script that batch-produces dated folders of site-specific HTML reports, plots, and CSV exports; it can also render one selected site for quick inspection
    * **render_site_selector.R** - the rendering helper used by `site_selector.Rmd` to discover sites in the current data and keep each site's batch outputs together
    * **water_report.Rmd** - a markdown script that produces a summary of all water quality data for all sites on a YTD basis
* **Data**
    * a folder containing example data to use in script execution ([please see data disclosure statement](#data-disclosure-statement-for-als-data-cleaning-tool)).
* **config/awqp-dictionaries**
    * the tracked dictionary snapshot and its upstream revision metadata; provides offline operation before the first successful download
* **cache/awqp-dictionaries**
    * runtime copies of validated upstream dictionaries, separated by Git commit and ignored by Git; processing runs never overwrite the tracked snapshot
* **figures**
    * a folder containing the AWQP logo for use in this README.
* **YTD Water Report**
    * contains the YTD HTML report and merged CSV export produced by `water_report.Rmd`.
* **site_selector_temporary_results**
    * contains site-specific outputs produced by `site_selector.Rmd`. By default, knitting the report creates one `<location>_YYYY-MM-DD` folder per research site plus a dated batch-summary CSV. Each site folder contains that site's HTML report, CSV export, and plot files.
    * single-site runs save their outputs directly in this folder. The [site report guide](Help%20Documents/How%20to%20create%20site%20reports.md) shows how to select a site.
* **TSS**
    * a separate folder where an excel file exists containing example total suspended solids, electrical conductivity, and pH data is stored in the format congruent with what AWQP staff use in-house.  It is in a separate folder because this mimics the true deployment of this code outside of the github repo.
* **ALS_Data_Cleaning_Tool.Rproj**
    * the R project file used to open the codebase into the correct directory for Rstudio.  Double click this file to begin using the coding tool in Rstudio.
* **AWQP Water Processing ID Key 2023**
    * a separate excel file that details the ID protocols used to label each water sample, that is the basis for this codebase to dissect information back into a more useable format.

## Workflow

The shared catalog connects sample preparation to interpretation of laboratory
results. Labels and dictionaries are separate outputs of the label-maker tool;
the ALS tool downloads the published dictionaries without requiring colleagues
to copy R code manually.

```mermaid
flowchart TD
    subgraph preparation["Sample preparation: AWQP Label Generator"]
        catalog["Shared location and treatment catalog"]:::catalog
        maker["Generate sample IDs and labels<br/>Export event and ALS COC tables"]:::catalog
        labels["Label bottles and collect samples"]:::field
        catalog --> maker --> labels
    end

    subgraph analysis["Laboratory analysis"]
        als["ALS Houston / Kelso<br/>Results and sample metadata"]:::lab
        awqp["AWQP laboratory<br/>TSS, pH, and conductivity workbook"]:::lab
    end
    labels --> als & awqp

    subgraph dictionaries["Shared location and treatment dictionaries"]
        published["Published R dictionary<br/>in the label-maker repository"]:::catalog
        localCopies["Validated local dictionaries<br/>Cache, then bundled snapshot"]:::local
        loader["Select and validate dictionaries<br/>Once per processing run"]:::process
        published -->|Online update check| loader
        localCopies -->|Offline or update fails| loader
    end
    catalog -->|Publish R export| published

    subgraph processing["ALS Data Cleaning Tool: R"]
        clean["Import and clean laboratory data"]:::process
        interpret["Interpret sample IDs<br/>using the selected dictionaries"]:::process
        merge["Merge results and metadata<br/>Apply QA/QC and output mappings"]:::process
        clean --> interpret --> merge
    end
    als & awqp --> clean
    loader --> interpret

    subgraph outputs["Analysis outputs"]
        sites["Site reports, plots, and CSVs<br/>All sites or one selected site"]:::output
        ytd["Year-to-date water report<br/>and merged CSV"]:::output
        csv["Standalone merged CSV<br/>for archiving and analysis"]:::output
    end
    merge --> sites & ytd & csv

    click maker "https://awqp-label-maker.streamlit.app" "Open the AWQP Label Generator"
    click published "https://github.com/CSU-Agricultural-Water-Quality-Program/awqp-label-maker/blob/main/config/als_data_cleaning_tool_dicts.R" "View the published R dictionary"

    classDef catalog fill:#DCECE6,stroke:#006144,color:#153B2C
    classDef field fill:#008FB3,stroke:#005E75,color:#FFFFFF
    classDef lab fill:#E3CDB1,stroke:#6F4D25,color:#332719
    classDef local fill:#F1F3F5,stroke:#59636E,color:#24292F
    classDef process fill:#006144,stroke:#004B34,color:#FFFFFF
    classDef output fill:#C8C372,stroke:#716C2A,color:#242400
```

## Shared AWQP dictionaries

Use the [AWQP Label Generator app](https://awqp-label-maker.streamlit.app) to
prepare sample labels. Its [repository and documentation](https://github.com/CSU-Agricultural-Water-Quality-Program/awqp-label-maker)
describe catalog editing and publication. The generated
[R dictionary](https://github.com/CSU-Agricultural-Water-Quality-Program/awqp-label-maker/blob/main/config/als_data_cleaning_tool_dicts.R)
supplies `location.dict`, `trt.dict`, and the catalog revision to this tool.
Other laboratory, analyte, unit, and result dictionaries remain in the ALS tool.

- **Normal runs:** check for an upstream update once at the start, validate any
  download, and keep the selected dictionary fixed throughout processing.
- **Offline runs or failed updates:** use the last validated cache, then the
  bundled snapshot if no valid cache is available. Ordinary downloads require
  no API key or GitHub account.
- **Reproducible runs:** pin a full upstream Git commit. A pinned run must use
  that exact revision or stop; it never substitutes another catalog.

Historical aliases remain available in the shared dictionaries. Before processing,
a preflight audit checks the inputs and saves an inspection CSV and HTML when
it finds possible issues. Warnings identify sample IDs, available collection dates,
work orders, source files, and the reason for review. A flag does not establish
that a value is wrong. Review-only findings can proceed with the existing parser;
unrecognized codes, conflicting sample-ID interpretations, or unreadable inputs
trigger a proceed/stop choice after the complete inspection report is saved.
Proceeding processes interpretable records and logs excluded samples/files in
`exclusions.csv`; the choice is recorded in `decision.dcf`, and reports identify
the batch as having documented exclusions. For unattended runs, explicitly set
`options(awqp.qc.action = "proceed")` or `"stop"` before starting. Site-selector
inspection files appear under `site_selector_temporary_results/QC Inspection/`;
other processing calls default to `YTD Water Report/QC Inspection/`.

The site-selector console shows progress by site and prints the actual paths to
the sample inspection reports, exclusions CSV, and batch summary when they exist.
The dated processing log records detailed warnings, EPA mapping diagnostics, and
errors. Open the sample inspection HTML to review the affected sample IDs and
source files. Open the batch summary CSV to check which site reports completed.

Stagecoach labels use `SC-<treatment>-…`. The shared catalog resolves full prefixes
such as `SC-TR` to the specific treatment, while historical standalone `SC` and
`SB` prefixes still resolve to Stagecoach ISCO. See the
[Stagecoach ID convention](Help%20Documents/Shared%20AWQP%20dictionaries.md#stagecoach-id-convention).
Kelso collection dates and subcontract identifiers are retained for inspection;
the Houston work order and metadata-file sample suffixes are kept distinct.
Date checks use the available source date or the paired sample metadata rather
than requiring a date column in every result export.
Each CSV export has an adjacent `.awqp-dictionaries.dcf` file recording its
upstream commit and catalog revision without adding data columns; both HTML
report templates display these revisions as well.

See the [R workflow guide](Help%20Documents/Shared%20AWQP%20dictionaries.md) for
the R options, cache locations, provenance records, and validation tests.

## <u>Some Helpful Troubleshooting Notes</u>


* ALS exports data as ".xls" file format in name only.  The actual result files are in ".htm" format.  The sample metadata, however is actually in ".xls" format, as found on the "samples" tab.

* If you edit the .htm file from ALS in excel and save it, it corrupts the file and cannot then be imported.  This occurred for us once when we tried to edit an erroneous date.

* When running file-merger.R, which occurs in all the markdown scripts, you CANNOT have the TSS excel file open, else an error will occur

* It is helpful to create a "Confidential Data" forlder in the repo you fork, to run the code locally with real data.  This avoids copy/pasting the entire repo elsewhere to operate it.

## <u>Future Developments</u>
* Overall
    * Automate the emailing of the report(s) after generation
    * fix the issue with HTML reports being saved in /Code folder
    * ~~Create confidential data folder to run using real ALS data~~
    * ~~create confidential TSS folder to run using real data~~
* file-merger
    * ~~Add integration of separate excel file results when ALS Houston exports work to other ALS labs (e.g., when Selenium analysis is requested.)~~
    * Fix sample hold time flag "H" in flagData funciton in file_merger.R
    * Add GPS coordinates dictionary to assign coordinates to each location and treatment (as necessary)
    * Develop a method to incorporate flow volume and calculate mass loads
        * Develop a standard format corresponding to ID?
    * Add functionality to merge lab results from Colorado Dept. of Ag AWQP
    * ~~Fix NA values in columns for TSS data by adding AWQP lab reported values (DILUTION, RESULT.REPORTED.TO, MDL, RL)~~
    * ~~Drop unnecesary columns (REPORT.BASIS, PERCENT.MOISTURE, PERCENT.SOLID, LAB.ID.y, MATRIX, HOLD)~~
    * ~~Add static box and whisker plot to show distribution of results for each analyte over all irrigation/storm events~~
    * ~~Add static box and whisker plot to show distribution of results for each analyte over all irrigation/storm events~~
    * ~~Add method to include/exclude lab blanks from the data~~
* water_report
    * See if we can parse Kerbel results by treatment, and any other sties with treatements
    * ~~Create table of methods used in introduction~~
    * ~~fix Kerbel inflow/outflow not being colorized properly~~
* site_selector
    * Set the plotly plots to start at the correct y range
    * Fix scatter plotly plot points for Point Sample on the violin plot
    * ~~Create a way to run the functions for multiple sites~~
    * Add histograms and correlations to scatterplot matrix
    * ~~Put analyte labels outside of the scatterplot matrix and shorten their names with a analyte dict.~~
    * ~~Fix mutate error in scatterplot matrix~~

---

# Data Disclosure Statement for ALS-Data-Cleaning-Tool

## 1. Purpose and Scope

This Data Disclosure Statement ("Statement") applies to all data contained within the **ALS-Data-Cleaning-Tool** repository hosted on GitHub (the "Repository"). The Statement's intent is to clarify the purpose, limitations, and appropriate usage of the data shared in the Repository.

## 2. Data Usage

The data provided in this Repository is for **example purposes only**. Users are explicitly discouraged from interpreting, sharing, or using this data for applications other than illustrative or educational examples related to the Repository's described purposes.

## 3. Limitations

The data in this Repository:

- Has not been controlled, verified, or vetted for use as final data in any application, project, or production environment.
- May not be complete, accurate, or representative of real-world scenarios.
- May contain inaccuracies or errors that could affect its utility or interpretation.

## 4. No Warranty

The data is provided "as is" without any warranties, either express or implied. The maintainers of **ALS-Data-Cleaning-Tool** make no representations or warranties about the suitability of this data for any purpose. Use at your own risk.

## 5. Restrictions

Users are prohibited from:

- Claiming the data as their own original work.
- Using the data for commercial purposes without prior written permission.
- Distributing or sharing the data without including this Data Disclosure Statement.

## 6. Liability

The maintainers of **ALS-Data-Cleaning-Tool**, contributors, or any affiliated parties shall not be held liable for any direct, indirect, incidental, special, exemplary, or consequential damages (including, but not limited to, procurement of substitute goods or services; loss of use, data, or profits; or business interruption) arising from the use or inability to use the data.

## 7. Acknowledgement

Users who reference or cite the Repository or its data in any public forums, publications, presentations, or similar mediums should acknowledge the source and include a link to the original Repository and this Data Disclosure Statement.

---

By accessing, downloading, or using the data, you acknowledge that you have read, understood, and agreed to comply with the terms outlined in this Data Disclosure Statement.

For any questions or clarifications regarding this statement or the data provided, please contact:

**A.J. Brown**  
*Agricultural Data Scientist*  
Colorado State University Agricultural Water Quality Program  
[Ansley.Brown@colostate.edu](mailto:Ansley.Brown@colostate.edu)
