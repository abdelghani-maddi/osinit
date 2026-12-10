# Community Open Science Mapping Initiatives (COSMI) Hub

COSMI Hub is the OPENIT project's catalogue of open science initiatives. The dashboard maps initiatives by territory and describes their activities, governance and economic role. An initiative can cover several open science dimensions.

[Open the dashboard](https://amcm.shinyapps.io/openit/)

## Data

The application reads one worksheet, `initiatives_master`, from the [COSMI Hub working spreadsheet](https://docs.google.com/spreadsheets/d/1o8r97sTmS3JQgwJD9kqpVm5WAucodZZqYOat5h8j-3o/edit#gid=143047838). It reads the sheet at startup and again when the data are refreshed. The R code builds the tables used in the maps, figures and data views from these records. Readers can use the contribution form in the dashboard to suggest an initiative or a correction.

For analyses based on the 8 October 2026 release, cite the [dataset on Zenodo](https://doi.org/10.5281/zenodo.23233124). The archived file, `cosmihub_master_2026-10-08.csv`, contains 1,186 records and 71 columns and is available under CC BY 4.0. The working spreadsheet can change between releases.

## Run locally

From the repository directory, install the packages listed at the start of `app.R`, then run:

```r
shiny::runApp()
```

By default, the application reads the Google Sheet without signing in. To use another readable spreadsheet with the same schema, set `COSMI_SHEET_URL` before starting R.

To load an Excel copy, keep the worksheet name `initiatives_master` and start the application with:

```r
Sys.setenv(COSMI_USE_GOOGLE_SHEETS = "false", COSMI_LOCAL_DATA = "data/COSMIHUB.xlsx")
shiny::runApp()
```

If a Google Sheets request fails, the application also looks for a local workbook. It checks `COSMI_LOCAL_DATA` first, then looks for `COSMIHUB.xlsx` or `COSMIHUB (2).xlsx` in `data/` and in the application directory.

## Deployment

To deploy to a configured shinyapps.io account, run `rsconnect::deployApp(appDir = ".", appName = "openit")`. Include the Excel workbook in the deployment if it will serve as a fallback. The map uses CARTO tiles and reads the tile key from `CARTO_BASEMAPS_API_KEY`.
