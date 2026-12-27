# sdarr-app

Web app for the R package [sdarr](https://github.com/soylentOrange/sdarr): slope
determination in the linear region of a test record according to ASTM E3076
(editions of 2025 and 2018), with an optional Ramberg-Osgood fit.

The app runs in the web browser, nothing has to be installed:
<https://soylentorange.github.io/sdarr-app/>. The first start takes some time, as R is
downloaded.

**Privacy:** test records stay on your computer, they are evaluated locally and are not sent
to any server. The app uses neither cookies nor any analysis of its usage. It is hosted by
GitHub Pages, and GitHub
[logs the IP address of visitors](https://docs.github.com/en/pages/getting-started-with-github-pages/what-is-github-pages)
for security purposes.

## Run locally

```r
install.packages(c("shiny", "bslib", "ggplot2", "remotes"))
remotes::install_github("soylentOrange/sdarr@v0.10.1")
shiny::runApp()
```

In RStudio, open `app.R` and select *Run App*, then *Open in Browser*. Printing might
not be available in the preview window of RStudio.

## Version of sdarr

The app is made for a fixed release of sdarr, currently
[0.10.1](https://doi.org/10.5281/zenodo.25685816). The versions of the app and of sdarr
are set in `R/about.R` and shown in every report. The app warns when another version of
sdarr is installed.

## Reports

The report is a single html file. The test record is only included on request, it can
then be saved from the report as csv file and opened in the app to repeat the evaluation.
*Print or save as PDF* uses the print dialog of the browser.

The Ramberg-Osgood fit is an addition by sdarr and not part of ASTM E3076.

## Verify installation

The button *Verify installation* compares the results with known values. They agree
when the relative deviation is 1e-6 or less.

* **Built-in test record:** a synthetic Ramberg-Osgood curve with noise. The expected
  values are calculated by `tools/make_verification.py` with exact fractions and
  without any code of sdarr.
* **E3076-DS1(2018) File 01:** the expected values were calculated with
  [pySDAR](https://sourceforge.net/projects/pysdar/). The file is not part of this
  repository. It is available from ASTM and with the validation data of pySDAR.

## Publish

Run the workflow *Publish app* for the branch `main`. It builds the app with
[shinylive](https://posit-dev.github.io/r-shinylive/), tests it in a web browser by
`tools/test_site.py`, and publishes it with GitHub Pages only when the tests pass. Pull
requests are tested without publishing.

To use a new release of sdarr, change its version and DOI in `R/about.R`.

## Files

| File | Content |
|:-----|:--------|
| `app.R` | user interface and server |
| `R/about.R` | versions and origin of the app |
| `R/read_record.R` | detect the file format, names, and units |
| `R/evaluate.R` | calls of sdarr and plots |
| `R/verify.R` | verification |
| `R/report.R` | html report and csv file |
| `data/` | test record and expected values for the verification |
| `tools/` | expected values for the verification and test of the published app |
| `www/` | style sheets of the app and the report, script for printing |

## License

MIT
