# sdarr-app

App and command line interface for the R package
[sdarr](https://github.com/soylentOrange/sdarr): slope determination in the linear region
of test records according to ASTM E3076 (editions of 2025 and 2018). The yield point is
available as an additional evaluation.

| Use | Needs | Start |
|:----|:------|:------|
| [Web app](#web-app) | web browser | <https://soylentorange.github.io/sdarr-app/> |
| [App on your computer](#app-on-your-computer) | R | `sdarrapp::run_app()` |
| [Command line](#command-line) | R | `Rscript -e "sdarrapp::cli()" --help` |

## Web app

The app runs in the web browser, nothing has to be installed:
<https://soylentorange.github.io/sdarr-app/>. About 50 MB are downloaded for the first
start, as R is included. The site is tested with Chrome, Firefox, and Safari when it is
published.

**Privacy:** test records stay on your computer, they are evaluated locally and are not sent
to any server. The app uses neither cookies nor any analysis of its usage. It is hosted by
GitHub Pages, and GitHub
[logs the IP address of visitors](https://docs.github.com/en/pages/getting-started-with-github-pages/what-is-github-pages)
for security purposes.

## App on your computer

Install the package in R, together with the release of sdarr it was made for:

```r
install.packages("remotes")
remotes::install_github("soylentOrange/sdarr-app")
```

This can also be done from the command line:

```
Rscript -e "install.packages('remotes', repos = 'https://cloud.r-project.org')"
Rscript -e "remotes::install_github('soylentOrange/sdarr-app')"
```

Then start the app, it opens in the web browser and works without internet:

```r
sdarrapp::run_app()
```

## Command line

```
Rscript -e "sdarrapp::cli()" -p test/data -f ASTM_01.csv --xdata Strain --ydata Load -o .
```

This saves the report as `ASTM_01_output.html` and the results as `ASTM_01_output.csv`.
Columns, units, and the file format are detected when they are not given. All of the csv,
dat, and txt files in a folder are evaluated without `-f`:

```
Rscript -e "sdarrapp::cli()" -p test/data -o results --combine --pdf
```

| Option | Meaning |
|:-------|:--------|
| `-p`, `--path` | folder with the test records |
| `-f`, `--filename` | file in this folder, can be repeated |
| `-x`, `--xdata` and `-y`, `--ydata` | names of the columns |
| `-r`, `--row-with-header-names` | line with the names of the columns |
| `--x-unit`, `--y-unit` | units, default: as given in the file |
| `-o`, `--output-path` | folder for the results |
| `-e`, `--edition` | edition of ASTM E3076, `2025` (default) or `2018` |
| `--yield`, `--offset` | yield point and its offset, not part of ASTM E3076 |
| `-c`, `--combine` | a single report and csv file for all test records |
| `--pdf` | save the report as pdf, needs Chrome, Edge, or Chromium |
| `--include-data` | include the test records in the html report |
| `--lab` | name of the lab, shown in the report |
| `--pysdar` | csv file with the layout of pySDAR |
| `--verify` | verify the installation |

The exit status is 1 when a file can not be evaluated, the other files are not affected.

## Csv files

The csv file has one row for each of the results with its value, unit, limit, and check. With
`--combine`, it has one column for each of the test records and the checks are added below. The
name of the test record, the edition of ASTM E3076, and the version of sdarr are always given.

## Comparison with pySDAR

The app is a faster alternative to [pySDAR](https://sourceforge.net/projects/pysdar/) based on
sdarr. The options have the same names, some are added. There are two differences in the results:

* The edition of 2025 is used by default, pySDAR uses the edition of 2018. Add `--edition 2018` to
  compare the quality metrics. The slope does not depend on the edition.
* The csv files have another layout, see above. Add `--pysdar` to get the layout of pySDAR, e.g.
  for existing scripts. It has no units, limits, edition, or results of the yield point.
  The percentages of the digital resolution are empty for the edition of 2025, which does not
  define them.

With the edition of 2018, the results agree for File 01 of the Reference Data Set and for the
[round robin data sets](https://soylentorange.github.io/sdarr/articles/round_robin_validation.html),
except for the check of the digital resolution of three data sets, for which the edition of
2018 allows two interpretations.

## Reports

The report is a single html file. Test records are only included on request, they can then be
saved from the report as csv file and opened in the app to repeat the evaluation. *Print or
save as PDF* uses the print dialog of the browser. Page numbers are included, except for Safari:
select its headers and footers in the print dialog instead.

Several test records are evaluated with the same settings. The names of their columns may
differ, they are detected and can be changed before the evaluation. The report starts with
an overview in this case, and the csv file has one column for each of the test records.

## Yield point

The yield point is an additional evaluation and not part of ASTM E3076. It does not change the
slope and is only included on request. Two methods are used:

* **Ramberg-Osgood fit:** uses all points around the yield point, i.e. with a plastic deformation
  of 0.8 to 1.25 times the offset, so that it is less sensitive to noise. See the
  [vignette on the yield point](https://soylentorange.github.io/sdarr/articles/ramberg_osgood.html#theory)
  of sdarr.
* **Offset method:** the intersection of the test record with the elastic line (final slope), which
  is shifted by the offset. It is given for comparison.

The app can not know the kind of test, so the meaning of the yield point has to be considered:

| Test | y | Yield point | Offset |
|:-----|:--|:------------|:-------|
| tensile | stress | yield strength of the material | 0.002 |
| tensile | force | force at yield, divide by the original cross-sectional area | 0.002 times the gauge length |
| bending | nominal stress | offset yield strength in bending, higher than the yield strength of the material | 0.002 |
| bending | force | force at yield of the specimen, e.g. for the bending strength of bone plates (ASTM F382) | 0.002 times the center span |

Both methods agree for test records with little noise, e.g. by 0.2 % for the
[TENSTAND data files](https://soylentorange.github.io/sdarr/articles/tenstand_validation.html) of
real tensile tests. The app gives a note when they differ by more than 1 %.

The offset is the plastic deformation at the yield point in units of x: 0.002 for strains, 0.2 for
strains in %, and 0.002 times the gauge length for an extension. The last one has to be entered,
as the gauge length is not known. The app gives a note when the yield point is within the linear region used for the slope, and a hint when values
above 1 have a unit like mm/mm or no unit. This is the case for File 01 of the ASTM Reference Data Set, which
states in/in and lbf. Its values are identical to file 01 of the TENSTAND data files, where they
are given as extension in mm (gauge length 50 mm) and force in kN. So use an offset of 0.1 for its
yield point.

Use the R package sdarr for other settings of the fit, the exponent of the Ramberg-Osgood
equation, or material parameters for finite element analysis, see its
[vignettes](https://soylentorange.github.io/sdarr/articles/).

## Verify installation

The button *Verify installation* compares the results with known values. They agree
when the relative deviation is 1e-6 or less.

* **Built-in test record:** a synthetic Ramberg-Osgood curve with noise. The expected
  values are calculated by `tools/make_verification.py` with exact fractions and
  without any code of sdarr.
* **E3076-DS1(2018) File 01:** the expected values were calculated with
  [pySDAR](https://sourceforge.net/projects/pysdar/). The file is not part of this
  repository. It is available from ASTM and with the validation data of pySDAR.

`tools/test_installation.R` tests the installed package with several file formats, the options
of the command line, and the reports. It runs on Windows, macOS, and Linux without further
packages. A folder with File 01, the round robin data sets, or the TENSTAND data files can be
added to compare their slopes with pySDAR:

```
Rscript tools/test_installation.R path/to/reference/data
```

## Version of sdarr

The app is made for a fixed release of sdarr, currently
[0.10.2](https://doi.org/10.5281/zenodo.25700470). The versions of the app and of sdarr are set in `R/about.R` and shown in every report. The app warns when another version
of sdarr is installed.

To use a new release of sdarr, change its version and DOI in `R/about.R`, and its version in
`DESCRIPTION`.

## Development

The repository is an R package, which is also published as a web app. Use
`devtools::load_all()` and `run_app()` to try changes, and `devtools::check()` to test them.

Run the workflow *Publish app* for the branch `main` to publish the web app. It is built with
[shinylive](https://posit-dev.github.io/r-shinylive/), tested in a web browser by
`tools/test_site.py`, and published with GitHub Pages only when the tests pass. Pull
requests are tested without publishing.

| File | Content |
|:-----|:--------|
| `app.R` | starts the web app |
| `R/run_app.R`, `R/app_ui.R`, `R/app_server.R` | app with user interface and server |
| `R/cli.R` | command line interface |
| `R/about.R` | versions and origin of the app |
| `R/read_record.R` | detect the file format, names, and units |
| `R/evaluate.R` | calls of sdarr and plots |
| `R/report.R`, `R/values.R` | html report and csv files |
| `R/verify.R` | verification |
| `inst/app/data/` | test record and expected values for the verification |
| `inst/app/www/` | style sheets of the app and the report, script for printing |
| `tests/` | tests of the package |
| `tools/` | expected values for the verification and test of the published app |

## License

MIT
