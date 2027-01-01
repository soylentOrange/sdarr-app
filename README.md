# sdarr-app <a href="https://soylentorange.github.io/sdarr-app/"><img src="tools/web/icon_512.png" align="right" height="100" alt="Open sdarr-app" /></a>

sdarr-app determines the slope of the linear region of a test record according to ASTM E3076,
for example Young's modulus from a tensile test. It can also determine the yield point. All
calculations are done by the R package [sdarr](https://github.com/soylentOrange/sdarr).

**Open the app: <https://soylentorange.github.io/sdarr-app/>**

The app runs in your browser, so there is nothing to install. The first start downloads about
60 MB because the app includes R. It works in current versions of Chrome, Edge, Brave, Safari,
and Firefox.

## Privacy

Your test records never leave your computer. They are evaluated in your browser and are not
uploaded to a server. The app does not use cookies or track its usage. It is hosted on GitHub
Pages, where GitHub
[logs the IP addresses of visitors](https://docs.github.com/en/pages/getting-started-with-github-pages/what-is-github-pages)
for security purposes.

## Installing the app

If you use the app regularly, you can install it from your browser. It then opens in its own
window.

* **Chrome, Edge, and Brave:** click the install icon in the address bar.
* **Safari on macOS:** choose *File > Add to Dock*.

Your browser stores the files of the app during the first start, so the app also works offline,
even if you do not install it. Your test records are not stored. When a new version is released,
the app lets you know, and you decide when to update.

## Evaluating test records

Open one or more csv or txt files. Each file needs a column for strain or displacement and a
column for stress or force. The app detects the columns, units, separator, and decimal mark, and
you can correct them before you start the evaluation.

The 2025 edition of ASTM E3076 is used by default. You can also select the 2018 edition.

## Saving the results

* **Report:** a single html file with the results, quality metrics, and plots. You can also print
  it or save it as a PDF. To get page numbers in Safari, turn on headers and footers in the print
  dialog.
* **Csv file:** all results with their units, limits, and checks.

If you evaluate several test records at once, the report starts with an overview, and the csv
file has one column for each record. You can include the test records in the html report, so that
others can extract them and repeat the evaluation.

## Warnings about the fit range

Sometimes the slope is taken from the wrong part of the curve. The app warns you in two cases:

* **Toe region:** the curve gets steeper after the start of the fit range, for example because
  the specimen was still settling. The slope is probably too low, even if the test record passes
  all quality metrics.
* **Beyond the yield point:** the fit range probably lies in the plastic region, for example
  because of strong hardening. The slope is then far too low.

Check the plot of the final fit in both cases. If the fit range is wrong, limit the search with
the [options below](#search-for-the-fit-range). If the linear region has only a few points,
repeat the test with a higher sampling rate.

## Beyond the standard

The following settings are not part of ASTM E3076 and are turned off by default. The report states
which of them you used.

### Search for the fit range

These options change how the fit range is found. The linked sections of the sdarr documentation
explain when they help and how they affect the slope.

* **Limits for y:** restrict the search for the fit range. Use a lower limit to skip a
  [toe region](https://soylentorange.github.io/sdarr/articles/smoothing.html#fit-range-within-the-toe-region)
  and an upper limit if the fit range is
  [beyond the yield point](https://soylentorange.github.io/sdarr/articles/smoothing.html#fit-range-beyond-the-yield-point).
  The quality metrics still refer to the complete test record, so do not delete data from your
  file instead. If you open several files, the limits are used for all of them with the same unit of
  y.
* **Smoothing:** helps to find the fit range in noisy data, i.e. for a relative y-noise above
  about 0.3. The slope itself is calculated from the original data. See [Smoothing](https://soylentorange.github.io/sdarr/articles/smoothing.html#smoothing).
* **Downsampling:** speeds up the evaluation of large test records. The fit range is first
  searched on a coarse grid and then refined. The slope is usually identical to that of the
  standard procedure, but this is not guaranteed. See
  [Subsampling](https://soylentorange.github.io/sdarr/articles/smoothing.html#subsampling).

### Yield point

The yield point is an additional evaluation, which does not change the slope. The app uses two
methods:

* **Ramberg-Osgood fit:** uses all points around the yield point, which makes it less sensitive to
  noise. The [sdarr documentation](https://soylentorange.github.io/sdarr/articles/ramberg_osgood.html#theory)
  explains the method.
* **Offset method:** the point where the test record crosses the elastic line after it has been
  shifted by the offset. It is given for comparison.

For real tensile tests with little noise, both methods agree within about 0.2 %, as shown for the
[TENSTAND data files](https://soylentorange.github.io/sdarr/articles/tenstand_validation.html).
The app tells you when they differ by more than 1 %.

What the yield point means, and which offset you need, depends on your test:

| Test | y | Yield point | Offset |
|:-----|:--|:------------|:-------|
| Tensile | Stress | Yield strength of the material | 0.002 |
| Tensile | Force | Force at yield; divide it by the original cross-sectional area | 0.002 × gauge length |
| Bending | Nominal stress | Offset yield strength in bending, which is higher than the yield strength of the material | 0.002 |
| Bending | Force | Force at yield of the specimen, e.g. for the bending strength of bone plates (ASTM F382) | 0.002 × center span |

The offset has the same unit as x, so use 0.2 instead of 0.002 for strain in %. For an extension
or displacement, you have to enter the offset yourself.

Only data up to the maximum of y is used. If the upper yield strength of a material is the highest
value of the test record, the app cannot determine a yield point.

## Limits

The app is designed for typical test records with a few thousand points. The standard requires that
every possible fit range is evaluated, so the
[processing time](https://soylentorange.github.io/sdarr/articles/speed_improvement.html) increases
with the square of the number of points in the search range. Use the downsampling option for larger
records.

Files can be up to 5 MB in size, which is roughly 200,000 points. For larger files, use
[sdarr](https://soylentorange.github.io/sdarr/) in R.

## Comparison with pySDAR

[pySDAR](https://sourceforge.net/projects/pysdar/) is a program by the Naval Nuclear Laboratory
([Madey et al., 2025](https://doi.org/10.1520/STP165420240023)). ASTM E3076-25 refers to it for
analyzing data and for validating other software. pySDAR itself uses the 2018 edition, so select
this edition in sdarr-app if you want to compare the quality metrics. The slope is the same for both
editions.

Both programs give the same results for File 01 of the ASTM reference data set and for the
[round robin data sets](https://soylentorange.github.io/sdarr/articles/round_robin_validation.html).
The only exception is the check of the digital resolution for three data sets, where the 2018
edition can be interpreted in two ways.

## Verifying the app

Click *Verify installation* to compare the results of the app with known values:

* **Built-in test record:** a synthetic test record. The expected values were calculated
  independently of sdarr.
* **File 01 of the ASTM reference data set (E3076-DS1):** the expected values were calculated with
  pySDAR. You can get the file from ASTM or with the
  [validation data of pySDAR](https://sourceforge.net/projects/pysdar/files/ValidationData/).

## Versions

Each version of the app uses a fixed version of sdarr, currently
[0.11.0](https://doi.org/10.5281/zenodo.25838112). Every report states both versions.

Earlier versions are listed under [Releases](https://github.com/soylentOrange/sdarr-app/releases).
Each of them includes the web app as a zip file, which can be started with a local web server.

## License

MIT
