# sdarr-app 0.3.0

* Several test records can be evaluated at once. The results are shown in an overview, and
  saved in a single report and a single csv file. The names of the columns and the units may
  differ between the files. Files that can not be evaluated are reported, the others are not
  affected.
* The Ramberg-Osgood fit is used for the yield point only, which is also given by the offset method
  for comparison. The exponent is still available with `fit_ramberg_osgood()` of sdarr.
* Columns named strain or stress are shown as extension or force when their unit is a length or a
  force.
* A hint is given for values that are too large for the unit of a strain, e.g. mm/mm, and a note
  for a yield point within the linear region or when both methods differ.
* The offset of the yield point has to be entered for an extension, e.g. in mm.
* The slope has the unit of y for a strain, e.g. MPa instead of MPa/mm/mm or MPa/%. For a strain in
  %, its value is now 100 times higher.
* A possible upper yield point is marked in the plot and given in the results when the curve drops
  after a first maximum.
* The csv file has one column for each of the test records, also for a single one. The rows are the
  same for all files of an edition, and the values are rounded to ten digits.
* Files can be up to 50 MB in size and are read faster. Single points are shown before the evaluation
  of test records with few points.
* Plots are drawn in another way, as the web app stopped in Safari. A message is shown when the
  app does not respond.
* The printed report has two pages for each of the test records.
* Test records in reversed order are refused with a clear message.
* The sidebar is more compact and fits on the screen without scrolling.
* A warning is given next to the quality metrics when the fit range is probably affected by a toe
  region or beyond the yield point, as the quality metrics may pass nevertheless.
* Options that are not part of ASTM E3076 were added: limits for y, smoothing, and subsampling.
  They are turned off by default. The app, the report, and the csv file state which of them were
  used.
* A message is shown before the evaluation of test records with many points in the search range.
* The offset of the yield point and the limits for y are used for all test records with the same
  unit. They can be changed for each group of test records with the same columns and units.
* A help text explains the offset of the yield point.
* The web app can be installed from the web browser and works offline. A new version is only used
  after the user has agreed to the update.
* Uses sdarr 0.11.0.
