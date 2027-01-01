# sdarr-app 0.3.0

* Several test records can be evaluated at once. The results are shown in an overview, and
  saved in a single report and a single csv file. The names of the columns and the units may
  differ between the files. Files that can not be evaluated are reported, the others are not
  affected.
* The app can be installed as the R package `sdarrapp` and started with `run_app()`.
* Added a command line interface. The names of the options are the same as for pySDAR, and the
  csv files can be saved with its layout.
* The Ramberg-Osgood fit is used for the yield point only, which is also given by the offset method
  for comparison. The exponent is still available with `fit_ramberg_osgood()` of sdarr. It is
  selected with `--yield` on the command line.
* Columns named strain or stress are shown as extension or force when their unit is a length or a
  force.
* A hint is given for values that are too large for the unit of a strain, e.g. mm/mm, and a note
  for a yield point within the linear region or when both methods differ.
* The offset of the yield point has to be entered for an extension, e.g. in mm.
* The slope has the unit of y for a strain without dimension, e.g. MPa instead of MPa/mm/mm.
* Plots are drawn in another way, as the web app stopped in Safari. A message is shown when the
  app does not respond.
* The printed report has two pages for each of the test records.
* Test records in reversed order are refused with a clear message.
* The sidebar is more compact and fits on the screen without scrolling.
* Uses sdarr 0.10.2.
