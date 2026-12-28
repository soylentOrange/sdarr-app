# sdarr-app 0.3.0

* Several test records can be evaluated at once. The results are shown in an overview, and
  saved in a single report and a single csv file. The names of the columns and the units may
  differ between the files. Files that can not be evaluated are reported, the others are not
  affected.
* The app can be installed as the R package `sdarrapp` and started with `run_app()`.
* Added a command line interface. The names of the options are the same as for pySDAR, and the
  csv files can be saved with its layout.
* The plot of the Ramberg-Osgood fit shows the vicinity of the yield point, and the data used
  for the slope, and for the yield point and the exponent. The exponent can also be found from
  the whole curve.
* A hint is given for strains that seem to be given in % with another unit in the file.
* Test records in reversed order are refused with a clear message.
* The sidebar is more compact and fits on the screen without scrolling.
* Uses sdarr 0.10.2.
