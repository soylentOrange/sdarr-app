# sdarr-app 0.3.0

* Several test records can be evaluated at once. The results are shown in an overview, and
  saved in a single report and a single csv file. Files that can not be evaluated are
  reported, the others are not affected.
* The app can be installed as the R package `sdarrapp` and started with `run_app()`.
* Added a command line interface with the options of pySDAR. The csv files can be saved with
  the layout of pySDAR.
* Test records in reversed order are refused with a clear message.
* The sidebar is more compact and fits on the screen without scrolling.
* Uses sdarr 0.10.2.
