# Contributing to sdarr-app

Thank you for your interest in sdarr-app. Reports of errors, questions, and suggestions are welcome.

## Reporting an error

Please open an [issue](https://github.com/soylentOrange/sdarr-app/issues) and use the template for bug reports. It asks for the versions, your browser, and the steps that lead to the error.

Issues are public. **Do not upload confidential test data or reference data of ASTM**, which is protected by copyright. This also applies to html reports, as they can contain the complete test record.

All calculations are done by the R package [sdarr](https://github.com/soylentOrange/sdarr). If you get the same unexpected result in R, please open an issue there.

## Asking a question

Questions on using the app can be asked in an issue as well. The [README](https://github.com/soylentOrange/sdarr-app#readme) explains the options and results of the app, and the [articles](https://soylentorange.github.io/sdarr/) of sdarr explain the methods.

## Suggesting a change

Please open an issue before working on a larger change. For a pull request:

* [Fork](https://docs.github.com/en/pull-requests/collaborating-with-pull-requests/working-with-forks/fork-a-repo) the repository and create a branch from `main` in your fork.
* Keep the pull request limited to one topic.
* Use `devtools::load_all()` and `run_app()` to try the change on your computer.
* Add a test for each change of the code and run `devtools::test()` and `devtools::check()`.
* Edit the roxygen2 comments and not the files in `man/`, then run `devtools::document()`.
* Add an entry to `NEWS.md`.

Changes of the calculation belong in sdarr, see its [contributing guide](https://github.com/soylentOrange/sdarr/blob/main/.github/CONTRIBUTING.md). Options that are not part of ASTM E3076 have to be switched off by default and have to be mentioned in the report.

Contributions are published under the [MIT license](https://github.com/soylentOrange/sdarr-app/blob/main/LICENSE.md) of the app.

## Publishing a release

This section is for maintainers.

* **New version of sdarr:** change its version and DOI in `R/about.R`, `CITATION.cff`, and `README.md`, and its version in `DESCRIPTION`. The release of sdarr has to include the WebAssembly files.
* **Tests:** pull requests are tested on Windows, macOS, and Linux, and the web app is tested in Chrome. Test the app by hand in Safari and Brave.
* **Release:** merge the pull request and publish a release with the tag `v` and the version, for example `v0.3.0`. Zenodo archives the source code.
* **Web app:** run the workflow *Publish app* for the branch `main` after the release. It tests the app, publishes it, and attaches the web app to the release as a zip file. The app is only published if the tests pass. Users are asked before the new version is installed.
* **Reference data:** run `Rscript tools/test_installation.R path/to/reference/data` to compare the slopes of the ASTM reference data, the round robin data sets, and the TENSTAND data files with pySDAR. The data are not part of the repository.
