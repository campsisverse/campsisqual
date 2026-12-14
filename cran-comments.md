## Resubmission

This is a resubmission. In this version I have:

* Explained all acronyms in the Description field of the DESCRIPTION file (IQ/OQ, PK/PD and NONMEM) and quoted software names.
* Added a reference to the 'campsis' package (the simulation platform qualified by this package) in the Description field: Luyckx (2026) <doi:10.32614/CRAN.package.campsis>.
* Added a `\value` section to all Rd files of exported functions and methods (including `write,qualification_summary,character-method`), describing the class and meaning of the output. The `%>%` operator is now documented as a standard re-export from 'magrittr' (`reexports.Rd`).
* Added executable examples to all exported functions. Examples are wrapped in `\donttest{}` only when they require external software (TinyTeX/LaTeX, the suggested simulation engines 'rxode2' and 'mrgsolve') or packages installed with their tests, and take more than 5 seconds (simulation model compilation, running complete test suites).
* Replaced `print()`/`cat()` calls by `message()` or `warning()`, so that information written to the console can be suppressed. The remaining console output is the progress bar of `run_qualification_core()`.

## Test environments
* local R installation, R 4.6.1
* ubuntu-latest (GitHub Actions), R 4.6.2
* windows-latest (GitHub Actions), R 4.6.2
* macos-latest (GitHub Actions), R 4.6.2

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Submission Summary

This is a first submission of the `campsisqual` package.
