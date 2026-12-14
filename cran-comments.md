## MERIDIAN 0.1.3

MERIDIAN is an interactive application for analysing multi-environment crop
trials. The bundled example, statistical analyses and automated tests run
without downloading weather data. The optional weather action sends site
coordinates and dates to NASA POWER. The application uses system fonts.

## Release checks

On 14 December 2026 the same source archive built by R 4.6.2 passed
R CMD check --as-cran --no-manual with 0 errors, 0 warnings and 0 notes
on Linux, macOS and Windows. Each system also installed the package with
required dependencies only and served the application, stylesheet and logo
over HTTP. Incoming checks and the PDF manual are assigned to R-devel.

[Check results and source archives](https://github.com/SalvaOsuna/MERIDIAN/actions/workflows/R-CMD-check.yaml?query=branch%3Amain)

## Local checks

Ubuntu 26.04, R 4.5.2, Pandoc 3.10, g++ 15.2.0

- R CMD build and R CMD check --as-cran --no-manual completed with
  0 errors, 0 warnings and 3 notes.
- All 264 test expectations passed without warnings or skips.
- The restricted local build environment could not resolve external hosts
  for incoming checks or verify the system time. The compiler flag
  -mno-omit-leaf-frame-pointer comes from R CMD config CXX17FLAGS on Ubuntu.
  The package does not set compiler flags.

## Maintainer checklist before submission

- Review the current R-CMD-check run for the exact commit. The source job
  builds the package with R release. All jobs use the same source archive.
  Review the R-devel incoming checks, URLs, PDF manual, and platform logs.
- Confirm the maintainer name, contact address, rights to the code, logo and
  simulated data, and whether CRAN sent feedback on any previous submission.
- Download MERIDIAN-source from the verified run. Extract the .tar.gz from
  the artifact ZIP. Recheck that exact archive with current R-devel and
  record the results and any remaining notes in the submission comment.
- If this is a resubmission, explain how each previous comment was addressed.
  Do not submit a second copy while a previous submission is pending.

[Repository policy](https://cran.r-project.org/web/packages/policies.html)
and [submission checklist](https://cran.r-project.org/web/packages/submission_checklist.html).
