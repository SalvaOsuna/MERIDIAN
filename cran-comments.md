# MERIDIAN 0.1.3

## Text for the CRAN Optional comment field

This is a resubmission of MERIDIAN following the April 2026 review of version 0.1.0.
Version 0.1.3 addresses both issues raised by CRAN.

- 27 April — I removed the link to LICENSE.md from README.md because LICENSE.md is excluded from the source package.
- 29 April — I included a top-level LICENSE file with the MIT template fields YEAR and COPYRIGHT HOLDER. The License field in DESCRIPTION reads "MIT + file LICENSE".

I checked the same source archive with R-devel using R CMD check --as-cran.
It passed with 0 errors, 0 warnings and 1 NOTE ("New submission").
Both the PDF and HTML manuals passed validation.

## Verification record

The [verified source archive](https://github.com/SalvaOsuna/MERIDIAN/actions/runs/49344802736/artifacts/16789060668)
was built with R 4.6.2 on 14 December 2026.
[All eight jobs passed](https://github.com/SalvaOsuna/MERIDIAN/actions/runs/49344802736).
On Linux, macOS and Windows, R CMD check --as-cran --no-manual returned
0 errors, 0 warnings and 0 notes. Each platform also served the installed
application, stylesheet and logo over HTTP with required dependencies only.

## Local checks

Ubuntu 26.04, R 4.5.2, Pandoc 3.10, g++ 15.2.0

- R CMD build and R CMD check --as-cran --no-manual completed with
  0 errors, 0 warnings and 3 notes.
- All 264 test expectations passed without warnings or skips.
- The restricted local build environment could not resolve external hosts
  for incoming checks or verify the system time. The compiler flag
  -mno-omit-leaf-frame-pointer comes from R CMD config CXX17FLAGS on Ubuntu.
  The package does not set compiler flags.

## Before submission

- Confirm the maintainer name, contact address and rights to the code, logo and simulated data.
- Extract MERIDIAN_0.1.3.tar.gz from the verified artifact ZIP. If the source changes, rebuild and recheck the new archive and update the results above.
- Check that no submission is pending. Upload the .tar.gz via the [CRAN submission form](https://CRAN.R-project.org/submit.html), paste only the text under the first heading into Optional comment, and confirm the email.

[Repository policy](https://cran.r-project.org/web/packages/policies.html)
and [submission checklist](https://cran.r-project.org/web/packages/submission_checklist.html).
