## Update from 1.2.4

Version 1.3.0 updates the bundled data; the package code is unchanged
apart from the documentation and the tests. The bundled ISO 3166-1
classification now has names in seven languages (English, French, Spanish,
Russian, Czech, Arabic, and Chinese), and its regular expressions recognize
the names in all seven; the codes are the same. The patterns use
look-aheads, which the package has always run as Perl-compatible regular
expressions (`perl = TRUE` in every match), so nothing has to be set. Five
ancillary classifications in the same format (languages, currencies, and
three sets of country groups) are installed in `inst/extdata`; the
installed size remains below 5 MB. The same data are released at the same
time in the Python, Julia, MATLAB, and Stata versions of the package.

## R CMD check results

`R CMD check --as-cran` on the submitted source tarball (R 4.5.3, macOS
arm64): 0 errors, 0 warnings, 2 notes of the local machine (the current
time could not be verified; HTML Tidy is too old). All 930 test
expectations passed.

CRAN lists no reverse dependencies (Depends, Imports, LinkingTo, or Suggests).

## Previous submission (1.2.4)

### Update from 1.2.2

This is a bug-fix update submitted soon after 1.2.2 (published on
2026-12-14). Six regular expressions in the bundled classification were too
broad, so several long country names used by the International Monetary
Fund were assigned the wrong ISO code, e.g., `Mauritania, Islamic Republic
of` gave `AUS` and `Liechtenstein, Principality of` gave `LTU`. Version
1.2.4 narrows these six patterns (Australia, Guinea-Bissau, Lithuania, the
Netherlands, the United Kingdom, and Western Sahara); the other 244
patterns, all codes and names, and the package code are unchanged apart
from the documentation. The same correction is released at the same time
in the Python, Julia, MATLAB, and Stata versions of the package. I would
be grateful if it could be accepted despite the short interval, because
users of the IMF names currently get wrong results.

## Previous submission (1.2.0)

### Resubmission of 1.2.0

The Windows incoming check failed at `test-files.R:250`. The test compared
the temporary file's parent directory (with forward slashes) to the same
directory as returned by `tempfile()` (with backslashes). It now applies
`dirname()` to both the temporary file and the destination and checks that
their parent directories match. No tests were removed or skipped for this
fix, and the package code is unchanged.

The Debian R-devel incoming check passed on the first submission.

On Windows 11 (x86_64 R 4.5.3 UCRT, Parallels), I reproduced the same
failure with the original tarball and ran the installed test suite from
the corrected tarball. The corrected suite passed all 478 expectations
with no warnings or failures and the same 11 platform-specific skips.

### Update from 1.1.0

Version 1.2.0 updates the bundled classification, normalizes inputs to NFC
before matching, and adds validation and error handling for custom mappings.
It adds one import, utf8.
