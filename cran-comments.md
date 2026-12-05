## Resubmission of 1.2.0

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

## Update from 1.1.0

Version 1.2.0 updates the bundled classification, normalizes inputs to NFC
before matching, and adds validation and error handling for custom mappings.
It adds one import, utf8.

## R CMD check results

`R CMD check --as-cran --run-donttest` on the submitted source tarball:
0 errors, 0 warnings, 0 notes (R 4.5.3, macOS arm64). All 658 test
expectations passed. The PDF and HTML manuals and the Rd examples were
included in the check.

CRAN lists no reverse dependencies (Depends, Imports, LinkingTo, or Suggests).
