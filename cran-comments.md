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
