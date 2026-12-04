# rconvertu 1.2.0

Version 1.2.0 brings `cconv()` in line with the Stata commands `pyconvertu`
1.4.2 and `cconv` 1.1.3 and the Python package pyconvertu 1.2.0, and ships
their default classification. The preparation of version 1.2.0 — code
changes, tests and documentation — was assisted by Claude (Anthropic), an AI
assistant.

## Changes
* Every input is matched in Unicode normalization form C (NFC) and without
  leading or trailing whitespace (the characters Python's `str.strip()`
  removes), so decomposed accents (e.g. `e` followed by U+0301) and padding
  give the same result as the composed, trimmed text. An input that matches
  nothing is returned unchanged, as before. New dependency: utf8.
* The regular expressions are matched with Unicode `\w`, `\W` and `\s`
  (`(*UCP)`), as in Python and Stata: before, an accented letter counted as
  `\W`, so e.g. `(.*\W)?x` matched inside a word.
* The bundled `classification.json` is the current ISO 3166-1 list of the
  Stata commands (the -1_All sheet of their workbook): alpha-2, alpha-3 and
  numeric codes and short names in English, French, Czech, Russian and
  Chinese (new fields `name_cs`, `name_ru`, `name_zh`), the numeric codes as
  three-digit text (`"004"`, not `"4"`; Kosovo has no numeric code). The
  regular expressions take only the English and French names and the three
  codes (the Czech, Russian and Chinese names are output fields), every code
  and English or French name matches exactly one entry, and the metadata and
  the seven sources were updated.
* Conversion is vectorized over the inputs (one `grepl()` call per entry);
  the first entry that matches still wins. An entry whose `regex` does not
  compile is skipped, and an entry with the field `to` set to `null` is
  matched and returns the input, as in Python.
* `cconv(data = ..., json_file = ...)` writes the file as Python's
  `json.dump(..., ensure_ascii = FALSE, indent = 2)` does (no final newline,
  `NULL` and `NA` as `null`, `sources` always an array), so the bundled file
  is reproduced byte for byte.

## Tests
* Every code and English or French name of the bundled classification
  converts to its own entry (to any of the eight fields), also decomposed (NFD)
  and padded; Czech, Russian and Chinese names are output fields; unmatched text and `NA` are returned
  unchanged; the JSON writer round trip. Added `tests/testthat.R`, so that
  `R CMD check` runs the tests.

# rconvertu 1.1.0

## Changes
* Updated the minimum R version to R 4.3.

# rconvertu 1.0.0

## Changes
* Promoted the package to a stable 1.0.0 release.

# rconvertu 0.1.0

* Initial release: regex-based text → classification conversion.
* Bundled ISO-3166-style demo mapping with metadata and sources.
