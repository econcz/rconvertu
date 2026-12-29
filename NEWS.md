# rconvertu 1.3.0

* The bundled classification is the updated ISO 3166-1 list with names in
  seven languages: English, French, Spanish, Russian, Czech, Arabic, and
  Chinese. Spanish (`name_es`) and Arabic (`name_ar`) are new fields.
* The regular expressions recognize the names in all seven languages, not
  only the English and French ones: `Alemania` gives `DEU`, and so do the
  Russian, Czech, Arabic, and Chinese names of Germany. The codes are the
  same, and every English and French name of version 1.2.4 still gives its
  own record. The file lists four sources.
* The patterns use one syntax for all versions: literal characters instead
  of escapes, `[0-9]`, a written-out class instead of `\W`, and look-aheads
  that keep names of rivers, gulfs, lakes, and cities from matching (`Niger
  River` and `Mexico City` are returned unchanged). They give the same
  results in Python, R, Julia, MATLAB, GNU Octave, and Stata.
* Patterns are always matched as Perl-compatible regular expressions:
  `perl = TRUE` (PCRE2 in current versions of R) is passed in every match,
  as before, so look-aheads need no setting. A new test covers this.
* Five ancillary classifications in the same format are installed in
  `extdata`: languages (`iso0639-2_all.json`), currencies
  (`iso4217-2026_all.json`), and the country groups of the United Nations
  (`isogroups-un_m49.json`), the International Monetary Fund
  (`isogroups-imf_weo.json`), and the European Union
  (`isogroups-eu_ea.json`). Read one with `json_file =
  system.file("extdata", "iso4217-2026_all.json", package = "rconvertu")`.
* The functions and their arguments are unchanged.

# rconvertu 1.2.4

* Six long country names used by the International Monetary Fund now get
  their own codes: `Mauritania, Islamic Republic of` gives `MRT` (before:
  `AUS`), `Palau, Republic of` gives `PLW` (before: `AUS`), `Nauru, Republic
  of` gives `NRU` (before: `AUS`), `Equatorial Guinea, Republic of` gives
  `GNQ` (before: `GNB`), `Liechtenstein, Principality of` gives `LIE`
  (before: `LTU`), and `Aruba, Kingdom of the Netherlands` gives `ABW`
  (before: `NLD`).
* The regional aggregate `Sub-Saharan Africa (excluding high income)` is
  returned unchanged instead of giving `ESH`.
* The regular expressions of Australia, Guinea-Bissau, Lithuania, the
  Netherlands, the United Kingdom, and Western Sahara are narrower; the
  other 244, and all codes and names, are the same. Every code and every
  English and French name still gives its own record, and the Czech name
  `Západní Sahara` is now recognized as well. Common spellings in other
  languages, e.g., `Litauen`, `Austràlia`, or `Sahara Zachodnia`, are still
  recognized; only a few rare ones that matched by chance, e.g.,
  `Lithwania`, are returned unchanged.

# rconvertu 1.2.2

* Preserve noncharacters when copying text for comparisons. Count zero
  repetitions and assertions correctly in single-character captures.

* An ASCII-only backreference compares non-ASCII letters exactly even
  after a lazy, possessive or zero-padded exact repeat. For example,
  `^(é{1}?)(?a:\1)$` rejects `éÉ`. In a wholly case-insensitive rule,
  the comparison also works for captures of variable length.
* `\B` no longer matches an empty or whitespace-only input after trimming,
  consistent with Python 3.12.
* An ASCII-only backreference now compares a captured non-ASCII letter
  exactly when the pattern spells it by name. For example,
  `^(\N{LATIN SMALL LETTER E WITH ACUTE})(?a:\1)$` accepts `éé` but
  rejects `éÉ`. This also works for single-character alternatives
  inside a group repeated exactly once.
* Non-ASCII capture names are kept intact. For example, `^(?P<σ>.)(?P=σ)$`
  matches `iİ` but not `ſs`, just as `^(.)\1$` does.
* Backreferences distinguish the combining mark U+0345 from Greek iota and
  the two ligatures U+FB05 and U+FB06 from each other. A three-digit octal
  escape counts as one character for an ASCII-only reference.
* Case-insensitive patterns now match `I`, `i`, `İ`, and `ı` as in pyconvertu.
  For example, `Guinea-Bİssau` now gives `GNB` instead of `GIN`. Use
  `(?-i:İ)` to require the dotted capital.
* A combining dot left after NFC no longer counts as a word character on
  newer versions of PCRE. Unicode character names are looked up the same way
  in Turkish and English locales.
* The translation of a pattern is independent of the other inputs. In
  verbose mode (`(?x)`), parentheses in line comments do not change the
  case setting. ASCII groups use PCRE's ASCII classes where available.
* Inline comments cannot change flags or introduce a character name.
  A backreference uses its own case setting. For example, `^(?a:(i))\1$`
  matches `iİ`, while `^(i)(?-i:\1)$` does not.
* Literal characters in a rule with a backreference keep their original
  meaning. For example, `^(更)\1$` (U+F901) cannot match `ſſ` (long s).
  A reference distinguishes `Σς` from `Σσ` as in Python.

# rconvertu 1.2.0

Version 1.2.0 brings `cconv()` in line with the Stata commands `pyconvertu`
1.4.2 and `cconv` 1.1.2 and the Python package pyconvertu 1.2.0, and ships
their default classification. The preparation of version 1.2.0 — code
changes, tests, and documentation — was assisted by Claude (Anthropic), an AI
assistant.

## Changed
* Every input is matched in Unicode normalization form C (NFC) and without
  leading or trailing whitespace (the characters Python's `str.strip()`
  removes), so decomposed accents (e.g., `e` followed by U+0301) and padding
  give the same result as the composed, trimmed text. An input that matches
  nothing is returned unchanged, as before. New dependency: utf8.
* The regular expressions are matched with Unicode `\w`, `\W`, and `\s`
  (`(*UCP)`), as in Python and Stata: before, an accented letter counted as
  `\W`, so, e.g., `(.*\W)?x` matched inside a word.
* The bundled `classification.json` is the current ISO 3166-1 list of the
  Stata commands (the -1_All sheet of their workbook): alpha-2, alpha-3, and
  numeric codes and short names in English, French, Czech, Russian, and
  Chinese (new fields `name_cs`, `name_ru`, and `name_zh`), the numeric codes
  as three-digit text (`"004"`, not `"4"`; Kosovo has no numeric code). The
  regular expressions take only the English and French names and the three
  codes (the Czech, Russian, and Chinese names are output fields), every code
  and English or French name matches exactly one entry, and the metadata and
  the seven sources were updated.
* Conversion is vectorized over the inputs (one `grepl()` call per entry); the
  first entry that matches still wins. An entry whose `regex` does not compile
  is skipped, and an entry with the field `to` set to `null` is matched and
  returns the input, as in Python.
* `cconv(data = ..., json_file = ...)` writes the file as Python's
  `json.dump(..., ensure_ascii=False, indent=2)` does (no final newline,
  `NULL` and `NA` as `null`, and `sources` always an array), so the bundled
  file is reproduced byte for byte.
* `check_classification()` and `cconv(data = ...)` tell JSON objects from
  arrays (named and unnamed lists, as `jsonlite` reads them) and look keys up
  exactly, as the Python and Julia versions do: `metadata` must be an object,
  `sources` an array of strings (or a character vector), and `records` and
  `data` arrays, so, e.g., `"metadata": ["a"]` or `"sources": {"a": "b"}` is
  now an error, and a key such as `regex_old` no longer counts as `regex`
  (`d$regex` matched it partially). The `check_classification()` message for
  `metadata` now reads `` `metadata` must be a non-empty named list ``.
* Documentation: a full README after the template of pyconvertu 1.2.0
  (installation, a quick start, how matching works, the bundled classification
  and its format, seven worked examples with their output, a user reference,
  warnings and troubleshooting, limitations, the correspondence with the other
  versions, and the R-specific differences), and help pages of `cconv()` and
  `check_classification()` restyled after rclsp, with the same examples, every
  error message, and the limitations; the stale help content was corrected
  (the data template that listed only some fields, the file-portability note
  that omitted MATLAB). In `R/convertu.R` and `R/validate.R`, the exported
  functions now come first, followed by the ancillary functions. U.S. spelling
  and punctuation. No change in behavior.
* `cconv(data = ...)` is checked by the validator of `check_classification()`
  (one validator, the rules and messages of pyconvertu, ConvertU.jl, and
  mconvertu): `data` may also be a named list with the elements `records`,
  `metadata`, and `sources`, which is converted to the layout of a
  classification file (also what `cconv(data = ..., json_file = ...)`
  writes). As before, `sources` may be a single string, and an element that
  is not a named list is ignored (`dump = TRUE` no longer returns a JSON
  array element as a record). The messages of `cconv()` are those of
  `check_classification()`: `` `data` must be a list `` (was
  `` `data` must be a list/array ``), `` exactly one `metadata` ``,
  `` exactly one `sources` ``, `need at least one record`, and
  `` at least one record needs non-empty `regex` `` (were
  `` `data` must contain ... ``). A named list without one of the three
  elements gives the new message `` a named list `data` needs the elements
  `records`, `metadata`, and `sources` `` (also in `check_classification()`,
  which gave `` `data` must be a list/array ``), and the message for
  `sources` is `` `sources` must be a non-empty character vector `` in both
  (`check_classification()` gave `` `sources` must be non-empty character ``).
* Errors are conditions of class `c("convertuError", "error", "condition")`
  (new help page `?convertuError`), modeled on `clspError` in rclsp and the
  counterpart of `ConvertUError` in pyconvertu and ConvertU.jl, instead of
  plain `simpleError`s; `tryCatch(..., error = ...)` still catches them.
* Classification files give the messages of the other versions:
  `Classification file not found: <path>` (also for a folder; the path after
  the expansion of `~`) instead of R's warning *cannot open file* and the
  error *cannot open the connection*; `Unable to read <path>: <system
  message>`; `Invalid JSON in <path>: <message of jsonlite>` instead of the
  message of jsonlite alone; and, for `cconv(data = ..., json_file = ...)`,
  `Unable to write to <path>: <system message>`. R's warnings about the file
  are no longer shown.
* `to`: the message is `` `to` must be a non-empty string `` (was
  `'to' must be a non-empty character(1)`); `to = NA_character_` is now an
  error too (it returned the text unchanged).
* `text`: a logical `NA` (e.g., `text = NA`) and `NULL` or `NA` in a list
  (e.g., a JSON `null` read by jsonlite) are kept as `NA`, as `NA_character_`
  already was (they were errors); the message is
  `` `text` must be a character vector or a list of strings `` (was
  `'text' must be a character vector or a list of character(1)`).
* `info` and `dump` accept `TRUE`, `FALSE`, `1`, and `0`; any other value
  signals `` `info` must be TRUE or FALSE `` (likewise for `dump`). Before,
  any value other than `TRUE` counted as `FALSE`, so `info = 1` was ignored.
* A JSON number is returned as the fewest significant digits (15, 16, or 17)
  that read back to it, e.g., `"1.2345678901234567"` (was the 15 digits of
  `as.character()`, `"1.23456789012346"`), and an integer of 16 or more
  digits as its exact digits, e.g., `"9007199254740993"`, beyond 2^53 (was
  `"9007199254740992"`). In `dump = TRUE` and `info = TRUE`, such an integer
  is text of class `"json"` (jsonlite's class for JSON text), which the
  writer writes back as the same number.
* `cconv(data = ..., json_file = ...)` writes the JSON text itself instead of
  with `jsonlite::toJSON()`: a double with the fewest significant digits that
  read back to it (was 15 digits, so `1.2345678901234567` became
  `1.23456789012346` and `9007199254740993` became `9.00719925474099e+15`),
  negative zero as `-0.0` (was `-0`, which reads back as 0), `/` not escaped
  (`</script>` was written as `<\/script>`), and a vector of several values
  as an array with one value per line, as Python writes it. The bundled
  classification and the currency and language classifications of Stata's
  `pyconvertu` are still written byte for byte as Python writes them.
* An input that PCRE cannot finish matching against a pattern (match limit
  exceeded, e.g., `strrep("a", 8000)` against the pattern of American Samoa)
  is treated as not matching it, as before, but PCRE's warnings
  (`PCRE error ... for element ...`, one per input and pattern) are replaced
  by one warning per call: `PCRE could not finish matching <n> input(s)
  against a pattern (match limit exceeded); they were treated as not
  matching it.`
* Documentation: the shared text of the four READMEs (the results that all
  versions share, unconverted inputs and `null` values, the recognized Czech
  names, portable patterns with named characters and their limits, the
  dialect differences, the Stata column of the correspondence table, and the
  shared rules for files, writers, and numbers, including `NaN` and
  `Infinity`, elements that are not objects, and Stata's empty strings); the
  new warning and messages in the README, `?cconv`, and `?convertuError`; in
  `?check_classification` and the README, what the structural check does not
  prove and the rule for repeated keys; the R-specific differences (NUL,
  numbers, named characters, the match limit); and how to load and test a
  source checkout (`pkgload::load_all()`, `testthat::test_local()`).

## Fixed
* A classification file that holds a JSON object (e.g., a single record)
  instead of an array signals `Mapping JSON must be a list of objects`, as in
  the other versions: nothing was converted, and `info = TRUE` and
  `dump = TRUE` returned empty lists.
* `cconv()` looks keys up exactly: a record with a key such as `sources_url`
  or `metadata_note` was taken for the `sources` or `metadata` entry
  (`d$sources` matched it partially), so it was left out of the conversion
  and returned by `info = TRUE`. Conversely, an entry whose `metadata` or
  `sources` is a JSON `null` is such an entry (by its key, as in the other
  versions), not a record.
* A record whose `regex` is `NA` is skipped, like one whose `regex` is a JSON
  `null`: the pattern became the text `"NA"` and took every input that
  contains *na* (e.g., *Canada*).
* A classification file with NUL in a string (escaped as `\u0000` or as a
  raw byte) signals `Invalid JSON in <path>: R strings cannot hold NUL
  (\u0000)`: jsonlite cut the string at the NUL, so the pattern
  `"^a\u0000b$"` became `"^a"` and took every input that begins with *a*,
  and the value `"before\u0000after"` was returned as `"before"`.
* Python's named characters `\N{NAME}` in a pattern are translated to
  `\x{HHHH}` with the table of mconvertu (new file
  `inst/extdata/unicode_names.txt`: the 1,734 names of Unicode 16.0.0 for
  Latin, Greek, and Cyrillic letters, punctuation, and currency and
  letterlike symbols; the name is matched case-insensitively after
  trimming). PCRE rejected these patterns, so the records of USD, VND, and
  Maori in the currency and language classifications of Stata's
  `pyconvertu` were skipped without notice (`840` and `704` were not
  converted to `USD` and `VND`, nor `mi` to `mri`). A name that is not in the
  table, `\N` without `{NAME}`, or an unterminated `\N{` makes the pattern
  invalid, so it is skipped, as in Python; `\\N{...}` is a backslash followed
  by the text `N{...}`.
* A classification file that is not valid UTF-8 signals
  `Invalid JSON in <path>: not valid UTF-8` (a `convertuError`): it gave a
  plain error (`input string 1 is invalid`) and an R warning
  (`unable to translate ... to a wide string`).
* A key repeated in a record of a file keeps its last value, as in Python,
  Julia, MATLAB, and Stata (the first one won), for the pattern, the target
  field, `metadata`, and `sources`, and in `dump = TRUE` and `info = TRUE`
  (the key keeps the place of its first occurrence). The same rule applies
  to a named list given as `data` (in `check_classification()` too), whose
  `dump = TRUE` and `info = TRUE` return it as given.
* A value of `data` that cannot be written to a file (e.g., an environment or
  a string that is not valid UTF-8) signals `Unable to write to <path>:
  <reason>` (a `convertuError`); the JSON text is complete before anything
  is written, so an existing file is left unchanged.
* A record of a named list `data` with a `metadata` or `sources` key signals
  `` a record cannot have a `metadata` or `sources` key `` in
  `check_classification()` and `cconv(data = ...)` (after
  `need at least one record`, before
  `` at least one record needs non-empty `regex` ``), as in the other
  versions: such a record passed the check, was taken for a `metadata` or
  `sources` entry (so it was left out of the conversion), and was written as
  a second entry of that name, so the written file failed the check
  (`` exactly one `metadata` ``). In the layout of a file, an element with
  such a key is the entry, as before.
* `cconv(data = ..., json_file = ...)` signals `Unable to write to <path>:
  NaN and Infinity are not valid JSON` for a `NaN`, `Inf`, or `-Inf`
  anywhere in the written data (e.g., in a vector, a nested list, a matrix,
  or a data frame) before anything is written, so an existing file is left
  unchanged: they were written as `null` without notice. `NA` is still
  written as `null`, and a conversion with such data in memory is unchanged.
  A file that contains `NaN`, `Infinity`, or `-Infinity` was already refused
  (`Invalid JSON in <path>: <message of jsonlite>`).
* `cconv(data = ..., json_file = ...)` leaves out the elements that are not
  named lists (e.g., a number, a string, `NULL`, or an unnamed list), in the
  layout of a file and in `records`, which the conversion, `info = TRUE`, and
  `dump = TRUE` already ignored: they were written, so, e.g., the first
  element of the file could be `7`.
* With `data`, `info = TRUE` returns `sources` as an unnamed list, as read
  from a file, also when it was given as a single string or a character
  vector (`list("src")` for `sources = "src"`, as pyconvertu returns
  `["src"]`); it returned the string or the vector as given.
* `cconv(data = ..., json_file = ...)` writes the file safely, as the other
  versions do: the text goes to a new temporary file in the folder of the
  destination (`.<name>.<random>.tmp`), which is renamed over the
  destination (`file.rename()`) once it is written, flushed, and closed.
  Any error or warning while writing (R reports a full disk or a file-size
  limit only as the warning *problem writing to connection*, which was not
  shown) signals `Unable to write to <path>: <reason>`, the destination is
  left as it was (or is not created), and the temporary file is removed:
  the function returned the file name, and the file was left cut short. A
  symbolic link is written through (the file it points to is replaced, and
  the link stays a link; links are followed one at a time by their text,
  up to 40, without resolving `..` first, so `link -> absent/../victim`
  fails when `absent` does not exist); a destination that ends in `/` is
  refused (`Not a directory`) before anything is created; an existing file
  that the user cannot write (e.g., mode 444) is refused with `Permission
  denied`, as before; an existing file keeps its permission bits (not its
  owner, group, or other attributes), which the temporary file gets before
  any byte is written; and only a device is written directly: an existing
  file in a folder whose real path (`normalizePath()`, after links and
  `..`) is under `/dev` or `/proc`, where links are no longer followed
  (e.g., `/dev/null`, `/dev/stdout` also when it is redirected to a file or
  a pipe, `/proc/self/fd/1`, a link to one of them, or, on Linux, an
  ordinary file in `/dev/shm`). Any other path, even one spelled
  `/dev/../<folder>/x.json`, goes through the temporary file (so does a
  named pipe elsewhere, which R cannot tell from a file), and a destination
  that does not exist is never written directly. Since the temporary file
  is created in the folder of the destination, a file in a folder that the
  user cannot write can no longer be replaced.
* `cconv(data = ..., json_file = ...)` signals `Unable to write to <path>:
  complex numbers are not valid JSON` before anything is written when the
  written data hold a complex number anywhere (also a complex `NaN`: this
  message comes before the NaN one): it failed with jsonlite's message
  `invalid value -2147483648 for 'digits' argument`. A conversion with such
  data in memory is unchanged.

## Tests
* Every code and English or French name of the bundled classification converts
  to its own entry (to any of the eight fields), also decomposed (NFD) and
  padded; Czech, Russian, and Chinese names are output fields; unmatched text
  and `NA` are returned unchanged; the JSON writer round trip. Added
  `tests/testthat.R`, so that `R CMD check` runs the tests.
* `check_classification()` accepts both shapes and rejects each kind of
  invalid input, with the same outcome as Python and Julia;
  `cconv(data = ...)` gives the same result and message for each of them and
  accepts the named-list shape, a single-string `sources`, and elements that
  are not named lists.
* New `tests/testthat/test-errors.R`: every error is a `convertuError`
  without a call; the messages for files (missing, a folder, unreadable,
  invalid JSON, not an array, unwritable), `to`, `text`, `info`, and `dump`,
  and no R warning; missing values in `text`; the named-list `data` gives the
  same results, `info`, `dump`, and file as the file layout; exact keys; a
  `null`, `NA`, or empty `regex` is skipped.
* New `tests/testthat/test-files.R`: a file that is not valid UTF-8 and a file
  with NUL (escaped in a pattern, a value, or a key, after an escaped
  backslash, or as a raw byte) give their messages without a warning, while
  an escaped backslash before `u0000` is text; big integers and doubles are
  converted and written exactly (the bytes of Python's writer), and doubles
  made in R read back identically; strings are escaped as Python escapes them
  (`/` not escaped); a repeated key keeps its last value in files and in
  `data`; a failed write leaves an existing file unchanged.
* Contract review: in `tests/testthat/test-classification.R`, a record of a
  named list with a `metadata` or `sources` key (the review's case, a later
  record, a `NULL` value, a record without `regex`) is rejected by
  `check_classification()` and by `cconv()` with `to`, `info`, `dump`, and
  `json_file` (no file is written), keys stay exact, and the layout of a file
  is unchanged; `sources` given as a string, a list, or a named or longer
  character vector comes back from `info = TRUE` as from a file. In
  `tests/testthat/test-files.R`, a file with `NaN`, `Infinity`, or
  `-Infinity` signals `Invalid JSON in <path>: ...`; `NaN`, `Inf`, and `-Inf`
  in a value, a vector, a nested list, a matrix, a data frame, or the
  metadata signal the write error and leave an existing file as it was (and
  create no file), while `NA` is written as `null`; elements that are not
  named lists are left out of a written file in both layouts.
* New `tests/testthat/test-patterns.R`: named characters (case and spaces in
  the name, inside a character class, above U+00FF with an ASCII-only input,
  the USD, VND, and Maori patterns of the currency and language files), an
  escaped backslash before `N{...}`, unknown or incomplete names; an input
  that PCRE cannot finish matching does not match the pattern, with one
  warning per call (the bundled classification and `strrep("a", 8000)`).
* Third review, in `tests/testthat/test-files.R`: a failure injected after
  the temporary file was written (a rename that fails with or without a
  warning, a write that stops halfway with R's warning, a write that signals
  an error; `with_mocked_bindings()` on the internal `.rename()` and
  `.put()`) leaves an existing file byte for byte as it was, creates no file
  where there was none, and leaves no temporary file; the temporary file is
  complete and in the folder of the destination before the rename; a
  symbolic link (relative, absolute, to another link, or to a file that
  does not exist yet) is written through and stays a link, and a loop of
  links is refused; a read-only file, also through a link, and a folder are
  refused and left unchanged; an existing file keeps its permission bits,
  a new one gets those of any new file, and `/dev/null` is written; complex
  numbers (also `NaN`, infinite, or `NA` ones, in a vector, a nested list, a
  matrix, a data frame, or the metadata) are not written, before the NaN
  message, while a conversion in memory is unchanged. Fourth review: a
  path spelled `/dev/../<folder>/out.json` (an ordinary file), existing or
  not, goes through the temporary file, so an injected failure leaves an
  existing file as it was and creates none; `/dev/null` and a link to it
  are written directly (no temporary file, no rename), and `/dev/null/`
  is refused; a link in a folder that counts as `/proc` (`.devfolder()`
  mocked) is not followed but written through, while a new file there
  goes through the temporary file; a child R whose standard output is a
  file or a pipe writes the JSON there through `json_file = "/dev/stdout"`
  or a link to it; `link ->
  absent/../victim`, `link -> victim/`, `victim/`, and `new/` fail and
  change nothing; chains of 32 and 40 links are followed, and 41 are
  refused; with umask 022, the temporary file of a 0600 file is 0600
  before any byte is written and until the rename; an existing file of the
  temporary name (`.tmpname()` mocked) is never opened, moved, or removed
  (the write fails with `File exists`); and names of 248 ASCII characters
  or of 120 two-byte and 61 four-byte characters are written, with a
  temporary name cut to 50 whole characters.

# rconvertu 1.1.0

## Changes
* Updated the minimum R version to R 4.3.

# rconvertu 1.0.0

## Changes
* Promoted the package to a stable 1.0.0 release.

# rconvertu 0.1.0

* Initial release: regex-based text → classification conversion.
* Bundled ISO-3166-style demo mapping with metadata and sources.
