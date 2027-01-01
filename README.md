# rconvertu — From/to Classification Converter

**rconvertu** converts text into a target classification with a JSON mapping of regular expressions: e.g., country names in English, French, Spanish, Russian, Czech, Arabic, or Chinese and ISO 3166-1 alpha-2, alpha-3, or numeric codes into any of these names or codes. It can also return the mapping and its metadata, validate a classification, and write a classification of your own to a JSON file. The package provides the functions `cconv()`, its alias `convertu()`, and `check_classification()`.

Every input is matched in Unicode normalization form C (NFC) and without leading or trailing whitespace; the first record whose regular expression matches wins, and an input that matches nothing is returned unchanged (see [How Matching Works](#how-matching-works) and [Limitations](#limitations)).

Version 1.3.0 of rconvertu corresponds to version 1.3.0 of the Python package [pyconvertu](https://github.com/econcz/pyconvertu), version 1.1.0 of the Julia package `ConvertU.jl`, version 1.2.0 of the MATLAB package `mconvertu`, and Stata's [`pyconvertu`](https://github.com/econcz/stata-pyconvertu) 1.5.0 and [`cconv`](https://github.com/econcz/stata-cconv) 1.2.0: all six share the bundled classifications and give the same results on their codes and on their names in seven languages (see [Correspondence with Other Versions](#correspondence-with-other-versions)); the [R-specific differences](#r-specific-differences) are listed below. Changes between versions are listed in [NEWS.md](NEWS.md).

## Contents

- [Installation](#installation)
- [Quick Start](#quick-start)
- [How Matching Works](#how-matching-works): [In Plain Terms](#in-plain-terms), [The Bundled Classification](#the-bundled-classification), [The Classification Format](#the-classification-format)
- [Examples](#examples):
  [1. Names and Codes](#1-names-and-codes-to-iso-3166-1-codes),
  [2. Names in Seven Languages](#2-names-in-seven-languages),
  [3. Accents, Padding, and Unmatched Text](#3-accents-padding-and-unmatched-text),
  [4. Metadata and Records](#4-metadata-and-records-info-and-dump),
  [5. A Classification of Your Own](#5-a-classification-of-your-own-data),
  [6. Writing and Reading a File](#6-writing-and-reading-a-classification-file-json_file),
  [7. Validation](#7-validating-a-classification-check_classification)
- [User Reference](#user-reference): [`cconv()`](#conversion-cconv-and-convertu), [`check_classification()`](#validation-check_classification), [`convertuError`](#errors-convertuerror)
- [Warnings and Troubleshooting](#warnings-and-troubleshooting)
- [Limitations](#limitations)
- [Correspondence with Other Versions](#correspondence-with-other-versions)
- [R-Specific Differences](#r-specific-differences)
- [What's New in 1.3.0](#whats-new-in-130)
- [Citing](#citing)
- [Acknowledgments](#acknowledgments) · [License](#license)

## Installation

For version 1.3.0, run `conda install -c ilyabolotov -c conda-forge r-rconvertu=1.3.0` or download `rconvertu_1.3.0.tar.gz` from the [GitHub release](https://github.com/econcz/rconvertu/releases/tag/v1.3.0) and run the following in the download directory. The version on CRAN may differ.

```r
install.packages(c("jsonlite", "utf8"))
install.packages("rconvertu_1.3.0.tar.gz", repos = NULL, type = "source")
```

The package requires R ≥ 4.3 and imports [jsonlite](https://cran.r-project.org/package=jsonlite) and [utf8](https://cran.r-project.org/package=utf8), installed in the first step; the examples below were checked with R 4.5.3. It provides the functions `cconv()`, `convertu()`, and `check_classification()`.

From a source checkout (e.g., a clone of the GitHub repository in the folder `rconvertu`), `pkgload::load_all()` loads the package without installing it, and `testthat::test_local()` runs its tests:

```r
pkgload::load_all("rconvertu")
testthat::test_local("rconvertu")
```

## Quick Start

The example converts two country names into ISO 3166-1 alpha-3 codes and a padded name into the French short name.

```r
library(rconvertu)

# the result has the length of text
print(cconv(to = "iso3", text = c("Czech Republic", "Slovakia")))
print(cconv(to = "name_fr", text = "  Afghanistan "))
```

Output:

```text
[1] "CZE" "SVK"
[1] "Afghanistan (l')"
```

`to` names the field to return, here the alpha-3 code (`iso3`) and the French short name (`name_fr`) of the bundled ISO 3166-1 classification. The padding of `"  Afghanistan "` is removed before matching; an input that matches no record would be returned unchanged.

When reading the output, look first at:

- **unconverted inputs**, i.e., values that are not valid codes of the target field: they matched no record, or a record whose value in the target field is `null` ([Example 3](#3-accents-padding-and-unmatched-text)); for an exact audit, convert into a field that has a distinct, non-null value in every record, such as `iso3`;
- **empty values**: the field is empty in the matched record (the numeric code of Kosovo, [Example 1](#1-names-and-codes-to-iso-3166-1-codes)).

## How Matching Works

### In Plain Terms

`cconv()` converts each input string in four steps:

1. **Clean copy.** The input is put into Unicode normalization form C (NFC, with `utf8::utf8_normalize()`) and stripped of leading and trailing whitespace: the characters Python's `str.strip()` removes (U+0009–U+000D, U+001C–U+0020, U+0085, U+00A0, U+1680, U+2000–U+200A, U+2028, U+2029, U+202F, U+205F, and U+3000). Decomposed accents (`e` followed by U+0301) and padding therefore give the same result as the composed, trimmed text.
2. **Patterns.** Every record with a non-empty `regex` and the field `to` is checked: Python's named characters `\N{NAME}` are translated to `\x{HHHH}`, and a pattern that PCRE cannot compile (or with a name it does not know) is skipped. The others are always matched as Perl-compatible regular expressions, with `grepl(perl = TRUE, ignore.case = TRUE)` (PCRE2 in current versions of R; nothing has to be switched on) and the prefix `(*UTF)(*UCP)` for UTF-8 and Unicode character properties. Without a multiline flag, `^` and `$` anchor the whole input. As in Python, a case-insensitive `i` matches `I`, `i`, `İ`, and `ı`. A word character (`\w`) is a letter, a number, or an underscore.
3. **First match wins.** The records are tried in the order of the file; the value of the field `to` of the first record whose pattern matches (a zero-width match counts) is returned as text (the input itself if that value is `null`). An input that PCRE cannot finish matching against a pattern (*match limit exceeded*) is treated as not matching it, with one warning per call ([Warnings and Troubleshooting](#warnings-and-troubleshooting)).
4. **Unmatched input.** An input that matches nothing is returned unchanged, not normalized or trimmed. `NA` stays `NA`, and an input that is not valid UTF-8 is never matched.

Three properties matter most in practice:

- **The order of the records matters.** The first matching record wins, so a broad pattern placed early takes the inputs of the records after it. In the bundled classification, every code and every name in the seven languages matches exactly one record, also decomposed and padded.
- **Unmatched text passes through.** The output can mix converted values and unconverted inputs; compare it with the values of the field (e.g., from `dump = TRUE`) to find the inputs that were not converted ([Example 3](#3-accents-padding-and-unmatched-text)).
- **The patterns are Python `re` patterns** in every version: rconvertu and ConvertU.jl run them with PCRE2 (rconvertu always sets `perl = TRUE`, so nothing has to be switched on), Stata's `cconv` with ICU, and mconvertu after a translation. A classification meant for all versions should use the portable subset described in [The Classification Format](#the-classification-format).

### The Bundled Classification

`inst/extdata/classification.json`, installed as `system.file("extdata", "classification.json", package = "rconvertu")`, is the ISO 3166-1 list of countries and territories (250 records), the same file as the default classification of the Python, Julia, MATLAB, and Stata versions:

| Field | Content | Recognized as input |
|---|---|---|
| `iso2` | alpha-2 code, e.g., `"AF"` | yes |
| `iso3` | alpha-3 code, e.g., `"AFG"` | yes |
| `isoN` | numeric code, three digits as text, e.g., `"004"` (empty for Kosovo) | yes |
| `name_en` | English short name, e.g., `"Afghanistan"` | yes |
| `name_fr` | French short name, e.g., `"Afghanistan (l')"` | yes |
| `name_es` | Spanish short name, e.g., `"Afganistán"` | yes |
| `name_ru`, `name_cs` | Russian and Czech short names, e.g., `"Афганистан"` and `"Afghánistán"` | yes |
| `name_ar`, `name_zh` | Arabic and Chinese short names, e.g., `"أفغانستان"` and `"阿富汗"` | yes |

The regular expressions take the three codes and the names in all seven languages: English, French, Spanish, Russian, Czech, Arabic, and Chinese (with common variants such as *Ivory Coast*, *Burma*, or *Holland*). Every name field is thus recognized as input and available as output. The metadata describe the fields, and the four sources are listed by `info = TRUE` ([Example 4](#4-metadata-and-records-info-and-dump)). Five ancillary classifications in the same format are in the same folder and are read with `json_file`: `iso0639-2_all.json` (ISO 639 languages, 487 records), `iso4217-2026_all.json` (ISO 4217 currencies, 182), `isogroups-un_m49.json` (regions of the United Nations M49 standard, 251), `isogroups-imf_weo.json` (country groups of the International Monetary Fund, 196), and `isogroups-eu_ea.json` (European Union and euro area, 28). Their codes and their names in the seven languages are recognized in the same way; `system.file("extdata", "iso4217-2026_all.json", package = "rconvertu")` gives the path of one.

### The Classification Format

A classification is a JSON array of records, each with a `regex` and any other fields, followed by one `metadata` object (descriptions of the fields) and one `sources` array:

```json
[
  {
    "regex": "^(.*afgh.*|\\s*AFG\\s*|\\s*AF\\s*|\\s*004\\s*)$",
    "iso2": "AF",
    "iso3": "AFG",
    "isoN": "004",
    "name_en": "Afghanistan",
    "name_fr": "Afghanistan (l')"
  },
  {
    "metadata": {
      "iso3": "ISO 3166-1 alpha-3 code",
      "name_en": "English short name"
    }
  },
  {
    "sources": [
      "[https://www.iso.org/obp/ui/#search](ISO 3166-1)"
    ]
  }
]
```

- **Records.** Only `regex` has a meaning; the other fields are the classifications to convert into. A record without the field `to` is skipped for that conversion.
- **Metadata and sources.** Exactly one of each; `check_classification()` checks the structure ([Example 7](#7-validating-a-classification-check_classification)).
- **Portable patterns.** For a file that works alike in all versions, write the characters themselves (a literal `é`, `č`, `я`, or `中`) rather than `\xe9`, `\u00e9`, or `\N{...}` escapes (PCRE has no `\u`), `[0-9]` rather than `\d`, and a written-out class such as `[^a-z0-9_À-ɏͰ-ӿḀ-ỿ]` rather than `\W` or `\b`, as in the bundled files; look-aheads such as `(?!...)` work in every version (in R through PCRE2, which rconvertu always uses), and the bundled patterns stay within 2,045 bytes. For older versions, use `[iIİı]` to match all four forms of `i`. Unicode versions can differ on newly assigned letters, and special case folds vary (ICU matches `ß` with `ss` and the ligature U+FB06 with `st`). For portable patterns, use numbered groups instead of `(?P<name>...)` and literal letters instead of Python's octal escapes.

In R, a classification is a list of named lists, as `jsonlite::read_json(..., simplifyVector = FALSE)` reads such a file: a JSON object is a named list and an array an unnamed list; `sources` may also be a character vector or a single string ([Example 5](#5-a-classification-of-your-own-data)). As `data`, a named list with the elements `records`, `metadata`, and `sources` is accepted too and converted to the layout of a file; a record of it cannot have a `metadata` or `sources` key, which in a file would make the record such an entry.

A classification file must be UTF-8; `NaN` and `Infinity`, which are not JSON, are refused when reading and writing; and a key repeated in a record keeps its last value, as in the other versions. `cconv(data = ..., json_file = ...)` writes a file as Python's `json.dump(..., ensure_ascii=False, indent=2)` does (UTF-8, no final newline, `NULL` and `NA` as `null`, `sources` always an array, and `/` not escaped), without the elements that are not named lists. The writer escapes quotes and backslashes itself, so a regular expression needs no extra escaping beyond R's own string escapes (the R string `"\\s*"` is the pattern `\s*`) ([Example 6](#6-writing-and-reading-a-classification-file-json_file)). A double is written with the fewest significant digits (15, 16, or 17) that read back to it, e.g., `1.2345678901234567`, and an integer of 16 or more digits read from a file as it was, e.g., `9007199254740993` ([R-Specific Differences](#r-specific-differences)). The text is complete before anything is written, so a value that cannot be written (e.g., an environment, a complex number, or `NaN`, `Inf`, or `-Inf`) signals an error first. The text then goes to a new temporary file in the folder of the destination (`.<name>.<random>.tmp`), which is renamed over the destination once it is complete: a symbolic link is written through (the file it points to is replaced, and the link stays a link; links are followed one at a time by their text, up to 40, without resolving `..` first), a destination that ends in `/` or an existing file that you cannot write (e.g., a read-only file) is refused, and the new file keeps the permission bits of the file it replaces (not its owner or other attributes). Any error or warning while writing (e.g., a full disk) signals an error, and the destination is left as it was (or is not created), with no temporary file left. The folder must therefore be writable. Only a device is written directly, without a temporary file: an existing file in a folder whose real path is under `/dev` or `/proc`, where links are no longer followed, e.g., `/dev/null`, `/dev/stdout` (also when it is redirected to a file or a pipe), `/proc/self/fd/1`, or a link to one of them (on Linux, also an ordinary file there, e.g., in `/dev/shm`). Any other path, even one spelled `/dev/../…`, goes through the temporary file (so does a named pipe elsewhere, which R cannot tell from a file), and a destination that does not exist is never written directly.

## Examples

Each example is self-contained. The examples were checked with rconvertu 1.3.0 and R 4.5.3 on macOS (Apple silicon). The original examples, with the same results, are in the READMEs of pyconvertu, ConvertU.jl, and mconvertu and, as Stata commands, in the help files of `pyconvertu` and `cconv`.

### 1. Names and Codes to ISO 3166-1 Codes

Names in English or French and codes of any kind are converted into two of the codes and back into the English name.

```r
library(rconvertu)

# input: names in English and French, an alpha-2 and a numeric code
text <- c("Czechia", "Slovaquie", "DE", "004", "Kosovo", "Atlantis")

# results
print(cconv(to = "iso3",    text = text))
print(cconv(to = "isoN",    text = text))
print(cconv(to = "name_en", text = text))
```

Output:

```text
[1] "CZE"      "SVK"      "DEU"      "AFG"      "XKX"      "Atlantis"
[1] "203"      "703"      "276"      "004"      ""         "Atlantis"
[1] "Czechia"     "Slovakia"    "Germany"     "Afghanistan" "Kosovo*"    
[6] "Atlantis"   
```

The numeric codes are text with three digits (`"004"`, not `4`). Kosovo has no ISO 3166-1 numeric code, so its `isoN` is empty, and its English name carries the footnote mark of the metadata (`* (Footnotes)`). *Atlantis* matches no record and is returned unchanged.

### 2. Names in Seven Languages

The names in English, French, Spanish, Russian, Czech, Arabic, and Chinese are output fields, and the regular expressions recognize all of them as input, so a name in one language converts into any other language or into a code.

```r
library(rconvertu)

# input: names in English and French
text <- c("Germany", "Chine", "United States of America")

# results
print(cconv(to = "name_cs", text = text))
print(cconv(to = "name_ru", text = text))
print(cconv(to = "name_zh", text = text))

# Spanish, Russian, Czech, Chinese, and Arabic names as input
print(cconv(to = "iso3", text = c("Alemania", "Китай", "Japonsko", "法国", "مصر")))
```

Output:

```text
[1] "Německo"                "Čína"                   "Spojené státy americké"
[1] "Германия"                  "Китай"                    
[3] "Соединённые Штаты Америки"
[1] "德国"                 "中华人民共和国"       "美利坚合众国（美国）"
[1] "DEU" "CHN" "JPN" "FRA" "EGY"
```

*Alemania*, *Китай*, *Japonsko*, *法国*, and *مصر* are Germany, China, Japan, France, and Egypt in Spanish, Russian, Czech, Chinese, and Arabic. A name in another language, e.g., *Deutschland*, is returned unchanged.

### 3. Accents, Padding, and Unmatched Text

The input is matched in NFC without outer whitespace; an input that matches nothing comes back exactly as it was.

```r
library(rconvertu)

# input: a decomposed accent with padding (e + U+0301, a tab), composed and
# unaccented spellings, upper case, an unknown name, and an empty string
text <- c("  Re\u0301union\t", "Côte d'Ivoire", "Cote d'Ivoire",
          "CÔTE D'IVOIRE", "Atlantis", "")

# results
print(cconv(to = "iso3", text = text))
print(cconv(to = "iso3", text = " Atlantis "))
```

Output:

```text
[1] "REU"      "CIV"      "CIV"      "CIV"      "Atlantis" ""        
[1] " Atlantis "
```

The unmatched `" Atlantis "` keeps its padding: only the copy that is matched is cleaned.

### 4. Metadata and Records: `info` and `dump`

`info = TRUE` returns the `metadata` and `sources` entries, `dump = TRUE` the records; neither converts anything.

```r
library(rconvertu)

# metadata and sources
info    <- cconv(info = TRUE)
print(names(info[[1]]$metadata))            # the described fields
print(length(info[[2]]$sources))            # the number of sources

# records
records <- cconv(dump = TRUE)
print(length(records))
afg     <- Filter(function(r) r[["iso3"]] == "AFG", records)[[1]]
str(afg[names(afg) != "regex"])
```

Output:

```text
 [1] "* (Footnotes)" "iso2"          "iso3"          "isoN"         
 [5] "name_ar"       "name_cs"       "name_en"       "name_es"      
 [9] "name_fr"       "name_ru"       "name_zh"      
[1] 4
[1] 250
List of 10
 $ iso2   : chr "AF"
 $ iso3   : chr "AFG"
 $ isoN   : chr "004"
 $ name_en: chr "Afghanistan"
 $ name_fr: chr "Afghanistan (l')"
 $ name_es: chr "Afganistán"
 $ name_ru: chr "Афганистан"
 $ name_cs: chr "Afghánistán"
 $ name_ar: chr "أفغانستان"
 $ name_zh: chr "阿富汗"
```

Both are lists of named lists, as `jsonlite::read_json(..., simplifyVector = FALSE)` reads the file; the fields of a record are in the order of the file.

### 5. A Classification of Your Own: `data`

A classification can be supplied directly, here a list of two records with a field `region`, the metadata, and the sources.

```r
library(rconvertu)

# classification
regions <- list(
  list(regex = "^(.*czech.*|\\s*CZE?\\s*)$", iso3 = "CZE", region = "Europe"),
  list(regex = "^(.*afgh.*|\\s*AFG?\\s*)$",  iso3 = "AFG", region = "Asia"),
  list(metadata = list(iso3 = "ISO 3166-1 alpha-3 code", region = "Continent")),
  list(sources  = list(
    "[https://unstats.un.org/unsd/methodology/m49/](UN M49)"))
)

# results
print(cconv(data = regions, to = "region",
            text = c("Czechia", "AF", "Atlantis")))
print(cconv(data = regions, to = "iso3", text = c("Czech Republic", " cz ")))
```

Output:

```text
[1] "Europe"   "Asia"     "Atlantis"
[1] "CZE" "CZE"
```

The bundled country classification has no city rule. In a custom classification, `^istanbul$` matches all four initials. To distinguish `İstanbul` from `Istanbul`, put the more specific rule first. `(?-i:İ)` turns off case-insensitive matching for just the initial.

```r
library(rconvertu)

cities <- list(
  list(regex = "^(?-i:\u0130)stanbul$", label = "dotted"),
  list(regex = "^istanbul$", label = "other"),
  list(metadata = list(label = "Initial")),
  list(sources = list("Example"))
)
text <- c("İstanbul", "Istanbul", "istanbul", "ıstanbul")
print(cconv(data = cities, to = "label", text = text))
```

Output:

```text
[1] "dotted" "other"  "other"  "other"
```

Here R reads `\u0130` as `İ` before the pattern reaches PCRE. A capital `I` followed by a combining dot (U+0307) becomes `İ` in NFC. A lowercase `i` followed by the same dot remains two characters and does not match the single initial in either rule. To match all four initials across engines, including ones where `i` matches only `i` and `I`, write `^[iIİı]stanbul$`.

### 6. Writing and Reading a Classification File: `json_file`

With both `data` and `json_file`, the classification is written to the file, and the file name is returned invisibly; with `json_file` alone, the file is read.

```r
library(rconvertu)

regions <- list(
  list(regex = "^(.*czech.*|\\s*CZE?\\s*)$", iso3 = "CZE", region = "Europe"),
  list(regex = "^(.*afgh.*|\\s*AFG?\\s*)$",  iso3 = "AFG", region = "Asia"),
  list(metadata = list(iso3 = "ISO 3166-1 alpha-3 code", region = "Continent")),
  list(sources  = list(
    "[https://unstats.un.org/unsd/methodology/m49/](UN M49)"))
)

# write
f <- file.path(tempdir(), "regions.json")
cconv(data = regions, json_file = f)

# read
print(cconv(json_file = f, to = "region", text = c("CZE", "Afghanistan")))
writeLines(readLines(f, encoding = "UTF-8", warn = FALSE))
```

Output:

```text
[1] "Europe" "Asia"  
[
  {
    "regex": "^(.*czech.*|\\s*CZE?\\s*)$",
    "iso3": "CZE",
    "region": "Europe"
  },
  {
    "regex": "^(.*afgh.*|\\s*AFG?\\s*)$",
    "iso3": "AFG",
    "region": "Asia"
  },
  {
    "metadata": {
      "iso3": "ISO 3166-1 alpha-3 code",
      "region": "Continent"
    }
  },
  {
    "sources": [
      "[https://unstats.un.org/unsd/methodology/m49/](UN M49)"
    ]
  }
]
```

pyconvertu, ConvertU.jl, and mconvertu write the same bytes, and Stata's `pyconvertu __dump` writes the same layout from data in memory; the file can be read by every version.

### 7. Validating a Classification: `check_classification`

`check_classification()` accepts either the list layout of a classification file or a named list with the elements `records`, `metadata`, and `sources`; it signals a `convertuError` for an invalid one.

```r
library(rconvertu)

regions <- list(
  list(regex = "^(.*czech.*|\\s*CZE?\\s*)$", iso3 = "CZE", region = "Europe"),
  list(regex = "^(.*afgh.*|\\s*AFG?\\s*)$",  iso3 = "AFG", region = "Asia"),
  list(metadata = list(iso3 = "ISO 3166-1 alpha-3 code", region = "Continent")),
  list(sources  = list(
    "[https://unstats.un.org/unsd/methodology/m49/](UN M49)"))
)

# the list layout and the named-list layout
print(check_classification(regions))
print(check_classification(list(records  = regions[1:2],
                                metadata = regions[[3]]$metadata,
                                sources  = regions[[4]]$sources)))

# an invalid classification: no metadata
e <- tryCatch(check_classification(regions[-3]),
              convertuError = function(e) e)
writeLines(conditionMessage(e))
```

Output:

```text
[1] TRUE
[1] TRUE
exactly one `metadata`
```

## User Reference

The help pages of the package (`?cconv`, `?check_classification`) describe every function and argument; this section summarizes them.

### Conversion: `cconv` and `convertu`

```r
cconv(data = NULL, json_file = NULL, info = FALSE, dump = FALSE, to = NULL,
      text = character())
```

Convert text into a target classification, or return the metadata or the records of the classification. `convertu()` is an alias of `cconv()`, as in pyconvertu, ConvertU.jl, and mconvertu.

**Parameters:**

`data` : *list*, default = *NULL*<br>
A classification supplied directly, in either shape that `check_classification()` accepts and checked with its rules: the layout of a classification file (an unnamed list of records, one `metadata` entry, and one `sources` entry) or a named list with the elements `records`, `metadata`, and `sources` (a single string or a character vector in `sources` becomes an unnamed list, as `info = TRUE` returns it). A record of the named list cannot have a `metadata` or `sources` key, and elements that are not named lists (e.g., a string, a number, or `NULL`) are ignored. Without `json_file`, it is used for the conversion; with `json_file`, it is written to that file in the layout of a classification file, without the elements that are not named lists, and the file name is returned invisibly. Complex numbers and `NaN`, `Inf`, and `-Inf`, which are not JSON, cannot be written (`NA` is written as `null`); a failed write leaves an existing file unchanged ([The Classification Format](#the-classification-format)).

`json_file` : *character*, default = *NULL*<br>
Path of a classification JSON file (a leading `~` is the home folder); the bundled `classification.json` if `NULL` (five ancillary classifications are in the same folder, see [The Bundled Classification](#the-bundled-classification)). Read when `data` is not supplied (a file that contains `NaN`, `Infinity`, or `-Infinity`, which are not JSON, is refused).

`info` : *logical*, default = *FALSE*<br>
Return the `metadata` and `sources` entries. No conversion. `TRUE`, `FALSE`, `1`, and `0` are accepted.

`dump` : *logical*, default = *FALSE*<br>
Return the records (without the `metadata` and `sources` entries). No conversion. `TRUE`, `FALSE`, `1`, and `0` are accepted.

`to` : *character*, default = *NULL*<br>
The field to return from the matched record, e.g., `"iso3"`: a non-empty string, required unless `info` or `dump` is `TRUE`, or `data` is written to `json_file`. Records without this field are skipped; if no record has it, the text is returned unchanged.

`text` : *character vector* or *list of character scalars*, default = *character()*<br>
The text to convert. The result has the same length; `NULL` or an empty vector gives `character(0)`. A missing value (`NA`, or `NULL` in a list, as jsonlite reads a JSON `null`) stays `NA`.

**Returns:** with `info = TRUE` or `dump = TRUE`, a list of named lists (with `data`, `sources` as an unnamed list, e.g., `list("src")` for `sources = "src"`); with `data` and `json_file`, the file name, invisibly; otherwise a character vector. The value of the field is returned as text (a string in the bundled classification; a JSON number with the fewest significant digits that read back to it, and `true` as `"TRUE"`); a JSON `null` returns the input.

### Validation: `check_classification`

```r
check_classification(x)
```

Validate a classification, e.g., one read with `jsonlite::read_json(..., simplifyVector = FALSE)`, as `check_classification()` does in pyconvertu, ConvertU.jl, and mconvertu. Two shapes are accepted:

- an unnamed list of records with one `metadata` entry and one `sources` entry (the layout of a classification file);
- a named list with the elements `records`, `metadata`, and `sources`.

`metadata` must be a non-empty named list, `sources` a non-empty character vector or unnamed list of strings (or a single string), `records` a non-empty unnamed list, and at least one record must have a non-empty `regex`; no other keys are enforced, keys are matched exactly, and a key repeated in a record (or in the `metadata` or `sources` entry) keeps its last value. A record of the named list cannot have a `metadata` or `sources` key (in the unnamed list, an element with such a key is the `metadata` or `sources` entry). Elements that are not named lists are ignored, and `cconv()` leaves them out of a written file. Returns `TRUE` or signals a `convertuError`.

This is a structural check. It does not prove that every pattern compiles, that each record is reachable, that matches are unique, or that all field values can be written to a file; `cconv(json_file = ...)` does not apply it to a file it reads. Neither a successful check nor a conversion establishes a unique identification: an input can match several records, and the first one wins.

### Errors: `convertuError`

```r
tryCatch(cconv(...), convertuError = function(e) conditionMessage(e))
```

The condition signaled for invalid inputs and for files that cannot be read or written: class `c("convertuError", "error", "condition")`, without a call, with the elements `message` and `code` (`NULL`), as `clspError` in rclsp (`?convertuError`). It can be caught selectively, as above, or with `error = function(e) ...` like any other error. It is the counterpart of `ConvertUError` in pyconvertu and ConvertU.jl and of the error identifier `convertu:error` in mconvertu.

## Warnings and Troubleshooting

An input that matches nothing is not an error and is returned unchanged, and a record whose `regex` does not compile is skipped without notice. Invalid inputs signal a `convertuError`; R's own warnings about files (e.g., *cannot open file '…'*) are not shown, and their system message is part of the error; a warning while a file is written (e.g., *problem writing to connection* for a full disk) is an error too. PCRE's warnings (*PCRE error … for element …*) are not shown either: rconvertu gives one warning of its own instead.

### Warning

| Message | Cause and remedy |
|---|---|
| PCRE could not finish matching *n* input(s) against a pattern (match limit exceeded); they were treated as not matching it. | PCRE gave up on *n* inputs before it could tell whether a pattern matches them, typically a long input and a pattern with nested repetition (e.g., `strrep("a", 8000)` against `^(.*a.+s.moa*)$`). The call goes on: such an input can still match a later record or is returned unchanged. The warning is given at most once per call; shorten the input or simplify the pattern. |

### Errors (`convertuError`)

| Message | Cause and remedy |
|---|---|
| \`data\` must be a list / a named list \`data\` needs the elements \`records\`, \`metadata\`, and \`sources\` | `data` (or the argument of `check_classification()`) is neither of the two accepted shapes ([The Classification Format](#the-classification-format)), e.g., a string, or a named list lacks one of the three elements. |
| exactly one \`metadata\` / exactly one \`sources\` | The unnamed list has no or several `metadata` or `sources` entries. |
| \`metadata\` must be a non-empty named list / \`sources\` must be a non-empty character vector | The metadata is empty or not a named list (e.g., a JSON array), or the sources are empty, not strings, or a named list (a single string is accepted). |
| need at least one record / at least one record needs non-empty \`regex\` | The classification has no records, or no record has a pattern (a string that is not empty or `NA`). |
| a record cannot have a \`metadata\` or \`sources\` key | A record of a named list `data` has a `metadata` or `sources` key, which would make it a `metadata` or `sources` entry in the layout of a file (the unnamed list). Rename the field. |
| Classification file not found: … / Unable to read …: … / Invalid JSON in …: … | `json_file` does not exist (or is a folder), cannot be read (e.g., *Permission denied*), is not valid JSON (the message of jsonlite follows), is not valid UTF-8 (*Invalid JSON in …: not valid UTF-8*), or contains `NaN` or `Infinity` (also `-Infinity`; the message of jsonlite follows). The path is shown after the expansion of `~`. |
| Invalid JSON in …: R strings cannot hold NUL (\u0000) | A key or a value of the file holds the character NUL (escaped as `\u0000` or as a raw byte), which R strings cannot hold; an R-specific limit ([R-Specific Differences](#r-specific-differences)). |
| Mapping JSON must be a list of objects | The file is valid JSON but not an array (e.g., a single record or another JSON object). |
| Unable to write to …: … | The file of `cconv(data = ..., json_file = ...)` cannot be written (e.g., its folder does not exist or is not writable; the file is read-only: *Permission denied*; the path ends in `/`: *Not a directory*; it is reached through more than 40 symbolic links: *Too many levels of symbolic links*; or the disk is full: *problem writing to connection*), or a value of `data` cannot be written as JSON (e.g., an environment; a string that is not valid UTF-8: *a string is not valid UTF-8*; a complex number: *complex numbers are not valid JSON*; or `NaN`, `Inf`, or `-Inf`: *NaN and Infinity are not valid JSON*, while `NA` is written as `null`). The text is written to a temporary file in the folder of the file and then renamed over it, so a failure leaves an existing file unchanged and no temporary file behind; only a device (an existing file in a folder under `/dev` or `/proc`, e.g., `/dev/null` or `/dev/stdout`) is written directly. |
| \`to\` must be a non-empty string | A conversion was requested without a field, e.g., `to = ""`, `to = NA`, or `to = NULL`, or `to` is not a single string. |
| \`text\` must be a character vector or a list of strings | `text` is of another type, e.g., a number, a factor, or a list with an element that is not a single string or a missing value. |
| \`info\` must be TRUE or FALSE / \`dump\` must be TRUE or FALSE | The flag is not `TRUE`, `FALSE`, `1`, or `0` (e.g., `NA` or `"yes"`). |

## Limitations

- **Patterns, not a dictionary.** The conversion is as good as the regular expressions: a misspelling or a variant they do not cover is returned unchanged, and an ambiguous name goes to the record that takes it (*Korea* gives `KOR`, *Congo* gives `COG`). There is no fuzzy matching and no transliteration (*Chekhiya* is returned unchanged).
- **Current countries only.** The bundled classification is the current ISO 3166-1 list. Names of former countries are returned unchanged (*Czechoslovakia*, *Yugoslavia*, *USSR*) or matched to a current country where a pattern takes them (*East Germany* gives `DEU`); check historical data before converting it.
- **Seven languages.** Names are recognized in English, French, Spanish, Russian, Czech, Arabic, and Chinese ([Example 2](#2-names-in-seven-languages)); a name in another language is returned unchanged unless a pattern takes its spelling (*Litauen* gives `LTU`, *Deutschland* is returned unchanged).
- **Normalization.** Only NFC and outer whitespace are normalized; inner whitespace, punctuation, and compatibility forms (e.g., full-width letters) are left to the patterns.
- **Regular-expression dialects.** The same pattern can behave differently in Python's `re`, PCRE2 (R, Julia), ICU (Stata's `cconv`), and MATLAB's `regexp`, e.g., `\b`, `\u` escapes, word characters, or special case folds; the portable subset of [The Classification Format](#the-classification-format) avoids most of these differences.

## Correspondence with Other Versions

| Feature | Python (pyconvertu 1.3.0) | R (rconvertu 1.3.0) | Julia (ConvertU.jl 1.1.0) | MATLAB (mconvertu 1.2.0) | Stata (`pyconvertu` 1.5.0 / `cconv` 1.2.0) |
|---|---|---|---|---|---|
| convert | `cconv(to=, text=)` | `cconv(to =, text =)` | `cconv(to =, text =)` | `convertu.cconv('to', …, 'text', …)` | `pyconvertu var, to() generate()` / `replace` / `print` (`cconv` alike) |
| metadata and sources | `info=True` | `info = TRUE` | `info = true` | `'info', true` | `__info` |
| records | `dump=True` | `dump = TRUE` | `dump = true` | `'dump', true` | `__classification, to()` (the values of one field) |
| another classification | `json_file`, `data` | `json_file`, `data` | `json_file`, `data` | `'json_file'`, `'data'` | `from()` |
| write a classification | `data` + `json_file` | `data` + `json_file` | `data` + `json_file` | `'data'` + `'json_file'` | `pyconvertu __dump, to()` (from data in memory; `cconv __dump` only displays the records) |
| validate | `check_classification()` | `check_classification()` | `check_classification()` | `convertu.check_classification()` | — |
| errors | `ConvertUError` | `convertuError` (condition) | `ConvertUError` | `convertu:error` | Stata errors (e.g., 198, 7102) |
| regex engine | Python `re` | PCRE2 (`perl = TRUE`, always on; `(*UTF)(*UCP)`) | PCRE2 | MATLAB `regexp` (translated) | Python `re` / ICU |

All versions match the NFC form of the input without outer whitespace, case-insensitively, and without a multiline flag; they take the first matching record (a zero-width match counts) and return unmatched text unchanged. They give the same results on every code and every name in the seven languages of the bundled classification and of the five ancillary ones, converted into each of their fields, in NFC, NFD, and padded form, and on unmatched text; other inputs and classifications can meet the dialect differences listed under Limitations. The five ancillary classifications (languages, currencies, and three sets of country groups) are shipped with every version and are read with `json_file`. The Python, R, Julia, and MATLAB versions also share the rules for `data` (those of `check_classification()`, with the same messages up to the name of the type), for files (UTF-8 only; `NaN` and `Infinity`, which are not JSON, are refused when reading and writing; a key repeated in a record keeps its last value; elements that are not objects are left out of a written file; a failed write leaves an existing file unchanged), for `to` (a non-empty string), and for missing values in `text` (kept), and their writers reproduce the bundled classification files byte for byte. In Stata, an empty string is the missing value of a string variable, and both commands leave it unchanged. They differ in how numbers are kept: pyconvertu and mconvertu return a field value as stored (a JSON number as a number), rconvertu and ConvertU.jl as text, and the writers may spell the same number differently (e.g., `1e-08` in Python, `1.0e-8` in Julia).

## R-Specific Differences

rconvertu 1.3.0 gives the same results as pyconvertu 1.3.0 on the bundled classifications and on the examples above, and it has the same rules and messages for `data`, files, `to`, `text`, `info`, and `dump`, up to the R type words (e.g., *named list* for *dict*, *TRUE or FALSE* for *true or false*). The differences are in types and in the R idiom:

- **Errors.** Invalid inputs signal a `convertuError` condition instead of raising a `ConvertUError` ([Errors](#errors-convertuerror)). The message *Invalid JSON in …: …* ends with the message of jsonlite, which shows the place of the error on the next lines.
- **NUL.** R strings cannot hold the character NUL, so a classification file with NUL in a key or a value (escaped as `\u0000` or as a raw byte) signals *Invalid JSON in …: R strings cannot hold NUL (\u0000)*; the other versions read such a file. (Before, the string was cut at the NUL: the pattern `"^a\u0000b$"` became `"^a"` and took every input that begins with *a*.)
- **Types and numbers.** A field value is returned as text, as in ConvertU.jl: a JSON number `203` gives `"203"`, a double gives the fewest significant digits (15, 16, or 17) that read back to it (`1.2345678901234567` gives `"1.2345678901234567"`, not the 15 digits of `as.character()`), and `true` gives `"TRUE"`; pyconvertu and mconvertu return the stored value. An integer of 16 or more digits is read as its digits, since a double cannot hold every integer beyond 2^53 (`9007199254740993` gives `"9007199254740993"`); in `dump = TRUE` and `info = TRUE` it is text of class `"json"` (jsonlite's class for JSON text), which the writer writes back as the same number.
- **Missing values.** `NA` in `text` is kept as `NA`, as `None` in pyconvertu, `nothing` or `missing` in ConvertU.jl, and `<missing>` in mconvertu (in a string array). A logical `NA` (e.g., `text = NA`) and `NULL` in a list (a JSON `null`, as jsonlite reads it) are missing values too. An input that is not valid UTF-8 is never matched and is returned unchanged.
- **Vectors.** R has no separate scalar type: a string is a character vector of length one and gives one. A list of single strings is accepted as `text`, and `NULL` or an empty vector gives `character(0)` (pyconvertu: `None` gives `[]`).
- **Named lists.** A named list is a JSON object and an unnamed list a JSON array: as `data`, a named list must have the elements `records`, `metadata`, and `sources` (a JSON object in pyconvertu), and a file whose top level is read as a named list is not a classification. Keys are matched exactly: a key such as `sources_url` or `regex_old` is a field of a record, not `sources` or `regex` (R's `$` would match it partially).
- **Writing.** `cconv(data = ..., json_file = ...)` returns the file name invisibly. The file has the same bytes as that of pyconvertu for strings, `null`, Booleans, and integers (checked for Example 6 and for the bundled classification and the five ancillary ones, which are reproduced byte for byte); a double has the same value, but R writes an integral double without `.0` (`1` and `1e+15` for Python's `1.0` and `1000000000000000.0`; R reads `1.0` as `1`), and negative zero as `-0.0`, as Python does. `NA` is written as `null` (a missing value), while `NaN`, `Inf`, and `-Inf`, which JSON cannot hold, signal *Unable to write to …: NaN and Infinity are not valid JSON*, and a complex number (also `NA_complex_`) signals *Unable to write to …: complex numbers are not valid JSON*. A warning of R while the file is written (e.g., *problem writing to connection*, which is all R reports for a full disk) is an error. R tells a device only by its folder: a path under `/dev` (e.g., `/dev/stdout` or `/dev/null`) is written directly, while a named pipe elsewhere would be replaced by a file. On Windows, R does not follow symbolic links (`Sys.readlink()` reads none there).
- **Regular expressions.** The patterns are always run as Perl-compatible regular expressions (`grepl(perl = TRUE)`, PCRE2 in current versions of R; there is no setting to switch on) with the prefix `(*UTF)(*UCP)`. rconvertu translates literals and character classes for the four forms of `i` and uses Python's word characters for `\w`, `\W`, `\b`, and `\B`. A combining dot left after NFC is not a word character. As in Python 3.12, `\B` never matches empty text after trimming. The case setting at the backreference determines the comparison. For example, `^(?-i:(İ))\1$` matches `İi`, whereas `^(i)(?-i:\1)$` does not match `iİ`. NFC applies only to the input: a literal `更` (U+F901) in `^(更)\1$` does not match `ſſ` (long s). The name of a capture does not change the comparison. For example, `^(?P<σ>.)(?P=σ)$` matches `iİ` but not `ſs`. At a backreference, U+0345 (a combining mark) differs from Greek iota, and the ligatures U+FB05 and U+FB06 are distinct. The Unicode version still matters: PCRE2 10.49 treats U+1C89 and U+1C8A as a case pair, while Python 3.12 does not. For an ASCII-only backreference, `\N{LATIN SMALL LETTER E WITH ACUTE}` counts as one character, just like `é`. For example, `^(\N{LATIN SMALL LETTER E WITH ACUTE})(?a:\1)$` accepts `éé` and `ÉÉ` but rejects `éÉ`. The first letter matches without regard to case; the second must repeat the exact non-ASCII letter. `^((?:é|a){1})(?a:\1)$` also accepts `aA`, since the ASCII letters are compared without regard to case. The same comparison applies to `^(é{1}?)(?a:\1)$`, `^(é{1}+)(?a:\1)$`, and `^(é{01})(?a:\1)$`. Each capture consumes exactly one letter. If the entire rule ignores case, an ASCII-only backreference can compare a capture of any length: only `A`–`Z` are converted to lowercase for that comparison. If the rule also contains a case-sensitive scope, PCRE may still fold non-ASCII letters in longer captures or in expressions not recognized as a single character. A pattern that PCRE cannot compile is skipped, as are a `null` or `NA` pattern and an empty one. PCRE accepts `\x{69}` and `(?<n>i)\k<n>`, both invalid in Python, but lacks Python's `\u` escape. For a shared file, use a literal `i`, `(i)\1`, and a literal `é`.
- **Named characters.** PCRE does not know Python's `\N{NAME}`: rconvertu translates it to `\x{HHHH}` with the table of mconvertu (`inst/extdata/unicode_names.txt`, the 1,734 names of Unicode 16.0.0 for Latin, Greek, and Cyrillic letters, punctuation, and currency and letterlike symbols), the name matched case-insensitively after trimming; `\\N{…}` is a backslash followed by the text `N{…}`. A name that is not in the table makes the pattern invalid, so it is skipped. The bundled classifications of version 1.3.0 hold literal characters and no named ones; the translation remains for classifications of your own and for the files of earlier versions.
- **Match limit.** PCRE stops a match that takes too many steps, e.g., a long input against a pattern with nested repetition. Such an input is treated as not matching that pattern, and one warning per call gives the number of these inputs ([Warnings and Troubleshooting](#warnings-and-troubleshooting)); Python's `re` has no such limit.

## What's New in 1.3.0

The bundled classification is the updated ISO 3166-1 list with names in seven languages: English, French, Spanish, Russian, Czech, Arabic, and Chinese. Spanish (`name_es`) and Arabic (`name_ar`) are new fields, and the regular expressions now recognize the names in all seven languages, not only the English and French ones: *Alemania*, *Германия*, *Německo*, *ألمانيا*, and *德国* all give `DEU`. The codes are the same, and every English and French name of version 1.2.4 still gives its own record. Some names follow the current sources (e.g., *Česko* is the Czech name of Czechia), and the file lists four sources.

The patterns use one syntax for all versions: literal characters instead of escapes, `[0-9]`, a written-out class instead of `\W`, and look-aheads that keep names of rivers, gulfs, lakes, and cities from matching (*Niger River* and *Mexico City* are returned unchanged). They give the same results in Python's `re`, in PCRE2 (R, where `perl = TRUE` is always on, and Julia), in MATLAB and GNU Octave, and in Stata. Five ancillary classifications in the same format are shipped with the package: languages (ISO 639), currencies (ISO 4217), and the country groups of the United Nations (M49), the International Monetary Fund, and the European Union; read them with `json_file`. The functions and their arguments are unchanged; `perl = TRUE` was and is passed in every match, so look-aheads need no setting.

### Changes in 1.2.4 and 1.2.2

Six long country names used by the International Monetary Fund got their own codes in version 1.2.4: *Mauritania, Islamic Republic of* gives `MRT` (before: `AUS`), *Palau, Republic of* gives `PLW` (before: `AUS`), *Nauru, Republic of* gives `NRU` (before: `AUS`), *Equatorial Guinea, Republic of* gives `GNQ` (before: `GNB`), *Liechtenstein, Principality of* gives `LIE` (before: `LTU`), and *Aruba, Kingdom of the Netherlands* gives `ABW` (before: `NLD`). The regional aggregate *Sub-Saharan Africa (excluding high income)* is returned unchanged instead of giving `ESH`, and the regular expressions of Australia, Guinea-Bissau, Lithuania, the Netherlands, the United Kingdom, and Western Sahara are narrower.

Since version 1.2.2, case-insensitive matching treats `i`, `I`, `İ`, and `ı` alike. For example, `Guinea-Bİssau` gives `GNB` instead of `GIN`: the earlier rule for Guinea-Bissau matches before the one for Guinea. A combining dot left after NFC no longer counts as a word character. Unicode character names are looked up the same way in Turkish and English locales. See Example 5 for a case-sensitive exception. The same rule applies whether a string is converted alone or in a vector. In verbose mode (`(?x)`), a `#` outside a character class starts a comment unless escaped. Parentheses in that comment do not change a surrounding `(?-i:...)` group. On versions of PCRE that support `(?a:...)`, `^(?a:\w)$` matches `I` but neither `İ` nor `é`. Use `[A-Za-z0-9_]` inside a case-sensitive group if the rule must work on older engines too.

Inline comments are ignored before interpreting flags or Unicode names. On `iİ`, `^(?#(?a:)(i)\1$` and `^(i)\1$` both match. An ASCII group restricts only its own contents: `^(?a:(i))\1$` matches the same input but `^(i)(?a:\1)$` does not. U+FFFE and U+FFFF in one string no longer interrupt the conversion of the other strings in its vector. In a rule such as `^(?-i:(.x{0}))(?a:\1)$`, `x{0}` consumes nothing. The repeated character must match under ASCII rules: `éé` matches, `éÉ` does not. This does not extend to an optional or variable-length capture in a mixed-scope rule.

### Changes in 1.2.0

Version 1.2.0 brings `cconv()` in line with Stata's `pyconvertu` 1.4.2 and `cconv` 1.1.2 and the Python package pyconvertu 1.2.0 and ships their default classification; the full list of changes is in [NEWS.md](NEWS.md).

- Every input is matched in NFC and without outer whitespace, and the patterns are matched with Unicode `\w`, `\W`, and `\s` (`(*UCP)`), so an accented letter no longer counts as `\W`. New dependency: utf8.
- The bundled classification is the current ISO 3166-1 list with names in English, French, Czech, Russian, and Chinese, and with three-digit numeric codes as text.
- Conversion is vectorized over the inputs; a record whose `regex` does not compile is skipped, and a record whose field `to` is `null` returns the input.
- `cconv(data = ..., json_file = ...)` writes the file as Python's `json.dump(..., ensure_ascii=False, indent=2)` does.
- `check_classification()` and `cconv(data = ...)` tell JSON objects from arrays and look keys up exactly.
- `data` is checked with the rules and messages of `check_classification()` and may also be a named list with `records`, `metadata`, and `sources`; `to` must be a non-empty string (also not `NA`); `info` and `dump` must be `TRUE`, `FALSE`, `1`, or `0`; a missing value in `text` stays `NA`.
- Every error is a `convertuError` condition; a missing, unreadable, or invalid file and a file that holds a JSON object give the messages of the other versions.
- Classification files: a file that is not valid UTF-8 or holds NUL signals *Invalid JSON in …* instead of a jsonlite error or a cut string; a key repeated in a record keeps its last value; integers beyond 2^53 and doubles are read and written exactly; the writer no longer escapes `/`; and a failed write leaves an existing file unchanged, also when writing fails midway (e.g., a full disk, which R reports only as a warning): the text goes to a temporary file in the same folder, which is renamed over the destination, a symbolic link is written through, and a read-only file is refused.
- A record of a named list `data` cannot have a `metadata` or `sources` key (it was written as a second `metadata` or `sources` entry); `NaN`, `Inf`, and `-Inf` are not written (they became `null`), nor are complex numbers (*complex numbers are not valid JSON*); elements that are not named lists are left out of a written file; and with `data`, `info = TRUE` returns `sources` as a list, as from a file.
- Python's named characters `\N{NAME}` are translated, so the currency and language classifications of Stata's `pyconvertu` convert completely; an input that PCRE cannot finish matching gives one warning per call instead of PCRE's warnings.

## Citing

If you use rconvertu in your work, please cite the version of the package you used (`packageVersion("rconvertu")`, `citation("rconvertu")`):

rconvertu, version 1.3.0: From/to Classification Converter [R package]. [https://github.com/econcz/rconvertu](https://github.com/econcz/rconvertu)

```bibtex
@manual{rconvertu,
  title   = {rconvertu: From/to Classification Converter},
  author  = {Bolotov, I.},
  note    = {R package version 1.3.0},
  url     = {https://github.com/econcz/rconvertu}
}
```

## Acknowledgments

The preparation of versions 1.2.0 and 1.3.0 — code changes, tests, and documentation — was assisted by Claude (Anthropic), an AI assistant.

OpenAI ChatGPT assisted with testing, cross-language comparisons, and documentation for version 1.2.2.

## License

MIT License — see the [LICENSE](LICENSE) file.
