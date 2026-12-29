#' From/to classification converter
#'
#' @description
#' Converts text into a target classification with a JSON mapping of regular
#' expressions: e.g., country names in English, French, Spanish, Russian,
#' Czech, Arabic, or Chinese and ISO 3166-1 alpha-2, alpha-3, or numeric
#' codes into one another. \code{cconv()} can also return the metadata
#' and the records of a classification and write a classification of your
#' own to a JSON file. \code{convertu()} is an alias of \code{cconv()}.
#'
#' Every input is matched in Unicode normalization form C (NFC) and without
#' leading or trailing whitespace; the first record whose regular expression
#' matches wins, and an input that matches nothing is returned unchanged.
#'
#' @details
#' \code{cconv()} converts each input string in four steps:
#' \enumerate{
#'   \item \strong{Clean copy.} The input is put into Unicode normalization
#'     form C (NFC) and stripped of leading and trailing whitespace: the
#'     characters Python's \code{str.strip()} removes (U+0009–U+000D,
#'     U+001C–U+0020, U+0085, U+00A0, U+1680, U+2000–U+200A, U+2028,
#'     U+2029, U+202F, U+205F, and U+3000). Decomposed accents (\code{e}
#'     followed by U+0301) and padding therefore give the same result as the
#'     composed, trimmed text.
#'   \item \strong{Patterns.} Every record with a non-empty \code{regex} and
#'     the field \code{to} is checked: Python's named characters
#'     \code{\\N{NAME}} are translated to \code{\\x{HHHH}}, and a pattern
#'     that PCRE cannot compile (or with a name it does not know) is
#'     skipped, as are a \code{null} or \code{NA} pattern and elements that
#'     are not named lists. The others are always matched by PCRE,
#'     \code{grepl(perl = TRUE, ignore.case = TRUE)}, with the prefix
#'     \code{(*UTF)(*UCP)} for UTF-8 and Unicode character properties.
#'     Without a multiline flag, \code{^} and \code{$} anchor the whole
#'     input. As in Python,
#'     a case-insensitive \code{i} matches \code{I}, \code{i}, \code{İ}
#'     and \code{ı}. Use \code{(?-i:İ)} to require the dotted capital.
#'     A word character (\code{\\w}) is a letter, a number, or an underscore.
#'     A combining dot (U+0307) left after NFC is not a word character.
#'   \item \strong{First match wins.} The records are tried in the order of
#'     the classification; the value of the field \code{to} of the first
#'     record whose pattern matches (a zero-width match counts) is returned
#'     as text (the input itself if that value is \code{null}). An input
#'     that PCRE cannot finish matching against a pattern (\emph{match limit
#'     exceeded}) is treated as not matching it, with one warning per call
#'     (see \emph{Warnings and troubleshooting}).
#'   \item \strong{Unmatched input.} An input that matches nothing is
#'     returned unchanged, not normalized or trimmed. \code{NA} stays
#'     \code{NA}, and an input that is not valid UTF-8 is never matched.
#' }
#'
#' Three properties matter most in practice:
#' \itemize{
#'   \item \strong{The order of the records matters.} The first matching
#'     record wins, so a broad pattern placed early takes the inputs of the
#'     records after it. In the bundled classification, every code and
#'     every name in the seven languages matches exactly one record, also
#'     decomposed and padded.
#'   \item \strong{Unmatched text passes through.} The output can mix
#'     converted values and unconverted inputs; compare it with the values
#'     of the field (e.g., from \code{dump = TRUE}) to find the inputs that
#'     were not converted.
#'   \item \strong{The patterns are Python \code{re} patterns} in every
#'     version: rconvertu and ConvertU.jl run them with PCRE, Stata's
#'     \code{cconv} with ICU, and mconvertu after a translation. A
#'     classification meant for all versions should use the portable subset
#'     described in the section \emph{The classification format}.
#' }
#'
#' \strong{The bundled classification}, \code{system.file("extdata",
#' "classification.json", package = "rconvertu")}, is the ISO 3166-1 list of
#' countries and territories (250 records), the same file as the default
#' classification of the Python, Julia, MATLAB, and Stata versions. Its
#' fields are:
#' \itemize{
#'   \item \code{iso2}, \code{iso3}: alpha-2 and alpha-3 codes, e.g.,
#'     \code{"AF"} and \code{"AFG"};
#'   \item \code{isoN}: numeric code, three digits as text, e.g.,
#'     \code{"004"}, empty for Kosovo;
#'   \item \code{name_en}, \code{name_fr}, \code{name_es}: English, French,
#'     and Spanish short names, e.g., \code{"Afghanistan"},
#'     \code{"Afghanistan (l')"}, and \code{"Afganistán"};
#'   \item \code{name_ru}, \code{name_cs}: Russian and Czech short names,
#'     e.g., \code{"Afghánistán"};
#'   \item \code{name_ar}, \code{name_zh}: Arabic and Chinese short names.
#'     For example, \code{cconv(to = "name_zh", text = "AF")}
#'     returns the Chinese name of Afghanistan\ifelse{latex}{.}{, \code{"阿富汗"}.}
#' }
#' The regular expressions take the three codes and the names in all seven
#' languages (with common variants such as \emph{Ivory Coast} or
#' \emph{Burma}); the four sources are returned by \code{info = TRUE}. Five
#' ancillary classifications are in the same folder: languages
#' (\code{iso0639-2_all.json}), currencies (\code{iso4217-2026_all.json}),
#' and country groups (\code{isogroups-un_m49.json},
#' \code{isogroups-imf_weo.json}, \code{isogroups-eu_ea.json}); read one
#' with \code{json_file = system.file("extdata", <name>, package = ...)}.
#'
#' Version 1.3.0 of \pkg{rconvertu} corresponds to version 1.3.0 of the
#' Python package \pkg{pyconvertu}, version 1.1.0 of the Julia package
#' \pkg{ConvertU.jl}, version 1.2.0 of the MATLAB package \pkg{mconvertu},
#' and Stata's \code{pyconvertu} 1.5.0 and \code{cconv} 1.2.0: all six share
#' the bundled classifications and give the same results on their codes and
#' names in seven languages.
#'
#' @param data list or \code{NULL}, default = \code{NULL}.
#'   A classification supplied directly, in the layout of a classification
#'   file (an unnamed list of records, one \code{metadata} entry, and one
#'   \code{sources} entry; see \emph{The classification format}) or as a
#'   named list with the elements \code{records}, \code{metadata}, and
#'   \code{sources}, which is converted to the layout of a file (a single
#'   string or a character vector in \code{sources} becomes an unnamed
#'   list). It is checked with the rules and messages of
#'   \code{\link{check_classification}}: a record of the named list cannot
#'   have a \code{metadata} or \code{sources} key, and elements that are not
#'   named lists (e.g., a string, a number, or \code{NULL}) are ignored.
#'   Without \code{json_file}, it is used for the conversion; with
#'   \code{json_file}, it is written to that file in the layout of a file,
#'   without the elements that are not named lists, and the file name is
#'   returned invisibly. Complex numbers and \code{NaN}, \code{Inf}, and
#'   \code{-Inf}, which are not JSON, cannot be written (\code{NA} is
#'   written as \code{null}).
#'
#' @param json_file character scalar or \code{NULL}, default = \code{NULL}.
#'   Path of a classification JSON file (a leading \code{~} is the home
#'   folder); the bundled \code{classification.json} if \code{NULL}. Read
#'   when \code{data} is not supplied (a file that contains \code{NaN},
#'   \code{Infinity}, or \code{-Infinity}, which are not JSON, is refused);
#'   written when it is.
#'
#' @param info logical scalar, default = \code{FALSE}.
#'   If \code{TRUE}, return the \code{metadata} and \code{sources} entries.
#'   No conversion. \code{TRUE}, \code{FALSE}, \code{1}, or \code{0}.
#'
#' @param dump logical scalar, default = \code{FALSE}.
#'   If \code{TRUE}, return the records (without the \code{metadata} and
#'   \code{sources} entries). No conversion. \code{TRUE}, \code{FALSE},
#'   \code{1}, or \code{0}.
#'
#' @param to character scalar.
#'   The field to return from the matched record, e.g., \code{"iso3"}; a
#'   non-empty string, required unless \code{info} or \code{dump} is
#'   \code{TRUE} or \code{data} is written to \code{json_file}. Records
#'   without this field are skipped; if no record has it, the text is
#'   returned unchanged.
#'
#' @param text character vector or a list of character scalars,
#'   default = \code{character()}.
#'   The text to convert. The result has the same length; \code{NULL} or an
#'   empty vector gives \code{character(0)}. A missing value (\code{NA}, or
#'   \code{NULL} in a list, as \code{jsonlite} reads a JSON \code{null}) is
#'   kept as \code{NA} at its position.
#'
#' @return
#' \itemize{
#'   \item With \code{info = TRUE} or \code{dump = TRUE}: a list of named
#'     lists, the \code{metadata} and \code{sources} entries or the records,
#'     as \code{jsonlite::read_json(..., simplifyVector = FALSE)} reads them,
#'     except that a key repeated in a record keeps its last value and an
#'     integer of 16 or more digits (a double cannot hold every integer
#'     beyond 2^53) is kept exactly, as text of class \code{"json"}
#'     (\pkg{jsonlite}'s class for JSON text). With \code{data}, they are
#'     the entries of \code{data} in the layout of a file, with
#'     \code{sources} as an unnamed list, as read from a file (e.g.,
#'     \code{list("src")} for \code{sources = "src"}).
#'   \item With \code{data} and \code{json_file}: the file name, invisibly.
#'   \item Otherwise: a character vector of the length of \code{text}. Each
#'     element is the value of the field \code{to} of the first matching
#'     record as text, or the input itself if no record matches or the value
#'     is \code{null} (\code{NA} for a missing input). A string is returned
#'     as is, a JSON number with the fewest significant digits that read
#'     back to it (\code{203} gives \code{"203"}, \code{1.2345678901234567}
#'     gives \code{"1.2345678901234567"}, and \code{9007199254740993}, beyond
#'     2^53, gives \code{"9007199254740993"}), and any other value with
#'     \code{as.character()} (\code{true} gives \code{"TRUE"}). An integer of
#'     16 or more digits is returned as its digits.
#' }
#' Invalid arguments and unusable files signal a \code{convertuError} (see
#' \emph{Warnings and troubleshooting}).
#'
#' @section The classification format:
#' A classification is a JSON array of records, each with a \code{regex}
#' and any other fields, followed by one \code{metadata} object
#' (descriptions of the fields) and one \code{sources} array. In R, it is a
#' list of named lists, as \code{jsonlite::read_json(..., simplifyVector =
#' FALSE)} reads such a file (a JSON object is a named list, an array an
#' unnamed list; \code{sources} may also be a character vector or a single
#' string):
#' \preformatted{
#' list(
#'   list(regex = "^(.*afgh.*|\\\\s*AFG\\\\s*|\\\\s*AF\\\\s*|\\\\s*004\\\\s*)$",
#'        iso2 = "AF", iso3 = "AFG", isoN = "004",
#'        name_en = "Afghanistan", name_fr = "Afghanistan (l')"),
#'   list(metadata = list(iso3    = "ISO 3166-1 alpha-3 code",
#'                        name_en = "English short name")),
#'   list(sources  = list("[https://www.iso.org/obp/ui/#search](ISO 3166-1)"))
#' )
#' }
#' \itemize{
#'   \item \strong{Records.} Only \code{regex} has a meaning; the other
#'     fields are the classifications to convert into. A record without the
#'     field \code{to} is skipped for that conversion.
#'   \item \strong{Metadata and sources.} Exactly one of each;
#'     \code{\link{check_classification}} checks the structure. As
#'     \code{data}, a named list with the elements \code{records},
#'     \code{metadata}, and \code{sources} is accepted too; its records
#'     cannot have a \code{metadata} or \code{sources} key, which would
#'     make them such entries in the layout of a file.
#'   \item \strong{Portable patterns.} For a file that works alike in all
#'     versions, write the characters themselves (a literal \code{é})
#'     rather than \code{\\xe9}, \code{\\u00e9}, or \code{\\N{...}} escapes
#'     (PCRE has no \code{\\u}), \code{[0-9]} rather than \code{\\d}, and a
#'     written-out class rather than \code{\\W} or \code{\\b}, as in the
#'     bundled files. Look-aheads such as \code{(?!...)} need no setting:
#'     \code{perl = TRUE} is always passed (PCRE2 in current versions of
#'     R). Bundled patterns stay within 2,045 bytes. Even this subset leaves
#'     differences: Unicode versions can differ on new letters and the engines
#'     on special case folds (ICU matches \code{ß} with \code{ss} and the
#'     ligature U+FB06 with \code{st}), so test unusual input in each version.
#'     Write \code{[iIİı]} to match all four forms even in versions where a
#'     case-insensitive \code{i} matches only the two ASCII letters.
#' }
#' A classification file must be UTF-8; \code{NaN} and \code{Infinity},
#' which are not JSON, are refused when reading and writing; and a key
#' repeated in a record keeps its last value, as in the other versions.
#' \code{cconv(data = ..., json_file = ...)} writes the file as Python's
#' \code{json.dump(..., ensure_ascii=False, indent=2)} does (UTF-8, no
#' final newline, \code{NULL} and \code{NA} as \code{null}, \code{sources}
#' always an array, and \code{/} not escaped), without the elements that
#' are not named lists, so the bundled files are reproduced byte for byte, and
#' the file can be read by every version. The writer escapes quotes and
#' backslashes itself, so a regular expression needs no extra escaping. A
#' double is written with the fewest significant digits (15, 16, or 17) that
#' read back to it, negative zero as \code{-0.0}, and an integer of 16 or
#' more digits read from a file as it was (e.g., \code{9007199254740993},
#' beyond 2^53); the spelling of a number can differ from Python's (e.g., R
#' reads \code{1.0} as \code{1} and writes it so). The text is complete
#' before anything is written, so a value that cannot be written (e.g., an
#' environment, a complex number, or \code{NaN}, \code{Inf}, or \code{-Inf})
#' signals an error first. The text then goes to a new temporary file in the
#' folder of the destination (\code{.<name>.<random>.tmp}), which is renamed
#' over the destination once it is complete: a symbolic link is written
#' through (the file it points to is replaced, and the link stays a link;
#' links are followed one at a time by their text, up to 40, without
#' resolving \code{..} first), a destination that ends in \code{/} or an
#' existing file that you cannot write (e.g., a read-only file) is refused,
#' and the new file keeps the permission bits of the file it replaces (not
#' its owner or other attributes). Any error or warning while writing (e.g.,
#' a full disk) signals an error, and the destination is left as it was (or
#' is not created), with no temporary file left. The folder must therefore
#' be writable. Only a device is written directly, without a temporary
#' file: an existing file in a folder whose real path is under \code{/dev}
#' or \code{/proc}, where links are no longer followed, e.g.,
#' \code{/dev/null}, \code{/dev/stdout} (also when it is redirected to a
#' file or a pipe), \code{/proc/self/fd/1}, or a link to one of them (on
#' Linux, also an ordinary file there, e.g., in \code{/dev/shm}). Any other
#' path, even one spelled \code{/dev/../...}, goes through the temporary
#' file (so does a named pipe elsewhere, which R cannot tell from a file),
#' and a destination that does not exist is never written directly.
#'
#' @section Warnings and troubleshooting:
#' An input that matches nothing is not an error and is returned unchanged,
#' and a record whose \code{regex} does not compile is skipped without
#' notice. \pkg{rconvertu} issues one warning of its own, at most once per
#' call:
#' \itemize{
#'   \item \strong{PCRE could not finish matching <n> input(s) against a
#'     pattern (match limit exceeded); they were treated as not matching
#'     it.} PCRE gave up on <n> inputs before it could tell whether a
#'     pattern matches them, typically a long input and a pattern with
#'     nested repetition (e.g., \code{strrep("a", 8000)} against the
#'     pattern \code{^(.*a.+s.moa*|.*s.moa.+a.*)$}); the call
#'     goes on, and such an input can still match a later record or is
#'     returned unchanged. Shorten the input or simplify the pattern. PCRE's
#'     own warnings (\emph{PCRE error ... for element ...}) are not shown.
#' }
#' Invalid inputs and unusable files signal a condition of class
#' \code{c("convertuError", "error", "condition")}, without a call (see
#' \code{\link{convertuError}}); catch it with
#' \code{tryCatch(..., convertuError = function(e) ...)}. Each item gives
#' the message and its cause and remedy.
#' \itemize{
#'   \item \strong{`data` must be a list / a named list `data` needs the
#'     elements `records`, `metadata`, and `sources`}. \code{data} is not a
#'     list (e.g., a string), or it is a named list without one of the three
#'     elements.
#'   \item \strong{exactly one `metadata` / exactly one `sources`}.
#'     \code{data} lacks the \code{metadata} or \code{sources} entry or has
#'     two of them.
#'   \item \strong{`metadata` must be a non-empty named list / `sources`
#'     must be a non-empty character vector}. An empty or mistyped entry,
#'     e.g., a JSON array as \code{metadata}, a JSON object as
#'     \code{sources}, or a source that is not a string.
#'   \item \strong{need at least one record / at least one record needs
#'     non-empty `regex`}. \code{data} has no records, or no record has a
#'     pattern.
#'   \item \strong{a record cannot have a `metadata` or `sources` key}. A
#'     record of a named list \code{data} has a \code{metadata} or
#'     \code{sources} key, which would make it a \code{metadata} or
#'     \code{sources} entry in the layout of a file; rename the field.
#'   \item \strong{Classification file not found: ...}. \code{json_file}
#'     does not exist or is a folder (the path is shown after the expansion
#'     of \code{~}).
#'   \item \strong{Unable to read ...: ...}. \code{json_file} exists but
#'     cannot be read (the message of the system follows, e.g.,
#'     \emph{Permission denied}).
#'   \item \strong{Invalid JSON in ...: ...}. \code{json_file} is not valid
#'     JSON, e.g., an empty or truncated file or a file that contains
#'     \code{NaN}, \code{Infinity}, or \code{-Infinity} (the message of
#'     \pkg{jsonlite} follows), or is not valid UTF-8 (\emph{Invalid JSON in
#'     ...: not valid UTF-8}, e.g., a file saved in Latin-1; save it as
#'     UTF-8).
#'   \item \strong{Invalid JSON in ...: R strings cannot hold NUL
#'     (\\u0000)}. A string of the file (a key or a value) holds the
#'     character NUL, escaped as \code{\\u0000} or as a raw byte; R strings
#'     cannot hold it, so the file cannot be read in R (an R-specific limit;
#'     the other versions read it).
#'   \item \strong{Mapping JSON must be a list of objects}. The file holds a
#'     JSON object or a single value (a string, a number, \code{true},
#'     \code{false}, or \code{null}) instead of an array.
#'   \item \strong{Unable to write to ...: ...}. With \code{data}, the file
#'     \code{json_file} cannot be written, e.g., its folder does not exist
#'     or is not writable, the file is read-only (\emph{Permission denied}),
#'     the path ends in \code{/} (\emph{Not a directory}), it is reached
#'     through more than 40 symbolic links (\emph{Too many levels of
#'     symbolic links}), or the disk is full (R's \emph{problem writing to
#'     connection}), or a value cannot be written as JSON, e.g., an
#'     environment, a string that is not valid UTF-8 (\emph{a string is not
#'     valid UTF-8}), a complex number (\emph{complex numbers are not valid
#'     JSON}), or \code{NaN}, \code{Inf}, or \code{-Inf} (\emph{NaN and
#'     Infinity are not valid JSON}; \code{NA} is written as \code{null});
#'     an existing file is then left unchanged, and no temporary file is
#'     left (a device, i.e., an existing file in a folder under
#'     \code{/dev} or \code{/proc}, e.g., \code{/dev/null} or
#'     \code{/dev/stdout}, is written directly).
#'   \item \strong{`info` must be TRUE or FALSE / `dump` must be TRUE or
#'     FALSE}. A flag that is not a single \code{TRUE}, \code{FALSE},
#'     \code{1}, or \code{0}, e.g., \code{NA} or \code{"yes"}.
#'   \item \strong{`to` must be a non-empty string}. \code{to} is missing,
#'     empty, \code{NA}, not a string, or longer than one string.
#'   \item \strong{`text` must be a character vector or a list of strings}.
#'     \code{text} is of another type, e.g., a number or a factor, or a list
#'     with an element that is not a single string or a missing value.
#' }
#'
#' @section Limitations:
#' \itemize{
#'   \item \strong{Patterns, not a dictionary.} The conversion is as good as
#'     the regular expressions: a misspelling or a variant they do not cover
#'     is returned unchanged, and an ambiguous name goes to the record that
#'     takes it (\emph{Korea} gives \code{KOR}, \emph{Congo} gives
#'     \code{COG}). There is no fuzzy matching and no transliteration
#'     (\emph{Chekhiya} is returned unchanged).
#'   \item \strong{Current countries only.} The bundled classification is
#'     the current ISO 3166-1 list. Names of former countries are returned
#'     unchanged (\emph{Czechoslovakia}, \emph{Yugoslavia}, \emph{USSR}) or
#'     matched to a current country where a pattern takes them (\emph{East
#'     Germany} gives \code{DEU}); check historical data before converting
#'     it.
#'   \item \strong{Seven languages.} Names are recognized in English, French,
#'     Spanish, Russian, Czech, Arabic, and Chinese; a name in another
#'     language is usually returned unchanged (\emph{Deutschland}).
#'   \item \strong{Normalization.} Only NFC and outer whitespace are
#'     normalized; inner whitespace, punctuation, and compatibility forms
#'     (e.g., full-width letters) are left to the patterns.
#'   \item \strong{Regular-expression dialects.} The same pattern can behave
#'     differently in Python's \code{re}, PCRE (R, Julia), ICU (Stata's
#'     \code{cconv}), and MATLAB's \code{regexp}, e.g., \code{\\b},
#'     \code{\\u} escapes, word characters, or special case folds; the
#'     portable subset of \emph{The classification format} avoids most of
#'     these differences. A backreference uses the case setting where it
#'     occurs. Thus \code{(i)\\1} matches \code{iİ}, but
#'     \code{(i)(?-i:\\1)} does not. NFC applies to the input, not the
#'     pattern. In an ASCII-only backreference, \code{A} and \code{a}
#'     compare equal under case-insensitive matching, but \code{é} and
#'     \code{É} do not. If a separate group requires exact case, PCRE may
#'     still fold non-ASCII letters in a capture that is not recognized as
#'     a single character. For example, an optional capture may be
#'     empty or one character. Prefer explicit alternatives when
#'     exact and ASCII-only groups must be combined.
#'   \item \strong{R strings.} A classification file whose strings hold NUL
#'     cannot be read in R (see \emph{Warnings and troubleshooting}).
#' }
#'
#' @seealso \code{\link{check_classification}},
#'   \code{\link{convertuError}}, \code{\link[jsonlite]{read_json}}
#'
#' @examples
#' # names and codes to ISO 3166-1 codes
#' text    <- c("Czechia", "Slovaquie", "DE", "004", "Kosovo", "Atlantis")
#' print(cconv(to = "iso3",    text = text))
#' print(cconv(to = "isoN",    text = text))
#' print(cconv(to = "name_en", text = text))
#'
#' # the names in the seven languages are output fields
#' text    <- c("Germany", "Chine", "United States of America")
#' print(cconv(to = "name_cs", text = text))
#' print(cconv(to = "name_ru", text = text))
#' print(cconv(to = "name_zh", text = text))
#' # Spanish, Russian, Czech, Chinese, and Arabic names as input (escapes)
#' ru      <- "\u041a\u0438\u0442\u0430\u0439"
#' zh      <- "\u6cd5\u56fd"
#' ar      <- "\u0645\u0635\u0631"
#' print(cconv(to = "iso3", text = c("Alemania", ru, "Japonsko", zh, ar)))
#'
#' # accents, padding, and unmatched text: a decomposed accent with padding
#' # (e + U+0301, a tab), composed and unaccented spellings, upper case, an
#' # unknown name, and an empty string
#' text    <- c("  Re\u0301union\t", "C\u00f4te d'Ivoire", "Cote d'Ivoire",
#'              "C\u00d4TE D'IVOIRE", "Atlantis", "")
#' print(cconv(to = "iso3", text = text))
#' print(cconv(to = "iso3", text = " Atlantis "))
#'
#' # metadata and records
#' info    <- cconv(info = TRUE)
#' print(names(info[[1]]$metadata))            # the described fields
#' print(length(info[[2]]$sources))            # the number of sources
#' records <- cconv(dump = TRUE)
#' print(length(records))
#'
#' # a classification of your own
#' regions <- list(
#'   list(regex = "^(.*czech.*|\\s*CZE?\\s*)$", iso3 = "CZE",
#'        region = "Europe"),
#'   list(regex = "^(.*afgh.*|\\s*AFG?\\s*)$",  iso3 = "AFG",
#'        region = "Asia"),
#'   list(metadata = list(iso3   = "ISO 3166-1 alpha-3 code",
#'                        region = "Continent")),
#'   list(sources  = list(
#'     "[https://unstats.un.org/unsd/methodology/m49/](UN M49)"))
#' )
#' print(cconv(data = regions, to = "region",
#'             text = c("Czechia", "AF", "Atlantis")))
#'
#' # distinguish the dotted capital before the general rule matches it
#' cities <- list(
#'   list(regex = "^(?-i:\u0130)stanbul$", label = "dotted"),
#'   list(regex = "^istanbul$", label = "other"),
#'   list(metadata = list(label = "Initial")),
#'   list(sources = list("Example"))
#' )
#' text <- c("\u0130stanbul", "Istanbul", "istanbul", "\u0131stanbul")
#' print(cconv(data = cities, to = "label", text = text))
#'
#' # writing and reading a classification file
#' f       <- file.path(tempdir(), "regions.json")
#' cconv(data = regions, json_file = f)
#' print(cconv(json_file = f, to = "region", text = c("CZE", "Afghanistan")))
#' unlink(f)
#'
#' @noMd
#' @export
cconv          <- function(data = NULL, json_file = NULL, info = FALSE,
                           dump = FALSE, to = NULL, text = character()) {
  info <- .flag(info, "info")                        # TRUE/FALSE or 1/0
  dump <- .flag(dump, "dump")

  # retrieve the metadata/sources and classification
  if (! is.null(data)) {                             # read from the argument
    # checked as by check_classification(); a named list (shape B) becomes
    # the layout of a file (shape A), which is also what is written
    data <- .validate(data)
    if (! is.null(json_file)) {
      return(.write.json(data, json_file))
    }
  } else {                                           # read from the file
    if (is.null(json_file)) {
      json_file <- system.file("extdata", "classification.json",
                               package = "rconvertu", mustWork = TRUE )
    }
    data <- .read.json(json_file)
  }
  metadata       <- Filter(function(d) .has(d, "metadata") ||
                                       .has(d, "sources"),  data)
  classification <- Filter(function(d) .is_object(d)       &&
                                       ! .has(d, "metadata") &&
                                       ! .has(d, "sources"),  data)

  # return metadata/sources or classification
  if (info) return(metadata      )
  if (dump) return(classification)

  # process arguments
  if (! is.character(to) || length(to) != 1L || is.na(to) || ! nzchar(to)) {
    stop(.error("`to` must be a non-empty string"))
  }
  if (length(text)     == 0) return(character())
  text <- .text(text)                                # NA kept
  t    <- .clean(text)

  # prepare patterns (\N{NAME} as \x{HHHH}; Unicode case and word rules
  # as in Python); skip empty, non-string, and invalid patterns. A key
  # repeated in a record keeps its last value.
  compiled <- list()
  for (d in classification) {                        # a record: a named list
    k <- names(d)
    i <- which(k == "regex")
    j <- which(k == to)
    if (! length(i) || ! length(j) || ! .is_regex(r <- d[[i[length(i)]]])) {
      next
    }
    p <- .pattern(r)
    if (! is.null(p)) compiled[[length(compiled) + 1L]] <- list(p, d[[max(j)]])
  }
  if (length(compiled) == 0) return(text)

  # convert compiled: match Unicode NFC (e + U+0301 as U+00E9) without outer
  # whitespace, as Stata's pyconvertu and cconv do, and keep the original
  # text for the unmatched case (NA stays NA); the first entry that matches
  # wins; an input that PCRE cannot finish matching against a pattern (match
  # limit exceeded) does not match it, with one warning per call
  result <- text
  todo   <- ! is.na(t)
  limit  <- rep(FALSE, length(t))
  for (d in compiled) {
    if (! any(todo)) break
    i   <- which(todo)
    p   <- d[[1L]]$pattern
    x   <- t[i]
    if (d[[1L]]$refs) {
      if (d[[1L]]$lower) x <- .map_scalars(x, 65:90, 97:122)
      x <- .recode(x)
    }
    hit <- .match(p, x, function(k) limit[i[k]] <<- TRUE)
    if (! any(hit)) next
    val <- d[[2L]]
    if (! is.null(val) && length(val) == 1L && ! is.na(val)) {
      result[i[hit]] <- .text_value(val)             # return converted text
    }                                                # or original text
    todo[i[hit]] <- FALSE
  }
  if (any(limit)) {
    warning(sprintf(paste("PCRE could not finish matching %d input(s)",
                          "against a pattern (match limit exceeded); they",
                          "were treated as not matching it."), sum(limit)),
            call. = FALSE)
  }
  if (length(text) == 1) result[1] else result
}

#' @rdname cconv
#' @export
convertu       <- cconv                                # alias
################################################################################
# Ancillary functions
################################################################################
# `info` and `dump`: TRUE, FALSE, 1, or 0 as a logical scalar; anything else
# (NA, a string, a vector) signals a convertuError
.flag <- function(x, name) {
  if ((is.logical(x) || is.numeric(x)) && length(x) == 1L && ! is.na(x) &&
      x %in% c(0, 1)) {
    return(isTRUE(x == 1))
  }
  stop(.error(sprintf("`%s` must be TRUE or FALSE", name)))
}

# `text`: a character vector (NA kept), a logical vector of NA only, or a
# list of single strings, NA, or NULL (a JSON null) as a character vector;
# a missing value is NA_character_ at its position
.text <- function(text) {
  na <- function(z) is.null(z) || (is.atomic(z) && length(z) == 1L &&
                                   (is.character(z) || is.logical(z)) &&
                                   is.na(z))
  if (is.character(text)) {
    return(as.character(text))
  }
  if (is.logical(text) && all(is.na(text))) {
    return(rep(NA_character_, length(text)))
  }
  if (is.list(text) && all(vapply(text, function(z) {
    na(z) || (is.character(z) && length(z) == 1L)
  }, logical(1)))) {
    return(vapply(text, function(z) if (na(z)) NA_character_ else z,
                  character(1), USE.NAMES = FALSE))
  }
  stop(.error("`text` must be a character vector or a list of strings"))
}

# Read a classification file: checks in the order of the other versions
# (not found, unreadable, invalid JSON, not an array); R's warning
# "cannot open file" is not shown: its system message is part of the error.
# The text must be valid UTF-8 and free of NUL (raw or escaped as \u0000,
# which R strings cannot hold); integers of 16 or more digits are read
# exactly, and a key repeated in an object keeps its last value (see
# .from_json()); the JSON parser is jsonlite's (its messages follow "Invalid
# JSON in <path>: ")
.read.json <- function(json_file) {
  path <- path.expand(json_file)
  if (! file.exists(path) || dir.exists(path)) {
    stop(.error(sprintf("Classification file not found: %s", path)))
  }
  bytes <- .io(readBin(path, "raw", file.size(path)), "Unable to read %s: %s",
               path)
  bad   <- function(why) {
    stop(.error(sprintf("Invalid JSON in %s: %s", path, why)))
  }
  nul   <- bytes == as.raw(0L)
  json  <- rawToChar(if (any(nul)) bytes[! nul] else bytes)
  Encoding(json) <- "UTF-8"
  if (! validUTF8(json)) bad("not valid UTF-8")
  esc   <- "(?<!\\\\)(?:\\\\\\\\)*\\\\u0000"       # not itself escaped
  if (any(nul) || (grepl("\\u0000", json, fixed = TRUE) &&
                   grepl(esc, json, perl = TRUE))) {
    bad("R strings cannot hold NUL (\\u0000)")
  }
  data  <- tryCatch(.from_json(json), error = function(e) {
    bad(sub("\\s+$", "", conditionMessage(e)))
  })
  if (! .is_array(data)) {                           # an object, a string, a
    stop(.error("Mapping JSON must be a list of objects"))  # number, null
  }
  data
}

# Parse JSON text as jsonlite::parse_json(..., simplifyVector = FALSE) does,
# except that an integer of 16 or more digits (beyond 2^53, a double cannot
# hold every integer) is its text, of class "json" (jsonlite's class for JSON
# text), so it is converted and written back exactly, and that a key
# repeated in an object keeps its last value at the place of its first (as
# Python's json.load() does)
.from_json <- function(json) {
  x   <- jsonlite::parse_json(json, simplifyVector = FALSE)
  big <- NULL
  if (grepl("[0-9]{16}", json, perl = TRUE)) {
    # the numbers of the text in its order, which is that of the walk below
    tok <- regmatches(json, gregexpr(paste0(
      '(?s)"(?:[^"\\\\]++|\\\\.)*+"|',                # a string (skipped) or
      "-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?"),  # a number
      json, perl = TRUE))[[1L]]
    tok <- tok[! startsWith(tok, "\"")]
    if (any(b <- grepl("^-?[0-9]{16,}$", tok))) big <- ifelse(b, tok, NA)
  }
  .tidy(x, big)
}

# The walk of .from_json(): numbers are replaced by the texts `big` (in
# their order; NA keeps a number), and a repeated key keeps its last value
.tidy <- function(x, big = NULL) {
  n    <- 0L
  walk <- function(x) {
    if (! is.list(x)) {
      if (! is.null(big) && is.numeric(x)) {
        n <<- n + 1L
        if (! is.na(big[n])) x <- structure(big[n], class = "json")
      }
      return(x)
    }
    if (! is.null(big)) {
      if (length(x)) x[] <- lapply(x, walk)
    } else if (any(sub <- vapply(x, is.list, NA))) {
      x[sub] <- lapply(x[sub], walk)
    }
    k <- names(x)
    if (! is.null(k) && anyDuplicated(k)) {
      u <- unique(k)
      x <- x[vapply(u, function(m) max(which(k == m)), 1L)]
      names(x) <- u
    }
    x
  }
  walk(x)
}

# Evaluate a file operation; on an error, signal a convertuError with `fmt`,
# the path, and the system message of R's warning "cannot open file '...':
# <message>" (or of the error), and do not show the warning
.io <- function(expr, fmt, path) {
  w <- NULL
  tryCatch(withCallingHandlers(expr, warning = function(x) {
    w <<- conditionMessage(x)
    invokeRestart("muffleWarning")
  }), error = function(e) {
    msg <- if (is.null(w)) conditionMessage(e) else
           sub("^cannot open file '.*': ", "", w)
    stop(.error(sprintf(fmt, path, msg)))
  })
}

# Code points removed from both ends of an input before matching: the
# characters Python's str.strip() removes (str.isspace()), as in Stata's
# pyconvertu and cconv: U+0009-U+000D, U+001C-U+0020, U+0085, U+00A0, U+1680,
# U+2000-U+200A, U+2028, U+2029, U+202F, U+205F, and U+3000
.space <- c(0x09:0x0d, 0x1c:0x20, 0x85, 0xa0, 0x1680, 0x2000:0x200a,
            0x2028, 0x2029, 0x202f, 0x205f, 0x3000)

# The copy of the input that is matched: Unicode NFC (e + U+0301 as U+00E9)
# without outer whitespace; invalid UTF-8 is returned as NA (never matched)
.clean <- function(s) {
  s  <- enc2utf8(s)
  ok <- !is.na(s) & utf8::utf8_valid(s)
  t  <- rep(NA_character_, length(s))
  t[ok] <- vapply(utf8::utf8_normalize(s[ok]), function(z) {
    cp <- utf8ToInt(z)
    i  <- which(! cp %in% .space)
    if (length(i) == 0L) "" else intToUtf8(cp[i[1L]:i[length(i)]])
  }, character(1), USE.NAMES = FALSE)
  enc2utf8(t)
}

# Compile the same pattern for a single value and for any batch containing
# it. Both translated names and case folds can require UTF mode.
.pattern <- function(regex) {
  p <- .named(.comments(regex))
  if (is.null(p)) return(NULL)
  # Check before expanding i: the closing bracket in the expansion must
  # not turn an invalid pattern such as "[i" into a valid character class.
  prefix <- "(*UTF)(*UCP)"
  orig   <- paste0(prefix, p)
  if (! .compiles(orig)) return(NULL)
  tokens <- gregexpr(.token, p, perl = TRUE)
  tok <- regmatches(p, tokens)[[1L]]
  refs <- any(grepl(.reference, tok, perl = TRUE))
  # When the whole rule ignores case, an ASCII reference is an exact
  # comparison on a copy with just A-Z lowered. This works for variable
  # lengths too. Preserve the case of the input if any scope needs it.
  lower <- refs && any(grepl("^\\(\\?[imsx]*a", tok)) &&
    ! any(grepl("^\\(\\?[a-zA-Z]*-[a-zA-Z]*i", tok))
  folded <- paste0(prefix, .translate(p, tokens, tok, refs, lower))
  if (! identical(folded, orig) && ! .compiles(folded)) {
    return(list(pattern = orig, refs = FALSE))
  }
  list(pattern = folded, refs = refs, lower = lower)
}

.compiles <- function(p) {
  tryCatch(suppressWarnings({
    grepl(p, "", perl = TRUE, ignore.case = TRUE)
    TRUE
  }), error = function(e) FALSE)
}

# Python's \w is a letter, a number, or _. PCRE 10.43 and later also count
# nonspacing marks (e.g., the dot in i + U+0307) and other connectors.
# A boundary is a word character on exactly one side of the current point.
.word   <- "[\\p{L}\\p{N}_]"
.other  <- "[^\\p{L}\\p{N}_]"
.edge   <- paste0("(?(?<=", .word, ")(?!", .word, ")|(?=", .word, "))")
.all_i  <- "[Ii\u0130\u0131]"

# A numbered reference has at most two digits. \101 is the letter A,
# even in an ASCII scope that also contains a real reference.
.reference <- r"(^(?:\\[1-9][0-9]?$|\(\?P=))"

# Take classes, escapes and group headers whole. In particular, an escaped
# hash, a hash in a class and the hash in (?#...) do not start a line comment.
# Use the same Unicode word syntax for group names as for compilation.
# Otherwise the tokenizer can mistake a name such as σ for a literal.
.token <- paste0("(*UCP)",
  r"((?s)\[\^?\]?(?:\\.|\[:[^]:]+:\]|[^]\\])*\]|)",
  r"(\\(?:Q.*?(?:\\E|$)|[pPgkN]\{[^}]*\}|[gk]<[^>]*>|)",
  r"(x(?:\{[[:xdigit:]]+\}|[[:xdigit:]]{2})|[0-7]{3}|[1-9][0-9]|.)|)",
  r"(\(\?(?:#(?:\\.|[^\\)])*\)|P=[^)]*\)|P?<\w+>|'\w+'|\(\w+\)|)",
  r"([a-zA-Z-]+[:)])|[()#IiKkSs]|[^\x00-\x7f])")

# In verbose mode discard comments before reading names or case flags.
# Resume scanning at the newline: a stray [ in the comment must not take
# a closing bracket from the next line.
.comments <- function(p) {
  if (! grepl("#", p, fixed = TRUE)) return(p)
  verbose <- FALSE
  out <- ""
  repeat {
    m <- regexpr(.token, p, perl = TRUE)
    if (m < 0L) return(paste0(out, p))
    x <- regmatches(p, m)
    out <- paste0(out, substr(p, 1L, m - 1L))
    p <- substring(p, m + attr(m, "match.length"))
    if (startsWith(x, "(?#")) {
      x <- "(?#)"                # leave a separator, not names or flags
    } else if (x == "#" && verbose[1L]) {
      p <- sub(r"((?s)^(?:\\.|[^\\\n])*)", "", p, perl = TRUE)
      next
    }
    if (startsWith(x, "(")) {
      if (! endsWith(x, ")") || startsWith(x, "(?(")) {
        verbose <- c(verbose[1L], verbose)
      }
      if (grepl("^\\(\\?[a-zA-Z-]*x[a-zA-Z-]*[:)]$", x)) {
        verbose[1L] <- ! grepl("-.*x", x)
      }
    } else if (x == ")" && length(verbose) > 1L) {
      verbose <- verbose[-1L]
    }
    out <- paste0(out, x)
  }
}

# Python's re.I treats I, i, U+0130 and U+0131 as one set. Expand the
# pattern rather than folding the input: a negated class must exclude all
# four forms, and (?-i:...) must still see the original spelling.
.translate <- function(p, m, tok, refs, lower) {
  # In an ASCII scope PCRE supplies the word classes and boundaries.
  fold  <- TRUE
  ascii <- FALSE
  # For one-character captures, compare non-ASCII letters exactly in
  # ASCII mode. PCRE's r only separates ASCII from non-ASCII.
  one <- if (refs && !lower) .unit_refs(p) else character()
  for (k in seq_along(tok)) {
    x <- tok[k]
    if (lower && ascii[1L] && grepl(.reference, x, perl = TRUE)) {
      tok[k] <- paste0("(?-i:", x, ")")
    } else if (refs && ascii[1L] && x %in% one) {
      tok[k] <- paste0("(?:(?=[\\x00-\\x7f])", x, "|(?-i:", x, "))")
    } else if (startsWith(x, "(")) {
      if (! endsWith(x, ")") || startsWith(x, "(?(")) {
        fold <- c(fold[1L], fold)
        ascii <- c(ascii[1L], ascii)
      }
      if (grepl("^\\(\\?[a-zA-Z-]+[:)]$", x)) {
        if (grepl("-.*i", x)) fold[1L] <- FALSE else
        if (grepl("i", x))    fold[1L] <- TRUE
        if (grepl("a", x)) {
          ascii[1L] <- ! grepl("-.*a", x)
          # PCRE's r also prevents, e.g., long s matching ASCII [a-z].
          if (grepl("^\\(\\?[imsx]*a[imsx]*(-[imsx]+)?[:)]$", x)) {
            tok[k] <- sub("a", "ar", x, fixed = TRUE)
          }
        }
      }
    } else if (x == ")") {
      fold <- fold[-1L]
      ascii <- ascii[-1L]
      if (! length(fold)) return(p)                  # unbalanced pattern
    } else if ((refs || ascii[1L]) &&
               (x %in% c("s", "S", "i", "I", "k", "K") ||
                startsWith(x, "[") || grepl(.atom, x, perl = TRUE))) {
      # NFC applies only to subjects. Even a bare literal can be a
      # destination of the matching alphabet, so guard it like a class.
      if (ascii[1L] && fold[1L]) {
        # Keep the exact branch off ASCII letters even for negated sets.
        x <- paste0("(?:(?=[\\x00-\\x7f])", x,
                    "|(?![\\x00-\\x7f])(?-i:", x, "))")
      } else if (! ascii[1L]) {
        x <- .fold_class(x, fold[1L])
      }
      tok[k] <- if (refs) .ref_class(x, fold[1L], ascii[1L]) else x
    } else if (x == "\\B") {
      # Python 3.12 requires text on at least one side of a nonboundary.
      edge <- if (ascii[1L]) "\\b" else .edge
      tok[k] <- paste0("(?!\\A\\z)(?!", edge, ")")
    } else if (ascii[1L]) {
      next
    } else if (startsWith(x, "[")) {
      tok[k] <- .fold_class(x, fold[1L])
    } else if (fold[1L] && x %in% c("I", "i", "\u0130", "\u0131")) {
      tok[k] <- .all_i
    } else if (fold[1L] && grepl("^\\\\(x|[01][0-7]{2})", x)) {
      tok[k] <- .fold_class(x, TRUE)
    } else {
      tok[k] <- switch(x, "\\w" = .word, "\\W" = .other, "\\b" = .edge, x)
    }
  }
  regmatches(p, m) <- list(tok)
  p
}

.atom <- r"(^\\(?:x|[0-7]{3})|[^\x00-\x7f])"

# Complete the translation lexer with structural group headers, repeats
# and ordinary characters. Only the width pass needs every literal.
.width_token <- paste0("(*UCP)(?s)",
  r"(\(\?(?:[>=!:]|<[=!])|(?:\{(?:[0-9]+(?:,[0-9]*)?|,[0-9]*)\}|[*+?])[?+]?|)",
  substring(.token, nchar("(*UCP)(?s)") + 1L), "|.")

# A frame keeps the sum before the last atom, the atom a repeat can
# modify, and a common width for earlier alternatives. 2 means either
# unknown or at least two. Never infer a unit from an unequal branch.
.unit_refs <- function(p) {
  tokens <- regmatches(p, gregexpr(.width_token, p, perl = TRUE))[[1L]]
  size <- length(tokens) + 1L
  head <- last <- id <- integer(size)
  alt <- rep.int(-1L, size)
  verbose <- assertion <- logical(size)
  label <- character(size)
  known <- list()
  d <- 1L
  n <- 0L
  for (x in tokens) {
    if (verbose[d] && x %in% c(" ", "\t", "\n", "\r", "\f", "\v")) next
    if (startsWith(x, "(?#")) next
    if (x == "|") {
      a <- min(2L, head[d] + last[d])
      alt[d] <- if (alt[d] < 0L || alt[d] == a) a else 2L
      head[d] <- last[d] <- 0L
      next
    }
    if (grepl(.reference, x, perl = TRUE)) {
      a <- known[[x]]
      if (is.null(a)) a <- 2L
    } else if (startsWith(x, "(")) {
      if (!endsWith(x, ")") || startsWith(x, "(?(")) {
        d <- d + 1L
        head[d] <- last[d] <- id[d] <- 0L
        alt[d] <- -1L
        verbose[d] <- verbose[d - 1L]
        assertion[d] <- x %in% c("(?=", "(?!", "(?<=", "(?<!")
        if (x == "(" || startsWith(x, "(?P<")) {
          n <- n + 1L
          id[d] <- n
          label[d] <- if (x == "(") "" else substr(x, 5L, nchar(x) - 1L)
        }
      }
      if (grepl("^\\(\\?[a-zA-Z-]*x[a-zA-Z-]*[:)]$", x))
        verbose[d] <- !grepl("-.*x", x)
      next
    } else if (x == ")") {
      if (d == 1L) return(character())
      a <- min(2L, head[d] + last[d])
      if (alt[d] >= 0L && alt[d] != a) a <- 2L
      if (assertion[d]) a <- 0L
      if (id[d] > 0L) {
        known[[paste0("\\", id[d])]] <- a
        if (nzchar(label[d])) known[[paste0("(?P=", label[d], ")")]] <- a
      }
      d <- d - 1L
    } else if (grepl(r"(^([?*+]|\{[0-9,]+\}))", x, perl = TRUE)) {
      if (grepl(r"(^\{(?:0+|0*,0+)\})", x, perl = TRUE)) {
        last[d] <- 0L
      } else if (last[d] != 0L &&
                 !grepl(r"(^\{0*1(?:,0*1)?\})", x, perl = TRUE)) {
        last[d] <- 2L
      }
      next
    } else {
      a <- if (x %in% c("^", "$", "\\A", "\\b", "\\B", "\\Z")) 0L else 1L
    }
    head[d] <- min(2L, head[d] + last[d])
    last[d] <- a
  }
  names(known)[vapply(known, identical, logical(1L), 1L)]
}

# A Python backreference equates I, i and U+0130, not U+0131. PCRE has
# that three-way relationship for K, k and the Kelvin sign. Swap the two
# alphabets on a matching copy. Keep letters with distinct simple lowercase
# forms (long s, final sigma, micro sign, etc.) distinct in references.
# Use NFC-excluded letters for letters, including the long-s-t ligature.
# U+0345 needs a nonword mark (U+0340), not a letter, to preserve \b.
# The engine can then use the flags at each reference, including exact
# spelling and ASCII-only folding, even when the capture used other flags.
.variants <- c(383, 962, 181, 976, 977, 981, 982, 1008, 1009, 1013,
               7296:7304, 7835, 0xfb05)
.from <- paste0("Ii\u0130Kk\u0345", intToUtf8(.variants))
.into <- paste0("Kk\u212aIi\u0340", intToUtf8(0xf900 + seq_along(.variants)))
# chartr uses the system wide-character conversion, which can reject
# U+FFFE and U+FFFF even in valid UTF-8. Work with Unicode scalars only.
.map_scalars <- function(x, from, into) {
  vapply(x, function(s) {
    if (is.na(s)) return(s)
    u <- utf8ToInt(s)
    j <- match(u, from, nomatch = 0L)
    if (!any(j > 0L)) return(s)
    u[j > 0L] <- into[j]
    intToUtf8(u)
  }, character(1L), USE.NAMES = FALSE)
}
.recode <- function(x) .map_scalars(x, utf8ToInt(.from), utf8ToInt(.into))

# Preserve class membership, including ranges, without moving endpoints.
.ref_class <- function(x, fold, ascii) {
  letters <- strsplit(.from, "", fixed = TRUE)[[1L]]
  flags <- if (ascii) "(?ar)" else ""
  hits <- grepl(paste0("(*UTF)(*UCP)", flags, x), letters,
                perl = TRUE, ignore.case = fold)
  other <- paste0("(?!(?-i:[", .into, "]))", x)
  if (! any(hits)) return(paste0("(?:", other, ")"))
  include <- paste0(.recode(letters[hits]), collapse = "")
  paste0("(?:(?-i:[", include, "])|", other, ")")
}

# A class or an escaped code point. Ask PCRE about ranges and escapes
# rather than parsing their endpoints. Only a class that separates the
# four forms of i needs extending, or restricting if negated.
.fold_class <- function(x, fold) {
  neg <- startsWith(x, "[^")
  if (startsWith(x, "[") && grepl("\\\\[wW]", x)) {
    m <- gregexpr("\\\\.", x, perl = TRUE)
    e <- regmatches(x, m)[[1L]]
    e[e == "\\w"] <- "\\p{L}\\p{N}_"
    regmatches(x, m) <- list(e)
    # PCRE's \W is a subset of Python's. Keep the original class intact
    # (a hyphen or closing bracket can depend on its position).
    if ("\\W" %in% e) {
      x <- if (neg) paste0("(?:(?=", .word, ")", x, ")") else
                    paste0("(?>", .other, "|", x, ")")
    }
  }
  if (! fold) return(x)
  probe <- paste0("(*UTF)(*UCP)", x)
  forms <- c("I", "i", "\u0130", "\u0131")
  hit   <- tryCatch(suppressWarnings(grepl(probe, forms, perl = TRUE,
                                            ignore.case = TRUE)),
                    error = function(e) FALSE)
  if (! any(hit) || all(hit)) return(x)
  if (neg) paste0("(?:(?!", .all_i, ")", x, ")") else
           paste0("(?>", .all_i, "|", x, ")")
}

# Python's named character \N{NAME} as \x{HHHH}, with the table of mconvertu
# (inst/extdata/unicode_names.txt: Latin, Greek, and Cyrillic letters,
# punctuation, and currency and letterlike symbols of Unicode 16.0.0), the
# name matched case-insensitively after trimming; an escaped backslash is
# skipped (\\N{...} is a backslash and the text N{...}); \N without {NAME}
# or an unknown name makes the pattern invalid (NULL), as in Python
.named <- function(p) {
  if (! grepl("\\N", p, fixed = TRUE)) return(p)
  m   <- gregexpr("(?s)\\\\(?:N(?:\\{[^}]*\\})?|.)", p, perl = TRUE)
  tok <- regmatches(p, m)[[1L]]
  n   <- startsWith(tok, "\\N")
  if (! any(n)) return(p)
  if (! all(endsWith(tok[n], "}"))) return(NULL)
  # Unicode names use ASCII, even in a locale that uppercases i to U+0130.
  key <- trimws(substr(tok[n], 4L, nchar(tok[n]) - 1L))
  cp  <- .names()[chartr("abcdefghijklmnopqrstuvwxyz",
                         "ABCDEFGHIJKLMNOPQRSTUVWXYZ", key)]
  if (anyNA(cp)) return(NULL)
  tok[n] <- sprintf("\\x{%X}", cp)
  regmatches(p, m) <- list(tok)
  p
}

# The table of character names (upper case) and code points, read once
.names <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      l   <- readLines(system.file("extdata", "unicode_names.txt",
                                   package = "rconvertu", mustWork = TRUE),
                       encoding = "UTF-8", warn = FALSE)
      l   <- l[grepl("^[0-9A-F]+\t", l)]
      k   <- regexpr("\t", l, fixed = TRUE)
      v   <- strtoi(substr(l, 1L, k - 1L), 16L)
      names(v) <- toupper(substr(l, k + 1L, nchar(l)))
      tab <<- v
    }
    tab
  }
})

# Match the inputs `x` against the pattern `p`; PCRE's warning for an input
# that it cannot finish matching (e.g., "match limit exceeded" for element
# k) is not shown: fail(k) is called, and the input does not match
.match <- function(p, x, fail) {
  withCallingHandlers(grepl(p, x, perl = TRUE, ignore.case = TRUE),
                      warning = function(w) {
    m <- conditionMessage(w)
    if (grepl("PCRE", m, fixed = TRUE)) {
      k <- regmatches(m, gregexpr("[0-9]+", m))[[1L]]
      if (length(k)) fail(as.integer(k[length(k)]))
      invokeRestart("muffleWarning")
    }
  })
}

# A field value as text: a double with the digits of .num(), any other value
# with as.character() (e.g., TRUE as "TRUE", an integer of 16 or more digits
# read from a file as its digits)
.text_value <- function(v) {
  if (is.double(v) && ! is.object(v) && is.finite(v)) .num(v) else
    as.character(v)
}

# Doubles as JSON numbers with the fewest significant digits (15, 16, or 17)
# that read back to the same double, e.g., 1.2345678901234567 and 1e-09;
# negative zero as -0.0 (-0 reads back as the integer 0); NA otherwise
.num <- function(x) {
  s <- sprintf("%.15g", x)
  for (d in 16:17) {
    i <- which(is.finite(x))
    i <- i[jsonlite::parse_json(sprintf("[%s]", paste(s[i], collapse = ",")),
                                simplifyVector = TRUE) != x[i]]
    if (! length(i)) break
    s[i] <- sprintf(paste0("%.", d, "g"), x[i])
  }
  s[which(x == 0 & 1 / x < 0)] <- "-0.0"
  s[! is.finite(x)] <- NA_character_
  s
}

# Strings as JSON strings, as Python's json.dumps(..., ensure_ascii=False):
# a quote, a backslash, and U+0001-U+001F escaped (\b, \t, \n, \f, \r, or
# six characters such as \u001c), the rest (including /) as is; NA as NA
.str <- function(s) {
  s <- enc2utf8(as.character(s))
  if (! all(validUTF8(s[! is.na(s)]))) stop("a string is not valid UTF-8")
  i <- which(grepl("[\\x01-\\x1f\"\\\\]", s, perl = TRUE))
  if (length(i)) {
    x <- gsub("\\", "\\\\", s[i], fixed = TRUE)
    x <- gsub("\"", "\\\"", x,    fixed = TRUE)
    for (k in 1:31) {
      e <- switch(as.character(k), "8" = "\\b", "9" = "\\t", "10" = "\\n",
                  "12" = "\\f", "13" = "\\r", sprintf("\\u%04x", k))
      x <- gsub(intToUtf8(k), e, x, fixed = TRUE)
    }
    s[i] <- x
  }
  ifelse(is.na(s), NA_character_, paste0("\"", s, "\""))
}

# TRUE if `x` holds NaN, Inf, or -Inf (not NA) at any depth, e.g., in a
# list, a vector, a matrix, or a data frame
.nonfinite <- function(x) {
  if (is.list(x)) {
    for (v in x) if (.nonfinite(v)) return(TRUE)
    return(FALSE)
  }
  is.double(x) && any(is.nan(x) | is.infinite(x))
}

# TRUE if `x` holds a complex number (also NaN or NA as a complex) at any
# depth, e.g., in a list, a vector, a matrix, or a data frame
.complex <- function(x) {
  if (is.list(x)) {
    for (v in x) if (.complex(v)) return(TRUE)
    return(FALSE)
  }
  is.complex(x)
}

# JSON text of `x` as Python's json.dumps(x, ensure_ascii=False, indent=2)
# writes it: a named list is an object and another list an array; a vector
# of length one is a value and another vector an array; NULL and NA are
# null; a big integer of class "json" is written as is; other objects (e.g.,
# a date) as jsonlite::toJSON() writes them, and a value that it cannot
# write (e.g., an environment) signals its error
.json <- function(x, ind = "") {
  if (is.null(x)) return("null")
  if (inherits(x, "json")) {
    s <- as.character(x)
    if (length(s) == 1L && grepl(paste0("^-?(0|[1-9][0-9]*)(\\.[0-9]+)?",
                                        "([eE][+-]?[0-9]+)?$"), s)) return(s)
    return(.json(.from_json(paste(s, collapse = "")), ind))
  }
  if (is.factor(x)) x <- as.character(x)
  if (is.object(x) || ! is.null(dim(x)) ||
      ! (is.list(x) || is.logical(x) || is.numeric(x) || is.character(x))) {
    return(.json(.from_json(jsonlite::toJSON(x, auto_unbox = TRUE,
                                             digits = NA, null = "null",
                                             na = "null")), ind))
  }
  in2 <- paste0(ind, "  ")
  arr <- function(v, o, c) {
    if (! length(v)) return(paste0(o, c))
    paste0(o, "\n", in2, paste(v, collapse = paste0(",\n", in2)), "\n", ind,
           c)
  }
  if (is.list(x)) {
    v <- vapply(x, .json, "", in2, USE.NAMES = FALSE)
    if (! .is_object(x)) return(arr(v, "[", "]"))
    return(arr(if (length(v)) paste0(.str(names(x)), ": ", v), "{", "}"))
  }
  s <- if (is.character(x)) .str(x) else if (is.double(x)) .num(x) else
       if (is.logical(x)) ifelse(x, "true", "false") else as.character(x)
  s[is.na(s)] <- "null"
  if (length(s) == 1L) s else arr(s, "[", "]")
}

# Write data (the layout of a file) as Python's json.dump(data, f,
# ensure_ascii=False, indent=2) does (see .json()): UTF-8, no final newline;
# only the elements that are objects (named lists: the records and the
# `metadata` and `sources` entries) are written, and `sources` is always an
# array. Complex numbers and NaN, Inf, and -Inf, which are not JSON, signal
# an error (the complex message first; NA is null). The text is complete
# before anything is written, and .write.file() replaces the file only when
# all of it was written, so a failure leaves an existing file as it was
.write.json <- function(data, json_file) {
  path <- path.expand(json_file)
  data <- lapply(Filter(.is_object, data), function(d) {
    for (k in which(names(d) == "sources")) {
      s <- d[[k]]
      if (! is.null(s)) d[[k]] <- as.list(unlist(s, use.names = FALSE))
    }
    d
  })
  json <- tryCatch({
    if (.complex(data))   stop("complex numbers are not valid JSON")
    if (.nonfinite(data)) stop("NaN and Infinity are not valid JSON")
    .json(data)
  }, error = function(e) {
    stop(.error(sprintf("Unable to write to %s: %s", path,
                        sub("\\s+$", "", conditionMessage(e)))))
  })
  .write.file(path, charToRaw(json))
  invisible(json_file)
}

# Write `bytes` to the file `path` safely, as the other versions do:
# 1. a symbolic link is followed (.link_target()), so the file it points to
#    is written and the link stays a link;
# 2. a folder is refused, and so is a destination that ends in "/" (the
#    reason is the system's, e.g., "Not a directory"; nothing is created)
#    and an existing destination that the user cannot write (e.g., mode
#    444), since renaming over it would bypass its permissions;
# 3. the bytes go to a new temporary file ".<name>.<random>.tmp" in the
#    folder of the destination (.tmpname(); created exclusively, mode "wxb",
#    so a file of that name is never opened; <name> is cut to 50
#    characters), which first gets the permission bits of an existing
#    destination (Sys.chmod(); not the owner, group, ACLs, or extended
#    attributes) and is then written, flushed, and closed;
# 4. it is renamed over the destination (file.rename()).
# On Unix-alikes, a device, which cannot be replaced, is written directly
# (no temporary file, no rename): .link_target() stops following links at
# an existing file whose folder has a real path under /dev or /proc
# (.devfolder()), e.g., /dev/null, /dev/stdout, or /proc/self/fd/1, and
# that path is opened. There, a link is not what its text says: on Linux,
# /proc/self/fd/1 is "pipe:[N]" (no such file) or the real path of the file
# that the standard output is redirected to, which a rename would replace
# while the shell keeps writing to the old file; on macOS, /dev/fd/1 is no
# link at all but a regular file to stat(). The spelling of the path does
# not count, so "/dev/../tmp/x.json" (folder "/dev/..", i.e., "/") is an
# ordinary file, and a destination that does not exist is never written
# directly. A named pipe outside these folders is not recognized (R cannot
# tell its type) and is replaced like a file. Any error or warning in
# these steps (e.g., R's warning "problem writing to connection" for a full
# disk or a file-size limit, or a status other than 0 from close()) signals
# "Unable to write to <path>: <reason>"; the destination is then as it was
# (or absent), and the temporary file is removed. .devfolder(), .tmpname(),
# .put(), and .rename() are separate so that tests can mark a folder as a
# device folder, choose the temporary name, and inject a failure after the
# temporary file was written
.write.file <- function(path, bytes) {
  fail <- function(why) {
    stop(.error(sprintf("Unable to write to %s: %s", path, why)))
  }
  step <- function(expr) {                           # a warning is an error
    why <- NULL
    val <- tryCatch(expr, warning = function(w) why <<- .reason(w),
                          error   = function(e) why <<- .reason(e))
    if (! is.null(why)) fail(why)
    val
  }
  if (! nzchar(path))      fail("No such file or directory")
  dest <- .link_target(path)
  if (is.null(dest))       fail("Too many levels of symbolic links")
  if (dir.exists(dest))    fail("Is a directory")
  if (endsWith(dest, "/")) {                         # opened to read only for
    close(step(file(dest, open = "rb", raw = TRUE))) # the system's reason
    fail("Not a directory")
  }
  old  <- file.exists(dest)
  if (old && file.access(dest, 2L) != 0L) fail("Permission denied")
  dev  <- isTRUE(attr(dest, "device"))               # opened as reached
  tmp  <- if (dev) as.vector(dest) else .tmpname(dest)
  made <- FALSE                                      # tmp is ours to remove
  con  <- NULL
  on.exit({
    if (! is.null(con)) try(close(con), silent = TRUE)
    if (made) unlink(tmp)
  })
  con  <- step(file(tmp, open = if (dev) "wb" else "wxb", raw = TRUE))
  made <- ! dev
  if (made && old) {                                 # before any byte
    mode <- file.mode(dest)
    if (! is.na(mode) &&
        ! isTRUE(step(Sys.chmod(tmp, mode, use_umask = FALSE)))) {
      fail("cannot set the permissions of the temporary file")
    }
  }
  step(.put(bytes, con))
  step(flush(con))
  c0   <- con
  con  <- NULL
  st   <- step(close(c0))
  if (length(st) && ! identical(as.integer(st), 0L)) {
    fail("problem closing connection")
  }
  if (made && ! isTRUE(step(.rename(tmp, dest)))) {
    fail("cannot rename the temporary file")
  }
  made <- FALSE                                      # it is the file now
  invisible(path)
}

# The steps of .write.file() that tests replace to choose the temporary name
# or inject a failure: the name of the temporary file for the destination
# `dest` (".<name>.<random>.tmp" in its folder, <name> cut to 50 whole
# characters, so that a name of up to 255 bytes leaves a valid name), write
# the bytes to the connection, and rename the temporary file
.tmpname <- function(dest) {
  tempfile(paste0(".", substr(basename(dest), 1L, 50L), "."), dirname(dest),
           ".tmp")
}
.put     <- function(bytes, con) writeBin(bytes, con)
.rename  <- function(from, to)   file.rename(from, to)

# The file that `path` names: a symbolic link is followed one link at a
# time by its text (an absolute target replaces the path, and a relative one
# is joined to the folder of the link as text: ".." is not resolved and a
# final "/" is kept, so the system decides, e.g., that absent/../victim names
# no file when `absent` does not exist) until a path that is not a link (or
# does not exist); 40 links are followed, and NULL means more (e.g., a loop).
# The path as given and the path after each link are first checked: an
# existing file in a device folder (.devfolder()) ends the search, and the
# result carries the attribute device = TRUE (written directly). On Windows,
# Sys.readlink() gives "" (no links are followed), and no folder is one
.link_target <- function(path) {
  unix <- .Platform$OS.type == "unix"
  for (i in 0:40) {
    if (unix && file.exists(path) && .devfolder(path)) {
      return(structure(path, device = TRUE))
    }
    to <- Sys.readlink(path)
    if (is.na(to) || ! nzchar(to)) return(path)
    path <- if (startsWith(to, "/")) to else file.path(dirname(path), to)
  }
  NULL
}

# TRUE if the folder that holds `path` has a real path (normalizePath(),
# which follows links and resolves "..") that is /dev or /proc or under one
# of them; FALSE also if it cannot be resolved
.devfolder <- function(path) {
  d <- tryCatch(normalizePath(dirname(path), mustWork = TRUE),
                error = function(e) "")
  grepl("^/(dev|proc)(/|$)", d)
}

# The reason of a condition of the writer, without R's prefixes that repeat
# the paths: "cannot open file '...': " and "cannot rename file '...' to
# '...', reason '...'"
.reason <- function(cond) {
  m <- sub("\\s+$", "", conditionMessage(cond))
  m <- sub("^cannot open file '.*': ", "", m)
  sub("^cannot rename file '.*' to '.*', reason '(.*)'$", "\\1", m)
}
