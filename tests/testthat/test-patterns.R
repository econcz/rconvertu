# tests/testthat/test-patterns.R
# Patterns as in the other versions: the four forms of i, Python's named
# characters \N{NAME} translated with the table of mconvertu, and an input PCRE
# cannot finish matching (match limit exceeded) does not match the pattern,
# with one warning per call
md     <- list(list(metadata = list(out = "value")),
               list(sources  = list("local")))
recs   <- function(...) {                 # records list(regex = ., out = name)
  r <- list(...)
  c(lapply(seq_along(r), function(k) list(regex = r[[k]],
                                          out   = names(r)[k])), md)
}
caught <- function(expr) {                # the value and the warnings
  w <- character()
  value <- withCallingHandlers(expr, warning = function(x) {
    w <<- c(w, conditionMessage(x))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = w)
}

test_that("named characters \\N{NAME} are matched as in Python", {
  d <- recs(PRIST = paste0("^(p\\N{LATIN SMALL LETTER R WITH CARON}[i\\xed]",
                           "\\N{LATIN SMALL LETTER S WITH CARON}t|",
                           "\\s*0*840\\s*)$"),
            CAFE  = "^caf[e\\N{latin small letter e with acute}]$",
            EURO  = "^\\N{  EURO SIGN }$",
            ZHE   = paste0("^\\N{CYRILLIC SMALL LETTER ZHE}",
                           "\\N{GREEK SMALL LETTER ALPHA}$"))
  expect_identical(cconv(data = d, to = "out", text = "840"), "PRIST")
  expect_identical(cconv(data = d, to = "out",
                         text = c("příšt", "PŘÍŠT",
                                  " 0840 ", "café", "CAFÉ", "cafe",
                                  "€", "ЖΑ", "past")),
                   c("PRIST", "PRIST", "PRIST", "CAFE", "CAFE", "CAFE", "EURO",
                     "ZHE", "past"))
})

test_that("the four forms of i match each other as in Python's re.I", {
  forms <- c("i", "I", "\u0130", "\u0131")
  city  <- paste0(c(forms, "I\u0307"), "stanbul")
  x     <- c(city, "  \u0130STANBUL  ", "i\u0307stanbul", " Istanbul! ", NA)
  for (p in c(forms, "[a-z]", "[H-J]", "[\u0130\u0131]", "\\x49",
              "\\N{LATIN SMALL LETTER DOTLESS I}",
              "\\N{latin capital letter i with dot above}")) {
    d <- recs(CITY = paste0("^", p, "stanbul$"), LATE = "^Istanbul$")
    expect_identical(cconv(data = d, to = "out", text = x),
                     c(rep("CITY", 6L), x[7:9]), info = p)
  }
  # A non-ASCII pattern also has to work on a single ASCII input.
  d <- recs(CITY = "^\u0130stanbul$")
  expect_identical(convertu(data = d, to = "out", text = "Istanbul"), "CITY")
  expect_identical(cconv(to = "iso3", text = city), city)
  expect_identical(cconv(to = "iso3", text = c("\u0130T", "\u0131ndia",
                                               "I\u0307talie", "INDIA")),
                   c("ITA", "IND", "ITA", "IND"))
  # A missed match can let a later rule select a different country.
  x <- c("Guinea-B\u0130ssau", "Guinea-B\u0131ssau", "Guinée-B\u0131ssau (la)",
         "V\u0130erges des États-Unis (les Îles)", "Guinea", "États-Unis")
  expect_identical(cconv(to = "iso3", text = x),
                   c("GNB", "GNB", "GNB", "VIR", "GIN", "USA"))
})

test_that("a combining dot left after NFC is not a word character", {
  # I + dot composes to U+0130; i + dot stays two characters.
  d <- recs(WORD = "^\\w+$", DOT = "^i\\b\\Wstanbul$")
  x <- c("I\u0307stanbul", "i\u0307stanbul", "i\u0307", "\u0131", "i_2")
  expect_identical(cconv(data = d, to = "out", text = x),
                   c("WORD", "DOT", x[3L], "WORD", "WORD"))
  d <- recs(WORD = "^i\\B\\w$", NONWORD = "^(?-i:i\\W)$")
  expect_identical(cconv(data = d, to = "out",
                         text = c("i\u0307", "i\u0130", "ii", "i_")),
                   c("NONWORD", "WORD", "WORD", "WORD"))
  d <- recs(OTHER = "^[^\\Wi]$", WORD = "^[\\w]$", DOT = "^[\\W]$")
  expect_identical(cconv(data = d, to = "out",
                         text = c("\u0307", "\u0130", "a", "_", "\u203f")),
                   c("DOT", "WORD", "OTHER", "OTHER", "DOT"))
  expect_identical(cconv(to = "iso3", text = c("Djibouti\u0307", "i\u0307IT",
                                                "i\u0307India", "i\u0307t")),
                   c("DJI", "i\u0307IT", "IND", "i\u0307t"))
})

test_that("case-sensitive groups, negation, and rule order are respected", {
  d <- recs(DOTTED = "^(?-i:\u0130)stanbul$", ASCII = "^(?-i:I)stanbul$",
            OTHER  = "^[^i]stanbul$",          CITY  = "^(?i:istanbul)$")
  x <- c("Istanbul", "\u0130stanbul", "istanbul", "\u0131stanbul", "Xstanbul")
  expect_identical(cconv(data = d, to = "out", text = x),
                   c("ASCII", "DOTTED", "CITY", "CITY", "OTHER"))
  d <- recs(PAIR = "^(?-i:(I))(?P<initial>i)$", OTHER = "^[^a-z]+$")
  expect_identical(cconv(data = d, to = "out",
                         text = c("I\u0130", "i\u0130", "\u0131", "--")),
                   c("PAIR", "i\u0130", "\u0131", "OTHER"))
  d <- recs(BAD = "[i", RANGE = "[z-a]", OK = "^(?-i:(?i:i))i$")
  expect_silent(y <- cconv(data = d, to = "out", text = c("I\u0130", "i")))
  expect_identical(y, c("OK", "i"))
})

test_that("a verbose comment cannot change another input's winning rule", {
  x <- c("i", "I", "\u0130", "\u0131", "[", "#")
  for (note in c("#)(", "# [ (?i:", "# )", "# \\N{NOT A NAME}")) {
    d <- recs(FIRST = paste0("(?x)^(?-i:", note, "\ni)$"), SECOND = ".")
    f <- function(s) cconv(data = d, to = "out", text = s)
    want <- c("FIRST", rep("SECOND", 5))
    expect_identical(f(x), want)
    expect_identical(f(rev(x)), rev(want))
    expect_identical(vapply(x, f, "", USE.NAMES = FALSE), want)
  }
  for (p in c("(?x)^\\#i$", "(?x)^[#]i$", "^(?x:(?-x:#)i)$")) {
    expect_identical(cconv(data = recs(HIT = p), to = "out",
                           text = "#\u0130"), "HIT")
  }
})

test_that("ASCII scope is local to the group", {
  skip_if_not(.compiles("(?ar:a)"))
  x <- c("i", "I", "\u0130", "\u0131", "\u00e9", "\u017f")
  for (p in c("i", "[a-z]", "\\b\\w\\b", "[\\w]")) {
    d <- recs(ASCII = paste0("^(?a:(?i:", p, "))$"), OTHER = "^(?a:\\W)$")
    expect_identical(cconv(data = d, to = "out", text = x),
                     c("ASCII", "ASCII", rep("OTHER", 4)))
  }
  d <- recs(HIT = "^(?a:i)i$")
  expect_identical(cconv(data = d, to = "out", text = c("I\u0130", "\u0130I")),
                   c("HIT", "\u0130I"))
  d <- recs(HIT = "^(?a:[^a-z])$")
  expect_identical(cconv(data = d, to = "out", text = x),
                   c("i", "I", rep("HIT", 4)))
})

test_that("a repeated name follows Python's backreference rule for i", {
  x <- c("Istanbul \u0130stanbul", "\u0130stanbul istanbul",
         "\u0131stanbul \u0131stanbul", "Istanbul \u0131stanbul")
  for (p in c("^(istanbul) \\1$", "^(?P<city>istanbul) (?P=city)$")) {
    d <- recs(SAME = p)
    expect_identical(cconv(data = d, to = "out", text = x),
                     c("SAME", "SAME", "SAME", x[4L]))
  }
  d <- recs(EXACT = "^(istanbul) (?-i:\\1)$")
  expect_identical(cconv(data = d, to = "out", text = x),
                   c(x[1:2], "EXACT", x[4L]))
})

test_that("a reference uses the flags at the reference, not the capture", {
  x <- c("iİ", "Iİ", "İi", "ıi", "ıı", "ii", "iI", "ki", "kK")
  run <- function(p) cconv(data = recs(YES = p, NO = "(?s).*"),
                           to = "out", text = x) == "YES"
  for (p in c("^(?#(?a:)(i)\\1$", "^(?#\\N{BOGUS})(i)\\1$",
              "^(?#a\\)b)(?P<i>i)(?P=i)$")) {
    expect_identical(which(run(p)), c(1L, 2L, 3L, 5L, 6L, 7L))
  }
  expect_identical(which(run("^(?-i:(i))\\1$")), c(1L, 6L, 7L))
  expect_identical(which(run("^(?-i:(İ))\\1$")), 3L)
  expect_identical(which(run("^(i)(?-i:\\1)$")), c(5L, 6L))
  expect_identical(which(run("^([k])\\1$")), 9L)
  expect_identical(which(run("^([^k])\\1$")), c(1L, 2L, 3L, 5L, 6L, 7L))
  if (.compiles("(?ar:a)")) {
    expect_identical(which(run("^(?a:((?:i)))\\1$")), c(1L, 2L, 6L, 7L))
    expect_identical(which(run("^(i)(?a:\\1)$")), c(5L, 6L, 7L))
    for (p in c("^(.)(?a:\\1)$", "^(?P<n>\\w)(?a:(?P=n))$",
                "^(.{1})(?a:\\1)$", "^((?:.))(?a:\\1)$")) {
      s <- c("iI", "iİ", "éÉ", "éé", "𐐀𐐨", "𐐀𐐀")
      expect_identical(cconv(data = recs(YES = p), to = "out", text = s),
                       c("YES", s[2:3], "YES", s[5], "YES"))
    }
    expect_identical(cconv(data = recs(YES = "^(?a:é)$"), to = "out",
                           text = c("é", "É")), c("YES", "É"))
    for (p in c("^(?a:a)?(i)\\1$", "^(i)\\1(?a:a)?$")) {
      expect_identical(which(run(p)), c(1L, 2L, 3L, 5L, 6L, 7L))
    }
  }
})

test_that("a named character has the same width as its literal", {
  skip_if_not(.compiles("(?ar:a)"))
  x <- c("éé", "éÉ", "ÉÉ", "Éé", "aA")
  for (a in c("é", "\\xe9", "\\351", "\\N{LATIN SMALL LETTER E WITH ACUTE}",
              "(?:é|a){1}", "(?i:(?:é|a)){1,1}")) {
    d <- recs(FIRST = paste0("^(?P<n>", a, ")(?a:(?P=n))$"), SECOND = ".*")
    y <- cconv(data = d, to = "out", text = x)
    expect_identical(y == "FIRST", c(TRUE, FALSE, TRUE, FALSE,
                                    grepl("|a", a, fixed = TRUE)))
  }
  d <- recs(FIRST = "^(\\N{LATIN SMALL LETTER E WITH ACUTE})(?a:\\1)$",
            SECOND = ".*")
  expect_identical(cconv(data = d, to = "out", text = x[1:2]),
                   c("FIRST", "SECOND"))
})

test_that("ASCII references depend on captured text, not its spelling", {
  skip_if_not(.compiles("(?ar:a)"))
  x <- c("éé", "éÉ", "ÉÉ", "Éé")
  for (a in c("é{1}?", "é{1}+", "é{01}", "é{01,001}?", "(?=é)é", "(?>é)",
              "(?P<inner>é)", "(?=é)(?:é|a){1,1}+", "(?:é|ab)", "é+?",
              "é{,1}", "(?-i:é|É){01}?", "(?=(?-i:é|É))é",
              "(?-i:(?=é|É))(?:é){1}?", "é(?-i:(?:(?<=é)|(?<=É)))")) {
    d <- recs(FIRST = paste0("^(", a, ")(?a:\\1)$"), SECOND = ".*")
    expect_identical(cconv(data = d, to = "out", text = x),
                     c("FIRST", "SECOND", "FIRST", "SECOND"), info = a)
  }
  d <- recs(FIRST = "^(?P<n>.+)(?a:(?P=n))$", SECOND = ".*")
  x <- c("aéAé", "aéAÉ", "Ii", "iİ", "éAéa", "éAÉA", "kK")
  expect_identical(cconv(data = d, to = "out", text = x) == "FIRST",
                   c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE))
  d <- recs(FIRST = "^(?-i:(A))(?a:\\1)(?-i:\\1)$", SECOND = ".*")
  expect_identical(cconv(data = d, to = "out", text = c("AaA", "Aaa", "aAA")),
                   c("FIRST", "SECOND", "SECOND"))
  x <- c("ééa", "ééA", "éÉa", "éÉA", "ééb")
  for (p in c(r"(^(é)(?a:\1\101)$)", r"(^(?P<n>é)(?a:(?P=n)\101)$)")) {
    d <- recs(FIRST = p, SECOND = ".*")
    expect_identical(cconv(data = d, to = "out", text = x) == "FIRST",
                     c(TRUE, TRUE, FALSE, FALSE, FALSE))
  }
  d <- recs(FIRST = r"(^(.)\1(?a:\101)$)", SECOND = ".*")
  expect_identical(cconv(data = d, to = "out", text = x) == "FIRST",
                   c(TRUE, TRUE, TRUE, TRUE, FALSE))
  for (p in c("^\\B", "^(?a:\\B)")) {
    d <- recs(FIRST = p, SECOND = ".*")
    expect_identical(cconv(data = d, to = "out", text = c("", " ", "!", "a")),
                     c("SECOND", "SECOND", "FIRST", "SECOND"))
  }
})

test_that("a literal never names an internal backreference spelling", {
  run <- function(p, x) cconv(data = recs(FIRST = p, SECOND = "(?s).*"),
                              to = "out", text = x)
  for (p in c("^(\uf901)\\1$", "^([\uf901])\\1$", "^(\\x{f901})\\1$",
              "^(?=\uf901)(.)\\1$", "^(\uf900)\\1$")) {
    expect_identical(run(p, c("ſſ", "ıı", "\uf901更")), rep("SECOND", 3L))
  }
  expect_identical(run("^(更)\\1$", "\uf901更"), "FIRST")
  expect_identical(run("^(豈)\\1$", "\uf900豈"), "FIRST")
  expect_identical(run("^([^\uf901])\\1$", "ſſ"), "FIRST")
  expect_identical(run("^(.)\\1$", c("Σς", "µΜ", "ςς", "Σσ", "μμ")),
                   c("SECOND", "SECOND", rep("FIRST", 3L)))
  expect_identical(run("^(σ)\\1$", c("ςς", "ςσ")), c("FIRST", "SECOND"))
})

test_that("a group name does not change the spelling compared", {
  run <- function(p, x) cconv(data = recs(YES = p, NO = "(?s).*"),
                              to = "out", text = x) == "YES"
  x <- c("iİ", "İi", "ſs", "\u0345Ι", "Ι\u0345", "\u0345ι", "ι\u0345",
         "ﬅﬆ", "ﬆﬅ", "Ιι", "ﬅﬅ", "ﬆﬆ", "\u0345\u0345")
  for (p in c("^(.)\\1$", "^(.)(?<=\\1)\\1$", "^(.)(?(1)\\1|b)$",
              "^(?P<σ>.)(?P=σ)$", "^(?P<名>.)(?(名)(?P=名)|b)$",
              "^(?P<é>.)(?P=é)$")) {
    expect_identical(which(run(p, x)), c(1L, 2L, 10:13))
  }
  expect_identical(which(run("^(\\w)\\1$", x)), c(1L, 2L, 10:12))
  expect_identical(which(run("^(\\W)\\1$", x)), 13L)
  expect_true(run("^(\\W)\\1\\bA$", "\u0345\u0345A"))
  expect_false(run("^([\u0340])\\1$", x[13L]))
  expect_true(run("^(\u0345)\\1$", x[13L]))
  if (.compiles("(?ar:a)")) {
    expect_identical(run("^(\\351)(?a:\\1)$", c("éé", "éÉ")), c(TRUE, FALSE))
  }
})

test_that("the named characters of the currency and language files", {
  d <- recs(VND = paste0("^(.*[d\\N{LATIN SMALL LETTER D WITH STROKE}]",
                         "[o\\N{LATIN SMALL LETTER O WITH CIRCUMFLEX AND ",
                         "GRAVE}]ng.*|(.*\\W)?viet.*|\\s*VND\\s*|",
                         "\\s*0*704\\s*)$"),
            mri = paste0("^(?!.*(\\W(and|et|or|ou)\\W|[&+/;]))([^c,]*m",
                         "[a\\N{LATIN SMALL LETTER A WITH MACRON}]ori[^c,]*|",
                         "\\s*mao\\s*|\\s*mri\\s*|\\s*mi\\s*)$"))
  expect_identical(cconv(data = d, to = "out", text = c("704", "VND", "mi")),
                   c("VND", "VND", "mri"))
  expect_identical(cconv(data = d, to = "out",
                         text = c("đồng", "Māori", "Maori")),
                   c("VND", "mri", "mri"))
})

test_that("an escaped backslash before N{...} is not a named character", {
  d <- recs(LITERAL = "^a\\\\N{LATIN SMALL LETTER E WITH ACUTE}$")
  expect_identical(cconv(data = d, to = "out",
                         text = c("a\\N{LATIN SMALL LETTER E WITH ACUTE}",
                                  "aé")),
                   c("LITERAL", "aé"))
})

test_that("an unknown or incomplete name makes the pattern invalid", {
  d <- recs(UNKNOWN = "^(\\N{NO SUCH CHARACTER NAME}|a)$",
            BARE    = "^(\\N|b)$",                 # PCRE: any but a newline
            OPEN    = "^(\\N{LATIN SMALL LETTER C|c)$",
            EMPTY   = "^(\\N{}|d)$",
            ANY     = "^.$")
  expect_silent(out <- cconv(data = d, to = "out",
                             text = c("a", "b", "c", "d", "z")))
  expect_identical(out, rep("ANY", 5L))
})

test_that("an input that PCRE cannot finish matching does not match it", {
  long  <- strrep("a", 8000)
  samoa <- "^(.*a.+s.moa*|.*s.moa.+a.*)$"      # as in American Samoa
  msg   <- function(n) {
    sprintf(paste("PCRE could not finish matching %d input(s) against a",
                  "pattern (match limit exceeded); they were treated as not",
                  "matching it."), n)
  }
  skip_if_not(length(caught(grepl(paste0("(*UCP)", samoa), long, perl = TRUE,
                                  ignore.case = TRUE))$warnings) > 0L,
              "this PCRE finishes the match")
  z <- caught(cconv(to = "iso3", text = c("AF", long)))   # bundled file:
  expect_identical(z$value, c("AFG", long))               # its patterns
  expect_identical(z$warnings, character())               # finish the match
  d <- recs(SAMOA = samoa, AGAIN = samoa, A = "^a+$")
  z <- caught(cconv(data = d, to = "out",
                    text = c(long, "x", paste0(long, "a"), "samoa")))
  expect_identical(z$value, c("A", "x", "A", "samoa"))
  expect_identical(z$warnings, msg(2L))           # one warning per call
  z <- caught(cconv(data = d[-3], to = "out", text = list(long, NULL)))
  expect_identical(z$value, c(long, NA))
  expect_identical(z$warnings, msg(1L))
  expect_silent(cconv(data = d, to = "out", text = c("x", "aaa", "samoa")))
})

test_that("comparison copies preserve noncharacters and unrelated rows", {
  for (p in c("^(.)\\1$", "^(.)(?a:\\1)$")) {
    for (cp in c(65534L, 65535L)) {
      s <- intToUtf8(cp)
      x <- c("iI", s, "kK")
      rules <- recs(FIRST = p, SECOND = "(?s).*")
      expect_identical(cconv(text = x, to = "out", data = rules),
                       c("FIRST", "SECOND", "FIRST"))
      expect_identical(cconv(text = rev(x), to = "out", data = rules),
                       c("FIRST", "SECOND", "FIRST"))
      expect_identical(cconv(text = s, to = "out", data = rules), "SECOND")
      z <- paste0(" ", s, " ")
      expect_identical(cconv(text = z, to = "out", data = recs(FIRST = p)), z)
      rules[[2L]]["out"] <- list(NULL)
      expect_identical(cconv(text = z, to = "out", data = rules), z)
    }
  }
})

test_that("a mixed-scope reference measures the consumed capture", {
  for (p in c("^(?-i:((?=\\xe9){1}\\xe9))(?a:\\1)$",
              "(?x)^(?-i:(\\xe9 ))(?a:\\1)$",
              "^(?-i:(.x{0}))(?a:\\1)$",
              "^(?-i:(x{0}.))(?a:\\1)$",
              "^(?-i:((?:.|x{0}.)))(?a:\\1)$")) {
    d <- recs(FIRST = p, SECOND = "(?s).*")
    expect_identical(cconv(text = c("\u00e9\u00c9", "\u00e9\u00e9"),
                           to = "out", data = d), c("SECOND", "FIRST"))
  }
})

test_that("long country names get their own codes", {
  text <- c("Mauritania, Islamic Republic of",
            "Palau, Republic of",
            "Nauru, Republic of",
            "Equatorial Guinea, Republic of",
            "Liechtenstein, Principality of",
            "Aruba, Kingdom of the Netherlands",
            "Sub-Saharan Africa (excluding high income)",
            "Western Sahara",
            "Z\u00e1padn\u00ed Sahara",
            "Litva",
            "Austr\u00e1lie",
            "Utd. Kingdom",
            "Guinea Bissau",
            "Kingdom of the Netherlands",
            "Saudi Arabia, Kingdom of",
            "Litauen",
            "Austr\u00e0lia",
            "Sahara Zachodnia",
            "Ukingo wa Magharibi na Ukanda wa Gaza wa Palestina")
  code <- c("MRT",
            "PLW",
            "NRU",
            "GNQ",
            "LIE",
            "ABW",
            "Sub-Saharan Africa (excluding high income)",
            "ESH",
            "ESH",
            "LTU",
            "AUS",
            "GBR",
            "GNB",
            "NLD",
            "SAU",
            "LTU",
            "AUS",
            "ESH",
            "PSE")
  expect_identical(cconv(to = "iso3", text = text), code)
})
