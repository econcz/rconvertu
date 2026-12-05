# tests/testthat/test-patterns.R
# Patterns as in the other versions: Python's named characters \N{NAME} are
# translated to \x{HHHH} with the table of mconvertu, and an input that PCRE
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
  z <- caught(cconv(to = "iso3", text = c("AF", long)))   # bundled file
  expect_identical(z$value, c("AFG", long))
  expect_identical(z$warnings, msg(1L))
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
