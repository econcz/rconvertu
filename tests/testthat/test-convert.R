# tests/testthat/test-convert.R
# The bundled classification: the ISO 3166-1 list (alpha-2, alpha-3 and
# three-digit numeric codes, names in English, French, Spanish, Russian, Czech,
# Arabic and Chinese), the same file as the default dictionary of Stata's
# pyconvertu 1.5.0 and cconv 1.2.0; Kosovo has no numeric code (an empty isoN).
# The regular expressions recognize the codes and the names in all seven
# languages (fields); the first five fields have Latin letters only (latin)
fields  <- c("iso2", "iso3", "isoN", "name_en", "name_fr", "name_es",
             "name_ru", "name_cs", "name_ar", "name_zh")
outputs <- fields
keys    <- c("regex", fields)
latin   <- fields[1:5]
records <- cconv(dump = TRUE)
inputs  <- do.call(rbind, lapply(seq_along(records), function(k) {
  r <- records[[k]]
  data.frame(s = unlist(r[fields]), k = k, f = fields,
             stringsAsFactors = FALSE)
}))
inputs  <- inputs[nzchar(inputs$s), ]
# the ancillary classifications: records, fields without regex and sources
others  <- list("iso0639-2_all"     = c(487L,  9L, 7L),
                "iso4217-2026_all"  = c(182L, 11L, 8L),
                "isogroups-eu_ea"   = c( 28L, 17L, 9L),
                "isogroups-imf_weo" = c(196L, 19L, 5L),
                "isogroups-un_m49"  = c(251L, 37L, 4L))
# canonical decomposition (NFD) of the precomposed letters of the English and
# French names (utf8::utf8_normalize() composes only): code point, base, mark
nfd_map <- rbind(c(0xc5, 0x41, 0x30a), c(0xc9, 0x45, 0x301),
                 c(0xce, 0x49, 0x302), c(0xe7, 0x63, 0x327),
                 c(0xe8, 0x65, 0x300), c(0xe9, 0x65, 0x301),
                 c(0xeb, 0x65, 0x308), c(0xef, 0x69, 0x308),
                 c(0xf4, 0x6f, 0x302), c(0xfc, 0x75, 0x308))
nfd     <- function(x) {
  for (i in seq_len(nrow(nfd_map))) {
    x <- gsub(intToUtf8(nfd_map[i, 1]), intToUtf8(nfd_map[i, 2:3]), x,
              fixed = TRUE)
  }
  x
}

test_that("bundled classification has the ISO 3166-1 records", {
  expect_length(records, 250L)
  expect_true(all(vapply(records, function(r)
    identical(names(r), keys), logical(1))))
  isoN <- vapply(records, `[[`, "", "isoN")
  expect_identical(vapply(records, `[[`, "", "iso3")[
    ! grepl("^[0-9]{3}$", isoN)], "XKX")
  info <- cconv(info = TRUE)
  expect_identical(lapply(info, names), list("metadata", "sources"))
  expect_true(all(outputs %in% names(info[[1]]$metadata)))
  expect_length(info[[2]]$sources, 4L)
  expect_identical(nrow(inputs), 10L * 250L - 1L)
})

test_that("every code and name matches exactly one entry", {
  hits <- vapply(records, function(r)
    grepl(paste0("(*UCP)", r$regex), inputs$s, perl = TRUE,
          ignore.case = TRUE), logical(nrow(inputs)))
  expect_identical(unname(rowSums(hits)), rep(1, nrow(inputs)))
  expect_identical(unname(max.col(hits, "first")), inputs$k)
})

test_that("codes and names convert to their own entry", {
  for (to in outputs) {
    expect_identical(cconv(to = to, text = inputs$s),
                     vapply(records[inputs$k], `[[`, "", to), info = to)
  }
})

test_that("names in all seven languages are recognized", {
  iso3 <- vapply(records, `[[`, "", "iso3")
  for (f in grep("^name_", fields, value = TRUE)) {
    expect_identical(cconv(to = "iso3", text = vapply(records, `[[`, "", f)),
                     iso3, info = f)
  }
  afg <- records[[which(iso3 == "AFG")]]
  expect_identical(cconv(to = "name_ru", text = " Afghanistan "), afg$name_ru)
  expect_identical(cconv(to = "name_zh", text = "004"), afg$name_zh)
  expect_identical(cconv(to = "name_cs", text = "AF"), afg$name_cs)
  expect_identical(cconv(to = "name_ar", text = afg$name_es), afg$name_ar)
  # Spanish, Russian, Czech, Chinese and Arabic; German is not recognized
  expect_identical(cconv(to = "iso3",
                         text = c("Alemania", "\u041a\u0438\u0442\u0430\u0439",
                                  "Japonsko", "\u6cd5\u56fd",
                                  "\u0645\u0635\u0631", "Deutschland")),
                   c("DEU", "CHN", "JPN", "FRA", "EGY", "Deutschland"))
})

test_that("look-aheads need no setting: PCRE is always used", {
  expect_true(all(grepl("(?!", vapply(records, `[[`, "", "regex"),
                        fixed = TRUE)))
  x <- c("Niger River", "Mexico City", "Lake Chad", "Gulf of Mexico")
  expect_identical(cconv(to = "iso3", text = c("Niger", "Mexico", x)),
                   c("NER", "MEX", x))
  d <- list(list(regex = "^a(?!b).*$", out = "A"),
            list(metadata = list(out = "a letter")),
            list(sources = "[https://example.org](Example)"))
  expect_identical(cconv(data = d, to = "out", text = c("ac", "ab")),
                   c("A", "ab"))
  # the default engine of grepl() (TRE, perl = FALSE) refuses the pattern
  expect_error(suppressWarnings(grepl(d[[1]]$regex, "ac")))
  expect_identical(grepl(d[[1]]$regex, c("ac", "ab"), perl = TRUE),
                   c(TRUE, FALSE))
})

test_that("ancillary classifications are installed and convert", {
  dir <- system.file("extdata", package = "rconvertu")
  expect_setequal(list.files(dir, pattern = "[.]json$"),
                  c("classification.json", paste0(names(others), ".json")))
  for (n in names(others)) {
    path <- file.path(dir, paste0(n, ".json"))
    r    <- cconv(json_file = path, dump = TRUE)
    info <- cconv(json_file = path, info = TRUE)
    f    <- setdiff(names(r[[1]]), "regex")
    expect_identical(c(length(r), length(f), length(info[[2]]$sources)),
                     others[[n]], info = n)
    expect_true(all(vapply(r, function(z) identical(names(z), c("regex", f)) &&
                             all(vapply(z, is.character, NA)), NA)), info = n)
    expect_identical(lapply(info, names), list("metadata", "sources"))
    expect_true(all(f %in% names(info[[1]]$metadata)), info = n)
    g <- grep("^(iso2|iso3|isoN|name_[a-z]{2})$", f, value = TRUE)
    x <- do.call(rbind, lapply(seq_along(r), function(k) {
      data.frame(s = unlist(r[[k]][g]), k = k, stringsAsFactors = FALSE)
    }))
    x <- x[nzchar(x$s), ]
    # the numeric code 532 of the withdrawn ANG is the code of XCG
    x <- x[! (n == "iso4217-2026_all" & x$s == "532" &
                vapply(r[x$k], `[[`, "", "iso3") == "ANG"), ]
    for (to in f) {
      expect_identical(cconv(json_file = path, to = to, text = x$s),
                       unname(vapply(r[x$k], `[[`, "", to)),
                       info = paste(n, to))
    }
    out <- tempfile(fileext = ".json")                    # the writer
    cconv(data = jsonlite::read_json(path, simplifyVector = FALSE),
          json_file = out)
    expect_identical(readBin(out, "raw", file.size(out)),
                     readBin(path, "raw", file.size(path)), info = n)
  }
  path <- file.path(dir, "iso4217-2026_all.json")
  expect_identical(cconv(json_file = path, to = "iso3", text = "532"), "XCG")
})

test_that("decomposed (NFD) input is matched as NFC", {
  lat <- inputs[inputs$f %in% latin, ]
  d   <- nfd(lat$s)
  expect_identical(utf8::utf8_normalize(d), lat$s)
  expect_true(all(utf8ToInt(paste(lat$s, collapse = "")) < 0x80 |
                  utf8ToInt(paste(lat$s, collapse = "")) %in% nfd_map[, 1]))
  expect_identical(sum(d != lat$s), 101L)
  expect_identical(cconv(to = "iso3", text = d),
                   vapply(records[lat$k], `[[`, "", "iso3"))
  expect_identical(cconv(to = "iso3", text = "Re\u0301union"), "REU")
  expect_identical(cconv(to = "name_fr", text = "Co\u0302te d'Ivoire"),
                   "C\u00f4te d'Ivoire (la)")
})

test_that("outer whitespace is ignored", {
  for (p in c(" ", "\t", "\u00a0", "\u3000", "\034", " \n ")) {
    expect_identical(cconv(to = "iso3", text = paste0(p, "Czechia", p)), "CZE")
    expect_identical(cconv(to = "isoN", text = paste0(p, "AF", p)), "004")
  }
  expect_identical(cconv(to = "iso3", text = paste0(" ", inputs$s, " ")),
                   vapply(records[inputs$k], `[[`, "", "iso3"))
})

test_that("unmatched input is returned unchanged", {
  x <- c("", "Atlantis", "  Atlantis  ", "Re\u0301publique de Nulle Part",
         "XX", "999", "AF\nAtlantis", "Atlantis\nAF")
  expect_identical(cconv(to = "iso3", text = x), x)
  expect_identical(cconv(to = "iso3", text = "Atlantis"), "Atlantis")
  expect_identical(cconv(to = "iso3", text = c("CZ", NA, "x")),
                   c("CZE", NA, "x"))
  expect_identical(cconv(to = "isoN", text = "Kosovo"), "")
  expect_identical(cconv(to = "iso3", text = character()), character())
})

test_that("matching is case-insensitive and Unicode-aware", {
  expect_identical(cconv(to = "iso3", text = c("czechia", "CZECHIA", "cze",
                                               "Cz")), rep("CZE", 4L))
  expect_identical(cconv(to = "iso3",
                         text = c("\u00c9TATS-UNIS D'AM\u00c9RIQUE",
                                  "\u00e9tats-unis")),
                   c("USA", "USA"))
  # an accented letter is no word boundary: "...éargentin" is not Argentina
  expect_identical(cconv(to = "iso3", text = "R\u00e9publique argentine"),
                   "ARG")
  expect_identical(cconv(to = "iso3", text = "caf\u00e9argentin"),
                   "caf\u00e9argentin")
})

test_that("custom data and the JSON writer", {
  path <- system.file("extdata", "classification.json", package = "rconvertu")
  ref  <- readBin(path, "raw", file.size(path))
  out  <- tempfile(fileext = ".json")
  data <- jsonlite::read_json(path, simplifyVector = FALSE)
  expect_identical(cconv(data = data, json_file = out), out)
  expect_identical(readBin(out, "raw", file.size(out)), ref)  # byte-identical
  small <- list(list(regex = "^(.*\\bfoo\\b.*|\\s*\"q\"\\s*)$", code = "F",
                     none = NULL),
                list(metadata = list(code = "a code")),
                list(sources = "[https://example.org](Example)"))
  cconv(data = small, json_file = out)
  back <- jsonlite::read_json(out, simplifyVector = FALSE)
  expect_identical(back[[1]], small[[1]])
  expect_identical(back[[3]]$sources, list("[https://example.org](Example)"))
  expect_identical(cconv(json_file = out, to = "code",
                         text = c("a foo b", ' "q" ', "food")),
                   c("F", "F", "food"))
  expect_true(grepl('"none": null', paste(readLines(out, warn = FALSE),
                                          collapse = "\n"),
                    fixed = TRUE))
  expect_identical(cconv(json_file = out, to = "none", text = "foo"), "foo")
  expect_identical(cconv(data = small, to = "code", text = "foo"), "F")
  bad <- c(list(list(regex = "(", code = "X")), small)
  expect_identical(cconv(data = bad, to = "code", text = "foo"), "F")
})
