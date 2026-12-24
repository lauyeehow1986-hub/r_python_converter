# License classifier and CRAN license mapper for converted Python packages.

license_error <- function(message, license = NULL, reason = c("unknown", "refused")) {
  stop(structure(
    list(message = message, call = NULL, license = license, reason = match.arg(reason)),
    class = c("pyport_license_error", "error", "condition")
  ))
}

refuse_license <- function(raw, matched) {
  license_error(
    sprintf(
      "Cannot convert package with non-free/non-derivative license '%s' (matched '%s').",
      raw, matched
    ),
    license = raw, reason = "refused"
  )
}

# `precise = FALSE` marks declarations such as "GPL" or "BSD License" that name
# a license family without its version or variant.
license_spec <- function(family, cran_license, spdx, category = "permissive",
                         needs_license_file = FALSE, precise = TRUE) {
  list(
    category = category,
    cran_license = cran_license,
    needs_license_file = needs_license_file,
    spdx = spdx,
    family = family,
    precise = precise
  )
}

# GPL-family licenses keep the upstream version terms: "only" (or an unqualified
# version) is never widened to "or later".
classify_gnu_license <- function(low) {
  family <- if (grepl("agpl|affero", low)) {
    "AGPL"
  } else if (grepl("lgpl|lesser general public|library general public", low)) {
    "LGPL"
  } else {
    "GPL"
  }
  known <- list(AGPL = "3", LGPL = c("2", "2.1", "3"), GPL = c("2", "3"))[[family]]

  ver <- regmatches(low, regexpr("[0-9]+(\\.[0-9]+)?", low))
  if (length(ver) == 0L) {
    # The GNU licenses allow any published version when none is stated.
    return(license_spec(
      family, sprintf("%s (>= %s)", family, known[[1L]]), family,
      category = "copyleft", precise = FALSE
    ))
  }
  ver <- sub("\\.0$", "", ver)
  if (!ver %in% known) return(NULL)

  or_later <- grepl("or[- ](any[- ])?(later|newer)|\\+|>=", low)
  spdx_ver <- if (grepl(".", ver, fixed = TRUE)) ver else paste0(ver, ".0")
  license_spec(
    family,
    if (or_later) sprintf("%s (>= %s)", family, ver) else sprintf("%s-%s", family, ver),
    sprintf("%s-%s-%s", family, spdx_ver, if (or_later) "or-later" else "only"),
    category = "copyleft"
  )
}

classify_bsd_license <- function(low) {
  if (grepl("0bsd|zero[- ]clause|4[- ]clause|original|patent|clear|nuclear", low)) {
    return(NULL)
  }
  if (grepl("bsd[- ]?2|2[- ]clause|two[- ]clause|simplified|freebsd", low)) {
    return(license_spec("BSD", "BSD_2_clause + file LICENSE", "BSD-2-Clause", needs_license_file = TRUE))
  }
  license_spec(
    "BSD", "BSD_3_clause + file LICENSE", "BSD-3-Clause",
    needs_license_file = TRUE,
    precise = grepl("bsd[- ]?3|3[- ]clause|three[- ]clause|new|modified|revised", low)
  )
}

# Classify a declared license string. Returns NULL when it is not recognized and
# signals `pyport_license_error` when it forbids conversion.
classify_license <- function(raw) {
  raw <- trimws(raw)
  low <- tolower(raw)

  refused_patterns <- c(
    "proprietary", "all rights reserved", "non-commercial", "noncommercial",
    "cc-by-nc", "cc-by-nd", "no derivative", "do not distribute", "unlicensed",
    "sspl", "server side public", "busl", "business source", "commons clause",
    "commons-clause", "elastic license", "elastic-2.0"
  )
  for (pat in refused_patterns) {
    if (grepl(pat, low, fixed = TRUE)) refuse_license(raw, pat)
  }

  # SPDX choice: the first recognized alternative applies.
  if (grepl(" OR ", raw, fixed = TRUE)) {
    for (part in strsplit(gsub("[()]", "", raw), " OR ", fixed = TRUE)[[1L]]) {
      spec <- classify_license(part)
      if (!is.null(spec)) return(spec)
    }
    return(NULL)
  }
  # SPDX conjunction: several licenses apply at once, so a person must decide.
  if (grepl(" AND ", raw, fixed = TRUE)) return(NULL)

  if (grepl("gpl|general public license", low)) return(classify_gnu_license(low))
  if (grepl("apache", low, fixed = TRUE)) {
    if (grepl("1\\.[01]", low)) return(NULL)
    return(license_spec(
      "Apache", "Apache License (== 2.0)", "Apache-2.0",
      precise = grepl("2", low, fixed = TRUE)
    ))
  }
  if (grepl("bsd", low, fixed = TRUE)) return(classify_bsd_license(low))
  if (grepl("mpl|mozilla", low)) {
    if (grepl("1\\.[01]", low)) return(NULL)
    return(license_spec("MPL", "MPL-2.0", "MPL-2.0", precise = grepl("2", low, fixed = TRUE)))
  }
  if (grepl("\\bmit\\b|\\bexpat\\b", low, perl = TRUE) && !grepl("mit-cmu", low, fixed = TRUE)) {
    return(license_spec("MIT", "MIT + file LICENSE", "MIT", needs_license_file = TRUE))
  }
  # Free licenses without a CRAN abbreviation: the upstream text is the license.
  if (grepl("\\bisc\\b|\\biscl\\b", low, perl = TRUE)) {
    return(license_spec("ISC", "file LICENSE", "ISC", needs_license_file = TRUE))
  }
  if (grepl("\\bpsf\\b|python software foundation|psf-2|python-2\\.0", low, perl = TRUE)) {
    return(license_spec("PSF", "file LICENSE", "PSF-2.0", needs_license_file = TRUE))
  }
  NULL
}

# Classify the full text of an upstream license file (same contract as
# `classify_license()`). Standard texts are recognized before looking for
# prohibitions, because e.g. BSD texts also say "All rights reserved". That
# phrase alone only counts when the package declares no recognized license.
classify_license_text <- function(txt, declared = FALSE) {
  low <- tolower(gsub("[[:space:]]+", " ", txt))
  head <- substr(low, 1L, 400L)
  has <- function(pat, where = low) grepl(pat, where, fixed = TRUE)

  gnu <- regmatches(
    head,
    regexpr("gnu (affero |lesser |library )?general public license,? version [0-9](\\.[0-9])?", head)
  )
  if (length(gnu) == 1L) return(classify_license(gnu))
  if (has("apache license version 2.0", head)) return(classify_license("Apache-2.0"))
  if (has("mozilla public license version 2.0", head) ||
      has("mozilla public license, version 2.0", head)) {
    return(classify_license("MPL-2.0"))
  }

  forbids <- has("no derivative") || has("commons clause")
  if (!forbids && has("permission is hereby granted, free of charge, to any person obtaining a copy")) {
    return(classify_license("MIT"))
  }
  if (!forbids && has("redistribution and use in source and binary forms")) {
    if (has("advertising materials")) return(NULL)
    return(classify_license(if (has("neither the name")) "BSD-3-Clause" else "BSD-2-Clause"))
  }
  if (!forbids && grepl("permission to use, copy, modify, and(/or)? distribute this software for any purpose with or without fee", low)) {
    return(classify_license("ISC"))
  }

  if (has("psf license agreement") || has("python software foundation license version 2")) {
    return(classify_license("PSF-2.0"))
  }

  # The short notices that some projects ship in place of the full text.
  if (!forbids && !has("non-commercial")) {
    if (has("licensed under the apache license, version 2.0")) return(classify_license("Apache-2.0"))
    if (has("subject to the terms of the mozilla public license, v. 2.0")) return(classify_license("MPL-2.0"))
  }

  prohibitions <- c("no derivative", "commons clause", "non-commercial")
  if (!declared) prohibitions <- c(prohibitions, "proprietary", "all rights reserved")
  for (pat in prohibitions) {
    if (has(pat)) refuse_license("upstream license file", pat)
  }
  NULL
}

public_license_info <- function(spec) {
  spec[c("category", "cran_license", "needs_license_file", "spdx")]
}

#' Audit a Python package license and map it to a CRAN `License:` specification
#'
#' Classifies an upstream Python license identifier or declaration into
#' `"permissive"` or `"copyleft"` (GPL/LGPL/AGPL, inherited by the generated R
#' package). Licenses that forbid derivative works or commercial use, and
#' missing or unrecognized licenses, are refused with a `pyport_license_error`:
#' `pyport` never assumes a license that upstream did not grant.
#'
#' GPL-family versions are kept exactly. `"GPL-2.0-only"` maps to `GPL-2`, and
#' only an explicit "or later" maps to `GPL (>= 2)`.
#'
#' @param license_str Character string declaring the upstream Python license
#'   (e.g. `"MIT"`, `"BSD-3-Clause"`, `"Apache-2.0"`, `"GPL-3.0-or-later"`).
#' @returns A named list with elements:
#'   - `category`: `"permissive"` or `"copyleft"`,
#'   - `cran_license`: valid CRAN `DESCRIPTION` `License:` string,
#'   - `needs_license_file`: logical indicating whether a `LICENSE` file is
#'     required by `R CMD check`,
#'   - `spdx`: normalized identifier string.
#'
#'   The error condition has a `reason` element, either `"refused"` or
#'   `"unknown"`.
#' @export
#' @examples
#' check_python_license("MIT")
#' check_python_license("GPL-3.0-or-later")
#' try(check_python_license("Some Custom License"))
check_python_license <- function(license_str) {
  if (!is.character(license_str) || length(license_str) == 0L ||
      is.na(license_str[[1L]]) || !nzchar(trimws(license_str[[1L]]))) {
    license_error("No license was declared, so permission to convert cannot be established.")
  }
  spec <- classify_license(license_str[[1L]])
  if (is.null(spec)) {
    license_error(
      sprintf("License '%s' is not recognized, so permission to convert cannot be established.",
              trimws(license_str[[1L]])),
      license = license_str[[1L]]
    )
  }
  public_license_info(spec)
}

# License files shipped by upstream: top level of a source tree or sdist, or
# inside a wheel's `.dist-info` directory.
find_license_files <- function(src_dir) {
  info_dirs <- list.files(src_dir, pattern = "\\.dist-info$", full.names = TRUE)
  dirs <- c(src_dir, info_dirs, file.path(info_dirs, "licenses"))
  files <- list.files(
    dirs[dir.exists(dirs)],
    pattern = "^(LICEN[SC]E|COPYING|NOTICE)([-._].*)?$",
    ignore.case = TRUE, full.names = TRUE
  )
  files <- files[!dir.exists(files) & !grepl("\\.(py|pyc|R)$", files, ignore.case = TRUE)]
  sort(files, method = "radix")
}

read_text_file <- function(path) {
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  iconv(txt, "UTF-8", "UTF-8", sub = "?")
}

# Metadata saying "MIT" next to a GPL license text leaves the terms unclear, so
# the user has to say which of the stated licenses applies.
check_license_conflict <- function(specs, from_texts, user_license) {
  if (length(specs) == 0L || length(from_texts) == 0L) return(invisible())
  text_families <- vapply(from_texts, `[[`, character(1), "family")
  if (specs[[1L]]$family %in% text_families) return(invisible())

  stated <- unique(vapply(c(specs, from_texts), `[[`, character(1), "spdx"))
  if (!is.null(user_license) && check_python_license(user_license)$spdx %in% stated) {
    return(invisible())
  }
  license_error(
    sprintf(
      "The source states conflicting licenses (%s). Confirm which applies and pass it as `license`.",
      paste(sprintf("'%s'", stated), collapse = ", ")
    ),
    license = stated
  )
}

# Decide the license of an upstream package from, in order, its declared
# license, trove classifiers and license files. `user_license` is consulted only
# when none of those is recognized.
resolve_python_license <- function(src_dir, declared, classifiers, user_license = NULL) {
  files <- find_license_files(src_dir)
  texts <- files[!grepl("^NOTICE", basename(files), ignore.case = TRUE)]

  # Several different classifiers do not say which one applies.
  classifiers <- unique(classifiers)
  from_classifiers <- lapply(classifiers, classify_license)
  if (length(classifiers) != 1L) from_classifiers <- list()

  specs <- c(list(if (length(declared) == 1L) classify_license(declared)), from_classifiers)
  specs <- Filter(Negate(is.null), specs)
  # Read the texts even when a license is declared: they may forbid conversion.
  from_texts <- lapply(texts, function(f) {
    classify_license_text(read_text_file(f), declared = length(specs) > 0L)
  })
  from_texts <- Filter(Negate(is.null), from_texts)
  check_license_conflict(specs, from_texts, user_license)
  specs <- c(specs, from_texts)

  if (length(specs) > 0L) {
    spec <- specs[[1L]]
    if (!is.null(user_license)) {
      # The user may pick between the licenses that upstream itself states.
      chosen <- check_python_license(user_license)$spdx
      stated <- Filter(function(s) identical(s$spdx, chosen), specs)
      if (length(stated) > 0L) spec <- stated[[1L]]
    }
    if (!spec$precise) {
      # e.g. "GPL" in the metadata, but the GPL-3 text in `LICENSE`.
      exact <- Filter(function(s) s$precise && s$family == spec$family, specs)
      if (length(exact) > 0L) spec <- exact[[1L]]
    }
    if (!is.null(user_license) &&
        !identical(check_python_license(user_license)$spdx, spec$spdx)) {
      warning(sprintf(
        "Ignoring `license = \"%s\"`: the source declares '%s'.", user_license, spec$spdx
      ), call. = FALSE)
    }
    return(public_license_info(spec))
  }

  if (!is.null(user_license)) return(check_python_license(user_license))

  found <- c(declared, classifiers, basename(texts))
  license_error(
    paste0(
      if (length(found) > 0L) {
        sprintf("Could not recognize the upstream license (found: %s).",
                paste(sprintf("'%s'", found), collapse = ", "))
      } else {
        "No upstream license was found."
      },
      " Converting creates a derivative work, which needs permission. If you have",
      " confirmed the license, or own the code, pass it explicitly, e.g.",
      " `convert(..., license = \"MIT\")`."
    ),
    license = declared
  )
}

# Year and holder from the first "Copyright (c) <years> <holder>" line.
parse_copyright_notice <- function(txt) {
  pat <- "(?im)^[\\s#*]*copyright\\s*(?:\\(c\\)|\u00a9)?\\s*([0-9]{4}(?:\\s*[-,\u2013]\\s*(?:[0-9]{4}|present))*)[,\\s]+(?:by\\s+)?([^\\r\\n]+)$"
  m <- regmatches(txt, regexec(pat, txt, perl = TRUE))[[1L]]
  if (length(m) < 3L) return(NULL)
  holder <- trimws(sub("[.,]?\\s*all rights reserved\\.?\\s*$", "", m[[3L]], ignore.case = TRUE))
  if (!nzchar(holder)) return(NULL)
  list(year = m[[2L]], holder = holder)
}

# Checked before an earlier conversion in `dest` is replaced.
require_license_text <- function(lic_info, src_dir) {
  if (!identical(lic_info$cran_license, "file LICENSE")) return(invisible())
  files <- find_license_files(src_dir)
  if (all(grepl("^NOTICE", basename(files), ignore.case = TRUE))) {
    license_error(
      sprintf("The '%s' license requires its original text, but the source has no license file.",
              lic_info$spdx),
      license = lic_info$spdx
    )
  }
}

# Write `LICENSE` (when the CRAN license needs one) and keep verbatim copies of
# all upstream license and notice files under `inst/upstream-license/`.
write_license_files <- function(lic_info, src_dir, dest, author) {
  files <- find_license_files(src_dir)
  texts <- files[!grepl("^NOTICE", basename(files), ignore.case = TRUE)]

  if (identical(lic_info$cran_license, "file LICENSE")) {
    write_lf(read_text_file(texts[[1L]]), file.path(dest, "LICENSE"))
  } else if (isTRUE(lic_info$needs_license_file)) {
    notice <- NULL
    for (f in texts) {
      notice <- parse_copyright_notice(read_text_file(f))
      if (!is.null(notice)) break
    }
    if (is.null(notice)) notice <- list(year = format(Sys.Date(), "%Y"), holder = author)
    write_lf(
      c(
        sprintf("YEAR: %s", notice$year),
        sprintf("COPYRIGHT HOLDER: %s", notice$holder),
        sprintf("ORGANIZATION: %s", notice$holder)
      ),
      file.path(dest, "LICENSE")
    )
  }

  if (length(files) > 0L) {
    keep_dir <- file.path(dest, "inst", "upstream-license")
    dir.create(keep_dir, recursive = TRUE, showWarnings = FALSE)
    file.copy(files, file.path(keep_dir, basename(files)), overwrite = TRUE)
  }
  invisible(files)
}
