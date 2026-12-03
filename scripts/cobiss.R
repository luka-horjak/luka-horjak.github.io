# ---------------------------------------------------------------------------
# cobiss.R – builds the Objave page from the COBISS personal bibliography
#
# What it does:
#   1. downloads your bibliography from bib.cobiss.net twice:
#      as BibTeX (the entries) and as XML (the SICRIS typology of each entry)
#   2. cleans the entries for APA (strips "letn.", "št.", "str.", fixes
#      subtitles, theses, brackets ...)
#   3. writes one .bib file per typology into bib/cobiss/
#   4. writes objave.qmd with one section per typology (multibib)
#
# When it runs:
#   - automatically on a full `quarto render` (pre-render step)
#   - NOT during `quarto preview` (the committed files are used)
#   - manually: Rscript scripts/cobiss.R   (from the project root)
# If COBISS cannot be reached, the existing files are kept unchanged.
#
# Do not edit objave.qmd by hand – edit _objave-uvod.qmd instead.
# ---------------------------------------------------------------------------

# ---- settings --------------------------------------------------------------
SICRIS_CODE <- "56403"            # your SICRIS researcher code
PAGE_FILE   <- "objave.qmd"       # generated page
INTRO_FILE  <- "_objave-uvod.qmd" # your own text above the list (hand-edited)
BIB_DIR     <- "bib/cobiss"       # generated .bib files
CSL_FILE    <- "bib/apa.csl"
PAGE_TITLE  <- "Objave"
LANG        <- "slv"              # "slv" or "eng" (language of the typology names)
# ---------------------------------------------------------------------------

# Run only on a full render or when started by hand (not on every preview).
in_quarto  <- nzchar(Sys.getenv("QUARTO_PROJECT_DIR"))
render_all <- Sys.getenv("QUARTO_PROJECT_RENDER_ALL") == "1"
if (in_quarto && !render_all) {
  message("cobiss.R: not a full render, keeping existing publication files.")
  quit(save = "no", status = 0)
}

suppressPackageStartupMessages({
  library(httr2)
  library(xml2)
})

# ---- 1. download -------------------------------------------------------------
# The direct link redirects to a file that is generated on the fly: for the
# first few seconds it is only a "loading" page, so we wait and try again.
fetch_cobiss <- function(query) {
  url <- sprintf("https://bib.cobiss.net/biblioweb/direct/si/%s/cris/%s?%s",
                 LANG, SICRIS_CODE, query)
  resp <- request(url) |> req_timeout(60) |> req_perform()
  file_url <- resp_url(resp)
  body <- resp_body_string(resp, encoding = "UTF-8")
  for (i in 1:20) {
    if (!grepl("ajax-loader", body, fixed = TRUE)) return(body)
    Sys.sleep(3)
    body <- request(file_url) |>
      req_headers(`Cache-Control` = "no-cache") |>
      req_timeout(60) |> req_perform() |>
      resp_body_string(encoding = "UTF-8")
  }
  stop("COBISS did not finish generating the bibliography in time.")
}

# For testing without internet: COBISS_TEST_DIR=folder with cobiss.bib.txt + cobiss.xml
test_dir <- Sys.getenv("COBISS_TEST_DIR")
read_utf8 <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")

downloaded <- tryCatch({
  if (nzchar(test_dir)) {
    list(bib = read_utf8(file.path(test_dir, "cobiss.bib.txt")),
         xml = read_utf8(file.path(test_dir, "cobiss.xml")))
  } else {
    list(bib = fetch_cobiss("formatbib=BibTex&format=T"),
         xml = fetch_cobiss("format=X"))
  }
}, error = function(e) {
  message("cobiss.R: could not download from COBISS (", conditionMessage(e),
          "). Keeping existing publication files.")
  NULL
})
if (is.null(downloaded)) quit(save = "no", status = 0)

# ---- 2. parse ----------------------------------------------------------------
# COBISS writes one field per line:  name = {value},
parse_bib <- function(txt) {
  txt <- gsub("\r", "", txt, fixed = TRUE)
  chunks <- strsplit(txt, "\n(?=@)", perl = TRUE)[[1]]
  chunks <- chunks[grepl("^@", chunks)]
  entries <- lapply(chunks, function(ch) {
    lines <- strsplit(ch, "\n", fixed = TRUE)[[1]]
    head <- regmatches(lines[1], regexec("^@(\\w+)\\{([^,]+),", lines[1]))[[1]]
    m <- regmatches(lines, regexec("^\\s*(\\w+) = \\{(.*)\\},?\\s*$", lines))
    m <- m[lengths(m) == 3]
    list(type   = tolower(head[2]),
         id     = sub(".*:", "", head[3]),
         fields = setNames(vapply(m, `[`, "", 3), vapply(m, `[`, "", 2)))
  })
  entries <- entries[!duplicated(vapply(entries, `[[`, "", "id"))]
  setNames(entries, vapply(entries, `[[`, "", "id"))
}

# Typology sections, in COBISS order. "Sekundarno avtorstvo" (editor, proofreader …)
# has no typology code in its headings and is skipped.
parse_typology <- function(txt) {
  x <- read_xml(txt)
  divs <- xml_find_all(x, "//BiblioDiv[@level='2']")
  rows <- lapply(divs, function(d) {
    heading <- xml_text(xml_find_first(d, "./Title"))
    if (!grepl("^[0-9]+\\.[0-9]+ ", heading)) return(NULL)
    ents <- xml_find_all(d, "./BiblioList/BiblioEntry")
    if (length(ents) == 0) return(NULL)
    data.frame(
      group   = xml_text(xml_find_first(d, "./parent::BiblioDiv/Title")),
      code    = sub(" .*", "", heading),
      heading = heading,
      id      = xml_attr(xml_find_first(ents, "./COBISS"), "id"),
      lang    = xml_attr(xml_find_first(ents, "./Language"), "code"),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

entries  <- parse_bib(downloaded$bib)
typology <- parse_typology(downloaded$xml)

if (length(entries) == 0 || is.null(typology) || nrow(typology) == 0) {
  message("cobiss.R: COBISS returned no entries. Keeping existing publication files.")
  quit(save = "no", status = 0)
}

# ---- 3. clean ----------------------------------------------------------------
# š = š (escaped so the script works with any file encoding)
strip_prefix <- function(v) {
  v <- sub("^\\[?(letn|god|vol|št|br|no|str|f|s|pp|p)\\.\\]?\\s*", "", v, perl = TRUE)
  trimws(gsub("[][]", "", v))
}
# remove square brackets that COBISS uses for inferred data, e.g. "[Ljubljana"
strip_brackets <- function(v) trimws(gsub("[][]", "", v))
# "Naslov : podnaslov" -> "Naslov: podnaslov"
fix_subtitle <- function(v) gsub(" : ", ": ", v, fixed = TRUE)
# characters with a special meaning in (Bib)LaTeX
escape_tex <- function(v) gsub("([&%$#_])", "\\\\\\1", v)

# English is left out on purpose: with langid = english, citeproc would
# Title-Case journal names (e.g. "Govor: Časopis Za Fonetiku").
langid_map <- c(slv = "slovene", ger = "german", hrv = "croatian",
                srp = "serbian", bos = "bosnian", fre = "french", ita = "italian",
                spa = "spanish", rus = "russian", cze = "czech", pol = "polish")

thesis_types <- c("2.08" = "Doktorska disertacija", "2.09" = "Magistrsko delo",
                  "2.10" = "Specialistično delo", "2.11" = "Diplomsko delo")

clean_entry <- function(e, code, lang) {
  f <- e$fields
  type <- e$type

  for (k in intersect(c("volume", "number", "pages"), names(f))) f[[k]] <- strip_prefix(f[[k]])
  for (k in intersect(c("publisher", "address"), names(f))) f[[k]] <- strip_brackets(f[[k]])
  for (k in intersect(c("title", "booktitle", "journal"), names(f))) f[[k]] <- fix_subtitle(f[[k]])

  # editions: APA leaves out the 1st edition; "Različica 1.1" becomes a version
  if ("edition" %in% names(f)) {
    ed <- f[["edition"]]
    if (grepl("^Različica ", ed)) f[["version"]] <- sub("^Različica ", "", ed)
    if (grepl("^1\\.", ed) || grepl("^Različica ", ed)) f <- f[names(f) != "edition"]
  }

  # theses: @book -> @thesis with its type; drop the "[L. Horjak]" publisher
  if (code %in% names(thesis_types)) {
    type <- "thesis"
    f[["type"]] <- thesis_types[[code]]
    f[["title"]] <- sub(":\\s*(doktorska disertacija|magistrsko delo|diplomsko delo|specialistično delo)\\s*$",
                        "", f[["title"]], ignore.case = TRUE)
    f <- f[!names(f) %in% c("publisher", "address")]
  }

  # research data
  if (code %in% c("2.20")) type <- "dataset"

  # talks and other performed works (3.xx): "Title : predavanje na ..., date"
  # -> title + [Predavanje na ..., date]  (APA puts the description in brackets)
  if (startsWith(code, "3.")) {
    type <- "misc"
    pos <- regexpr(": (predavanje|prispevek|gostujo|razstava)", f[["title"]], perl = TRUE)
    if (pos > 0) {
      desc <- substring(f[["title"]], pos + 2)
      f[["title"]] <- substr(f[["title"]], 1, pos - 1)
      f[["type"]] <- paste0(toupper(substr(desc, 1, 1)), substring(desc, 2))
    }
  }

  if (!is.na(lang) && lang %in% names(langid_map)) f[["langid"]] <- langid_map[[lang]]

  # escape special characters (not in doi/url) and protect capitalisation
  for (k in setdiff(names(f), c("doi", "url"))) f[[k]] <- escape_tex(f[[k]])
  for (k in intersect(c("title", "booktitle", "journal"), names(f))) f[[k]] <- paste0("{", f[[k]], "}")

  e$type <- type
  e$fields <- f
  e
}

format_entry <- function(e) {
  f <- e$fields
  paste0("@", e$type, "{cobiss", e$id, ",\n",
         paste0("  ", names(f), " = {", unname(f), "}", collapse = ",\n"),
         "\n}\n")
}

# ---- 4. write files ------------------------------------------------------------
write_if_changed <- function(text, path) {
  old <- if (file.exists(path)) read_utf8(path) else ""
  if (!identical(sub("\n$", "", text), old)) {
    con <- file(path, open = "w", encoding = "UTF-8")
    on.exit(close(con))
    writeLines(text, con, sep = "")
    message("cobiss.R: updated ", path)
  }
}

sentence_case <- function(x) paste0(substr(x, 1, 1), tolower(substring(x, 2)))
section_key   <- function(code) paste0("t", gsub(".", "", code, fixed = TRUE))  # "1.01" -> "t101"

dir.create(BIB_DIR, recursive = TRUE, showWarnings = FALSE)

missing <- setdiff(typology$id, names(entries))
if (length(missing) > 0) message("cobiss.R: no BibTeX for COBISS IDs: ", paste(missing, collapse = ", "))
typology <- typology[typology$id %in% names(entries), ]

sections <- unique(typology[, c("group", "code", "heading")])
bib_files <- character(0)
for (i in seq_len(nrow(sections))) {
  code <- sections$code[i]
  rows <- typology[typology$code == code, ]
  text <- paste(vapply(seq_len(nrow(rows)), function(j)
    format_entry(clean_entry(entries[[rows$id[j]]], code, rows$lang[j])), ""), collapse = "\n")
  path <- file.path(BIB_DIR, paste0(section_key(code), ".bib"))
  write_if_changed(text, path)
  bib_files[section_key(code)] <- path
}

# remove .bib files of typologies that no longer exist
old_files <- list.files(BIB_DIR, pattern = "\\.bib$", full.names = TRUE)
unlink(setdiff(old_files, bib_files))

# the hand-edited intro file must exist for the include to work
if (!file.exists(INTRO_FILE)) write_if_changed("", INTRO_FILE)

yaml <- c(
  "---",
  "# GENERATED by scripts/cobiss.R - do not edit; your own text goes in _objave-uvod.qmd",
  sprintf('title: "%s"', PAGE_TITLE),
  "filters:",
  "  - multibib",
  "validate-yaml: false",
  "citeproc: false",
  sprintf("csl: %s", CSL_FILE),
  "nocite: |",
  "  @*",
  "bibliography:",
  sprintf("  %s: %s", names(bib_files), unname(bib_files)),
  "---"
)
body <- c("", sprintf("{{< include %s >}}", INTRO_FILE))
for (g in unique(sections$group)) {
  body <- c(body, "", paste("##", sentence_case(g)))
  for (code in sections$code[sections$group == g]) {
    body <- c(body, "", paste("###", sections$heading[sections$code == code]), "",
              sprintf("::: {#refs-%s}", section_key(code)), ":::")
  }
}
write_if_changed(paste0(paste(c(yaml, body), collapse = "\n"), "\n"), PAGE_FILE)

message(sprintf("cobiss.R: %d publications in %d sections.", nrow(typology), nrow(sections)))
