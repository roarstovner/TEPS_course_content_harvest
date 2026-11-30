# R/extract_fulltext.R
# The plan text (`extracted_text`) of each harvested page: the page's blocks
# (R/blocks.R) as text, or for pages without HTML the text the harvest kept.

# Characters that change how text matches but not what it says, made the same
# before a page is read (2026-11-19), so that blocks, headings, sections, the
# anonymizer and the plan id all see the same text: letters in Unicode NFC
# ("a" + combining ring U+030A becomes "å": 447 such in 181 teacher-ed plans,
# which a search for "å" and the heading and name patterns miss), without
# soft hyphens (U+00AD, 306 in 57 plans: they split words), zero-width
# spaces (U+200B, 366 in 205 plans), byte order marks (U+FEFF, 15 nla plans)
# and left-to-right/right-to-left marks (U+200E/F). Literal or as an HTML
# entity. Used on the HTML or text a page is read from (page_blocks()) and on
# the text kept without blocks (extract_fulltext_from_raw()).
.invisible_chars <- paste0("[\\x{00AD}\\x{200B}\\x{200E}\\x{200F}\\x{FEFF}]|",
                           "&(?:shy|ZeroWidthSpace|lrm|rlm|#(?:173|8203|8206|8207|65279)|",
                           "#x0*(?:ad|200b|200e|200f|feff));")

# C1 control characters (U+0080-U+009F) are Windows-1252 characters read as
# Latin-1 (2026-11-29: 370 teacher-ed plans at ntnu, uit and usn, mostly
# "•" and "–", so "2–3 fagtekster" read "23 fagtekster"). Literal, as most
# are, or as &#128;-&#159;, which libxml2 decodes literally where HTML5 reads
# Windows-1252: they become the Windows-1252 character, and the five
# positions it leaves undefined go. Two other uses come first: a pair
# U+0098 ... U+009C marks the non-sorting words of a library record
# (usn reading lists, "\u0098The\u009c dragon") and goes, and "Ì" (U+00CC)
# before one is a UTF-8 combining mark read as Latin-1 ("JuÌ\u0088rgen" is
# "Ju" + U+0308, so NFC makes "Jürgen"). Before NFC, in clean_chars().
.c1 <- intToUtf8(0x80:0x9f, multiple = TRUE)
.c1_to <- strsplit("€\u0081‚ƒ„…†‡ˆ‰Š‹Œ\u008dŽ\u008f\u0090‘’“”•–—˜™š›œ\u009džŸ", "")[[1]]
.c1_to[c(2, 14, 16, 17, 30)] <- ""
# Only the strings that hold one are rewritten: the 128 replacements on every
# page's whole HTML made the blocks step about 75 times slower (build of
# 2026-11-29).
.fix_c1 <- function(x) {
  i <- which(stringi::stri_detect_regex(x, "[\u0080-\u009f]|&#(?:1[2-5][0-9]|[xX]0*[89][0-9a-fA-F]);"))
  if (!length(i)) return(x)
  y <- stringi::stri_replace_all_regex(x[i], "\u0098([^\u0098\u009c]*)\u009c", "$1")
  x[i] <- stringi::stri_replace_all_fixed(
    y, c(paste0("\u00cc", .c1), paste0("&#", 128:159, ";"), sprintf("&#x%x;", 128:159), .c1),
    c(intToUtf8(0x300:0x31f, multiple = TRUE), rep(.c1_to, 3)), vectorize_all = FALSE,
    opts_fixed = stringi::stri_opts_fixed(case_insensitive = TRUE))
  x
}
clean_chars <- function(x) {
  stringi::stri_replace_all_regex(stringi::stri_trans_nfc(.fix_c1(x)), .invisible_chars, "",
                                  opts_regex = stringi::stri_opts_regex(case_insensitive = TRUE))
}

# Parse HTML without script/style text (ntnu's "function toggleRooms(...)"
# ended up in assessment; uit's page scripts) or form widgets
# (uib's semester picker "Vel emnebeskrivelse for semester 2027 Vår ...").
# Used by both fulltext and section extraction.
# html_text2() and the block walker drop a <br> inside an inline element and
# glue the words around it (uit's "Karakterregel:A–E", uib's
# "KunnskaparStudenten"), so such a <br> becomes a space.
# A table is one line per row, cells separated by tabs (an exam table: one
# line per exam). html_text2() reads a table whose rows sit in
# thead/tbody/tfoot as inline text and runs it together
# ("FormAndelHjemmeeksamen40%"), so the wrappers go; a cell's <div>s and
# <br>s would break its row, so each cell becomes its text on one line. No
# section heading sits in a table cell.
.read_doc <- function(html) {
  doc <- rvest::read_html(html)
  xml2::xml_remove(rvest::html_elements(doc, "script, style, noscript, select, label"))
  # MF's editor writes <list><listitem> for lists, which html_text2() runs
  # together ("Luthersk prestetjeneste i dagPastoralteologi")
  xml2::xml_set_name(xml2::xml_find_all(doc, "//list"), "ul")
  xml2::xml_set_name(xml2::xml_find_all(doc, "//listitem"), "li")
  # NHH's editor writes a link as <webLink><href>URL</href><linkName>label
  # </linkName></webLink>, read as URL and label glued to each other and to
  # the words around ("materialhttps://...https://...and"): it becomes its
  # label, else its URL, between spaces (none before "." or after "(")
  for (w in xml2::xml_find_all(doc, "//weblink")) {
    txt <- stringr::str_squish(xml2::xml_text(xml2::xml_find_all(w, "linkname | href")))
    txt <- c(rev(txt[nzchar(txt)]), "")[1]  # the linkname follows the href
    before <- xml2::xml_text(xml2::xml_find_first(w, "preceding::text()[1]"))
    after <- xml2::xml_text(xml2::xml_find_first(w, "following::text()[1]"))
    xml2::xml_remove(xml2::xml_contents(w))
    xml2::xml_set_name(w, "span")
    xml2::xml_text(w) <- paste0(if (!grepl("[([]$", before)) " ", txt,
                                if (!grepl("^[].,;:!?)]", after)) " ")
  }
  inline_br <- xml2::xml_find_all(doc, paste0("//", .inline_tags, "/br", collapse = " | "))
  xml2::xml_text(inline_br) <- " "
  for (w in rvest::html_elements(doc, "thead, tbody, tfoot")) {
    for (k in xml2::xml_contents(w)) xml2::xml_add_sibling(w, k, .where = "before")
    xml2::xml_remove(w)
  }
  for (cell in rvest::html_elements(doc, "td, th")) {
    txt <- stringr::str_squish(rvest::html_text2(cell))
    xml2::xml_remove(xml2::xml_contents(cell))
    xml2::xml_text(cell) <- txt
  }
  doc
}

#' Extract course plan text from the raw harvest
#'
#' One place for how `extracted_text` is made from what the harvest stored,
#' used by the harvest strategies and by the {targets} pipeline. A page
#' with HTML is read into blocks (R/blocks.R) and the blocks are its text,
#' so the text and the sections come from one reading of the page. USN
#' renders its pages in Chrome and keeps the text; rows the harvest filled from
#' a PDF (uis archive plans, steiner) have no `html`: their stored text is the
#' raw data and is returned as is (the PDF itself was not kept until
#' 2026-10-16; uis keeps it since, steiner since 2026-11-06, in the raw store's
#' `pdf` column).
#'
#' @param df Harvested rows of one institution (`html`, `course_id`;
#'   `extracted_text` for PDF rows).
#' @param config Institution config from get_institution_config().
#' @return Character vector of extracted text, one per row.
extract_fulltext_from_raw <- function(df, config) {
  stored <- df[["extracted_text"]] %||% rep(NA_character_, nrow(df))
  html <- df[["html"]] %||% rep(NA_character_, nrow(df))
  clean_chars(switch(config$strategy,
    noop       = rep(NA_character_, nrow(df)),
    pdf_split  = stored,
    shadow_dom = .cleanup_usn_text(html),
    {
      cfg <- .block_cfg(config)
      # a parsed page is freed (C memory, libxml2) only when R collects its
      # garbage, which it does seldom with a year's pages in memory: a
      # collection every 500 pages keeps the parsed pages from piling up
      vapply(seq_len(nrow(df)), function(i) {
        if (i %% 500L == 0L) gc()
        if (is.na(html[i]) || !nzchar(html[i])) return(stored[i])
        page_fulltext(page_blocks(html[i], NA, cfg, df$course_id[i]), config)
      }, character(1))
    }
  ))
}

#' The extracted_text of a page from its blocks
#'
#' @param blocks Block table from page_blocks().
#' @param config Institution config; its `post_fn` cuts what the blocks
#'   cannot leave out (uit's year picker and contact block).
#' @param facts Whether the title and facts box (`facts` blocks) are in the
#'   text. Without them it is the plan text for the plan id, the shell rule
#'   and the sections' text fallback.
#' @return Character(1), NA when there is no text.
page_fulltext <- function(blocks, config, facts = TRUE) {
  if (!facts) blocks <- blocks[!blocks$facts %in% TRUE, ]
  text <- .blocks_text(blocks)
  if (!is.na(text) && !is.null(config$post_fn)) text <- config$post_fn(text)
  if (is.na(text) || !nzchar(trimws(text))) NA_character_ else text
}

.pre_uit <- function(txt) {
  # the responsible unit in the contact block, without its e-mail, stays,
  # on two lines as ntnu has it (a .drop heading, so in no section)
  unit <- stringr::str_match(txt, paste0("\\n(Ansvarlig enhet|Responsible unit):[ \\t]*",
                                         "([^\\n]*?)[ \\t]*(?:E-post:[^\\n]*)?(?:\\n|$)"))
  txt <- txt |>
    # Banner on plans from earlier semesters
    stringr::str_remove(paste0("(?m)^[ \\t]*(?:OBS! Dette emnet tilhører et tidligere semester / år|",
                               "NOTE! This course belongs to a previous semester/year)\\s*")) |>
    # From a plan component that failed to render, or the year picker and the
    # contact block (staff names, titles, e-mails), to the end
    stringr::str_remove(paste0("(?s)\\n?(?:Error rendering component|Andre år og semester|",
                               "Previous years and semesters|Kontakt oss)\\b.*$")) |>
    # A heading left alone means the plan itself did not render
    stringr::str_remove("^(?:Om emnet|About the course)\\s*$") |>
    stringr::str_trim()
  if (is.na(unit[, 3]) || !nzchar(unit[, 3]) || !nzchar(txt)) return(txt)
  paste0(txt, "\n\n", unit[, 2], "\n", unit[, 3])
}

#' Parse UiS semester dropdown to discover available years and their URLs
#'
#' @param raw_html Character string of the base course page HTML
#' @return A tibble with columns: label, url, type ('html' or 'pdf'), year (integer)
.parse_uis_semester_dropdown <- function(raw_html) {
  if (is.na(raw_html) || !nzchar(raw_html)) {
    return(tibble::tibble(label = character(), url = character(),
                          type = character(), year = integer()))
  }

  doc <- rvest::read_html(raw_html)
  sel <- rvest::html_element(doc, "select#fs-semester-select")
  if (length(sel) == 0) {
    return(tibble::tibble(label = character(), url = character(),
                          type = character(), year = integer()))
  }

  options <- rvest::html_elements(sel, "option")
  if (length(options) == 0) {
    return(tibble::tibble(label = character(), url = character(),
                          type = character(), year = integer()))
  }

  values <- rvest::html_attr(options, "value")
  labels <- trimws(rvest::html_text(options))

  # Determine type: absolute URLs starting with http are PDFs, relative are HTML
  type <- dplyr::if_else(grepl("^https?://", values), "pdf", "html")

  # For HTML options, prepend base URL
  urls <- dplyr::if_else(
    type == "html",
    paste0("https://www.uis.no", values),
    values
  )

  # Extract year from label: "2025 - 2026" → 2025 (autumn start year)
  year <- as.integer(stringr::str_extract(labels, "^\\d{4}"))

  # Parse data-older JSON for even older entries
  older_json <- rvest::html_attr(sel, "data-older")
  if (!is.na(older_json) && older_json != "[]" && nzchar(older_json)) {
    older <- jsonlite::fromJSON(older_json, simplifyDataFrame = FALSE)
    if (length(older) > 0) {
      older_labels <- purrr::map_chr(older, "label", .default = NA_character_)
      older_urls   <- purrr::map_chr(older, "url", .default = NA_character_)
      older_years  <- as.integer(stringr::str_extract(older_labels, "^\\d{4}"))
      older_type   <- rep("pdf", length(older))

      labels <- c(labels, older_labels)
      urls   <- c(urls, older_urls)
      type   <- c(type, older_type)
      year   <- c(year, older_years)
    }
  }

  tibble::tibble(label = labels, url = urls, type = type, year = year)
}

#' Extract text from a PDF file
#'
#' @param pdf_raw Raw bytes of a PDF file (from httr2 response body)
#' @return Character string of extracted text
extract_fulltext_pdf <- function(pdf_raw) {
  safe <- purrr::possibly(.extract_fulltext_pdf_one, otherwise = NA_character_)
  purrr::map_chr(pdf_raw, safe)
}

.extract_fulltext_pdf_one <- function(pdf_raw) {
  if (is.null(pdf_raw) || length(pdf_raw) == 0) return(NA_character_)

  tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(pdf_raw, tmp)

  pages <- pdftools::pdf_text(tmp)
  if (length(pages) == 0) return(NA_character_)

  txt <- paste(pages, collapse = "\n")
  txt <- stringr::str_replace_all(txt, "\\n{3,}", "\n\n")
  txt <- stringr::str_trim(txt)
  if (!nzchar(txt)) NA_character_ else txt
}

.cleanup_usn_text <- function(raw_html) {
  raw_html |>
    stringr::str_remove_all("keyboard_backspace") |>
    # Banner left from the page shown before: the resolver keeps only pages
    # whose "Undervisningsstart" is the requested semester, and these show
    # that semester's plan without the banner when loaded again (6 pages)
    stringr::str_remove(paste0("MERK:\\s*Emneplanen for dette semesteret er ikke klar ennå\\.\\s*",
                               "For at du skal få et inntrykk av hva emnet inneholder, viser vi ",
                               "derfor emneplanen fra et tidligere semester\\.\\s*")) |>
    # the same banner on a page in English
    stringr::str_remove(paste0("Note:\\s*The course plan for this semester is not available yet\\.\\s*",
                               "To give you an idea about the course content, here.s the course ",
                               "plan from a previous semester\\.\\s*")) |>
    stringr::str_replace_all("(?m)^[ \\t]+|[ \\t]+$", "") |>
    stringr::str_replace_all("\\n{3,}", "\n\n") |>
    stringr::str_trim()
}

# --- VID: the plans as JSON ----------------------------------------------------
# VID's course page (Enonic XP, react4xp) renders the plan in the browser from
# JSON in its script tag: the course (title, code, credits, language, campus,
# duration, programmes) and `plans`, one per year and semester the course is
# taught in (spring 2024 on; checked 2026-11-01), each a list of articleBlocks:
# paragraphs (title, HTML) and accordions (title, items of title and HTML).

# The course object of a VID page's JSON (the one holding `plans`), or NULL.
vid_course_json <- function(html) {
  if (is.na(html) || !nzchar(html)) return(NULL)
  json <- rvest::html_text(rvest::html_element(rvest::read_html(html), "script[data-react4xp-ref='root']"))
  if (is.na(json)) return(NULL)
  find <- function(o) {
    if (!is.list(o)) return(NULL)
    if (!is.null(o[["plans"]])) return(o)
    for (v in o) if (!is.null(r <- find(v))) return(r)
    NULL
  }
  find(jsonlite::fromJSON(json, simplifyVector = FALSE))
}

# A VID plan with text: one with articleBlocks (many spring 2024 entries
# have none).
vid_has_text <- function(plan) length(plan[["articleBlocks"]]) > 0

#' The plan of a VID offering as HTML
#'
#' The `html_fn` of vid: the plan of the offering's year and semester (from
#' its course id) in the page's JSON, as <main> with the title (the plan's
#' own, titleHistory), a facts list (dl.facts) and an h2 with its HTML for
#' each paragraph and accordion item.
#'
#' @param html The stored page.
#' @param course_id The offering ("vid_VULS8001-1_2025_autumn_1").
#' @return Character(1), NA when the page has no plan with text for the term.
vid_plan_html <- function(html, course_id) {
  term <- stringr::str_match(course_id %||% NA_character_, "_(\\d{4})_(spring|autumn)_\\d+$")
  course <- if (!is.na(term[1, 1])) vid_course_json(html)
  semester <- c(spring = "Vår", autumn = "Høst")[term[1, 3]]
  plan <- Filter(function(p) identical(p[["year"]], term[1, 2]) && identical(p[["semester"]], unname(semester)) &&
                   vid_has_text(p), course[["plans"]])
  if (!length(plan)) return(NA_character_)
  plan <- plan[[1]]
  esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", as.character(x))))
  facts <- c(Emnekode = course[["code"]], Studiepoeng = course[["points"]],
             "Undervisningsspråk" = course[["language"]], Studiested = plan[["campus"]],
             Varighet = course[["duration"]],
             "Tilhører" = paste(vapply(course[["studyProgrammes"]], function(p) p[["title"]] %||% "", ""),
                                collapse = ", "))
  facts <- facts[nzchar(facts)]
  items <- unlist(lapply(plan[["articleBlocks"]], function(b) {
    x <- b[[b[["_selected"]] %||% ""]]
    if (length(x[["accordionItemSet"]])) x[["accordionItemSet"]] else list(x)
  }), recursive = FALSE)
  title <- vapply(items, function(i) i[["title"]] %||% "", "")
  content <- vapply(items, function(i) {
    x <- i[["content"]]
    (if (is.list(x)) x[["processedHtml"]] else x) %||% ""
  }, "")
  fact <- title %in% vid_fact_items
  body <- paste0(ifelse(nzchar(title), paste0("<h2>", esc(title), "</h2>"), ""), "<div>", content, "</div>")
  paste0("<html><body><main><h1>", esc(plan[["titleHistory"]] %||% course[["title"]]), "</h1>\n",
         "<dl class='facts'>", paste0("<dt>", names(facts), "</dt><dd>", esc(facts), "</dd>", collapse = ""),
         paste0("<dt>", esc(title[fact]), "</dt><dd>", content[fact], "</dd>", collapse = ""),
         "</dl>\n", paste(body[!fact], collapse = "\n"), "</main></body></html>")
}

# Items of a VID plan that are its facts box: course type (compulsory or
# elective, in which programmes), compulsory teaching (a bare yes or no; the
# requirements themselves are under "Obligatoriske aktiviteter"), workload,
# and whether and how the course is open on its own. They go to the facts
# list, so they are in course_plan, in no section and not in the plan id, as
# Nord's "Type emne" and UiA's admission flags are.
vid_fact_items <- c("Emnetype", "Obligatorisk undervisning", "Totalt antall studentarbeidstimer",
                    "Tilbys som enkeltemne", "Opptak til enkeltemne")
