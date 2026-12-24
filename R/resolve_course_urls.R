#' Resolve course URLs that can't be determined from metadata alone
#'
#' Some institutions (like USN) require trial-and-error to discover valid URLs.
#' This function takes courses with NA urls and attempts to discover them.
#'
#' @param df A tibble with course_id and url columns
#' @param checkpoint_path The institution's URL checkpoint folder
#'   (checkpoint_dir(inst, "urls")); its sibling "discovery" holds the course
#'   codes UiT, hivolda and NHH have looked up (discover_codes()). Set to NULL to
#'   disable checkpointing (useful for testing).
#' @param .progress Show progress bar
#' @return df with url column filled in where possible
resolve_course_urls <- function(df,
                                checkpoint_path = checkpoint_dir(df$institution[1], "urls"),
                                .progress = TRUE) {
  # Guardrails
  if (!all(c("course_id", "url", "institution") %in% names(df))) {
    stop("df must contain: course_id, url, institution")
  }

  # Only process rows where url is NA
  needs_resolution <- df |> dplyr::filter(is.na(url))

  if (nrow(needs_resolution) == 0) {
    return(df)
  }

  # Load checkpoint if exists (unless checkpointing disabled)
  checkpoint <- if (!is.null(checkpoint_path)) {
    read_checkpoint(checkpoint_path, "course_id", needs_resolution$course_id)
  }
  checkpoint <- checkpoint[!duplicated(checkpoint$course_id, fromLast = TRUE), ]

  # Skip courses already resolved in checkpoint
  n_needs_resolution <- nrow(needs_resolution)
  if (!is.null(checkpoint)) {
    needs_resolution <- dplyr::anti_join(needs_resolution, checkpoint, by = "course_id")
  }

  # Return early if nothing left to resolve (all in checkpoint)
  if (nrow(needs_resolution) == 0) {
    cli::cli_alert_success("All {n_needs_resolution} courses found in checkpoint")
    # Merge checkpoint data back into df
    update_cols <- intersect(c("course_id", "url", "html"), names(checkpoint))
    if ("html" %in% names(checkpoint) && !"html" %in% names(df)) {
      df <- df |> dplyr::mutate(html = NA_character_)
    }
    return(df |>
      dplyr::rows_update(
        checkpoint |> dplyr::select(dplyr::all_of(update_cols)),
        by = "course_id",
        unmatched = "ignore"
      ))
  }

  # Dispatch to institution-specific batch resolvers (enables reuse of chromium sessions)
  n_from_checkpoint <- n_needs_resolution - nrow(needs_resolution)
  if (n_from_checkpoint > 0) {
    cli::cli_alert_info("Found {n_from_checkpoint} courses in checkpoint, resolving {nrow(needs_resolution)} remaining")
  }

  discovery <- if (!is.null(checkpoint_path)) file.path(dirname(checkpoint_path), "discovery")
  resolve_batch <- function(df, inst, checkpoint_path, .progress) {
    if (inst == "usn") {
      resolve_urls_usn_batch(df, checkpoint_path = checkpoint_path, .progress = .progress)
    } else if (inst == "hivolda") {
      resolve_urls_hivolda_batch(df, .progress = .progress, checkpoint = discovery)
    } else if (inst == "uit") {
      resolve_urls_uit_batch(df, .progress = .progress, checkpoint = discovery)
    } else if (inst == "uio") {
      resolve_urls_uio_batch(df)
    } else if (inst == "hiof") {
      resolve_urls_hiof_batch(df)
    } else if (inst == "himolde") {
      resolve_urls_himolde_batch(df)
    } else if (inst == "phs") {
      resolve_urls_phs_batch(df)
    } else if (inst %in% c("uia", "nih")) {
      resolve_urls_english_tree_batch(df, inst)
    } else if (inst == "fhs") {
      resolve_urls_fhs_batch(df, .progress = .progress, checkpoint = discovery)
    } else if (inst == "nhh") {
      resolve_urls_nhh_batch(df, .progress = .progress, checkpoint = discovery)
    } else if (inst == "nmh") {
      resolve_urls_nmh_batch(df)
    } else if (inst == "vid") {
      resolve_urls_vid_batch(df, .progress = .progress, checkpoint = discovery)
    } else if (inst == "fjellhaug") {
      resolve_urls_fjellhaug_batch(df)
    } else if (inst == "aho") {
      resolve_urls_aho_batch(df)
    } else if (inst == "onh") {
      resolve_urls_onh_batch(df)
    } else if (inst == "barrattdue") {
      resolve_urls_barrattdue_batch(df)
    } else {
      df |> dplyr::mutate(url = NA_character_)
    }
  }

  resolved <- needs_resolution |>
    dplyr::group_by(institution) |>
    dplyr::group_modify(~ resolve_batch(.x, .y$institution, checkpoint_path, .progress)) |>
    dplyr::ungroup()

  # Append the offerings resolved now to the checkpoint (only if checkpointing
  # enabled), but those USN's resolver appended as it went
  if (!is.null(checkpoint_path)) {
    saved <- read_checkpoint(checkpoint_path, "course_id", resolved$course_id)$course_id
    new <- resolved[!resolved$course_id %in% saved, ]
    checkpoint_append(dplyr::select(new, dplyr::any_of(c("course_id", "url", "html"))), checkpoint_path)
    cli::cli_alert_success("Checkpoint: {nrow(new)} courses added")
  }

  # Merge back into original df: the rows resolved now and the checkpoint's
  # rows of the offerings resolved before (USN includes html, others may not)
  cols <- c("course_id", "url", "html")
  merged <- dplyr::bind_rows(
    if (!is.null(checkpoint)) {
      checkpoint |>
        dplyr::filter(course_id %in% df$course_id) |>
        dplyr::select(dplyr::any_of(cols))
    },
    resolved |> dplyr::select(dplyr::any_of(cols))
  )
  merged <- merged[!duplicated(merged$course_id, fromLast = TRUE), ]

  # Ensure df has html column if the merged rows have it
  if ("html" %in% names(merged) && !"html" %in% names(df)) {
    df <- df |> dplyr::mutate(html = NA_character_)
  }

  df |>
    dplyr::rows_update(merged, by = "course_id", unmatched = "ignore")
}

#' The semester pages of course codes, each code's page read once
#'
#' UiT and hivolda list a course's semester pages on one page per course
#' code. A code looked up before is read from the discovery checkpoint `dir`
#' instead, so a harvest that takes its years one at a time (harvest_all())
#' asks for each code's page once (UiT: about 13,000 codes, 16 hours). A
#' code without pages, or whose page is not found, is kept as a row without
#' url; a code whose page fails is not, and is asked for again next time. A
#' site that refuses the harvest or does not answer stops it (outage_watch()),
#' with the codes looked up before in the checkpoint.
#'
#' @param codes Course codes
#' @param discover Function of a code: its pages, a tibble with the columns of
#'   `none` (an error for a page that fails)
#' @param dir Discovery checkpoint folder (checkpoint_dir(inst,
#'   "discovery")), or NULL for none; appended every `save_every` codes
#' @param config Institution config (its pause between requests)
#' @param none The columns of the result, as a tibble without rows: the code
#'   first, and `url`
#' @param .progress Show progress bar
#' @return Tibble with the columns of `none`: the pages found
discover_codes <- function(codes, discover, dir = NULL, config = NULL, save_every = 50, .progress = TRUE,
                           none = tibble::tibble(course_code = character(), year = integer(),
                                                 semester_name = character(), url = character())) {
  codes <- unique(codes)
  key <- names(none)[1]
  have <- if (!is.null(dir)) read_checkpoint(dir, key, codes)
  todo <- setdiff(codes, have[[key]])
  cli::cli_alert_info("Discovering URLs for {length(todo)} course codes ({length(codes) - length(todo)} in the checkpoint)")

  found <- pending <- list()
  save <- function() {
    if (!is.null(dir)) checkpoint_append(dplyr::bind_rows(unname(pending)), dir)
    pending <<- list()
  }
  on.exit(save())   # also after an error or an interrupt
  if (.progress && length(todo)) pb <- cli::cli_progress_bar(total = length(todo))
  watch <- outage_watch(config)
  for (code in todo) {
    without <- vctrs::vec_init(none, 1)
    without[[key]] <- code
    pending[[code]] <- found[[code]] <- tryCatch({
      polite_pause(config$request_delay)
      x <- discover(code)
      watch()
      if (nrow(x)) x else without
    }, error = function(e) {
      watch(e)
      if (http_status_of(e) %in% c(404L, 410L)) return(without)
      cli::cli_alert_warning("Failed to fetch listing for {code}: {conditionMessage(e)}")
      NULL
    })
    if (length(pending) >= save_every) save()
    if (.progress) cli::cli_progress_update(id = pb)
  }
  out <- dplyr::bind_rows(unname(c(list(none, have), found)))
  out[!is.na(out$url), names(none)]
}

#' Resolve URLs for a batch of Hivolda courses
#'
#' For each unique course_code, fetches the base page /emne/{CODE} and parses
#' the "Semestre" section to find semester-specific version URLs.
#' Link text uses Nynorsk ("Haust") which is mapped to Bokmål ("Høst").
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param .progress Show progress bar
#' @param checkpoint Discovery checkpoint folder (discover_codes()), or NULL
#' @return df with url column filled in where possible
resolve_urls_hivolda_batch <- function(df, .progress = TRUE, checkpoint = NULL) {
  if (nrow(df) == 0) return(df |> dplyr::mutate(url = NA_character_))

  lookup <- discover_codes(df$course_code, function(code) {
    hivolda_semester_pages(site_html(paste0("https://www.hivolda.no/emne/", code)), code)
  }, checkpoint, get_institution_config("hivolda"), .progress = .progress)

  if (nrow(lookup) == 0) {
    cli::cli_alert_warning("No semester URLs discovered")
    return(df |> dplyr::mutate(url = NA_character_))
  }

  lookup <- lookup |>
    dplyr::distinct(course_code, year, semester_name, .keep_all = TRUE)
  cli::cli_alert_success("Discovered {nrow(lookup)} semester URLs across {length(unique(df$course_code))} course codes")

  # Join lookup to df, replacing the NA url column
  df |>
    dplyr::select(-url) |>
    dplyr::left_join(lookup, by = c("course_code", "year", "semester_name"))
}

# The semester pages a Hivolda course page links to, /emne/{CODE}/{ID}, by
# the link text ("2024 Haust", "2023 Vår"; Nynorsk "Haust" is "Høst").
hivolda_semester_pages <- function(page, code) {
  links <- rvest::html_elements(page, "a")
  links <- links[grepl(paste0("/emne/", code, "/\\d+"), rvest::html_attr(links, "href"))]
  m <- stringr::str_match(trimws(rvest::html_text2(links)), "(\\d{4})\\s+(\\S+)")
  tibble::tibble(
    course_code = code, year = as.integer(m[, 2]),
    semester_name = dplyr::recode_values(tolower(m[, 3]), "haust" ~ "Høst", "vår" ~ "Vår", default = m[, 3]),
    url = paste0("https://www.hivolda.no", rvest::html_attr(links, "href"))
  )[!is.na(m[, 1]), ]
}

#' Resolve URLs for a batch of HiOF courses from the site's folder listings
#'
#' A HiOF page is /studier/emner/{folder}/{year}/{var|host}/{code}.html, in a
#' faculty or department folder that DBH does not give and that changed with
#' the reorganisations (lusp/slik/, iio/ing/, nta/, videre/); a course no
#' longer taught moves to /studier/emner/historiske-emner/{hv|ir|it|lu|oss}/
#' with its years (up to 2024 there), and some sit in another faculty's folder
#' (hsb1209 in ir/). A course taught in English may have its page only in
#' the English tree, /english/studies/courses/{folder}/{year}/{spring|autumn}/
#' (historical-courses/ for historiske-emner/). vortex_course_index() lists
#' the pages of the offerings' years in both trees, and of the year before a
#' spring offering's (a course over two semesters is filed under its autumn;
#' harvest_all() resolves one year at a time); vortex_match_urls() picks the
#' offering's, the teacher-education folders' URL (add_course_url_hiof())
#' first.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param index Pages and year folders read, from vortex_course_index()
#' @return df with url filled in where possible
resolve_urls_hiof_batch <- function(df, index = vortex_course_index(
                                      unique(c(df$year, df$year[df$semester_name %in% "Vår"] - 1L)),
                                      c("https://www.hiof.no/studier/emner/", "https://www.hiof.no/english/studies/courses/"),
                                      get_institution_config("hiof"))) {
  cli::cli_alert_info("HiOF: {nrow(index$pages)} pages in {length(index$read)} year folders")
  vortex_match_urls(df, index, as.character(add_course_url_hiof(df$course_code, df$year, df$semester_name)))
}

#' Resolve URLs for a batch of Høgskolen i Molde courses from its folder listings
#'
#' As HiOF's (resolve_urls_hiof_batch()): a page is
#' /studier/emner/{folder}/{year}/{var|host}/{code}.html, in a department
#' folder DBH does not give (os/, log/, hs/, euv/ for continuing education),
#' and a course taught in English may have its page only in the English tree,
#' /english/studies/courses/{folder}/{year}/{spring|autumn}/ (checked
#' 2026-10-31: adm120). A course over two semesters has one page, under its
#' autumn ("LOG954 Masteroppgave (Høst 2022–Vår 2023)"), so the listings of
#' the year before a spring offering's are read too.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param index Pages and year folders read, from vortex_course_index()
#' @return df with url filled in where possible
resolve_urls_himolde_batch <- function(df, index = vortex_course_index(
                                         unique(c(df$year, df$year[df$semester_name %in% "Vår"] - 1L)),
                                         c("https://www.himolde.no/studier/emner/",
                                           "https://www.himolde.no/english/studies/courses/"),
                                         get_institution_config("himolde"))) {
  cli::cli_alert_info("HiMolde: {nrow(index$pages)} pages in {length(index$read)} year folders")
  vortex_match_urls(df, index)
}

#' Resolve URLs for a batch of PHS courses from its folder listings
#'
#' As HiMolde's (resolve_urls_himolde_batch()), without department folders:
#' a page is /studier/emner/{year}/{var|host}/{code}.html, from 2022, or
#' /english/studies/courses/{year}/{spring|autumn}/{code}.html. The listings
#' hold every page (checked 2026-11-02: offerings they do not list answer
#' 404), about a quarter of DBH's offerings of 2024 and 2025. A course over
#' two semesters is filed under its autumn.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param index Pages and year folders read, from vortex_course_index()
#' @return df with url filled in where possible
resolve_urls_phs_batch <- function(df, index = vortex_course_index(
                                     unique(c(df$year, df$year[df$semester_name %in% "Vår"] - 1L)),
                                     c("https://www.politihogskolen.no/studier/emner/",
                                       "https://www.politihogskolen.no/english/studies/courses/"),
                                     get_institution_config("phs"))) {
  cli::cli_alert_info("PHS: {nrow(index$pages)} pages in {length(index$read)} year folders")
  vortex_match_urls(df, index)
}

#' Resolve URLs for a batch of UiA or NIH courses: the Norwegian page, or
#' the English tree's where the Norwegian page is missing
#'
#' A UiA or NIH page is /studier/emner/{year}/{var|host}/{code}.html
#' (add_course_url_uia(), add_course_url_nih()), but a course taught in
#' English may have its page only in the English tree,
#' /english/studies/courses/{year}/{spring|autumn}/{code}.html (checked
#' 2026-11-23: UiA's MF-102 and NIH's LKI152 answer 404 on the Norwegian
#' path, 200 there). The English tree also holds a translation of most
#' courses that have a Norwegian page (UiA: some 1,600 English pages a year,
#' two thirds of them with a Norwegian page that answered 200), so the
#' English page is taken only where the Norwegian URL answered 404 when last
#' requested (raw_not_found_urls()): a course-year new to the harvest gets the
#' Norwegian URL first, and a retry (`retry = "not_found"`) the English page.
#' vortex_course_index() lists the English tree's pages of the offerings'
#' years; the page must be of the offering's year and semester. The Norwegian
#' listings are not read: UiA's stop at 500 pages, so they cannot tell that a
#' page is missing.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param inst "uia" or "nih"
#' @param index Pages of the English tree, from vortex_course_index()
#' @param gone The Norwegian URLs that answered 404, from raw_not_found_urls()
#' @return df with url filled in
resolve_urls_english_tree_batch <- function(df, inst, index = NULL, gone = raw_not_found_urls(inst)) {
  built <- as.character(switch(inst, uia = add_course_url_uia, nih = add_course_url_nih)(
    df$course_code, df$year, df$semester_name))
  df$url <- built
  if (!any(built %in% gone)) return(df)
  index <- index %||% vortex_course_index(unique(df$year[built %in% gone]),
                                          sub("/studier/emner/.*", "/english/studies/courses/", built[1]),
                                          get_institution_config(inst))
  # the page's code as the builder writes it (UiA without DBH's -G suffix,
  # NIH without the Norwegian letters)
  key <- paste(sub("\\.html$", "", basename(built)), df$year, semester_to_url(df$semester_name))
  english <- index$pages$url[match(key, paste(index$pages$code, index$pages$year, index$pages$semester))]
  english[!built %in% gone] <- NA
  cli::cli_alert_info("{toupper(inst)}: the English page for {sum(!is.na(english))} of {nrow(df)} offerings")
  df$url <- dplyr::coalesce(english, built)
  df
}

# The URLs of an institution whose latest request in the raw store answered
# not found (fetch_outcome(), as in its fetch ledger), read without the pages.
raw_not_found_urls <- function(inst, raw_dir = RAW_DIR) {
  rows <- read_raw(harvest_files(inst, raw_dir), content = FALSE)
  if (!nrow(rows)) return(character())
  led <- fetch_ledger(rows, inst, "", raw_dir = raw_dir)
  led <- led[!is.na(led$url) & !duplicated(led$url, fromLast = TRUE), ]
  led$url[led$outcome == "not_found"]
}

#' Resolve URLs for a batch of NHH courses from the site's search
#'
#' NHH shows only the plan in force (plan_years "current"), one page per
#' course at a URL named from its title, /emner/{slug}/ (and, for a course
#' taught in English, the same page at /en/courses/{slug}/), which DBH does
#' not give and which changes with the title (checked 2026-10-31: sitemap
#' URLs answer 404). The Norwegian site search, /sok/?q={code}, lists the
#' course pages of both languages with their code ("MRR451 (7,5 Stp)");
#' nhh_search_pages() picks the page of the code. Each code is searched once
#' (discover_codes()), and every offering of the code gets its page.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param .progress Show progress bar
#' @param checkpoint Discovery checkpoint folder (discover_codes()), or NULL
#' @return df with url filled in where possible
resolve_urls_nhh_batch <- function(df, .progress = TRUE, checkpoint = NULL) {
  if (nrow(df) == 0) return(df |> dplyr::mutate(url = NA_character_))
  lookup <- discover_codes(df$course_code, function(code) {
    nhh_search_pages(site_html(paste0("https://www.nhh.no/sok/?q=", utils::URLencode(code, reserved = TRUE))),
                     code)
  }, checkpoint, get_institution_config("nhh"), .progress = .progress)
  lookup <- lookup[!duplicated(lookup$course_code), c("course_code", "url")]
  cli::cli_alert_success("NHH: pages for {nrow(lookup)} of {length(unique(df$course_code))} course codes")
  df |>
    dplyr::select(-url) |>
    dplyr::left_join(lookup, by = "course_code")
}

# The course page of `code` in an NHH search result page: a link around an
# article.coursePageTeaser whose courseCode is the code ("MRR451 (7,5 Stp)";
# not "MRR451-OSL", another course); of several, the first whose title does
# not mark it as no longer taught ("(expired)", "(not offered)", "utgått",
# "ikke tilbudt"). A tibble of course_code, year and semester_name (NA: the
# page serves every offering) and url; no rows if none.
nhh_search_pages <- function(page, code) {
  teaser <- rvest::html_elements(page, xpath = "//a[article[contains(@class, 'coursePageTeaser')]]")
  hit_code <- trimws(sub("\\(.*", "", rvest::html_text2(rvest::html_element(teaser, ".courseCode"))))
  title <- rvest::html_text2(rvest::html_element(teaser, ".listHeading"))
  hit <- which(toupper(hit_code) == toupper(code))
  old <- grepl("expired|not offered|utg\u00e5tt|ikke tilbudt", title[hit], ignore.case = TRUE)
  hit <- c(hit[!old], hit[old])[seq_len(min(1, length(hit)))]
  tibble::tibble(course_code = rep(code, length(hit)), year = NA_integer_, semester_name = NA_character_,
                 url = xml2::url_absolute(rvest::html_attr(teaser[hit], "href"), "https://www.nhh.no/"))
}

#' Resolve URLs for a batch of VID courses from its sitemap
#'
#' VID has one page per course at a URL named from its title,
#' /studier/emner/{slug}-{code} (the code in lower case, a space as "-":
#' PHD-DVP 902 is ...-phd-dvp-902), which DBH does not
#' give; a few codes have a second page, with a numeric id after the code,
#' for another programme or semester (checked 2026-11-01). The sitemap lists
#' every course page. An offering takes the page whose URL ends in its code,
#' else (since 2026-11-22) one whose URL ends in its code with a variant
#' suffix of one or two letters stripped on both sides (BASOS3030-H:
#' ...-basos3030, BAVER2040: ...-baver2040-d; a campus or form of delivery,
#' so the page may be another campus's, methods.qmd); of several, the one
#' whose JSON has a plan for the offering's year and semester (each such
#' code's pages are read once, discover_codes()), else the first. The pages
#' hold plans from spring 2024: an earlier offering gets no
#' URL, without a request.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param index The course pages' URLs, from vid_course_index()
#' @param .progress Show progress bar
#' @param checkpoint Discovery checkpoint folder (discover_codes()), or NULL
#' @return df with url filled in where possible
resolve_urls_vid_batch <- function(df, index = NULL, .progress = TRUE, checkpoint = NULL) {
  df$url <- NA_character_
  # VID's pages have plans from spring 2024 on (checked 2026-11-01), though many
  # spring 2024 entries have no text
  new <- semester_term(df$year, df$semester_name) >= semester_term(2024L, "Vår")
  if (!any(new)) return(df)
  index <- index %||% vid_course_index()
  slug <- sub("-[0-9]{12,}$", "", sub(".*/", "", index))
  codes <- unique(df$course_code[new])
  key <- function(code) paste0("-", gsub(" ", "-", tolower(code)))
  stem <- function(x) sub("-[a-z]{1,2}$", "", x)
  pages <- lapply(stats::setNames(codes, codes), function(code) {
    p <- index[endsWith(slug, key(code))]
    if (length(p)) p else index[endsWith(stem(slug), stem(key(code)))]
  })
  terms <- discover_codes(names(pages)[lengths(pages) > 1], function(code) {
    dplyr::bind_rows(lapply(pages[[code]], function(url) {
      polite_pause()
      page <- httr2::resp_body_string(site_perform(site_request(url)))
      plans <- Filter(vid_has_text, vid_course_json(page)[["plans"]])
      tibble::tibble(course_code = rep(code, length(plans)), year = as.integer(vapply(plans, `[[`, "", "year")),
                     semester_name = vapply(plans, `[[`, "", "semester"), url = rep(url, length(plans)))
    }))
  }, checkpoint, get_institution_config("vid"), .progress = .progress)
  hit <- dplyr::left_join(df[c("course_code", "year", "semester_name")], terms[!duplicated(terms[1:3]), ],
                          by = c("course_code", "year", "semester_name"))$url
  first <- vapply(pages[df$course_code[new]], function(p) p[1] %||% NA_character_, "")
  df$url[new] <- dplyr::coalesce(hit[new], unname(first))
  cli::cli_alert_success("VID: pages for {sum(!is.na(df$url))} of {nrow(df)} offerings")
  df
}

# Every course page in VID's sitemap (/studier/emner/...). A sitemap without
# any is an error, so the harvest stops rather than leave its courses without
# a URL.
vid_course_index <- function(sitemap = "https://www.vid.no/sitemap.xml") {
  xml <- httr2::resp_body_string(site_perform(site_request(sitemap)))
  urls <- stringr::str_match_all(xml, "<loc>(https://www\\.vid\\.no/studier/emner/[^<]+)</loc>")[[1]][, 2]
  if (!length(urls)) stop("no course page in ", sitemap)
  urls
}

#' Resolve URLs for a batch of NMH courses from its study handbooks
#'
#' NMH publishes a study handbook per cohort, /studiehandboker/startkull-{year}/
#' (from 2021; checked 2026-10-31), with a page per course at a slug of its
#' title (/emner/akkompagnement, /valgemner-2026-27/alexanderteknikk), which
#' DBH does not give. The handbook's course lists give each page's code
#' ("AKKOMP10 - Akkompagnement"); nmh_handbook_index() reads them. An
#' offering takes the page of its code in the handbook of the cohort that
#' starts in its academic year (spring 2026: startkull-2025), else in the
#' latest earlier handbook that lists the code (a course no longer in new
#' cohorts' plans, taught to the students of an earlier one). Of two pages of
#' a code in one handbook, the one listed for the code alone ("OPERA21 -
#' Operaseminar II", DBH's title and credits) before one listed for several
#' ("OPERA20/21 - Operaseminar"), else the first listed (checked 2026-11-16:
#' the second is the same plan or the next cohort's copy). A code of the
#' ensemble and orchestra series registered per project (NMH_SERIES: BLENS21
#' to BLENS27) without a page of its own takes the page of its series in the
#' same way (BLENS20, "KAKOR"). Offerings before autumn 2021 get no URL,
#' without a request.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param index Tibble of cohort, code, url and shared (listed for several
#'   codes), from nmh_handbook_index()
#' @return df with url filled in where possible
resolve_urls_nmh_batch <- function(df, index = NULL) {
  df$.cohort <- academic_start_year(df$year, df$semester_name)
  if (is.null(index)) {
    index <- if (any(df$.cohort >= NMH_FIRST_COHORT)) nmh_handbook_index() else
      tibble::tibble(cohort = integer(), code = character(), url = character(), shared = logical())
  }
  index <- index[order(-index$cohort, index$shared, seq_len(nrow(index))), ]
  df$.row <- seq_len(nrow(df))
  find <- function(key, index_key) {
    hit <- dplyr::inner_join(tibble::tibble(.row = df$.row, key = key, .cohort = df$.cohort),
                             tibble::tibble(key = index_key, cohort = index$cohort, url = index$url),
                             by = dplyr::join_by(key, .cohort >= cohort), multiple = "first", na_matches = "never")
    hit$url[match(df$.row, hit$.row)]
  }
  series <- function(code) {
    stem <- sub("\\d+$", "", code)
    ifelse(stem %in% NMH_SERIES, stem, NA)
  }
  df$url <- dplyr::coalesce(find(df$course_code, index$code), find(series(df$course_code), series(index$code)))
  cli::cli_alert_success("NMH: pages for {sum(!is.na(df$url))} of {nrow(df)} offerings")
  dplyr::select(df, -".cohort", -".row")
}

# The first cohort with a study handbook on nmh.no (startkull-2021).
NMH_FIRST_COHORT <- 2021L

# The ensemble and orchestra series DBH registers per project, a code per
# number (BLENS21-BLENS27, KAKOR20-KAKOR27, OSINF60-OSINF72, BFO20-BFO24,
# CBE20-CBE32, JAENS20-JAENS29), for which a handbook has one page (BLENS20,
# KAKOR, BFO, CBE, JAENS: "2 studiepoeng per prosjekt") or none (OSINF); only
# these series (user decisions 2026-11-14 and, for CBE and JAENS, 2026-11-20,
# methods.qmd).
NMH_SERIES <- c("BLENS", "KAKOR", "OSINF", "BFO", "CBE", "JAENS")

# Every course page of NMH's study handbooks, from the course lists the
# study-plan sitemaps name (/studiehandboker/startkull-{year}/emner and the
# electives' /valgemner*, about 20 lists): a tibble of cohort, code (upper
# case), url and shared (the page is listed for several codes), in list order. A list that cannot be read is an error, so
# the harvest stops rather than leave its courses without a URL.
nmh_handbook_index <- function(sitemap = "https://nmh.no/sitemaps-1-sitemap.xml") {
  locs <- function(url) {
    polite_pause()
    xml <- httr2::resp_body_string(site_perform(site_request(url)))
    stringr::str_match_all(xml, "<loc>([^<]+)</loc>")[[1]][, 2]
  }
  maps <- grep("section-studyplans_content", locs(sitemap), value = TRUE)
  if (!length(maps)) stop("no study-plan sitemap in ", sitemap)
  lists <- unique(grep("/studiehandboker/startkull-\\d{4}/(emner|valgemner[^/]*)$",
                       unlist(lapply(maps, locs)), value = TRUE))
  dplyr::bind_rows(lapply(lists, function(url) {
    polite_pause()
    nmh_list_pages(site_html(url), url)
  }))
}

# The course pages on one of NMH's course lists: the links below the list
# whose text starts with a code ("AKKOMP10 - Akkompagnement"). A page for
# several codes ("BARENS20/21", "FRINST10A/B") counts for each: a part of
# digits or letters only takes the first code's stem.
nmh_list_pages <- function(page, list_url) {
  a <- rvest::html_elements(page, "main a[href]")
  href <- rvest::html_attr(a, "href")
  m <- stringr::str_match(rvest::html_text2(a), "^\\s*([A-Za-zÆØÅæøå0-9]+(?:\\s*/\\s*[A-Za-z0-9]+)*)\\s+[-–]\\s")
  keep <- startsWith(href, paste0(list_url, "/")) & !is.na(m[, 2])
  parts <- strsplit(toupper(m[keep, 2]), "\\s*/\\s*")
  code <- unlist(lapply(parts, function(p) {
    stem <- c(digits = sub("\\d+$", "", p[1]), letters = sub("[A-Z]+$", "", p[1]))
    c(p[1], ifelse(grepl("^\\d+$", p[-1]), paste0(stem["digits"], p[-1]),
                   ifelse(grepl("^[A-Z]+$", p[-1]), paste0(stem["letters"], p[-1]), p[-1])))
  }))
  tibble::tibble(cohort = as.integer(stringr::str_match(list_url, "startkull-(\\d{4})")[, 2]),
                 code = code, url = rep(href[keep], lengths(parts)), shared = rep(lengths(parts) > 1, lengths(parts)))
}

#' The page of each offering, from a Vortex site's folder listings
#'
#' The page of the offering's code (the file name, lower case; else without
#' Norwegian letters, ø as o; else also without dashes, æ as e), year and semester; of several, the one at `built` (hiof: the teacher-education
#' folders), then a Norwegian one, then one outside historiske-emner and
#' historical-courses. A spring offering without a page takes its course's
#' page of the autumn before: HiOF and HiMolde file a course over two
#' semesters ("Høst 2013–Vår 2014") under its autumn only, and a page for the
#' autumn alone gives the spring offering no plan (`page_end_term`). An
#' offering without a page whose year folder at `built` was not read (its
#' listing failed) keeps that URL; else its URL is NA.
#'
#' @param df A tibble with course_code, year, semester_name
#' @param index List of `pages` (tibble of url, code, year, semester) and
#'   `read` (the year folders read in full)
#' @param built The offerings' URLs built from DBH's columns, or NULL
#' @return df with url
vortex_match_urls <- function(df, index, built = NULL) {
  p <- index$pages
  p <- p[order(!p$url %in% built, grepl("/english/", p$url),
               grepl("/historiske-emner/|/historical-courses/", p$url)), ]
  key <- paste(p$code, p$year, p$semester)
  code <- tolower(df$course_code)
  # the code, else the code without Norwegian letters, as Vortex names a page
  # (HiMolde: BØK705 at bok705.html; HiOF keeps them, løk101)
  ascii <- stringr::str_replace_all(code, c("ø" = "o", "å" = "a", "æ" = "ae"))
  # else both without dashes and with æ as e (PHS: EL-KRISE at elkrise.html,
  # LEDLÆRUTV at ledlerutv.html; checked 2026-11-03)
  loose <- function(x) gsub("-", "", stringr::str_replace_all(x, c("ø" = "o", "å" = "a", "æ" = "e")))
  # only where no other code has the same loose form (hiof LFPTP-DX/LFPTPDX)
  loose_key <- paste(loose(p$code), p$year, p$semester)
  lc <- loose(code)
  lc[lc %in% names(which(tapply(code, lc, \(x) length(unique(x))) > 1))] <- NA
  page <- function(i, year, semester) dplyr::coalesce(p$url[match(paste(code[i], year, semester), key)],
                                                      p$url[match(paste(ascii[i], year, semester), key)],
                                                      p$url[match(ifelse(is.na(lc[i]), NA, paste(lc[i], year, semester)), loose_key, incomparables = NA)])
  url <- page(seq_along(code), df$year, semester_to_url(df$semester_name))
  spring <- is.na(url) & df$semester_name %in% "Vår"
  url[spring] <- page(which(spring), df$year[spring] - 1L, "host")
  if (!is.null(built)) {
    unread <- is.na(url) & !sub("[^/]+/[^/]+$", "", built) %in% index$read
    url[unread] <- built[unread]
  }
  df$url <- url
  df
}

#' A Vortex site's course pages of some years, from its folder listings
#'
#' Walks each root three levels down (faculty, department, the
#' historiske-emner folders) to the year folders, and reads each year folder
#' of `years` page by page (?page=2, ...) until a page lists no new course
#' page. HiOF: about 20 pages a listing page, some 1000 requests for all
#' years. A year folder that lists only its semester folders (HiMolde) is
#' read through them. The English tree's semester folders are spring/ and
#' autumn/. A root or faculty folder that fails (not one that is not found)
#' stops the harvest: its courses would have no URL. A year folder whose
#' listing fails is not in `read`, with a warning.
#'
#' @param years Calendar years of the offerings
#' @param root The course folders, such as the Norwegian and the English tree
#' @param config Institution config (its pause and user agent)
#' @return List of `pages`, a tibble of url, code (lower case), year and
#'   semester ("var", "host"), and `read`, the year folders read in full
vortex_course_index <- function(years, root, config = NULL) {
  watch <- outage_watch(config)
  failed <- character()
  links <- function(url) {
    polite_pause(config$request_delay)
    page <- tryCatch(site_html(url, config_user_agent(config)), error = function(e) {
      watch(e, url)
      if (!page_absent(e)) failed <<- c(failed, url)
      NULL
    })
    if (is.null(page)) return(NULL)
    watch(url = url)
    href <- rvest::html_attr(rvest::html_elements(page, "a[href]"), "href")
    unique(sub("[?#].*$", "", xml2::url_absolute(href, url)))
  }
  below <- function(l, folder, rx) l[startsWith(l, folder) & grepl(rx, substring(l, nchar(folder) + 1))]

  folders <- root
  year_folders <- character()
  for (depth in 1:3) {
    kids <- unlist(lapply(folders, function(f) below(links(f) %||% character(), f, "^[^/]+/$")))
    year <- grepl("/\\d{4}/$", kids)
    year_folders <- c(year_folders, kids[year & as.integer(stringr::str_match(kids, "/(\\d{4})/$")[, 2]) %in% years])
    folders <- unique(kids[!year])
  }
  if (length(failed)) stop("course folders that could not be read: ", paste(failed, collapse = ", "))

  # A folder's course pages, page by page, with attributes `ok` (every
  # listing page read) and `first` (the first page's links)
  listing <- function(folder, rx) {
    pages <- character()
    first <- character()
    for (p in 1:100) {
      l <- links(if (p == 1) folder else paste0(folder, "?page=", p))
      if (is.null(l)) break
      if (p == 1) first <- l
      new <- setdiff(below(l, folder, rx), pages)
      if (!length(new)) return(structure(pages, ok = TRUE, first = first))
      pages <- c(pages, new)
    }
    structure(pages, ok = FALSE, first = first)
  }
  read <- character()
  found <- list()
  for (yf in unique(year_folders)) {
    pages <- listing(yf, "^(var|host|spring|autumn)/[^/]+\\.html$")
    # a year folder that lists only its semester folders (HiMolde's os/2025/):
    # their listings
    sem <- below(attr(pages, "first"), yf, "^(var|host|spring|autumn)/$")
    if (!length(pages) && length(sem)) {
      sp <- lapply(sem, listing, rx = "^[^/]+\\.html$")
      pages <- structure(unlist(sp) %||% character(), ok = all(vapply(sp, attr, logical(1), "ok")))
    }
    if (attr(pages, "ok")) read <- c(read, yf)
    found[[yf]] <- as.vector(pages)
  }
  if (length(failed)) cli::cli_alert_warning("Listings that could not be read: {failed}")
  list(pages = vortex_pages(unlist(found, use.names = FALSE) %||% character()), read = read)
}

# Vortex course pages, .../{year}/{var|host|spring|autumn}/{code}.html, as
# a tibble of url, code (lower case), year and semester ("var", "host");
# other URLs are left out.
vortex_pages <- function(url) {
  m <- stringr::str_match(url, "/(\\d{4})/(var|host|spring|autumn)/([^/]+)\\.html$")
  url <- url[!is.na(m[, 1])]
  m <- m[!is.na(m[, 1]), , drop = FALSE]
  tibble::tibble(url = url, code = tolower(vapply(m[, 4], utils::URLdecode, "", USE.NAMES = FALSE)),
                 year = as.integer(m[, 2]),
                 semester = unname(c(var = "var", host = "host", spring = "var", autumn = "host")[m[, 3]]))
}

# The URLs a sitemap lists (its <loc> elements), after polite_pause(delay).
sitemap_locs <- function(url, delay = NULL) {
  polite_pause(delay)
  rvest::html_text(rvest::html_elements(site_html(url), "loc"), trim = TRUE)
}

#' Resolve URLs for a batch of AHO courses from the sitemap
#'
#' AHO's course pages are FS pages in Vortex, laid out as PHS's:
#' /studier/emner/{year}/{var|host}/{code}.html, or
#' /english/studies/courses/{year}/{spring|autumn}/{code}.html for a course
#' taught in English, from 2024 (three pages; 2025 on, checked 2026-11-20). The
#' sitemap lists every course page (the year folders' listings hold the same
#' pages), so it is read in place of the listings: one request. DBH's code
#' with a space is the page's with a dash ("40 333" at 40-333.html); the
#' match is vortex_match_urls()'s, so a spring offering without a page takes
#' the autumn before's, whose title says whether it is for both semesters
#' (`page_end_term`).
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param index List of `pages`, from vortex_pages() of the sitemap's URLs
#' @return df with url filled in where possible
resolve_urls_aho_batch <- function(df, index = aho_course_index()) {
  code <- df$course_code
  df$course_code <- gsub(" ", "-", code, fixed = TRUE)
  df <- vortex_match_urls(df, index)
  df$course_code <- code
  cli::cli_alert_success("AHO: pages for {sum(!is.na(df$url))} of {nrow(df)} offerings")
  df
}

# Every course page in AHO's sitemap, both trees. A sitemap without any is an
# error, so the harvest stops rather than leave its courses without a URL.
aho_course_index <- function(sitemap = "https://www.aho.no/sitemap.xml") {
  urls <- grep("^https://www\\.aho\\.no/(studier/emner|english/studies/courses)/", sitemap_locs(sitemap),
               value = TRUE)
  pages <- vortex_pages(unique(urls))
  if (!nrow(pages)) stop("no course page in ", sitemap)
  list(pages = pages, read = character())
}

#' Resolve URLs for a batch of UiO courses from the sitemap
#'
#' A UiO course page sits in a faculty and department folder
#' (/studier/emner/hf/ilos/ENG2165/) that DBH does not give. The sitemap lists
#' the folder of every course taught now (the same courses as the listing
#' /studier/emner/alle/). A course not taught now keeps its page but is not
#' listed: it gets the folder most listed courses with its code prefix
#' ("ENG") have, else the one most listed courses of its DBH department
#' (department_code) have, and a wrong guess is a 404. The URL is always the
#' base URL, never a semester page (/h24/: logistics, not the plan).
#'
#' @param df A tibble with course_code and department_code columns
#' @param folders Tibble of code, folder and name, from uio_course_folders()
#' @return df with url filled in
resolve_urls_uio_batch <- function(df, folders = uio_course_folders()) {
  code <- chartr("Ø", "O", toupper(df$course_code))   # MØNA2504's folder is MONA2504
  prefix <- function(code) sub("[0-9].*", "", code)
  common <- function(key, folder) {   # the folder most courses with the key have
    dplyr::count(tibble::tibble(key, folder), key, folder) |>
      dplyr::slice_max(n, n = 1, with_ties = FALSE, by = key)
  }
  listed <- dplyr::distinct(tibble::tibble(code, dept = df$department_code)) |>
    dplyr::inner_join(folders, by = "code")
  by_prefix <- common(prefix(folders$code), folders$folder)
  by_dept <- common(listed$dept, listed$folder)
  i <- match(code, folders$code)
  guess <- dplyr::coalesce(by_prefix$folder[match(prefix(code), by_prefix$key)],
                           by_dept$folder[match(df$department_code, by_dept$key)])
  path <- dplyr::coalesce(paste(folders$folder, folders$name, sep = "/")[i],
                          dplyr::if_else(is.na(guess), NA, paste(guess, code, sep = "/")))
  cli::cli_alert_info(paste("UiO: {sum(!is.na(i))} of {nrow(df)} offerings in the sitemap,",
                            "{sum(!is.na(path))} with a URL"))
  df$url <- dplyr::if_else(is.na(path), NA, paste0("https://www.uio.no/studier/emner/", path, "/"))
  df
}

#' UiO's course folders, from its sitemap
#'
#' A few folders are named in lower case (sv/iss/sos9009), and the URL must
#' be too.
#'
#' @param index URL of the sitemap index
#' @return Tibble of code (upper case), folder ("hf/ilos") and name (the
#'   course folder's own name), one row per code
uio_course_folders <- function(index = "https://www.uio.no/sitemapindex.xml") {
  get <- function(url) httr2::resp_body_string(fetch_html_cols_single(url))
  maps <- stringr::str_match_all(get(index), "<loc>(/sitemap-www\\.uio\\.no-\\d+\\.xml)</loc>")[[1]][, 2]
  if (!length(maps)) stop("no www.uio.no sitemap in ", index)
  m <- do.call(rbind, lapply(paste0("https://www.uio.no", maps), function(url) {
    polite_pause()
    stringr::str_match_all(get(url), "<loc>https://www\\.uio\\.no/studier/emner/([a-z]+/[^/<]+)/([A-Za-z0-9-]+)/")[[1]]
  }))
  tibble::tibble(code = toupper(m[, 3]), folder = m[, 2], name = m[, 3]) |>
    dplyr::distinct(code, .keep_all = TRUE)
}

#' Resolve URLs for a batch of UiT courses via document ID discovery
#'
#' For each unique course_code, fetches the active page /utdanning/aktivt/emne/{CODE}
#' and reads its documents with uit_semester_documents(). An offering whose
#' semester the page does not list takes its document from the semester's
#' course list (uit_listed_documents()).
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param .progress Show progress bar
#' @param checkpoint Discovery checkpoint folder (discover_codes()), or NULL
#' @return df with url column filled in where possible
resolve_urls_uit_batch <- function(df, .progress = TRUE, checkpoint = NULL) {
  if (nrow(df) == 0) return(df |> dplyr::mutate(url = NA_character_))

  docs <- discover_codes(df$course_code, function(code) {
    uit_semester_documents(site_html(paste0("https://uit.no/utdanning/aktivt/emne/", toupper(code))), code)
  }, checkpoint, get_institution_config("uit"), .progress = .progress)
  key <- c("course_code", "year", "semester_name")
  missing <- dplyr::anti_join(dplyr::distinct(df, dplyr::across(dplyr::all_of(key))), docs, by = key)
  if (nrow(missing)) {
    listed <- uit_listed_documents(dplyr::distinct(missing, year, semester_name),
                                   if (!is.null(checkpoint)) file.path(checkpoint, "listing"))
    listed$course_code <- missing$course_code[match(toupper(listed$course_code), toupper(missing$course_code))]
    listed <- dplyr::semi_join(listed, missing, by = key)
    cli::cli_alert_info("{nrow(dplyr::distinct(listed, dplyr::across(dplyr::all_of(key))))} of {nrow(missing)} semesters the course pages do not list are in the semester lists")
    docs <- dplyr::bind_rows(docs, listed)
  }

  if (nrow(docs) == 0) {
    cli::cli_alert_warning("No semester URLs discovered")
    return(df |> dplyr::mutate(url = NA_character_))
  }

  lookup <- docs |>
    dplyr::semi_join(df, by = c("course_code", "year", "semester_name")) |>
    uit_one_per_semester()
  cli::cli_alert_success("Discovered {nrow(lookup)} semester URLs across {length(unique(df$course_code))} course codes")

  # Join lookup to df, replacing the NA url column
  df |>
    dplyr::select(-url) |>
    dplyr::left_join(lookup, by = c("course_code", "year", "semester_name"))
}

#' The plan documents of a UiT course page, by semester
#'
#' The active page /utdanning/aktivt/emne/{CODE} shows the course's latest
#' document (its semester under "Semester / år", e.g. "Høst 2025", "Autumn
#' 2025"; its id only in the login link, `securerefresh?p_url=...?p_document_id=`)
#' and lists the others in a <select> ("Andre år og semester"; option text
#' "{CODE}: H 2020" / "{CODE}: V 2021"), not the one shown. The shown one is
#' added for a semester the list does not have. A page "Error rendering
#' component" (no course with this code) has neither.
#'
#' @param page The active page (an xml_document)
#' @param code The course code
#' @return Tibble of course_code, year, semester_name, url, in picker order,
#'   the shown document last
uit_semester_documents <- function(page, code) {
  opts <- rvest::html_elements(page, "option[value*='p_document_id']")
  m <- stringr::str_match(rvest::html_text2(opts), ":\\s+([HV])\\s+(\\d{4})")
  docs <- tibble::tibble(course_code = code, year = as.integer(m[, 3]),
                         semester_name = unname(c(H = "Høst", V = "Vår")[m[, 2]]),
                         url = paste0("https://uit.no", rvest::html_attr(opts, "value")))
  docs <- docs[!is.na(m[, 1]), ]

  shown <- stringr::str_match(rvest::html_text2(rvest::html_element(page, "#semester .sub_hero_text_innhold")),
                              "(Høst|Vår|Autumn|Spring)\\s+(\\d{4})")
  id <- stringr::str_match(rvest::html_attr(rvest::html_element(page, "a[href*='securerefresh']"), "href"),
                           "p_document_id=([1-9]\\d*)")[, 2]
  if (!is.na(shown[1]) && !is.na(id)) {
    sem <- c(Høst = "Høst", Autumn = "Høst", Vår = "Vår", Spring = "Vår")[[shown[2]]]
    year <- as.integer(shown[3])
    if (!any(docs$year == year & docs$semester_name == sem)) {
      docs <- tibble::add_row(docs, course_code = code, year = year, semester_name = sem,
                              url = paste0("https://uit.no/utdanning/emner/emne?p_document_id=", id))
    }
  }
  docs
}

#' UiT's documents of semesters, from its course lists
#'
#' The course list /utdanning/emner?ar={YEAR}&semester={H|V} links every
#' course of a semester to its document of that semester, 50 to a page
#' (`ikb6.startrow`). A course page's picker can lack a semester whose
#' document uit.no still serves: in November 2026 FIL-0700's listed none
#' from autumn 2023 to spring 2026, which the list has. The list's semester
#' is not taken on trust: the pipeline keeps a document's plan only for the
#' semester the document names (`page_term`, `page_end_term`). Each
#' semester's list is read once and kept in the checkpoint `dir`.
#'
#' @param semesters Tibble of year and semester_name ("Høst", "Vår")
#' @param dir Checkpoint folder, or NULL for none
#' @return Tibble of course_code, year, semester_name, url, in list order
uit_listed_documents <- function(semesters, dir = NULL) {
  semesters <- semesters[semesters$semester_name %in% c("Høst", "Vår") & !is.na(semesters$year), ]
  have <- if (!is.null(dir)) read_checkpoint(dir)
  todo <- dplyr::anti_join(semesters, have %||% semesters[0, ], by = c("year", "semester_name"))
  for (i in seq_len(nrow(todo))) {
    rows <- uit_semester_list(todo$year[i], todo$semester_name[i])
    # a semester without courses is kept as a row without url
    if (!nrow(rows)) rows <- tibble::tibble(course_code = NA_character_, year = todo$year[i],
                                            semester_name = todo$semester_name[i], url = NA_character_)
    if (!is.null(dir)) checkpoint_append(rows, dir)
    have <- dplyr::bind_rows(have, rows)
  }
  if (is.null(have)) return(tibble::tibble(course_code = character(), year = integer(),
                                           semester_name = character(), url = character()))
  dplyr::semi_join(have, semesters, by = c("year", "semester_name")) |>
    dplyr::filter(!is.na(url))
}

# One semester's course list, page by page, until a page adds no document.
uit_semester_list <- function(year, semester_name) {
  base <- paste0("https://uit.no/utdanning/emner?ar=", year, "&semester=", substr(semester_name, 1, 1))
  out <- list()
  start <- 1
  repeat {
    polite_pause()
    rows <- uit_list_documents(site_html(paste0(base, if (start > 1) paste0("&ikbAction=ikb6&ikb6.startrow=", start))),
                               year, semester_name)
    rows <- rows[!rows$url %in% unlist(lapply(out, `[[`, "url")), ]
    if (!nrow(rows)) break
    out[[length(out) + 1]] <- rows
    start <- start + nrow(rows)
  }
  cli::cli_alert_info("UiT {semester_name} {year}: {sum(vapply(out, nrow, 0L))} documents in the course list")
  dplyr::bind_rows(tibble::tibble(course_code = character(), year = integer(), semester_name = character(),
                                  url = character()), out)
}

# The documents a page of UiT's course list links to: "{CODE}: {title}".
uit_list_documents <- function(page, year, semester_name) {
  a <- rvest::html_elements(page, "span.studieProgramTittel a[href*='p_document_id=']")
  code <- stringr::str_match(rvest::html_text2(a), "^\\s*([^:\\s]+):")[, 2]
  tibble::tibble(course_code = code, year = as.integer(year), semester_name = semester_name,
                 url = xml2::url_absolute(rvest::html_attr(a, "href"), "https://uit.no"))[!is.na(code), ]
}

#' One UiT document per semester
#'
#' The semester picker can list a semester twice: an English document (heading
#' "Course code:", for ENG-2980 V 2017 an empty page) beside the Norwegian one,
#' or two Norwegian revisions. Only for such a semester are the documents
#' fetched; the first Norwegian one is kept.
#'
#' @param lookup Tibble with course_code, year, semester_name, url, in picker order
#' @param is_english Function of a URL: TRUE for an English document
#' @return lookup with one row per semester
uit_one_per_semester <- function(lookup, is_english = uit_page_is_english) {
  lookup |>
    dplyr::mutate(english = if (dplyr::n() > 1) purrr::map_lgl(url, is_english) else FALSE,
                  .by = c(course_code, year, semester_name)) |>
    dplyr::arrange(english) |>
    dplyr::distinct(course_code, year, semester_name, .keep_all = TRUE) |>
    dplyr::select(-english)
}

uit_page_is_english <- function(url) {
  polite_pause()
  tryCatch(grepl("Course code:", as.character(site_html(url)), fixed = TRUE),
           error = function(e) FALSE)
}

#' The semester a USN plan page is for
#'
#' "Planen gjelder for: Undervisningsstart høst 2025", on an English page
#' (a course taught in English) "Applies to: Course start autumn 2025".
#'
#' @param html Text of the page (read_usn_live_html())
#' @return List of `year` (integer) and `sem` ("høst" or "vår"), NA when the
#'   page has no such line
usn_page_term <- function(html) {
  m <- stringr::str_match(html, stringr::regex(
    "(?:Undervisningsstart|Course start)\\s+(høst|vår|autumn|spring)\\s+(\\d{4})", ignore_case = TRUE))
  sem <- c(høst = "høst", vår = "vår", autumn = "høst", spring = "vår")[tolower(m[, 2])]
  list(year = as.integer(m[, 3]), sem = unname(sem))
}

# The banner of a semester without a plan of its own, which shows another
# semester's plan, in Norwegian and English
USN_NOT_READY <- "ikke klar ennå|plan for this semester is not available yet"

#' Resolve URLs for a batch of USN courses using a single browser session
#'
#' This function reuses a single Chrome session for all URL validations,
#' navigating via hash changes instead of creating new sessions. This is
#' much faster than creating a new session per URL.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param max_version Maximum version number to try per course (default: 3; every
#'   URL found so far is version 1 or 2)
#' @param delay Seconds to wait after each page is shown, before it is read and
#'   the next one asked for: the config's `request_delay` (the Crawl-delay of
#'   USN's robots.txt), at least 2 for the page to render
#' @param checkpoint_path The URL checkpoint folder, or NULL: the offerings
#'   resolved are appended to it every `save_every` offerings
#' @param .progress Show progress bar
#' @param open_session Function of a URL: the browser session (a test's own)
#' @return df with url and html filled in. OUTAGE_RUN offerings in a
#'   row whose pages gave errors (Chrome died) stop the harvest
#'   (outage_watch()); they are not in the checkpoint, so the next one asks for
#'   them again.
resolve_urls_usn_batch <- function(df, max_version = 3, checkpoint_path = NULL,
                                   delay = get_institution_config("usn")$request_delay,
                                   .progress = TRUE, save_every = 20,
                                   open_session = rvest::read_html_live) {
  if (nrow(df) == 0) {
    return(df |> dplyr::mutate(url = NA_character_, html = NA_character_))
  }

  # Start a single browser session at the base URL. read_html_live() needs
  # chromote, which rvest only suggests; naming it here puts it in renv.lock
  rlang::check_installed("chromote")
  base_url <- "https://www.usn.no/studier/studie-og-emneplaner/"
  if (!robots_allows(base_url)) stop(robots_refusal(base_url), call. = FALSE)
  session <- open_session(base_url)
  on.exit(try(session$session$close(), silent = TRUE))

  # Initial wait for page to fully load
  Sys.sleep(3)

  # Initialize results storage
  results <- vector("list", nrow(df))
  if (.progress) pb <- cli::cli_progress_bar(total = nrow(df))
  pending <- list()   # offerings resolved, not yet in the checkpoint
  save <- function() {
    if (!is.null(checkpoint_path)) checkpoint_append(dplyr::bind_rows(pending), checkpoint_path)
    pending <<- list()
  }
  on.exit(save(), add = TRUE)   # also after an error or an interrupt
  watch <- outage_watch()

  for (i in seq_len(nrow(df))) {
    course_id <- df$course_id[i]
    course_code <- df$course_code[i]
    year <- df$year[i]
    semester <- df$semester_name[i]

    # Convert semester to USN format
    sem <- dplyr::recode_values(
      semester,
      "Vår" ~ "VÅR",
      "Høst" ~ "HØST",
      default = toupper(semester)
    )

    # Normalize expected semester for comparison
    expected_sem_norm <- dplyr::recode_values(
      tolower(semester),
      "vår" ~ "vår",
      "høst" ~ "høst",
      default = tolower(semester)
    )

    # Default result
    failure <- NULL
    result_url <- NA_character_
    result_html <- NA_character_

    # Try version numbers
    for (version in seq_len(max_version)) {
      hash <- glue::glue("#/emne/{course_code}_{version}_{year}_{sem}")
      full_url <- paste0(base_url, hash)

      tryCatch({
        # Navigate by changing the hash (much faster than new session)
        session$session$Runtime$evaluate(
          sprintf("window.location.hash = '%s';", hash)
        )

        # Wait for content to render and for the site's crawl delay
        polite_pause(pmax(delay %||% 2, 2))

        # Extract Shadow DOM content
        html_content <- read_usn_live_html(session)

        if (!is.null(html_content)) {
          # Early exit: if course code not in content, version doesn't exist.
          # Versions are sequential, so higher versions won't exist either.
          if (!stringr::str_detect(html_content, stringr::fixed(course_code))) {
            break
          }

          # Check for the expected year/semester
          shown <- usn_page_term(html_content)

          if (!is.na(shown$year)) {
            displayed_year <- shown$year
            displayed_sem <- shown$sem

            if (displayed_year == year && displayed_sem == expected_sem_norm) {
              # The notice that the semester's plan is not ready stays from the
              # page shown before when that page showed this same plan (a
              # semester without one); a reload clears it
              if (grepl(USN_NOT_READY, html_content)) {
                session$session$Page$reload()
                polite_pause(pmax(delay %||% 5, 5))
                html_content <- read_usn_live_html(session) %||% html_content
              }
              result_url <- full_url
              result_html <- html_content
              break
            }

            # Early exit: if version 1's teaching start is after requested year,
            # the course didn't exist yet. No need to check higher versions.
            if (version == 1 && displayed_year > year) {
              break
            }
          }
        }
      }, error = function(e) {
        message("Error checking version ", version, " for ", course_code, ": ", conditionMessage(e))
        failure <<- e
      })
    }

    results[[i]] <- list(url = result_url, html = result_html)
    if (.progress) cli::cli_progress_update(id = pb)
    if (!is.na(result_url)) failure <- NULL
    watch(failure)
    if (!is.null(failure)) next

    pending[[length(pending) + 1]] <- tibble::tibble(course_id = course_id, url = result_url, html = result_html)
    if (length(pending) >= save_every) save()
  }

  # Add results to dataframe
  df |>
    dplyr::mutate(
      url = purrr::map_chr(results, ~ .x$url %||% NA_character_),
      html = purrr::map_chr(results, ~ .x$html %||% NA_character_)
    )
}

#' Read rendered content from a USN LiveHTML session
#'
#' USN renders course content inside Shadow DOM (web components), which
#' standard html_text() cannot access. This function executes JavaScript
#' to recursively traverse shadow roots and extract text content.
#'
#' The caller is responsible for:
#' 1. Creating the session with rvest::read_html_live()
#' 2. Waiting for content to render before calling this function
#' 3. Closing the session when done
#'
#' @param session A LiveHTML session from rvest::read_html_live()
#' @return Character string with rendered page content, or NULL on error
#' @export
read_usn_live_html <- function(session) {

  # Wrap in IIFE to avoid const re-declaration errors on repeated calls
  shadow_js <- "(function() {
  // Block-level elements that should have newlines after them (like html_text2)
  const blockElements = new Set([
    'P', 'DIV', 'H1', 'H2', 'H3', 'H4', 'H5', 'H6',
    'LI', 'TR', 'BR', 'SECTION', 'ARTICLE', 'HEADER', 'FOOTER',
    'BLOCKQUOTE', 'PRE', 'HR', 'DT', 'DD'
  ]);

  function getTextWithShadow(node) {
    let text = '';
    if (node.shadowRoot) {
      text += getTextWithShadow(node.shadowRoot);
    }
    for (const child of node.childNodes) {
      if (child.nodeType === Node.TEXT_NODE) {
        text += child.textContent;
      } else if (child.nodeType === Node.ELEMENT_NODE) {
        text += getTextWithShadow(child);
        // Add newline after block elements for readable formatting
        if (blockElements.has(child.tagName)) {
          text += '\\n';
        }
      }
    }
    return text;
  }

  // Navigate to the course content in nested shadow DOMs
  var usnStudy = document.querySelector('usn-study');
  if (usnStudy && usnStudy.shadowRoot) {
    var subjectEl = usnStudy.shadowRoot.querySelector('usn-study-subject');
    if (subjectEl && subjectEl.shadowRoot) {
      return getTextWithShadow(subjectEl.shadowRoot);
    }
  }
  return '';
})();"

  tryCatch({
    js_result <- session$session$Runtime$evaluate(shadow_js)
    content <- js_result$result$value

    if (is.null(content) || content == "") {
      return(NULL)
    }

    content
  }, error = function(e) {
    message("Error in read_usn_live_html: ", conditionMessage(e))
    NULL
  })
}

#' Resolve URLs for a batch of FHS courses from each code's versions
#'
#' Forsvarets høgskole's course pages are on Forsvaret's site,
#' /utdanning/emner/{CODE}/{year}-{HØST|VÅR}, a page per version of the plan
#' from autumn 2018, for the semester it starts in: a course taught every year
#' may have pages for some years only (MILM1701: autumn 2020, 2021, 2023 and
#' 2025; checked 2026-11-04). The code's page, /utdanning/emner/{CODE},
#' redirects to the latest, which lists them all ("Emnehistorikk"); a code without pages
#' answers 404. Each code's page is read once (discover_codes()). An offering
#' takes the latest version that starts in or before its semester: the one
#' in force.
#'
#' @param df A tibble with course_code, year, semester_name columns
#' @param .progress Show progress bar
#' @param checkpoint Discovery checkpoint folder (discover_codes()), or NULL
#' @return df with url filled in where possible
resolve_urls_fhs_batch <- function(df, .progress = TRUE, checkpoint = NULL) {
  base <- "https://www.forsvaret.no/utdanning/emner/"
  pages <- discover_codes(df$course_code, function(code) {
    page <- site_html(utils::URLencode(paste0(base, code)))
    links <- rvest::html_elements(page, "ul[aria-labelledby='toggleSemesters'] a")
    m <- stringr::str_match(rvest::html_attr(links, "href"), "^(\\d{4})-(HØST|VÅR)$")
    tibble::tibble(course_code = code, year = as.integer(m[, 2]),
                   semester_name = ifelse(m[, 3] == "VÅR", "Vår", "Høst"),
                   url = utils::URLencode(paste0(base, code, "/", m[, 1])))[!is.na(m[, 1]), ]
  }, checkpoint, get_institution_config("fhs"), .progress = .progress)
  pages$term <- semester_term(pages$year, pages$semester_name)
  term <- semester_term(df$year, df$semester_name)
  df$url <- vapply(seq_len(nrow(df)), function(i) {
    p <- pages[pages$course_code == df$course_code[i] & pages$term <= term[i], ]
    if (nrow(p)) p$url[which.max(p$term)] else NA_character_
  }, "")
  cli::cli_alert_success("FHS: pages for {sum(!is.na(df$url))} of {nrow(df)} offerings")
  df
}

#' Resolve URLs for a batch of Fjellhaug courses from its sitemaps
#'
#' Fjellhaug (fih.fjellhaug.no, Craft CMS) shows each course's plan in force,
#' without a year, at /emne/{slug} or, for most courses taught in English,
#' /en/subjects/{slug} only; the slug is the code in lower case, for a few
#' courses followed by the title (/emne/btm2003n-markusevangeliet-10-ects-stp),
#' which DBH does not give (checked 2026-11-05). fjellhaug_course_index()
#' lists the pages. An offering takes the page of its code; DBH's codes of
#' the Danish campuses and of some variants carry a suffix the site does not
#' have (BTM2008-DK1, BMM1001-IS, EVU1001-EVU), and take the page of the code
#' without it, whose facts box names the campuses ("Aarhus, København"). Of a
#' Norwegian and an English page of one code, the Norwegian. A slug of a
#' code and a number only (/emne/btm1003-2, /emne/rle1001-2) is the CMS's
#' copy of another page's slug and may hold another course (RLE1003N,
#' RLE1001N; the code's own page has the bare slug, /emne/btm1003; checked
#' 2026-11-25): its code is read from the page's title.
#'
#' @param df A tibble with a course_code column
#' @param index The course pages' URLs, from fjellhaug_course_index()
#' @return df with url filled in where possible
resolve_urls_fjellhaug_batch <- function(df, index = fjellhaug_course_index()) {
  index <- index[order(grepl("/en/", index, fixed = TRUE))]
  slug <- sub(".*/", "", index)
  code <- toupper(sub("-.*", "", slug))
  copy <- grepl("^[^-]+-[0-9]+$", slug)
  code[copy] <- vapply(index[copy], fjellhaug_page_code, "", USE.NAMES = FALSE)
  df$url <- index[match(sub("-[A-Z]+[0-9]*$", "", toupper(df$course_code)), code)]
  cli::cli_alert_success("Fjellhaug: pages for {sum(!is.na(df$url))} of {nrow(df)} offerings")
  df
}

# The course code in a Fjellhaug page's title ("Fjellhaug - RLE1003N Kristen
# tro, etikk og livstolkning"); NA for a page that does not answer or names
# none.
fjellhaug_page_code <- function(url) {
  polite_pause()
  page <- or_absent(site_html(url))
  if (is.null(page)) return(NA_character_)
  title <- rvest::html_text2(rvest::html_element(page, "title"))
  stringr::str_match(title, "^Fjellhaug - ([A-Z]+[0-9]+[A-Z]*)\\b")[, 2]
}

# Every course page in Fjellhaug's subject sitemaps, Norwegian and English
# (/emne/..., /en/subjects/...). The study programmes' pages link no other
# live course page (checked 2026-11-05: their one extra link, /emne/heb1504,
# answers 404). A site without any is an error, so the harvest stops rather
# than leave its courses without a URL.
fjellhaug_course_index <- function(root = "https://fih.fjellhaug.no") {
  locs <- function(url) {
    polite_pause()
    xml <- httr2::resp_body_string(site_perform(site_request(url)))
    stringr::str_match_all(xml, "<loc>([^<]+)</loc>")[[1]][, 2]
  }
  maps <- c(locs(paste0(root, "/sitemaps-1-sitemap.xml")), locs(paste0(root, "/en/sitemaps-1-sitemap.xml")))
  pages <- unlist(lapply(grep("-section-subjects-", maps, value = TRUE), locs))
  pages <- unique(grep(paste0("^", root, "/(emne|en/subjects)/[^/]+$"), pages, value = TRUE))
  if (!length(pages)) stop("no course page in the sitemaps of ", root)
  pages
}

#' Resolve URLs for a batch of Oslo Nye Høyskole courses from the sitemap
#'
#' ONH shows only the plan in force (plan_years "current"), one page per
#' course at a URL named from its title, code and credits, which DBH does not
#' give, in several spellings (checked 2026-11-20):
#' /Emner/Psykologi-som-fag-og-vitenskap-PSY1120-15-sp, /emner/...-OKAD1250-75sp,
#' /emner/okad3110-Etikk-baerekraft-og-samfunnsansvar-15-sp, the code with Ø
#' (/emner/Digital-technologies-%C3%98KAD1150-75sp), and a few under a
#' programme (/digital-markedsforing/emner/okad1110-bedriftsokonomi). The
#' sitemap lists them. An offering takes the page whose path has its code as
#' a part between dashes or slashes, compared in upper case with Ø, Å as O,
#' A (DBH's ØKAD1110 is the site's OKAD1110 or ØKAD1110); of several, one
#' under /Emner/ before one under a programme, then the sitemap's first.
#'
#' @param df A tibble with a course_code column
#' @param index The course pages' URLs, from onh_course_index()
#' @return df with url filled in where possible
resolve_urls_onh_batch <- function(df, index = onh_course_index()) {
  index <- index[order(!grepl("^https://[^/]+/emner/", index, ignore.case = TRUE))]
  df$url <- code_in_path(df$course_code, index, c("Ø" = "O", "Å" = "A", "Æ" = "AE"))
  cli::cli_alert_success("ONH: pages for {sum(!is.na(df$url))} of {nrow(df)} offerings")
  df
}

# The first of `urls` whose path (percent-decoded) has the code as a part
# between dashes, slashes or en dashes, compared in upper case with the
# Norwegian letters replaced by `letters` as the site names them; NA for
# none (onh, barrattdue).
code_in_path <- function(code, urls, letters) {
  norm <- function(x) stringr::str_replace_all(toupper(x), letters)
  path <- norm(vapply(sub("^https://[^/]+/", "", urls), utils::URLdecode, "", USE.NAMES = FALSE))
  parts <- strsplit(path, "[-/\u2013]")
  urls <- rep(urls, lengths(parts))
  urls[match(norm(code), unlist(parts))]
}

# Every course page in ONH's sitemap (a path with /emner/ or /Emner/). A
# sitemap without any is an error, so the harvest stops rather than leave its
# courses without a URL.
onh_course_index <- function(sitemap = "https://oslonyehoyskole.no/sitemap.xml") {
  pages <- unique(grep("^https://oslonyehoyskole\\.no/(?:[^/]+/)?emner/[^/]+$", sitemap_locs(sitemap),
                       ignore.case = TRUE, perl = TRUE, value = TRUE))
  if (!length(pages)) stop("no course page in ", sitemap)
  pages
}

#' Resolve URLs for a batch of Barratt Due courses from the sitemap
#'
#' Barratt Due shows only the plan in force (plan_years "current"), one page
#' per course under its programme (WordPress), named from the code in lower
#' case with Ø as "oe" (HØR1100 at hoer1100/), some with the title after it
#' (valgemner/nokv5100-norske-kvinnelige-utovere-og-komponister/), and a
#' course taught in English also under /en/studier/ (checked 2026-11-20).
#' The studies' sitemap lists them. An offering takes the page whose path has
#' its code as a part (code_in_path()); of several, a Norwegian one before an
#' English one, and one named by the code alone before one with something
#' after it: verk2100/ is the plan in force and verk2100-2025/ the version
#' for students "t.o.m. 2025/2026"; ped2/ and ped2-2/ are two pages of PED2.
#'
#' @param df A tibble with a course_code column
#' @param index The course pages' URLs, from barrattdue_course_index()
#' @return df with url filled in where possible
resolve_urls_barrattdue_batch <- function(df, index = barrattdue_course_index()) {
  index <- index[order(grepl("/en/", index, fixed = TRUE), grepl("-", basename(index), fixed = TRUE))]
  df$url <- code_in_path(df$course_code, index, c("Ø" = "OE", "Å" = "AA", "Æ" = "AE"))
  cli::cli_alert_success("Barratt Due: pages for {sum(!is.na(df$url))} of {nrow(df)} offerings")
  df
}

# Every page of higher education in Barratt Due's studies sitemap, Norwegian
# and English (/studier/hoyere-utdanning/..., /en/studier/...); the code
# match leaves out the programme and information pages. A sitemap without
# any is an error, so the harvest stops rather than leave its courses without
# a URL.
barrattdue_course_index <- function(sitemap = "https://barrattdue.no/studier-sitemap.xml") {
  pages <- unique(grep("^https://barrattdue\\.no/(studier/hoyere-utdanning|en/studier)/", sitemap_locs(sitemap),
                       value = TRUE))
  if (!length(pages)) stop("no course page in ", sitemap)
  pages
}
