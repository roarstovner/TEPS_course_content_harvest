# URL discovery at a site that is down, refuses the harvest or lost its
# browser: the harvest stops, and no offering is written as "no_url"
# (outage_watch(), discover_codes(), vortex_course_index(), or_absent(),
# resolve_urls_usn_batch()). Requests are mocked, the browser is a stand-in.

local_no_pause <- function(env = parent.frame()) {
  rlang::local_bindings(polite_pause = function(...) invisible(), .env = globalenv(), .frame = env)
}

page <- function(body) httr2::response(200, headers = "Content-Type: text/html; charset=utf-8",
                                       body = charToRaw(enc2utf8(paste0("<html><body>", body, "</body></html>"))))

test_that("outage_watch() stops after OUTAGE_RUN failures in a row, not at pages that are absent", {
  watch <- outage_watch()
  for (i in seq_len(OUTAGE_RUN - 1)) watch(simpleError("timeout"))
  expect_equal(watch(), 0L)   # an answer ends the run
  for (i in seq_len(OUTAGE_RUN - 1)) watch(simpleError("timeout"))
  expect_error(watch(simpleError("timeout")), "10 requests in a row failed \\(the last: timeout\\)")
  gone <- structure(class = c("error", "condition"), list(message = "HTTP 404 Not Found.", http_status = 404L))
  for (i in seq_len(2 * OUTAGE_RUN)) expect_equal(watch(gone), 0L)
  unread <- rlang::catch_cnd(rlang::abort("not read", class = "robots_unread"))
  expect_error(outage_watch()(unread), class = "robots_unread")
})

test_that("or_absent() gives NULL for a page that is absent, and stops at a failure", {
  local_robots("x.no")
  status <- 404L
  httr2::local_mocked_responses(function(req) httr2::response(status))
  expect_message(expect_null(or_absent(site_html("https://x.no/a"))), "x.no/a HTTP 404")
  status <- 500L
  expect_error(or_absent(site_html("https://x.no/a")), "500")
})

test_that("discover_codes() stops at a site that is down or refuses, and keeps the codes looked up before", {
  local_no_pause()
  local_robots("x.no")
  dir <- file.path(withr::local_tempdir(), "discovery")
  status <- c(A = 200L, GONE = 404L)
  asked <- character()
  httr2::local_mocked_responses(function(req) {
    code <- basename(req$url)
    asked <<- c(asked, code)
    s <- if (code %in% names(status)) status[[code]] else other
    if (s == 200L) page("x") else httr2::response(s)
  })
  discover <- function(code) {
    site_html(paste0("https://x.no/", code))
    tibble::tibble(course_code = code, year = 2025L, semester_name = "Høst", url = paste0("u/", code))
  }
  look <- function(codes) suppressMessages(discover_codes(codes, discover, dir, .progress = FALSE))
  codes <- c("A", "GONE", paste0("D", 1:20))
  other <- 503L
  expect_error(look(codes), "requests in a row failed.*503")
  expect_length(asked, 2 + OUTAGE_RUN)
  # a code whose page is not found has no pages: known, as the one with a page
  expect_equal(read_checkpoint(dir)$course_code, c("A", "GONE"))
  other <- 429L
  asked <- character()
  expect_error(look(codes), "refuses the harvest \\(HTTP 429 at https://x.no/D1")
  expect_equal(asked, "D1")
  other <- 200L
  expect_equal(look(codes)$url, paste0("u/", c("A", paste0("D", 1:20))))
})

test_that("a site that is down during URL discovery gets no raw run", {
  withr::local_dir(withr::local_tempdir())
  local_no_pause()
  local_robots("www.hivolda.no")
  httr2::local_mocked_responses(function(req) httr2::response(503))
  dbh <- tibble::tibble(institution = "hivolda", course_code_raw = paste0("C", 1:15), course_code = course_code_raw,
                        year = 2025L, semester_name = "Høst", status = 1L)
  msg <- capture_messages(expect_error(harvest_all(dbh, institutions = "hivolda"), "not harvested to the end: hivolda"))
  expect_match(paste(msg, collapse = ""), "ERROR harvesting hivolda: 10 requests in a row failed")
  expect_length(harvest_files("hivolda"), 0)
  # a site that answers but has no page of any course: a run, and a warning
  httr2::local_mocked_responses(function(req) httr2::response(404))
  expect_warning(suppressMessages(harvest_all(dbh, institutions = "hivolda")),
                 "no page found in the newest year: hivolda 2025")
  expect_length(harvest_files("hivolda"), 1)
})

test_that("vortex_course_index() stops when a course folder cannot be read, not when it is not found", {
  local_no_pause()
  local_robots("x.no")
  status <- 404L
  httr2::local_mocked_responses(function(req) httr2::response(status))
  expect_equal(nrow(vortex_course_index(2025, "https://x.no/emner/")$pages), 0)
  status <- 500L
  expect_error(vortex_course_index(2025, "https://x.no/emner/"), "could not be read: https://x.no/emner/")
})

test_that("uis: an offering takes its academic year from the course page's menu, asked for once per code", {
  withr::local_dir(withr::local_tempdir())
  local_no_pause()
  local_robots(c("www.uis.no", "www6.uis.no"), disallow = c(NA, "/"))
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, sub("https://www.uis.no", "", req$url, fixed = TRUE))
    if (grepl("NOMENU", req$url)) return(page("<div class='article'>Bare denne</div>"))
    page(paste0("<select id='fs-semester-select' data-older='[{\"label\":\"2019 - 2020\",",
                "\"url\":\"https://www6.uis.no/Stine/EMNE/2019/a.pdf\"}]'>",
                "<option value='/c/ABC_1?semester=2025H'>2025 - 2026</option>",
                "<option value='/c/ABC_1?semester=2024H'>2024 - 2025</option></select>"))
  })
  df <- tibble::tibble(institution = "uis", course_code_raw = c("ABC-1", "ABC-1", "ABC-1", "NOMENU-1"),
                       course_id = paste0("uis_", 1:4), year = c(2025L, 2025L, 2019L, 2025L),
                       semester_name = c("Vår", "Høst", "Høst", "Høst")) |>
    dplyr::mutate(url = add_course_url_uis(course_code_raw))
  run <- function() suppressMessages(harvest_html_pdf_discovery(df, get_institution_config("uis")))
  out <- run()
  out <- out[order(out$course_id), ]
  expect_equal(sub("https://[^/]*", "", out$url),
               c("/c/ABC_1?semester=2024H", "/c/ABC_1?semester=2025H", "/Stine/EMNE/2019/a.pdf",
                 "/nb/student/course/NOMENU_1"))
  expect_equal(out$html_success, c(TRUE, TRUE, FALSE, TRUE))
  expect_match(out$html_error[3], "robots.txt disallows")
  # started again: the menus and pages are in the checkpoints, also of a code without a menu
  sent <- character()
  run()
  expect_length(sent, 0)
})

# A stand-in for the Chrome session: `pages` by hash; NULL for a dead browser.
fake_usn <- function(pages) {
  shown <- ""
  list(session = list(close = function() NULL, Page = list(reload = function() NULL), Runtime = list(
    evaluate = function(js) {
      if (is.null(pages)) stop("Chrome is gone")
      if (startsWith(js, "window.location.hash")) {
        shown <<- sub(".*#/emne/(.*)'.*", "\\1", js)
      } else list(result = list(value = pages[[shown]] %||% "Ingen emneplan"))
    })))
}

test_that("usn: the version whose page shows the offering's semester; Chrome dying stops the harvest", {
  local_no_pause()
  rlang::local_bindings(Sys.sleep = function(...) NULL, .env = globalenv())
  plan <- function(code, start) paste(code, "Planen gjelder for: Undervisningsstart", start, "Innhold")
  pages <- list(A1_1_2024_HØST = plan("A1", "høst 2024"),
                B1_1_2024_VÅR = plan("B1", "høst 2023"), B1_2_2024_VÅR = plan("B1", "vår 2024"),
                C1_1_2022_HØST = plan("C1", "høst 2025"), C1_2_2022_HØST = plan("C1", "høst 2022"))
  df <- tibble::tibble(course_id = 1:4, course_code = c("A1", "B1", "C1", "D1"),
                       year = c(2024L, 2024L, 2022L, 2024L), semester_name = c("Høst", "Vår", "Høst", "Høst"))
  out <- resolve_urls_usn_batch(df, .progress = FALSE, open_session = function(url) fake_usn(pages))
  # C1's version 1 starts after the year asked for, so version 2 is not tried
  expect_equal(sub(".*/", "", out$url), c("A1_1_2024_HØST", "B1_2_2024_VÅR", NA, NA))
  expect_equal(out$html[1], pages[[1]])

  dir <- file.path(withr::local_tempdir(), "urls")
  df <- tibble::tibble(course_id = 1:30, course_code = "A1", year = 2024L, semester_name = "Høst")
  expect_error(suppressMessages(resolve_urls_usn_batch(df, checkpoint_path = dir, .progress = FALSE,
                                                       open_session = function(url) fake_usn(NULL))),
               "requests in a row failed \\(the last: Chrome is gone\\)")
  expect_null(read_checkpoint(dir))
})
