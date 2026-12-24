# Tests for the fetch ledger and the retry policy by outcome class:
# fetch_outcome(), site_request(), fetch_html_cols(), fetch_ledger(),
# raw_ledger(), harvest_all(retry = ), offering_outcome(), fetch_coverage(),
# page_changes(); the URLs robots.txt disallows in a harvest. Sites are
# mocked (httr2::local_mocked_responses()), robots.txt by local_robots().

html_page <- function(text, head = "") {
  httr2::response(200, headers = list(`Content-Type` = "text/html; charset=utf-8"),
                  body = charToRaw(paste0("<html><head>", head, "</head><body>",
                                          "<div id='vrtx-fs-emne-content'><h1>Emne</h1><p>",
                                          text, "</p></div></body></html>")))
}

# hiof without its pause between requests, in a temporary working directory,
# and without its folder listings: every offering gets add_course_url_hiof()'s
# URL (vortex_match_urls())
local_hiof <- function(env = parent.frame()) {
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  old <- institution_configs$hiof$request_delay
  institution_configs$hiof$request_delay <<- 0
  withr::defer(institution_configs$hiof$request_delay <<- old, envir = env)
  old_index <- vortex_course_index
  vortex_course_index <<- function(...) list(pages = tibble::tibble(url = character(), code = character(),
                                                                  year = integer(), semester = character()),
                                           read = character())
  withr::defer(vortex_course_index <<- old_index, envir = env)
}

# The messages of a harvest_all() of an institution whose harvest stops: it
# ends with an error that names the institution.
stopped_harvest <- function(courses, institution, ...) {
  capture_messages(expect_error(harvest_all(courses, institutions = institution, ...),
                                paste("not harvested to the end:", institution)))
}

hiof_dbh <- function(codes) {
  dbh <- tibble::tibble(institution = "hiof", course_code_raw = codes, course_code = codes,
                        year = 2023L, semester_name = "Høst", status = 1L)
  attr(dbh, "dbh_snapshot") <- "2026-10-16"
  dbh
}

test_that("a fetch's outcome class comes from its page, status and error", {
  x <- tibble::tribble(
    ~url, ~page, ~status, ~error, ~outcome,
    "u", TRUE, 200L, NA, "ok",
    NA, TRUE, NA, NA, "ok",                       # a PDF's text (steiner)
    NA, FALSE, NA, NA, "no_url",
    "u", FALSE, 404L, "HTTP 404 Not Found.", "not_found",
    "u", FALSE, 400L, "HTTP 400 Bad Request.", "not_found",
    "u", FALSE, 200L, "Course not found (soft 404)", "not_found",
    "u", FALSE, 200L, "No course information available for this academic year", "shell",
    "u", FALSE, 429L, "HTTP 429 Too Many Requests.", "blocked",
    "u", FALSE, 403L, "HTTP 403 Forbidden.", "forbidden",
    "u", FALSE, NA, "robots.txt disallows u (data/robots_txt.csv): not requested", "robots",
    NA, FALSE, NA, "robots.txt disallows d/ (data/robots_txt.csv): not requested", "robots",
    "u", FALSE, 502L, "HTTP 502 Bad Gateway.", "server_error",
    "u", FALSE, NA, "Failed to perform HTTP request. Timeout was reached", "timeout",
    "u", FALSE, NA, "subscript out of bounds", "error")
  expect_equal(fetch_outcome(x$url, x$page, x$status, x$error), x$outcome)
  expect_true(all(x$outcome %in% FETCH_OUTCOMES))
})

test_that("a timeout or server error is tried again after a pause, a 404, 403 or 429 is not", {
  local_robots(c("example.org", "127.0.0.1"))
  req <- site_request("https://example.org/x")
  transient <- req$policies$retry_is_transient
  expect_true(transient(httr2::response(502)))
  expect_true(transient(httr2::response(503)))
  expect_false(transient(httr2::response(429)))
  expect_false(transient(httr2::response(403)))
  expect_false(transient(httr2::response(404)))
  expect_false(transient(httr2::response(200)))
  expect_true(req$policies$retry_on_failure)
  expect_equal(req$policies$retry_max_tries, FETCH_TRIES)
  expect_equal(req$policies$retry_backoff(1:2), FETCH_BACKOFF * c(1, 2))
  expect_equal(req$options$timeout_ms, FETCH_TIMEOUT * 1000)

  # no answer (nothing listens on port 1): tried FETCH_TRIES times, "timeout"
  old <- FETCH_BACKOFF
  FETCH_BACKOFF <<- 0
  withr::defer(FETCH_BACKOFF <<- old)
  tries <- 0
  out <- withCallingHandlers(fetch_html_cols("http://127.0.0.1:1/", .progress = FALSE),
                             httr2_retry = function(cnd) tries <<- tries + 1)
  expect_equal(tries, FETCH_TRIES)   # httr2 signals each failed try
  expect_equal(fetch_outcome("u", FALSE, out$http_status, fetch_error_text(out$html_error)), "timeout")
})

test_that("fetch_html_cols() records each request's status and time", {
  local_robots(c("x.no", "www.ntnu.no"))
  httr2::local_mocked_responses(function(req) {
    if (grepl("gone", req$url)) httr2::response(404) else html_page("Plan")
  })
  before <- Sys.time()
  out <- fetch_html_cols(c("https://x.no/a", "https://x.no/gone", NA), .progress = FALSE)
  expect_equal(out$http_status, c(200L, 404L, NA))
  expect_equal(out$html_success, c(TRUE, FALSE, NA))
  expect_true(all(out$requested_at[1:2] >= before))
  expect_true(is.na(out$requested_at[3]))
  expect_equal(fetch_error_text(out$html_error), c(NA, "HTTP 404 Not Found.", NA))

  # NTNU's page without the year's plan: a shell, with the page's status
  httr2::local_mocked_responses(function(req) {
    html_page("There is no information available for the given academic year")
  })
  out <- fetch_html_cols("https://www.ntnu.no/studier/emner/X/2003",
                         get_institution_config("ntnu"), .progress = FALSE)
  expect_equal(out$http_status, 200L)
  rows <- dplyr::bind_cols(tibble::tibble(course_id = "c", year = 2003L, url = "u"), out)
  expect_equal(fetch_ledger(rows, "ntnu", "r")$outcome, "shell")
})

test_that("a page that says the plan is on the English page gives the English page (hvl, nord)", {
  local_robots(c("www.hvl.no", "www.nord.no"))
  sent <- character()
  stub <- c(hvl = paste0('</p><div class="l-2-col__main-content" lang="nb-NO"><h3>Innhold og oppbygning</h3><p>',
                        'Dette emnet er berre skildra på engelsk. Klikk på knappen "English".'),
            nord = "Emnet foregår på engelsk. Se engelske nettsider ved å velge engelsk språk.")
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, req$url)
    if (grepl("/en/", req$url)) html_page("Learning outcomes")
    else if (grepl("FULL", req$url)) html_page("All undervisning i emnet foregår på engelsk. Læringsutbytte")
    else html_page(stub[[if (grepl("hvl", req$url)) "hvl" else "nord"]])
  })
  fetch <- function(url, inst) {
    fetch_html_cols(url, utils::modifyList(get_institution_config(inst), list(request_delay = 0)),
                    .progress = FALSE)
  }
  out <- fetch("https://www.hvl.no/studier/studieprogram/emne/2025/BI4-301", "hvl")
  expect_match(out$html, "Learning outcomes")
  expect_equal(sent, paste0("https://www.hvl.no/", c("studier/studieprogram/emne/2025/BI4-301",
                                                     "en/studies-at-hvl/study-programmes/courses/2025/BI4-301")))
  sent <- character()
  out <- fetch("https://www.nord.no/studier/emner/bio5031?year=2025&semester=H%C3%98ST", "nord")
  expect_match(out$html, "Learning outcomes")
  expect_equal(sent[2], "https://www.nord.no/en/studies/courses/bio5031?year=2025&semester=H%C3%98ST")
  # a plan that says it is taught in English stays
  sent <- character()
  out <- fetch("https://www.hvl.no/studier/studieprogram/emne/2025/FULL", "hvl")
  expect_match(out$html, "Læringsutbytte")
  expect_length(sent, 1)
  # hvl: the other wordings of the pointer (2017-2025), the first paragraph of
  # the content; a pointer with a plan after it or before it is not the notice
  notice <- function(content) {
    grepl(get_institution_config("hvl")$english_page$notice, perl = TRUE,
          paste0('<div class="l-2-col__main-content" lang="nb-NO">\r\n <h3 lang="nb-NO">Innhold og oppbygning</h3>\r\n',
                 content, "\r\n</div>"))
  }
  for (t in c("<p>Emneomtale finnast kunn på engelsk, gå til våre engelske heimesider ved å klikke \"English\" øvst i menyfeltet.</p>",
              "<p>Emneplanen er kun tilgjengelig på engelsk.</p>",
              "<p>Dette emnet vert undervist på engelsk. For å sjå emneskildringa, klikk på \"English\" øvst til høgre.</p>",
              "<p>Dette emnet er på engelsk. Klikk på \"English\" øvst til høgre for å få fram emneskildringa!</p>",
              "<p lang=\"nb-NO\">Se <a href=\"//www.hvl.no/en/studies-at-hvl/study-programmes/course/mmo5001\">engelske nettsider</a> for mer informasjon</p>",
              "<p><a href=\"//www.hvl.no/en/x/mare510\">Dette emnet kan du lese om på dei engelske nettsidene våre.</a></p>",
              "<p lang=\"nb-NO\"><p><a href=\"//www.hvl.no/en/x/mare560\">Du finn informasjon om dette emnet på dei engelske nettsidene våre.</a></p>",
              paste0("<p>Sjå <a href=\"https://www.hvl.no/en/x/ing0101\"> den engelske sida vår</a><p><a href=\"https://www.hvl.no/en/x/ing0101\">",
                     "</a> for meir informasjon.</p></p> <h3>Læringsutbytte</h3> <p>Sjå den engelske sida vår.</p>"),
              paste0("<p>Kursinformasjon finnes kun på engelsk. Se informasjon på <a href=\"https://www.hvl.no/en/x/phdh913\">",
                     "https://www.hvl.no/en/studies-at-hvl/study-programmes/courses/phdh913</a>.</p>"),
              "<p>This course will be taught in English, please see the English version of the course description.</p> <h3>Faglig overlapping</h3>",
              "<p>You can read about this course on our English website.</p>",
              "<p>For english course descripton, choose English language.</p>")) {
    expect_true(notice(t), label = t)
  }
  for (t in c("<p>For English course description, choose \"English\" at the top of the menu bar.</p> <p>Kursets formål er å utvikle</p>",
              "<p>Dette emnet vert undervist på engelsk. For å sjå emneskildringa, klikk på \"English\".</p><p>The course provides</p>",
              "<p>Emnet gir innsikt i læring.</p><p>Du finner mer informasjon om dette emnet på de engelske nettsidene våre.</p>",
              "<p>Emnet undervises på engelsk om 3 eller flere utvekslingsstudenter velger emnet.</p>",
              paste0("<p>Emnebeskrivelsen finnes kun på engelsk", strrep(" og mer tekst om emnet", 10), ".</p>"))) {
    expect_false(notice(t), label = t)
  }
})

test_that("ntnu: a course content that only points to the English text gives the English page", {
  local_robots(c("www.ntnu.no", "www.ntnu.edu"))
  sent <- character()
  page <- function(content) {
    html_page(paste0('</p><a title="English version: https://www.ntnu.edu/studies/courses/X/2025">EN</a>',
                     '<h3>Faglig innhold</h3><p class="content-course-content">', content, "</p><p>"))
  }
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, req$url)
    if (grepl("ntnu.edu", req$url)) page("Course content") else
      page(c(IMT4312 = "See English Version", MACS490 = "Se engelsk beskrivelse.", GEOG2500 = "Se engelsk tekst.",
             PED3001 = "Pedagogikk. See English version for the reading list.")[[basename(dirname(req$url))]])
  })
  cfg <- utils::modifyList(get_institution_config("ntnu"), list(request_delay = 0))
  out <- fetch_html_cols("https://www.ntnu.no/studier/emner/IMT4312/2025", cfg, .progress = FALSE)
  expect_match(out$html, "Course content")
  expect_equal(sent, c("https://www.ntnu.no/studier/emner/IMT4312/2025",
                       "https://www.ntnu.edu/studies/courses/IMT4312/2025"))
  out <- fetch_html_cols("https://www.ntnu.no/studier/emner/MACS490/2024", cfg, .progress = FALSE)
  expect_equal(sent[4], "https://www.ntnu.edu/studies/courses/MACS490/2024")
  out <- fetch_html_cols("https://www.ntnu.no/studier/emner/GEOG2500/2022", cfg, .progress = FALSE)
  expect_equal(sent[6], "https://www.ntnu.edu/studies/courses/GEOG2500/2022")
  # the template's "English version" link and a pointer inside a plan are not the notice
  sent <- character()
  out <- fetch_html_cols("https://www.ntnu.no/studier/emner/PED3001/2025", cfg, .progress = FALSE)
  expect_match(out$html, "Pedagogikk")
  expect_length(sent, 1)
  # the other wordings of the pointer (2019-2025), and paragraphs with a plan of their own
  notice <- function(content) grepl(cfg$english_page$notice, paste0('<p class="content-course-content">', content, "</p>"),
                                    perl = TRUE)
  for (t in c("Se engelsk versjon", "se engelsk versjon.", "<p>Se Engelsk versjon.", "Se engelsk versjon<br><br>",
              "Se engelsk versjon / See English version", "SE engels versjon / See English version",
              "Emnet undervises på engelsk. Se engelsk versjon for emnebeskrivelse.",
              "Dette emnet undervises kun på engelsk, se derfor engelsk emnebeskrivelse for detaljer om emnet.",
              "Se emnets engelske nettside \u0096 International MSc", "See the course's English website - International MSc",
              "Se beskrivelse på engelsk.", "Cf. English description", "See in English", "Undervises kun på engelsk",
              "Emnebeskrivelse finnes kun på engelsk.", ". Faglig innhold er beskrevet på engelsk",
              "You will find the course description in the English version.")) {
    expect_true(notice(t), label = t)
  }
  for (t in c("Se den engelske beskrivelsen dersom du finner noen av uttrykkene under litt merkelig / vanskelig å forstå.",
              "Emnet undervises normalt annet hvert år, neste gang høsten 2019. See English text.",
              "<p>Undervisningsspråket er engelsk.</p><p>Emnet tar for seg et utvalg kulturelle tekster.",
              "<p><i><b>Note: This course is in English (and therefore the text below is also only in English).</b></i>")) {
    expect_false(notice(t), label = t)
  }
})

test_that("nmbu: an 'Om dette emnet' that only points to the English text gives the English page", {
  local_robots("www.nmbu.no")
  sent <- character()
  page <- function(about) {
    html_page(paste0('<h3>Om dette emnet</h3><div class="cke">', about, '</div></div><h3>Dette lærer du</h3>',
                     '<div class="cke">Se engelsk emnebeskrivelse</div>'))
  }
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, req$url)
    if (grepl("/en/course/", req$url)) page("About this course") else
      page(c(`M60-IES` = "Se engelsk emnebeskrivelse ", `NOVA-416` = "<em>See English text</em>",
             VET354A = "Anatomi. Se engelsk emnebeskrivelse for pensum.")[[basename(req$url)]])
  })
  cfg <- utils::modifyList(get_institution_config("nmbu"), list(request_delay = 0))
  out <- fetch_html_cols("https://www.nmbu.no/emne/M60-IES", cfg, .progress = FALSE)
  expect_match(out$html, "About this course")
  expect_equal(sent, c("https://www.nmbu.no/emne/M60-IES", "https://www.nmbu.no/en/course/M60-IES"))
  out <- fetch_html_cols("https://www.nmbu.no/emne/NOVA-416", cfg, .progress = FALSE)
  expect_equal(sent[4], "https://www.nmbu.no/en/course/NOVA-416")
  # a plan that mentions the English description, and the pointer in a later accordion, stay
  sent <- character()
  out <- fetch_html_cols("https://www.nmbu.no/emne/VET354A", cfg, .progress = FALSE)
  expect_match(out$html, "Anatomi")
  expect_length(sent, 1)
})

test_that("harvest_all() writes the fetch ledger with the run, and a retry skips pages not found", {
  local_hiof()
  httr2::local_mocked_responses(function(req) {
    if (grepl("gone1", req$url)) httr2::response(404) else html_page("Plan")
  })
  dbh <- hiof_dbh(c("OK1", "GONE1", "SHELL1"))
  suppressMessages(harvest_all(dbh, institutions = "hiof"))
  run <- raw_run(harvest_files("hiof"))
  led <- arrow::read_parquet(ledger_file("hiof", run))
  expect_equal(led$outcome, c("ok", "not_found", "ok"))
  expect_equal(led$http_status, c(200L, 404L, 200L))
  expect_false(anyNA(led$requested_at))
  expect_equal(unique(led$dbh_snapshot), "2026-10-16")
  expect_equal(unique(led$raw_file), raw_file("hiof", 2023, run))
  raw <- read_raw(harvest_files("hiof"))
  expect_false(any(REQUEST_COLUMNS %in% names(raw)))
  expect_true(all(raw_ledger(harvest_files("hiof"))$recorded))
  # reconstructed from the raw run: the same, but for what only the fetch knows
  rec <- fetch_ledger(raw, "hiof", run)
  cols <- c("run", "course_id", "url", "outcome", "bytes", "sha256", "raw_file")
  expect_equal(rec[cols], led[cols])
  expect_equal(rec$http_status, c(NA, 404L, NA))
  expect_true(all(is.na(rec$requested_at)))

  # no plan for any of them: a retry fetches the pages again, not the 404
  dir.create("data/interim")
  saveRDS(dplyr::transmute(led, course_id, institution, url, plan_content_id = NA_character_),
          "data/interim/course_offerings_full.RDS")
  suppressMessages(harvest_all(dbh, institutions = "hiof", retry = TRUE))
  rows <- read_raw(harvest_files("hiof"), run = TRUE)
  expect_equal(rows$course_id[rows$retry %in% TRUE], led$course_id[c(1, 3)])
  expect_message(harvest_all(dbh, institutions = "hiof", retry = "server_error"), "nothing new")
  Sys.sleep(1)   # runs named by the second
  # unless asked for: a page published late
  suppressMessages(harvest_all(dbh, institutions = "hiof", retry = "not_found"))
  rows <- read_raw(harvest_files("hiof"), run = TRUE)
  expect_equal(rows$course_id[rows$.run == max(rows$.run)], led$course_id[2])
  expect_equal(nrow(raw_ledger(harvest_files("hiof"))), 6)
  expect_error(harvest_all(dbh, institutions = "hiof", retry = "gone"), "outcome classes")
})

test_that("a retry drops an earlier harvest's checkpoints, and resumes from its own when started again", {
  local_hiof()
  page <- "Plan"
  httr2::local_mocked_responses(function(req) html_page(page))
  dbh <- hiof_dbh(c("A1", "B1", "C1"))
  suppressMessages(harvest_all(dbh, institutions = "hiof"))
  led <- arrow::read_parquet(ledger_file("hiof", raw_run(harvest_files("hiof"))))
  dir.create("data/interim")
  saveRDS(dplyr::transmute(led, course_id, institution, url, plan_content_id = NA_character_),
          "data/interim/course_offerings_full.RDS")
  # checkpoints of an earlier harvest: an old copy of A1's page and a course listing
  checkpoint_append(tibble::tibble(url = led$url[1], html = "<p>Old</p>", html_error = NA_character_,
                                   html_success = TRUE, http_status = 200L, requested_at = Sys.time()),
                    checkpoint_dir("hiof", "html", 2023))
  checkpoint_append(tibble::tibble(code = "OLD"), checkpoint_dir("hiof", "discovery"))

  # the retry starts afresh, fetches A1, and is stopped at B1
  page <- "New"
  httr2::local_mocked_responses(function(req) if (grepl("b1", req$url)) httr2::response(429) else html_page(page))
  Sys.sleep(1)   # runs named by the second
  stopped_harvest(dbh, "hiof", retry = TRUE)
  expect_length(harvest_files("hiof"), 1)
  cp <- read_checkpoint(checkpoint_dir("hiof", "html", 2023))
  expect_equal(cp$url, led$url[1])
  expect_match(cp$html, "New")
  expect_false(dir.exists(checkpoint_dir("hiof", "discovery")))
  expect_true(file.exists("data/raw/checkpoint/hiof/retry"))
  # the retry's own course listing, as a site with URL discovery writes it
  checkpoint_append(tibble::tibble(code = "A1"), checkpoint_dir("hiof", "discovery"))

  # started again: its checkpoints are kept, so A1 is not fetched again
  sent <- character()
  page <- "Newer"
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, req$url)
    expect_equal(read_checkpoint(checkpoint_dir("hiof", "discovery"))$code, "A1")
    html_page(page)
  })
  msg <- capture_messages(harvest_all(dbh, institutions = "hiof", retry = TRUE))
  expect_match(paste(msg, collapse = ""), "resuming the retry started")
  expect_equal(sent, led$url[2:3])
  rows <- read_raw(harvest_files("hiof")[2])
  expect_equal(grepl("Newer", rows$html), c(FALSE, TRUE, TRUE))   # A1 from the checkpoint
  expect_true(all(grepl("New", rows$html)))
  # done: no checkpoint and no marker left
  expect_false(dir.exists("data/raw/checkpoint/hiof"))
})

test_that("a site that refuses the harvest stops it, and the pages fetched stay in the checkpoint", {
  local_hiof()
  httr2::local_mocked_responses(function(req) {
    if (grepl("b1", req$url)) httr2::response(429) else html_page("Plan")
  })
  msg <- stopped_harvest(hiof_dbh(c("A1", "B1", "C1")), "hiof")
  expect_match(paste(msg, collapse = ""), "refuses the harvest \\(HTTP 429")
  expect_length(harvest_files("hiof"), 0)
  expect_equal(basename(read_checkpoint(checkpoint_dir("hiof", "html", 2023))$url), "a1.html")
})

test_that("a site refuses the harvest with a 429, or with 403 to FORBIDDEN_RUN requests in a row and to a public page", {
  refused <- refusal_watch()
  expect_equal(refused(403L, "u"), 1L)
  expect_equal(refused(403L, "u"), 2L)
  expect_equal(refused(NA, "u"), 0L)   # a 403 among other answers is the page's own
  for (k in seq_len(FORBIDDEN_RUN - 1)) refused(403L, "u")
  saved <- NULL
  expect_error(refused(403L, "u/x", before_stop = function(run) saved <<- run),
               paste0("refuses the harvest \\(HTTP 403 at u/x, ", FORBIDDEN_RUN,
                      " in a row; no page known to be public to check\\)"))
  expect_equal(saved, FORBIDDEN_RUN)
  expect_error(refusal_watch()(429L, "u"), "refuses the harvest \\(HTTP 429 at u\\)")

  # a harvest: the site answers A1, then refuses every request, also A1 again
  # (the probe); the refusal's 403s stay out of the checkpoint, to be asked for again
  local_hiof()
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, basename(req$url))
    if (length(sent) > 1) httr2::response(403) else html_page("Plan")
  })
  codes <- c("A1", paste0("FORB", seq_len(FORBIDDEN_RUN)), "Z1")
  msg <- stopped_harvest(hiof_dbh(codes), "hiof")
  expect_match(paste(msg, collapse = ""),
               paste0("refuses the harvest \\(HTTP 403 .*forb", FORBIDDEN_RUN, ".html, ", FORBIDDEN_RUN,
                      " in a row; https://www.hiof.no/.*/a1.html, known to be public, answered HTTP 403\\)"))
  expect_equal(sent, paste0(c(tolower(codes[-length(codes)]), "a1"), ".html"))
  expect_length(harvest_files("hiof"), 0)
  expect_equal(basename(read_checkpoint(checkpoint_dir("hiof", "html", 2023))$url), "a1.html")
})

test_that("403s in a row while a public page answers 200 are the pages' own; the probe is in the ledger", {
  local_hiof()
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, basename(req$url))
    if (grepl("/forb", req$url)) httr2::response(403) else html_page("Plan")
  })
  forb <- paste0("FORB", seq_len(FORBIDDEN_RUN))
  # no page known to be public: stop
  msg <- stopped_harvest(hiof_dbh(forb), "hiof")
  expect_match(paste(msg, collapse = ""), "in a row; no page known to be public to check")
  expect_equal(sent, paste0(tolower(forb), ".html"))

  # a page in the raw store is known to be public: it is asked for, and the harvest goes on
  suppressMessages(harvest_all(hiof_dbh("OLD1"), institutions = "hiof"))
  Sys.sleep(1)   # runs named by the second
  sent <- character()
  suppressMessages(harvest_all(hiof_dbh(c(forb, "FORB9", "Z1")), institutions = "hiof"))
  expect_equal(sent, paste0(c(tolower(forb), "old1", "forb9", "z1"), ".html"))
  led <- raw_ledger(harvest_files("hiof"))
  expect_equal(led$outcome, c("ok", rep("forbidden", FORBIDDEN_RUN + 1), "ok", "probe"))
  probe <- led[led$outcome == "probe", ]
  expect_equal(basename(probe$url), "old1.html")
  expect_equal(probe$http_status, 200L)
  expect_true(is.na(probe$course_id) && !is.na(probe$requested_at))
  # the probe is not an offering's fetch
  expect_equal(offering_outcome("hiof_OLD1_2023_autumn_1", probe$url, led), "ok")
  expect_null(take_probes("hiof"))
})

test_that("a page that answers 403 among other answers is forbidden: the harvest goes on, no retry", {
  local_hiof()
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, basename(req$url))
    if (grepl("/forb", req$url)) httr2::response(403) else html_page("Plan")
  })
  dbh <- hiof_dbh(c("OK1", "FORB1", "FORB2", "OK2"))
  suppressMessages(harvest_all(dbh, institutions = "hiof"))
  led <- raw_ledger(harvest_files("hiof"))
  expect_equal(led$outcome, c("ok", "forbidden", "forbidden", "ok"))
  expect_equal(led$http_status, c(200L, 403L, 403L, 200L))

  dir.create("data/interim")
  saveRDS(dplyr::transmute(led, course_id, institution, url, plan_content_id = c("p1", NA, NA, "p2")),
          "data/interim/course_offerings_full.RDS")
  expect_message(harvest_all(dbh, institutions = "hiof", retry = TRUE), "nothing new")
  suppressMessages(harvest_all(dbh, institutions = "hiof", retry = "forbidden"))
  expect_equal(utils::tail(sent, 2), c("forb1.html", "forb2.html"))
})

test_that("a URL robots.txt disallows is not requested, and is not retried without a permission", {
  local_hiof()
  local_robots("www.hiof.no", disallow = "/*/no1.html", institution = "hiof")
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, req$url)
    html_page("Plan")
  })
  dbh <- hiof_dbh(c("OK1", "NO1"))
  # hiof's URLs come from URL discovery, after harvest_institution() counts
  # the URLs robots.txt disallows (its message): the ledger has them
  suppressMessages(harvest_all(dbh, institutions = "hiof"))
  expect_equal(basename(sent), "ok1.html")
  led <- raw_ledger(harvest_files("hiof"))
  expect_equal(led$outcome, c("ok", "robots"))
  expect_equal(is.na(led$requested_at), c(FALSE, TRUE))
  expect_true(is.na(led$http_status[2]))
  expect_match(read_raw(harvest_files("hiof"))$html_error[2], "^robots.txt disallows https://www.hiof.no/")

  dir.create("data/interim")
  saveRDS(dplyr::transmute(led, course_id, institution, url, plan_content_id = c("p1", NA)),
          "data/interim/course_offerings_full.RDS")
  expect_message(harvest_all(dbh, institutions = "hiof", retry = TRUE), "nothing new")
  # with a permission, a retry by name fetches it
  old <- institution_configs$hiof$robots_permission
  institution_configs$hiof$robots_permission <<- "granted 2026-10-17 by a test"
  withr::defer(institution_configs$hiof$robots_permission <<- old)
  suppressMessages(harvest_all(dbh, institutions = "hiof", retry = "robots"))
  expect_equal(basename(sent), c("ok1.html", "no1.html"))
  expect_equal(utils::tail(raw_ledger(harvest_files("hiof"))$outcome, 1), "ok")
})

test_that("a host whose robots.txt has not been read stops its harvest before any request", {
  local_hiof()
  local_robots("www.other.no")
  sent <- 0
  httr2::local_mocked_responses(function(req) {
    sent <<- sent + 1
    html_page("Plan")
  })
  msg <- stopped_harvest(hiof_dbh("A1"), "hiof")
  expect_match(paste(msg, collapse = ""),
               "ERROR harvesting hiof: the robots.txt of www.hiof.no has not been read.*Read robots.txt First")
  expect_equal(sent, 0)
  expect_length(harvest_files("hiof"), 0)
})

test_that("UiS's PDF archive and, without a permission, Steiner's subject PDFs are not requested", {
  withr::local_dir(withr::local_tempdir())
  old <- institution_configs$uis$request_delay
  institution_configs$uis$request_delay <<- 0
  withr::defer(institution_configs$uis$request_delay <<- old)
  old_steiner <- institution_configs$steiner$robots_permission   # as without the decision
  institution_configs$steiner$robots_permission <<- NULL
  withr::defer(institution_configs$steiner$robots_permission <<- old_steiner)
  sent <- character()
  menu <- paste0("<select id='fs-semester-select'><option ",
                 "value='https://www6.uis.no/Stine/EMNE/2019/H/MGL101.pdf'>2019 - 2020</option></select>")
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, req$url)
    html_page(menu)
  })
  dbh <- function(inst, code, year, semester) {
    tibble::tibble(institution = inst, course_code_raw = code, course_code = code, year = year,
                   semester_name = semester, status = 1L)
  }
  uis <- suppressMessages(harvest_institution("uis", dbh("uis", "MGL101", 2019L, "Høst")))
  expect_equal(uis$url, "https://www6.uis.no/Stine/EMNE/2019/H/MGL101.pdf")
  expect_equal(fetch_ledger(uis, "uis", "r")$outcome, "robots")
  expect_equal(sent, "https://www.uis.no/nb/student/course/MGL101")   # the course page's menu only

  steiner <- suppressWarnings(suppressMessages(
    harvest_institution("steiner", dbh("steiner", c("M-LP1", "M-LP2"), 2025L, "Vår"))))
  expect_equal(fetch_ledger(steiner, "steiner", "r")$outcome, c("robots", "robots"))
  expect_match(fetch_error_text(steiner$html_error),
               "robots.txt disallows https://www.steinerhoyskolen.no/dokumenter/ ")
  expect_length(sent, 1)
})

test_that("a run without a ledger has one reconstructed; outcomes are by URL", {
  raw <- withr::local_tempdir()
  rows <- tibble::tibble(
    course_id = c("x_A_2024_autumn_1", "x_A_2025_spring_1", "x_B_2024_autumn_1", "x_C_2024_autumn_1"),
    institution = "x", year = c(2024L, 2025L, 2024L, 2024L),
    url = c("u/A24", "u/A25", "u/B24", NA), html = c("plan", NA, NA, NA),
    html_error = list(NULL, "HTTP 404 Not Found.", "HTTP 502 Bad Gateway.", NULL),
    html_success = c(TRUE, FALSE, FALSE, NA))
  write_raw_run(rows, "x", "2026-10-01", raw)
  led <- raw_ledger(harvest_files("x", raw))
  expect_false(any(led$recorded))
  expect_equal(led$outcome, c("ok", "not_found", "server_error", "no_url"))
  expect_equal(led$http_status, c(NA, 404L, 502L, NA))
  expect_equal(led$bytes, c(4L, NA, NA, NA))
  expect_equal(led$sha256[1], cli::hash_sha256("plan"))

  # a later run, as harvest_all() writes it: B's page is fetched again
  again <- rows[3, ]
  again$html <- "plan B"; again$html_error <- list(NULL); again$http_status <- 200L
  again$requested_at <- Sys.time()
  write_raw_run(dplyr::select(again, -dplyr::all_of(REQUEST_COLUMNS)), "x", "2026-10-02", raw)
  write_fetch_ledger(fetch_ledger(again, "x", "2026-10-02", raw_dir = raw), "x", "2026-10-02", raw)
  expect_error(write_fetch_ledger(fetch_ledger(again, "x", "2026-10-02"), "x", "2026-10-02", raw),
               "not written twice")
  led <- raw_ledger(harvest_files("x", raw))
  expect_equal(led$recorded, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(led$raw_file[5], file.path(raw, "x", "2024", "2026-10-02.parquet"))

  # A spring 2025 reads /A24, which gave a page; /A23 nobody requested
  ids <- c("x_A_2025_spring_1", "x_B_2024_autumn_1", "x_C_2024_autumn_1", "x_D_2024_autumn_1",
           "x_A_2024_autumn_1", "x_A_2025_spring_1")
  out <- offering_outcome(ids, c("u/A24", "u/B24", NA, "u/D24", "u/A23", "u/A25"), led)
  expect_equal(out, c("ok", "ok", "no_url", "not harvested", "not requested", "not_found"))
  expect_equal(retry_wanted(out, TRUE), c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_equal(retry_wanted(out, "no_url"), c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE))
  expect_equal(retry_wanted(c("robots", "not_found"), TRUE), c(FALSE, FALSE))
  expect_equal(retry_wanted("robots", "robots"), TRUE)
  expect_equal(nrow(raw_ledger(character())), 0)
})

test_that("the coverage of a frame: outcome, plan and whether a retry would fetch it", {
  frame <- tibble::tibble(institution = c("hiof", "hiof", "hiof", "hiof", "uio", NA),
                          course_code_raw = c("A", "B", "C", "D", "E", "F"),
                          course_code = c("A", "B", "C", "D", "E", "F"), year = 2023L,
                          semester_name = "Høst", status = c(1L, 1L, 2L, 1L, 1L, 1L))
  ledger <- tibble::tibble(course_id = c("hiof_A_2023_autumn_1", "hiof_B_2023_autumn_1",
                                         "hiof_C_2023_autumn_1", "uio_E_2023_autumn_1"),
                           url = c("a", "b", "c", "e"), outcome = c("ok", "not_found", "timeout", "ok"))
  offerings <- tibble::tibble(course_id = ledger$course_id, url = ledger$url,
                              plan_content_id = c("p1", NA, NA, NA))
  cov <- fetch_coverage(frame, ledger, offerings)
  expect_equal(cov$course_id, c(ledger$course_id[1:3], "hiof_D_2023_autumn_1", ledger$course_id[4]))
  expect_equal(cov$outcome, c("ok", "not_found", "timeout", "not harvested", "ok"))
  expect_equal(cov$has_plan, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  # C (DBH's status 2 now) keeps the id it was harvested under; uio takes a new snapshot instead
  expect_equal(cov$retry, c(FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("page_changes() lists pages whose text changed between runs", {
  raw <- withr::local_tempdir()
  page <- function(text, token) rawToChar(html_page(text, paste0("<script>t='", token, "'</script>"))$body)
  rows <- function(html, ids = c("hiof_A_2023_autumn_1", "hiof_B_2023_autumn_1")) tibble::tibble(
    course_id = ids, institution = "hiof", year = 2023L, url = c("u/A", "u/B"),
    html = html, html_error = list(NULL), html_success = TRUE)
  for (r in list(list("2026-10-01", c(page("Plan A", "t1"), page("Plan B", "t1"))),
                 list("2026-10-14", c(page("Plan A", "t2"), page("Plan B reworded", "t2"))),
                 list("2026-10-15", c(page("Plan A", "t2"), page("Plan B reworded", "t2"))))) {
    write_raw_run(rows(r[[2]]), "hiof", r[[1]], raw)
  }
  files <- harvest_files("hiof", raw)
  led <- raw_ledger(files)
  # every body differs from the run before (the token), A's text does not
  out <- page_changes(led, files, get_institution_config("hiof"))
  expect_equal(out$url, "u/B")
  expect_equal(c(out$previous_run, out$run), c("2026-10-01", "2026-10-14"))
  expect_equal(nrow(page_changes(led[0, ], files, get_institution_config("hiof"))), 0)
})

test_that("nla: each academic year's page is fetched once and read by its own offerings", {
  withr::local_dir(withr::local_tempdir())
  local_robots("www.nla.no")
  old <- institution_configs$nla$request_delay
  institution_configs$nla$request_delay <<- 0
  withr::defer(institution_configs$nla$request_delay <<- old)
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, basename(req$url))
    if (!grepl("2023-2024$", req$url)) return(httr2::response(404))
    json <- paste0('{"page": "EmneplanPage", "props": {"items": {"2023-2024": {"title": "Norsk 1",',
                   ' "accordions": [{"title": "Innhold", "content": "<p>Tekst.</p>"}]}}}}')
    httr2::response(200, headers = list(`Content-Type` = "text/html; charset=utf-8"),
                    body = charToRaw(paste0("<html><body><script>", json, "</script></body></html>")))
  })
  # autumn 2023 and spring 2024 share /NO1/2023-2024; autumn 2024 reads /NO1/2024-2025
  dbh <- tibble::tibble(institution = "nla", course_code_raw = "NO1", course_code = "NO1",
                        year = c(2023L, 2024L, 2024L), semester_name = c("Høst", "Vår", "Høst"),
                        status = 1L)
  # 2024 first (its own run), then 2023, whose page 2024's spring offering fetched
  suppressMessages(harvest_all(dbh, institutions = "nla"))
  expect_equal(sent, c("2023-2024", "2024-2025"))
  x <- read_raw(harvest_files("nla"))
  expect_equal(x$year, c(2024L, 2024L, 2023L))
  expect_equal(basename(x$url), c("2023-2024", "2024-2025", "2023-2024"))
  expect_equal(!is.na(x$html), c(TRUE, FALSE, TRUE))
  # the spring offering reads the 2023-2024 entry of the JSON too
  expect_match(extract_fulltext_from_raw(x, get_institution_config("nla"))[c(1, 3)], "Tekst.", fixed = TRUE)
  led <- raw_ledger(harvest_files("nla"))
  expect_equal(led$outcome, c("ok", "not_found", "ok"))
  expect_equal(led$requested_at[3], led$requested_at[1])   # one request
})

# ntnu without its pause between requests, in a temporary working directory
local_ntnu <- function(env = parent.frame()) {
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  local_robots("www.ntnu.no", env = env)
  old <- institution_configs$ntnu$request_delay
  institution_configs$ntnu$request_delay <<- 0
  withr::defer(institution_configs$ntnu$request_delay <<- old, envir = env)
}

ntnu_dbh <- function(code, year, semester) {
  dbh <- tibble::tibble(institution = "ntnu", course_code_raw = code, course_code = code, year = year,
                        semester_name = semester, status = 1L)
  attr(dbh, "dbh_snapshot") <- "2026-10-16"
  dbh
}

test_that("each year is its own run, newest first; a URL is fetched once for all its offerings and years", {
  local_ntnu()
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, sub("^.*/emner/", "", req$url))
    html_page(paste("Plan", req$url))
  })
  # A1 and A1-A share /A1/{year}; spring 2024 reads /A1/2023, the page of autumn 2023
  dbh <- ntnu_dbh(c("A1", "A1", "A1-A", "A1"), c(2023L, 2024L, 2024L, 2024L), c("Høst", "Vår", "Høst", "Høst"))
  # the 2023 run fails to be written: the checkpoints of both years stay
  old <- write_raw_run
  write_raw_run <<- function(rows, ...) if (rows$year[1] == 2023) stop("disk full") else old(rows, ...)
  withr::defer(write_raw_run <<- old)
  msg <- stopped_harvest(dbh, "ntnu")
  expect_match(paste(msg, collapse = ""), "ERROR harvesting ntnu: disk full")
  expect_equal(sent, c("A1/2023", "A1/2024"))
  expect_equal(unique(read_raw(harvest_files("ntnu"))$year), 2024L)
  expect_equal(basename(read_checkpoint(checkpoint_dir("ntnu", "html", 2024))$url), c("2023", "2024"))
  expect_null(read_checkpoint(checkpoint_dir("ntnu", "html", 2023)))   # its page is in 2024's

  # the next harvest: 2024 is in the raw store, 2023 takes its page from 2024's checkpoint
  write_raw_run <<- old
  msg <- capture_messages(harvest_all(dbh, institutions = "ntnu"))
  expect_match(paste(msg, collapse = ""), "ntnu 2024: nothing new")
  expect_equal(sent, c("A1/2023", "A1/2024"))
  files <- harvest_files("ntnu")
  expect_equal(basename(dirname(files)), c("2024", "2023"))   # 2023's run is the later one
  raw <- read_raw(files)
  expect_equal(raw$course_id, c("ntnu_A1_2024_spring_1", "ntnu_A1-A_2024_autumn_1", "ntnu_A1_2024_autumn_1",
                                "ntnu_A1_2023_autumn_1"))
  expect_equal(raw$html[c(1, 4)], raw$html[c(4, 1)])
  expect_equal(raw$html[2], raw$html[3])
  led <- raw_ledger(files)
  expect_equal(nrow(led), 4)
  expect_equal(led$outcome, rep("ok", 4))
  expect_equal(length(unique(led$requested_at)), 2)   # two requests
  expect_false(dir.exists("data/raw/checkpoint/ntnu"))   # all written: no checkpoint left
})

test_that("check_sites() harvests pages that worked again, and leaves the raw store alone", {
  local_hiof()
  local_robots("www.hiof.no")
  httr2::local_mocked_responses(function(req) if (grepl("gone", req$url)) httr2::response(404) else html_page("Plan"))
  suppressMessages(harvest_all(hiof_dbh(c("A1", "GONE", "B1", "C1")), institutions = "hiof"))
  before <- list.files("data", recursive = TRUE)
  expect_equal(suppressMessages(check_sites()),
               tibble::tibble(institution = "hiof", year = 2023L, offerings = 2L, texts = 2L, error = NA_character_))
  # the site has moved its pages, then refuses
  httr2::local_mocked_responses(function(req) httr2::response(404))
  expect_equal(suppressMessages(check_sites())$texts, 0)
  httr2::local_mocked_responses(function(req) httr2::response(429))
  expect_match(suppressMessages(check_sites())$error, "refuses the harvest")
  expect_equal(list.files("data", recursive = TRUE), before)
  expect_equal(CHECKPOINT_DIR, "data/raw/checkpoint")
})

test_that("a harvest resumes from the checkpoint's parts; a part half-written by a crash is deleted", {
  local_ntnu()
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, sub("^.*/emner/", "", req$url))
    html_page("Plan")
  })
  cp <- checkpoint_dir("ntnu", "html", 2025)
  before <- rawToChar(html_page("fetched before")$body)
  checkpoint_append(tibble::tibble(url = "https://www.ntnu.no/studier/emner/A1/2025", html = before,
                                   html_error = NA_character_, html_success = TRUE, http_status = 200L,
                                   requested_at = as.POSIXct("2026-10-27 22:00:00")), cp)
  writeLines("half a part", file.path(cp, "part-000002.parquet.tmp"))
  expect_true(file.exists(file.path(cp, "part-000002.parquet.tmp")))
  out <- suppressMessages(harvest_institution("ntnu", ntnu_dbh(c("A1", "B1"), 2025L, "Høst")))
  expect_equal(sent, "B1/2025")
  expect_equal(out$html[1], before)
  expect_equal(out$requested_at[1], as.POSIXct("2026-10-27 22:00:00"))
  expect_equal(basename(checkpoint_parts(cp)), c("part-000001.parquet", "part-000002.parquet"))
  expect_false(file.exists(file.path(cp, "part-000002.parquet.tmp")))
})

test_that("a batch is written without its trailing 403s, so a refusal's never reach the checkpoint", {
  withr::local_dir(withr::local_tempdir())
  local_robots("x.no")
  cfg <- list(name = "x", request_delay = 0)
  withr::defer(take_probes("x"))
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, basename(req$url))
    if (length(sent) > 1) httr2::response(403) else html_page("Plan")
  })
  urls <- paste0("https://x.no/", c("ok1", paste0("f", seq_len(FORBIDDEN_RUN)), "z1"))
  courses <- tibble::tibble(institution = "x", url = urls)
  cp <- checkpoint_dir("x", "html", 2025)
  # batches of 2: the 403s carry over from batch to batch until the refusal
  expect_error(suppressMessages(fetch_html_with_checkpoint(courses, cp, .progress = FALSE, config = cfg,
                                                           save_every = 2)),
               "refuses the harvest")
  expect_equal(sent, c("ok1", paste0("f", seq_len(FORBIDDEN_RUN)), "ok1"))   # the probe last
  expect_equal(basename(read_checkpoint(cp)$url), "ok1")

  # the next harvest asks for them again; a 403 between pages is the page's own and is kept
  sent <- character()
  httr2::local_mocked_responses(function(req) {
    sent <<- c(sent, basename(req$url))
    if (basename(req$url) == "f2") httr2::response(403) else html_page("Plan")
  })
  out <- suppressMessages(fetch_html_with_checkpoint(courses, cp, .progress = FALSE, config = cfg, save_every = 2))
  expect_equal(sent, basename(urls[-1]))
  expect_equal(out$http_status, c(200L, 200L, 403L, rep(200L, FORBIDDEN_RUN - 1)))
  expect_equal(read_checkpoint(cp)$url, urls[c(1, 2:length(urls))])
  expect_equal(read_checkpoint(cp)$html_error[3], "HTTP 403 Forbidden.")
})

test_that("a course code's semester pages are looked up once, also across years", {
  dir <- file.path(withr::local_tempdir(), "discovery")
  asked <- character()
  discover <- function(code) {
    asked <<- c(asked, code)
    if (code == "FAIL") stop("timeout")
    if (code == "NONE") return(tibble::tibble(course_code = character(), year = integer(),
                                              semester_name = character(), url = character()))
    tibble::tibble(course_code = code, year = 2023:2024, semester_name = "Høst", url = paste0("u/", code, 2023:2024))
  }
  old <- polite_pause
  polite_pause <<- function(...) invisible()
  withr::defer(polite_pause <<- old)
  out <- suppressMessages(discover_codes(c("A", "NONE", "FAIL", "A"), discover, dir, save_every = 1, .progress = FALSE))
  expect_equal(out$url, c("u/A2023", "u/A2024"))
  # a code without pages is known; one whose page failed is asked for again
  out <- suppressMessages(discover_codes(c("A", "NONE", "FAIL", "B"), discover, dir, .progress = FALSE))
  expect_equal(asked, c("A", "NONE", "FAIL", "FAIL", "B"))
  expect_equal(out$url, c("u/A2023", "u/A2024", "u/B2023", "u/B2024"))
})

test_that("no_page_found(): a year with only not_found and no_url ends the harvest's years", {
  expect_true(no_page_found(c("not_found", "no_url", "not_found")))
  expect_false(no_page_found(c("not_found", "ok")))
  expect_false(no_page_found(c("not_found", "server_error")))   # the site failed, not the plans
  expect_false(no_page_found(c("shell", "not_found")))
  expect_false(no_page_found(character()))
})
