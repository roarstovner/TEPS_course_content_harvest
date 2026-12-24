# Data folders (docs/data-files.md "Data Files: Published and Internal"):
# data/input holds the DBH snapshots (in git); data/raw the harvest, which only
# harvesting writes; data/interim and data/processed are rebuilt by
# targets::tar_make(), interim with raw page text (personal data, internal),
# processed anonymized (can be shared). data/pilot holds the pilot samples
# (pilot_sample(), in git).
INPUT_DIR <- "data/input"
RAW_DIR <- "data/raw"
PILOT_DIR <- "data/pilot"
CHECKPOINT_DIR <- "data/raw/checkpoint"   # R/checkpoint.R

# The pilot sample of an institution (pilot_sample()).
pilot_file <- function(institution, pilot_dir = PILOT_DIR) {
  file.path(pilot_dir, paste0(institution, ".csv"))
}

# DBH study types (Studiumkode, table 347) of the five-year teacher education
# programmes: the teacher-ed frame (methods.qmd, "Population and sampling frame").
TEACHER_ED_STUDIUM <- c("INTMASTER", "IMALU5-10", "IMALU1-7", "LUPE")

# The frames the pipeline writes data files for: every harvested offering
# ("all", the default) and the teacher-ed filter of it (docs/data-files.md
# "Frames").
FRAMES <- c("all", "teacher_ed")

# The folder of a frame's data files: data/{stage}/ for all courses,
# data/{stage}/{frame}/ for a filter.
frame_dir <- function(frame, stage = "processed") {
  ifelse(frame == "all", file.path("data", stage), file.path("data", stage, frame))
}

# A DBH snapshot written by data-raw/courses.R, of `date` or the latest:
# data/input/dbh_{table}_{YYYY-MM-DD}.parquet. Two kinds, each with its own
# dates: the course list ("courses", table 208, and "programmes", table 347)
# and the student counts per course and semester ("exams", table 905, and
# "credits", table 900; dbh_offered()).
dbh_snapshot_file <- function(table = c("courses", "programmes", "exams", "credits"), date = NULL,
                              input_dir = INPUT_DIR) {
  table <- match.arg(table)
  input_snapshot(paste0("dbh_", table), date, input_dir, paste("DBH", table))
}

# The NUS snapshot written by data-raw/courses.R, of `date` or the latest:
# data/input/nus_{YYYY-MM-DD}.parquet (nus_fetch()).
nus_snapshot_file <- function(date = NULL, input_dir = INPUT_DIR) input_snapshot("nus", date, input_dir, "NUS")

# data/input/{prefix}_{YYYY-MM-DD}.parquet of `date`, or the latest.
input_snapshot <- function(prefix, date, input_dir, what) {
  files <- if (is.null(date)) sort(Sys.glob(file.path(input_dir, paste0(prefix, "_*.parquet")))) else
    file.path(input_dir, sprintf("%s_%s.parquet", prefix, format(as.Date(date))))
  files <- files[file.exists(files)]
  if (!length(files)) stop("No ", what, " snapshot in ", input_dir, ": run data-raw/courses.R")
  files[length(files)]
}

# The pipeline's names of DBH's columns (table 208), name = DBH's name. DBH's
# snapshots keep DBH's names; the raw files of the harvests until 2026-10-16
# and the data handed to the coding project on 2026-10-15 have them too, with `Emnekode_raw`
# for DBH's code and `Emnekode` for the code without its version number.
# dbh_rename() renames them where such data are read. data/variables.csv
# documents every variable of the data files (docs/data-files.md "Data
# Structure").
DBH_COLUMNS <- c(
  institution_code = "Institusjonskode", institution_name = "Institusjonsnavn",
  department_code = "Avdelingskode", department_name = "Avdelingsnavn",
  department_code_ssb = "Avdelingskode_SSB", year = "Årstall", semester = "Semester",
  semester_name = "Semesternavn", programme_code = "Studieprogramkode",
  programme_name = "Studieprogramnavn", course_code_raw = "Emnekode_raw",
  course_code = "Emnekode", course_name = "Emnenavn", level_code = "Nivåkode",
  level_name = "Nivånavn", credits = "Studiepoeng", nus_code = "NUS-kode",
  status = "Status", status_name = "Statusnavn", language_code = "Underv.språk",
  language_name = "Navn", subject_code = "Fagkode", subject_name = "Fagnavn",
  thesis = "Oppgave (ny fra h2012)")

# Data with DBH's column names (or the old `institution_short`) under the
# pipeline's names; other columns as they are.
dbh_rename <- function(df) {
  dplyr::rename(df, dplyr::any_of(c(institution = "institution_short", DBH_COLUMNS)))
}

#' DBH course offerings from a snapshot
#'
#' DBH table 208 holds every course of every institution, year and semester
#' (all levels and statuses): the all-courses frame. `frame = "teacher_ed"`
#' keeps the courses of the teacher education programmes, those whose
#' programme has a study type in `TEACHER_ED_STUDIUM` in table 347 in some year,
#' matched on institution and programme code (a programme code is unique only
#' within an institution). Both come from the same snapshot, so the
#' teacher-ed offerings have the same course ids in both frames.
#'
#' @param frame "all" or "teacher_ed"
#' @param date Snapshot date; NULL for the latest
#' @param input_dir Folder of the snapshots
#' @return One row per course, year and semester, with DBH's columns under
#'   the pipeline's names (DBH_COLUMNS), DBH's code as `course_code_raw` and
#'   without a trailing version number as `course_code`, and `institution`
#'   (NA for a code no config has); the input of `harvest_all(courses =
#'   ...)`. Attribute `dbh_snapshot`: the snapshot's date, which harvest_all()
#'   records in the fetch ledger.
dbh_courses <- function(frame = c("all", "teacher_ed"), date = NULL, input_dir = INPUT_DIR) {
  frame <- match.arg(frame)
  file <- dbh_snapshot_file("courses", date, input_dir)
  courses <- dbh_rename(dplyr::rename(arrow::read_parquet(file), course_code_raw = "Emnekode"))
  if (frame == "teacher_ed") {
    programmes <- arrow::read_parquet(dbh_snapshot_file("programmes", date, input_dir),
                                      col_select = c("Institusjonskode", "Studieprogramkode", "Studiumkode"))
    keys <- dbh_rename(programmes) |>
      dplyr::filter(Studiumkode %in% TEACHER_ED_STUDIUM) |>
      dplyr::distinct(institution_code, programme_code)
    courses <- dplyr::semi_join(courses, keys, by = c("institution_code", "programme_code"))
  }
  courses <- courses |>
    # one row per offering: 2 of the 2.16 million rows of 2026-10-16 (2007)
    # repeat a course and semester
    dplyr::distinct(institution_code, course_code_raw, year, semester, .keep_all = TRUE) |>
    dplyr::mutate(institution = institution_from_code(institution_code),
                  course_code = canon_remove_trailing_num(course_code_raw)) |>
    dplyr::relocate(institution) |>
    dplyr::relocate(course_code, .after = course_code_raw)
  attr(courses, "dbh_snapshot") <- dbh_snapshot_date(file)
  courses
}

# The date of a snapshot file of data/input (DBH or NUS), "YYYY-MM-DD".
dbh_snapshot_date <- function(file) sub("^.*_(\\d{4}-\\d{2}-\\d{2})\\.parquet$", "\\1", basename(file))

#' DBH tables from the API
#'
#' Codes are trimmed (DBH pads them with spaces) and a few names end in a
#' newline, so every character column is trimmed.
#'
#' @param table DBH table number.
#' @param codes NULL for the whole table (DBH's bulk file), or institution
#'   codes for the table summed by DBH per course, year and semester at those
#'   institutions: one request per code, `wait` seconds apart.
#' @return A tibble with DBH's column names.
dbh_fetch <- function(table, codes = NULL, wait = 2) {
  tidy <- function(df) {
    tibble::as_tibble(as.data.frame(dplyr::mutate(df, dplyr::across(dplyr::where(is.character), trimws))))
  }
  if (is.null(codes)) return(tidy(rdbhapi::dbh_data(table)))
  dplyr::bind_rows(lapply(codes, function(code) {
    Sys.sleep(wait)
    tidy(rdbhapi::dbh_data(table, filters = list(Institusjonskode = code),
                           group_by = c("Institusjonskode", "Emnekode", "Årstall", "Semester")))
  }))
}

#' The NUS classification from SSB's KLASS API
#'
#' NUS (Norsk standard for utdanningsgruppering, KLASS classification 36)
#' gives each education a six-digit code: level (1 digit), field (fagfelt,
#' 2 digits), subject group (faggruppe, 3), 4 digits and the education (6);
#' DBH's `nus_code` is the six-digit one. Every code valid from 2000 to `to`
#' (Norwegian names) and from 2007, the first version KLASS has in English
#' (English names), so that codes DBH still gives for older courses are there
#' too; a code renamed in the period has its latest name. Two requests, by
#' jsonlite with its own generic user agent (as dbh_fetch()'s by rdbhapi):
#' KLASS is an open statistics API, not a course site, so site_request() and
#' robots.txt do not apply.
#'
#' @param to The last date (today)
#' @return One row per code: `code`, `parent_code`, `level` (1-5, KLASS's),
#'   `name`, `name_en` (NA for a code that ended before 2007), `valid_from`,
#'   `valid_to` (the period's ends when valid throughout)
nus_fetch <- function(to = Sys.Date()) {
  get <- function(from, language) {
    Sys.sleep(1)
    url <- sprintf("https://data.ssb.no/api/klass/v1/classifications/36/codes.json?from=%s&to=%s&language=%s",
                   from, format(as.Date(to) + 1), language)
    tibble::as_tibble(jsonlite::fromJSON(url)$codes) |>
      dplyr::arrange(code, dplyr::desc(validToInRequestedRange)) |>
      dplyr::summarise(parent_code = parentCode[1], level = as.integer(level[1]), name = name[1],
                       valid_from = min(validFromInRequestedRange), valid_to = max(validToInRequestedRange),
                       .by = code)
  }
  en <- get("2007-01-01", "en")
  dplyr::left_join(get("2000-01-01", "nb"), dplyr::select(en, code, name_en = name), by = "code") |>
    dplyr::relocate(name_en, .after = name)
}

#' The NUS fields and subject groups, without the level
#'
#' The second digit of a NUS code is its field and the second and third its
#' subject group, whatever the level (first digit): KLASS gives a field or
#' group the same name at every level (2026-11-27), so "722105" (master,
#' grades 1-7 teacher education) is in field "2" and group "22" with "622101"
#' (its bachelor counterpart). The level is the browser's level filter.
#'
#' @param nus nus_fetch() (a NUS snapshot)
#' @return One row per subject group: `code` (2 digits), `name_no`,
#'   `name_en`, `field` (1 digit), `field_name_no`, `field_name_en`, by code
nus_fields <- function(nus) {
  named <- function(lv) {
    x <- nus[nus$level == lv, ]
    x <- x[order(is.na(x$name_en)), ]   # a level with an English name first
    x <- x[!duplicated(substring(x$code, 2)), ]
    tibble::tibble(code = substring(x$code, 2), name_no = x$name, name_en = dplyr::coalesce(x$name_en, x$name))
  }
  fields <- named(2L)
  named(3L) |>
    dplyr::mutate(field = substr(code, 1, 1)) |>
    dplyr::left_join(dplyr::rename(fields, field = code, field_name_no = name_no, field_name_en = name_en),
                     by = "field") |>
    dplyr::arrange(code)
}

#' Which course-years had students
#'
#' DBH's exam registrations (table 905, `Oppmeldt totalt`) and credits earned
#' (table 900, `Ny produksjon totalt`), per course (code with its version, as
#' table 208's) and year, summed over the year's semesters: DBH counts sit in
#' the exam semester, not the teaching semester, so only the year is used.
#' `had_students` is exam registrations or credits (methods.qmd, "Population
#' and sampling frame"); DBH zeroes small counts before summing, so a course
#' with one or two students can have no exam registrations. A course-year
#' with no row in either table has 0, 0 and FALSE. The counts are a snapshot
#' of their own, dated apart from the course list. DBH publishes a
#' semester's counts about one semester later: `counts_provisional` marks
#' the years after the last one whose autumn is in both tables of the
#' snapshot, whose counts can still grow.
#'
#' @param date The counts snapshot's date; NULL for the latest.
#' @param input_dir Folder of the snapshots.
#' @return One row per institution_code, course_code_raw and year in 905 or
#'   900, with `exam_registrations` (integer), `credits_earned` (full-time
#'   equivalents, 60 credits = 1), `had_students` and `counts_provisional`;
#'   attributes `complete_through` (the last complete year) and
#'   `dbh_snapshot` (the counts' date). An error if the snapshot lacks either
#'   table.
dbh_offered <- function(date = NULL, input_dir = INPUT_DIR) {
  date <- date %||% dbh_snapshot_date(dbh_snapshot_file("exams", NULL, input_dir))
  key <- c("institution_code", "course_code_raw", "year")
  read <- function(table, count) {
    cols <- c("Institusjonskode", "Emnekode", "Årstall", "Semester", count)
    x <- arrow::read_parquet(dbh_snapshot_file(table, date, input_dir), col_select = dplyr::all_of(cols))
    stats::setNames(x, c(key, "semester", "n"))
  }
  counts <- list(exams = read("exams", "Oppmeldt totalt"), credits = read("credits", "Ny produksjon totalt"))
  # the last year whose autumn (semester 3) both tables have
  complete <- min(vapply(counts, function(x) max(c(x$year[x$semester == 3], -Inf)), 0))
  per_year <- lapply(counts, function(x) {
    dplyr::summarise(x, n = sum(n, na.rm = TRUE), .by = dplyr::all_of(key))
  })
  out <- dplyr::full_join(dplyr::rename(per_year$exams, exam_registrations = n),
                          dplyr::rename(per_year$credits, credits_earned = n), by = key) |>
    dplyr::mutate(year = as.integer(year),
                  exam_registrations = dplyr::coalesce(exam_registrations, 0L),
                  credits_earned = dplyr::coalesce(credits_earned, 0),
                  had_students = exam_registrations > 0 | credits_earned > 0,
                  counts_provisional = year > complete) |>
    dplyr::arrange(institution_code, course_code_raw, year)
  attr(out, "complete_through") <- complete
  attr(out, "dbh_snapshot") <- format(as.Date(date))
  out
}

# The student counts of dbh_offered() on offerings (or any data with
# institution_code, course_code_raw and year): 0, 0 and FALSE for a course-year
# with no counts. counts_provisional is by year.
add_offered <- function(offerings, offered) {
  cols <- c("exam_registrations", "credits_earned", "had_students")
  key <- c("institution_code", "course_code_raw", "year")
  x <- dplyr::left_join(dplyr::select(offerings, -dplyr::any_of(c(cols, "counts_provisional"))),
                        offered[c(key, cols)], by = key)
  x$exam_registrations <- dplyr::coalesce(as.integer(x$exam_registrations), 0L)
  x$credits_earned <- dplyr::coalesce(x$credits_earned, 0)
  x$had_students <- dplyr::coalesce(x$had_students, FALSE)
  x$counts_provisional <- x$year > attr(offered, "complete_through")
  x
}

# --- The raw store -----------------------------------------------------------
# Append-only Parquet (docs/rebuilding.md "Raw Store and Finalized
# Releases"): one file per institution, DBH year and harvest run,
# data/raw/{inst}/{year}/{run}.parquet. A run is named by its date, a second
# run of the institution the same day by date and time ({YYYY-MM-DD}_{HHMMSS},
# which sorts after it). No raw file is written twice; read_harvest()
# combines them.

raw_file <- function(institution, year, run, raw_dir = RAW_DIR) {
  file.path(raw_dir, institution, year, paste0(run, ".parquet"))
}

# The harvest run of a raw file: its name.
raw_run <- function(file) sub("\\.parquet$", "", basename(file))

.raw_files <- function(raw_dir, institution = "*", year = "*") {
  f <- Sys.glob(file.path(raw_dir, institution, year, "*.parquet"))
  f[grepl("^\\d{4}$", basename(dirname(f)))]
}

# Institutions with a raw file.
harvested_institutions <- function(raw_dir = RAW_DIR) {
  sort(unique(basename(dirname(dirname(.raw_files(raw_dir))))))
}

# The partitions of the raw store: one row per institution and DBH year
# (`year`, as in the folder name) with a raw file.
raw_partitions <- function(raw_dir = RAW_DIR) {
  f <- .raw_files(raw_dir)
  p <- unique(tibble::tibble(institution = basename(dirname(dirname(f))), year = basename(dirname(f))))
  p[order(p$institution, p$year, method = "radix"), ]
}

# All raw files of an institution (or of one of its years), run by run, each
# run's years in order.
harvest_files <- function(institution, raw_dir = RAW_DIR, year = "*") {
  f <- .raw_files(raw_dir, institution, year)
  # byte order: the locale's ignores punctuation and puts {date}_{time} first
  f[order(raw_run(f), basename(dirname(f)), method = "radix")]
}

# The name of a new harvest run: today's date, with the time when the
# institution has a run of that name already, a second later while that is
# taken too (harvest_all() writes a run per year, which can take less than a
# second).
new_harvest_run <- function(institution, raw_dir = RAW_DIR, time = Sys.time()) {
  runs <- raw_run(harvest_files(institution, raw_dir))
  run <- format(time, "%Y-%m-%d")
  while (run %in% runs) {
    run <- format(time, "%Y-%m-%d_%H%M%S")
    time <- time + 1
  }
  run
}

#' Write a harvest run to the raw store
#'
#' One Parquet file (zstd) per DBH year of the rows. The rows keep every column
#' the harvest gave them, except that `html_error` is kept as text
#' (fetch_error_text()), `url` as text, and `extracted_text` only where there
#' is no `html` (text read from a PDF, which is the raw data there; elsewhere
#' it is rebuilt from the html). A `pdf` column (the PDF's bytes: uis on each row since
#' 2026-10-16, steiner on the first row of each subject PDF since 2026-11-06)
#' is stored as binary. `harvest_row` is each row's position in
#' the run, so read_raw() gives the rows in the order the harvest returned them.
#'
#' @param rows Harvested rows of one institution (harvest_institution()).
#' @param institution,run The institution and the name of the run
#'   (new_harvest_run()).
#' @return The files written, invisibly.
write_raw_run <- function(rows, institution, run, raw_dir = RAW_DIR) {
  html <- rows$html %||% rep(NA_character_, nrow(rows))
  rows$html_error <- rows$html_error %||% vector("list", nrow(rows))
  rows <- .parquet_columns(rows)
  if ("extracted_text" %in% names(rows)) rows$extracted_text[!is.na(html) & nzchar(html)] <- NA
  rows$harvest_row <- seq_len(nrow(rows))
  files <- raw_file(institution, rows$year, run, raw_dir)
  if (any(file.exists(files)) || run %in% raw_run(harvest_files(institution, raw_dir))) {
    stop("raw files are not written twice: run ", run, " of ", institution, " exists")
  }
  for (f in unique(files)) .write_plain_parquet(rows[files == f, ], f)
  invisible(unique(files))
}

# Harvested rows as the raw store and the checkpoints keep them: glue as text,
# `html_error` as text (fetch_error_text()), `pdf` as binary.
.parquet_columns <- function(rows) {
  rows <- dplyr::mutate(rows, dplyr::across(dplyr::where(~ inherits(.x, "glue")), as.character))
  if ("html_error" %in% names(rows)) rows$html_error <- fetch_error_text(rows$html_error)
  if ("pdf" %in% names(rows)) {
    rows$pdf <- structure(lapply(rows$pdf, function(x) x), class = c("arrow_binary", "vctrs_vctr", "list"))
  }
  rows
}

# Written `rows` rows at a time (a row group each), all with the schema of
# the whole of `df`: Arrow copies what it writes, and a year's pages are some
# 1 GB at NTNU.
.write_plain_parquet <- function(df, file, rows = 2000L) {
  # Written to `<file>.partial` and renamed when complete, so a process killed
  # while writing leaves no truncated file (NTNU 2021, 2026-11-03)
  part <- paste0(file, ".partial")
  on.exit(unlink(part), add = TRUE)
  .write_parquet_rows(df, part, rows)
  if (!file.rename(part, file)) stop("could not rename ", part, " to ", file)
  invisible(file)
}

.write_parquet_rows <- function(df, file, rows) {
  plain <- function(x) {
    x$metadata$r <- NULL   # plain Parquet, without R's attributes
    x
  }
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (nrow(df) <= rows) {
    return(arrow::write_parquet(plain(arrow::Table$create(df)), file,
                                compression = "zstd", compression_level = 9))
  }
  # (a subset's schema can differ: a time without a time zone gets "")
  schema <- plain(arrow::infer_schema(df))
  sink <- arrow::FileOutputStream$create(file)
  on.exit(sink$close(), add = TRUE)
  # as arrow::write_parquet() does, a part at a time
  writer <- arrow::ParquetFileWriter$create(schema, sink, properties = arrow::ParquetWriterProperties$create(
    names(schema), version = "2.4", compression = "zstd", compression_level = 9))
  for (i in split(seq_len(nrow(df)), (seq_len(nrow(df)) - 1L) %/% rows)) {
    tab <- plain(arrow::Table$create(df[i, , drop = FALSE], schema = schema))
    writer$WriteTable(tab, chunk_size = rows)
  }
  writer$Close()
}

#' Rows of raw files in the order they were harvested
#'
#' Run by run, each run's rows in the order its harvest returned them, with
#' the pipeline's column names (dbh_rename()): the harvests until 2026-10-16
#' have DBH's, those of 2026-04-04 `institution_short` for `institution`.
#'
#' @param files Raw files of one institution (harvest_files()).
#' @param run Keep `.run`, the run of each row.
#' @param content FALSE reads the rows without their pages, for choosing
#'   between them: `html` and `extracted_text` hold the row's page id
#'   (raw_page_id()) where they hold a page, and `pdf` is left out. The pages
#'   are not read into R.
#' @param page_id Add `page_id`, the row's page id.
#' @param course_ids Only the rows of these offerings, filtered while the file
#'   is read, so the other rows' pages never reach R (a year of NTNU holds
#'   ~12,000 pages; page_changes() OOM-killed builds on 2026-11-09).
read_raw <- function(files, run = FALSE, content = TRUE, page_id = FALSE, course_ids = NULL) {
  if (!length(files)) return(tibble::tibble())
  rows <- dplyr::bind_rows(lapply(files, function(f) {
    df <- if (!content) .raw_without_pages(f)
      else if (is.null(course_ids)) arrow::read_parquet(f)
      else tibble::as_tibble(dplyr::collect(dplyr::filter(arrow::open_dataset(f), course_id %in% course_ids)))
    df <- dbh_rename(df)
    if (page_id) df$page_id <- raw_page_id(f, df$harvest_row)
    df$.run <- raw_run(f)
    df
  }))
  rows <- rows[order(rows$.run, rows$harvest_row, method = "radix"), ]
  rows$harvest_row <- NULL
  if (!run) rows$.run <- NULL
  rows
}

# The id of a raw row's page: its raw file and its place in the run,
# "{institution}/{year}/{run}/{harvest_row}".
raw_page_id <- function(file, harvest_row) {
  if (!length(harvest_row)) return(character())
  paste(basename(dirname(dirname(file))), basename(dirname(file)), raw_run(file), harvest_row, sep = "/")
}

# A raw file's rows with the page id in place of each page (read_raw()).
.raw_without_pages <- function(f) {
  cols <- arrow::ParquetFileReader$create(f)$GetSchema()$names
  page <- intersect(c("html", "extracted_text"), cols)
  df <- arrow::read_parquet(f, col_select = dplyr::all_of(setdiff(cols, c(page, "pdf"))))
  if (length(page)) {
    stored <- arrow::read_parquet(f, col_select = dplyr::all_of(page), as_data_frame = FALSE)
    for (p in page) {
      id <- raw_page_id(f, df$harvest_row)
      id[as.vector(is.na(stored[[p]]))] <- NA_character_
      df[[p]] <- id
    }
  }
  df[setdiff(cols, "pdf")]
}

# The course ids in an institution's raw files.
raw_course_ids <- function(institution, raw_dir = RAW_DIR) {
  as.character(unlist(lapply(harvest_files(institution, raw_dir), function(f)
    arrow::read_parquet(f, col_select = "course_id")$course_id)))
}

# A fetch error as text: NA for none, else the message, with its cause
# (httr2's "Failed to perform HTTP request." of a timeout) since 2026-10-16
# (the raw store keeps text; a harvest gives conditions or messages, NULL for none).
fetch_error_text <- function(err) {
  if (is.character(err)) return(err)
  vapply(err, function(e) {
    if (is.null(e)) NA_character_ else if (is.character(e)) e[1]
    else if (is.null(e$message)) NA_character_
    else paste(c(e$message, e$parent$message), collapse = " ")
  }, character(1))
}

# Date of each row's harvest run: the run's harvested_at (stamped since
# 2026-10-06), else the date its name holds. Never a file's modification
# time, which a copy changes.
harvest_date <- function(run, harvested_at = NULL) {
  stamped <- as.Date(harvested_at %||% rep(NA_real_, length(run)))
  out <- as.Date(rep(NA_real_, length(run)))
  for (r in unique(run)) {
    i <- run == r
    d <- if (any(!is.na(stamped[i]))) max(stamped[i], na.rm = TRUE) else
      as.Date(substr(r, 1, 10), optional = TRUE)
    if (is.na(d)) stop("No harvest date for run ", r, ": no harvested_at, no date in its name")
    out[i] <- d
  }
  out
}

# --- The fetch ledger --------------------------------------------------------
# How each offering of a harvest run was fetched (docs/harvesting.md "Fetch
# Ledger and Retries"). harvest_all() writes it with the run, as
# data/raw/{inst}/ledger/{run}.parquet (write_fetch_ledger()), append-only
# like the raw files; raw_ledger() reads it and reconstructs it for a run
# without one (the harvests before 2026-10-16).

# The outcome classes of a fetch (fetch_outcome()), and those that
# harvest_all(retry = TRUE) fetches again: all but not_found, forbidden and
# robots.
FETCH_OUTCOMES <- c("ok", "not_found", "forbidden", "shell", "server_error", "timeout", "blocked", "robots",
                    "error", "no_url")
RETRY_OUTCOMES <- setdiff(FETCH_OUTCOMES, c("not_found", "forbidden", "robots"))
# Columns of a harvest's rows that only the ledger keeps.
REQUEST_COLUMNS <- c("http_status", "requested_at")

#' The outcome class of a fetch
#'
#' "ok": a page (or a PDF's text) was stored; "not_found": HTTP 404 or 410,
#' HTTP 400 (UiB's answer for a semester before its first), or the site's
#' own not-found page (HVL's "Course not found (soft 404)"; KHiO's empty page
#' of a course version no longer taught); "forbidden": HTTP 403 to this
#' page, among other answers (a page closed to the public; a site that
#' answers 403 to every request refuses the harvest, which stops,
#' refusal_watch()); "shell": the site answers that it has nothing for that
#' year (NTNU's "No course information available for this academic year");
#' "server_error": HTTP 5xx; "timeout": no answer (a timeout or a failed
#' connection); "blocked": HTTP 429; "robots": not requested, since
#' robots.txt disallows it (robots_refusal()); "error": anything else;
#' "no_url": no URL to request.
#'
#' @param url,status,error The URL, HTTP status (NA if unknown) and fetch
#'   error text (fetch_error_text()) of each fetch.
#' @param page Whether a page was stored.
fetch_outcome <- function(url, page, status, error) {
  dplyr::case_when(
    page ~ "ok",
    grepl("robots.txt disallows", error, fixed = TRUE) ~ "robots",
    is.na(url) ~ "no_url",
    status %in% c(400L, 404L, 410L) | grepl("soft 404", error, fixed = TRUE) ~ "not_found",
    grepl("No course information available", error, fixed = TRUE) ~ "shell",
    status %in% 403L ~ "forbidden",
    status %in% 429L ~ "blocked",
    status >= 500L ~ "server_error",
    status %in% 408L | grepl("Failed to perform HTTP request|[Tt]imeout|timed out", error) ~ "timeout",
    .default = "error")
}

#' The fetch ledger of a harvest run
#'
#' One row per offering of the run, in the run's order, and then one per
#' probe request (refusal_watch(): `outcome` "probe", no `course_id`): `run`,
#' `institution`, `course_id`, `url`, `requested_at` (when the request was
#' sent), `http_status`, `outcome` (fetch_outcome()), `bytes` and `sha256` of
#' the page as stored (`html`, else the text read from a PDF), `raw_file` (the
#' raw file of the row) and `dbh_snapshot` (the date of the DBH snapshot the
#' offerings came from). `requested_at` and `http_status` come from the fetch
#' (fetch_html_cols()); where the rows lack them they are NA, and
#' `http_status` is then read from the error message ("HTTP 404 Not Found.").
#' A URL robots.txt disallows was not requested: no `requested_at`.
#'
#' @param rows The run's rows (harvest_institution(), or read_raw()).
#' @param institution,run The institution and the run's name.
#' @param dbh_snapshot The DBH snapshot's date, if known.
#' @param probes The run's probe requests (take_probes()): url,
#'   requested_at, http_status.
fetch_ledger <- function(rows, institution, run, dbh_snapshot = NA_character_, raw_dir = RAW_DIR,
                         probes = NULL) {
  n <- nrow(rows)
  col <- function(x, na) rows[[x]] %||% rep(na, n)
  html <- col("html", NA_character_)
  page <- dplyr::if_else(!is.na(html) & nzchar(html), html, as.character(col("extracted_text", NA_character_)))
  error <- fetch_error_text(rows[["html_error"]] %||% vector("list", n))
  status <- dplyr::coalesce(as.integer(col("http_status", NA_integer_)),
                            as.integer(stringr::str_match(error, "^HTTP (\\d{3})")[, 2]))
  url <- as.character(col("url", NA_character_))
  outcome <- fetch_outcome(url, !is.na(page), status, error)
  requested_at <- rows[["requested_at"]] %||% .POSIXct(rep(NA_real_, n))
  requested_at[outcome == "robots"] <- NA   # not requested
  ledger <- tibble::tibble(
    run = rep(run, n), institution = rep(institution, n), course_id = rows$course_id, url = url,
    requested_at = requested_at,
    http_status = status,
    outcome = outcome,
    bytes = ifelse(is.na(page), NA_integer_, nchar(page, "bytes")),
    sha256 = cli::hash_sha256(page),
    raw_file = raw_file(institution, rows$year, run, raw_dir),
    dbh_snapshot = rep(as.character(dbh_snapshot), n))
  if (!NROW(probes)) return(ledger)
  dplyr::bind_rows(ledger, tibble::tibble(
    run = run, institution = institution, url = probes$url, requested_at = probes$requested_at,
    http_status = as.integer(probes$http_status), outcome = "probe", dbh_snapshot = as.character(dbh_snapshot)))
}

ledger_file <- function(institution, run, raw_dir = RAW_DIR) {
  file.path(raw_dir, institution, "ledger", paste0(run, ".parquet"))
}

ledger_files <- function(institution, raw_dir = RAW_DIR) {
  sort(Sys.glob(file.path(raw_dir, institution, "ledger", "*.parquet")), method = "radix")
}

# Write a run's fetch ledger (fetch_ledger()); like a raw file, never twice.
write_fetch_ledger <- function(ledger, institution, run, raw_dir = RAW_DIR) {
  f <- ledger_file(institution, run, raw_dir)
  if (file.exists(f)) stop("raw files are not written twice: ", f, " exists")
  .write_plain_parquet(ledger, f)
  invisible(f)
}

#' The fetch ledger of raw files
#'
#' Run by run: the ledger harvest_all() wrote with the run (`recorded`), or,
#' for a run without one (harvests before 2026-10-16), the ledger
#' reconstructed from its raw rows (fetch_ledger(): no `requested_at` or
#' `dbh_snapshot`, `http_status` only from an error message). Derived data:
#' the {targets} pipeline rebuilds it (target `ledger`).
#'
#' @param files Raw files of one institution (harvest_files()).
raw_ledger <- function(files) {
  if (!length(files)) {
    none <- fetch_ledger(tibble::tibble(course_id = character(), year = integer()), "", "")
    return(dplyr::mutate(none, recorded = logical()))
  }
  dir <- dirname(dirname(files))
  runs <- unique(data.frame(dir = dir, run = raw_run(files)))
  dplyr::bind_rows(lapply(seq_len(nrow(runs)), function(i) {
    inst <- basename(runs$dir[i])
    lf <- ledger_file(inst, runs$run[i], dirname(runs$dir[i]))
    if (file.exists(lf)) return(dplyr::mutate(arrow::read_parquet(lf), recorded = TRUE))
    rows <- read_raw(files[dir == runs$dir[i] & raw_run(files) == runs$run[i]])
    dplyr::mutate(fetch_ledger(rows, inst, runs$run[i], raw_dir = dirname(runs$dir[i])), recorded = FALSE)
  }))
}

#' How the URL of each offering answered, last
#'
#' The outcome of the latest request of the offering's URL, whichever
#' offering it was made for (an academic-year site shares a page between
#' offerings), but for a probe (refusal_watch()); for an offering without a
#' URL, its own latest outcome, and so for one whose own latest request got
#' a page but has no URL in the ledger (Steiner's runs until 2026-11 kept the
#' URL in url.y). "not requested": nobody requested the URL;
#' "not harvested": the offering is in no raw run.
#'
#' @param course_id,url Offerings and the URL the build gives them
#'   (course_offerings_full).
#' @param ledger The ledger of the institutions' raw files (raw_ledger()).
offering_outcome <- function(course_id, url, ledger) {
  ledger <- ledger[ledger$outcome != "probe", ]
  own <- ledger[!duplicated(ledger$course_id, fromLast = TRUE), ]
  hit <- ledger[!is.na(ledger$url), ]
  hit <- hit[!duplicated(hit$url, fromLast = TRUE), ]
  o <- match(course_id, own$course_id)
  out <- dplyr::coalesce(hit$outcome[match(url, hit$url)],
                         dplyr::if_else(is.na(url) | (is.na(own$url[o]) & own$outcome[o] %in% "ok"),
                                        own$outcome[o], "not requested"))
  out[!course_id %in% ledger$course_id] <- "not harvested"
  out
}

# Whether harvest_all(retry = ) fetches an offering without a plan again,
# by its offering_outcome(): `retry` TRUE takes every outcome but not_found,
# forbidden and robots, a character vector the outcomes it names; a URL nobody
# requested always.
retry_wanted <- function(outcome, retry = TRUE) {
  outcome %in% c(if (isTRUE(retry)) RETRY_OUTCOMES else retry, "not requested")
}

# Academic year ("2025-2026", August to July) of a date.
academic_year_of_date <- function(date) {
  y <- as.integer(format(date, "%Y")) - (as.integer(format(date, "%m")) < 8)
  out <- sprintf("%d-%d", y, y + 1)
  out[is.na(y)] <- NA_character_
  out
}

canon_remove_trailing_num <- function(x) {
  sub("([\\-_.])[0-9]+$", "", x, perl = TRUE)
}

canon_semester_name <- function(semester_name) {
  dplyr::recode_values(
    semester_name,
    "Vår" ~ "spring",
    "Høst" ~ "autumn",
    "Sommer" ~ "summer",
    default = semester_name
  )
}

# The year an offering's academic year (August-July) starts: autumn Y -> Y,
# spring and summer Y -> Y - 1
academic_start_year <- function(year, semester) {
  year - (semester %in% c("Vår", "Sommer"))
}

# The semesters in a page title, "... (Vår 2020)</h1>", "(Autumn 2024)", or
# a course over two semesters, "(Høst 2013–Vår 2014)" (HiOF): the first and
# the last, as semester_term(); NA where the title names none.
title_terms <- function(html) {
  m <- stringr::str_match(html, paste0("<h1>[^<]*\\((Vår|Høst|Spring|Autumn) (\\d{4})",
                                       "(?:\\s*[-–]\\s*(Vår|Høst|Spring|Autumn) (\\d{4}))?\\)\\s*</h1>"))
  list(first = semester_term(m[, 3], m[, 2]),
       last = semester_term(dplyr::coalesce(m[, 5], m[, 3]), dplyr::coalesce(m[, 4], m[, 2])))
}

# A semester as a sortable term: spring Y -> 2Y, autumn Y -> 2Y + 1; summer
# counts as spring (it ends the same academic year)
semester_term <- function(year, semester) {
  2L * as.integer(year) + (semester %in% c("Høst", "Autumn"))
}

nla_academic_year <- function(year, semester) {
  dplyr::recode_values(semester,
    "Høst"            ~ paste0(year, "-", year + 1),
    c("Vår", "Sommer") ~ paste0(year - 1, "-", year)
  )
}

semester_to_url <- function(semester) {
  dplyr::recode_values(semester,
    "Vår"  ~ "var",
    "Høst" ~ "host",
    default = tolower(semester)
  )
}


#' Add Course ID
#'
#' Creates a unique course identifier by combining institution, course code,
#' year, semester, and status information.
#'
#' @param dbh_df A data frame containing course information with columns:
#'   `institution`, `course_code_raw`, `year`, `semester_name`, and `status`.
#'
#' @return A data frame with an additional `course_id` column placed first.
#'   The course_id format is: `{institution}_{code}_{year}_{semester}_{status}`.
#'
#' @details
#' status codes: 1 = Aktivt, 2 = Nytt, 3 = Avviklet, 4 = Avviklet, men tas eksamen.
#' Uses `course_code_raw` instead of `course_code` which may result in fewer duplicates
#' if the raw code is more granular, but could miss normalization benefits.
add_course_id <- function(dbh_df) {
  dbh_df |>
    dplyr::mutate(
      course_id = paste(
        institution,
        course_code_raw, # Using `course_code_raw` instead of `course_code` may result in fewer duplicates if the raw code is more granular, but could miss normalization or grouping benefits provided by `course_code`.
        year,
        canon_semester_name(semester_name),
        status, # 1: Aktivt, 2: Nytt, 3: Avviklet, 4: Avviklet, men tas eksamen
        sep = "_"
      )
    ) |> 
    dplyr::relocate(course_id, .before = 1)
}

# An offering keeps the course_id it was first harvested under. The id ends
# with DBH's status, which a later DBH snapshot can change; the rest
# (institution, code, year, semester) is the offering, one row in DBH.
offering_key <- function(course_id) sub("_[^_]*$", "", course_id)

first_course_id <- function(course_id, known) {
  i <- match(offering_key(course_id), offering_key(known))
  course_id[!is.na(i)] <- known[i[!is.na(i)]]
  course_id
}


validate_courses <- function(df, stage = c("initial", "with_url", "with_html")) {
  stage <- match.arg(stage)

  required <- switch(stage,
    initial = c("institution", "course_code", "year"),
    with_url = c("institution", "course_id", "url"),
    with_html = c("institution", "course_id", "url", "html", "html_success"),
    c() # default case: returns empty character vector if stage does not match
  )
  
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    cli::cli_abort("Missing columns at {stage} stage: {paste(missing, collapse = ', ')}")
  }
  invisible(df)
}
