# Tests for HfY's study plans: a PDF's text split by course heading (both
# programmes' forms), and the plan in force for every offering of its code.

hfy_pages <- c(
  paste("Innhold", "11.1   Emneplan BPL1001 Realfaglige redskap ........................ 22",
        "11.12     Emneplan ITB3002 Forskning og utvikling, bacheloroppgave 58",
        "  BPL1001        Realfaglig redskap                     10", sep = "\n"),
  paste("                                                     22", "", "EMNEPLANER",
        "BPL1001 – Realfaglige redskap (10 studiepoeng)", "Studieprogram: Bachelor i byggeplassledelse",
        "Undervisningsspråk: Norsk", "", "Innledning", "Emnet omhandler realfag.", "",
        "Eksamen og vurdering", " •    Skriftlig eksamen 5 timer", "Ny og utsatt eksamen",
        "Ved karakteren ikke bestått kan omarbeidet versjon", "                        23", sep = "\n"),
  paste("  leveres til sensur.", "", "Litteratur", "Pensumliste tilgjengelig på LMS.", "",
        "11.12     Emneplan ITB3002 Forskning og utvikling,", "   bacheloroppgave",
        "Emnekode                                ITB3002", "Studiepoeng                             30", "",
        "Arbeidskrav for emnet", "Ett arbeidskrav.", "",
        "BPL1001 – Realfaglige redskap (10 studiepoeng)", "En kopi.", "     61", sep = "\n"))

test_that("a study plan is split into its courses, without page numbers and the table of contents", {
  x <- hfy_pdf_courses(hfy_pages, "https://s3-gustav.imgix.net/hfy/plan.pdf")
  expect_equal(x$code, c("BPL1001", "ITB3002"))                   # not the contents' lines; the first BPL1001
  expect_equal(x$start, c(0L, 0L))
  expect_true(all(is.na(x$k1)))
  expect_match(x$text[1], "^BPL1001 – Realfaglige redskap")
  expect_match(x$text[1], "omarbeidet versjon\n  leveres til sensur")  # across the page break
  expect_match(x$text[1], "Pensumliste tilgjengelig på LMS.$")
  expect_no_match(x$text[1], "\\b2[23]\\b|EMNEPLANER")
  expect_match(x$text[2], "^Emneplan ITB3002 Forskning")          # without the section number
  expect_match(x$text[2], "Ett arbeidskrav.$")
  expect_no_match(x$text[2], "\\b61\\b")
  expect_equal(nrow(hfy_pdf_courses("Generell del\n  BPL1001   Realfaglig redskap   10\n", "u")), 0)
})

test_that("HfY's config reads the plans in force for every offering of the code", {
  cfg <- get_institution_config("hfy")
  expect_equal(cfg$strategy, "cohort_plans")
  expect_equal(cfg$plan_years, "current")
  expect_equal(institution_from_code("1413"), "hfy")
  index <- hfy_pdf_courses(hfy_pages, "plan.pdf")
  m <- cohort_plan_match(c("BPL1001", "ITB3002", "BPL2005"),
                         semester_term(c(2026L, 2026L, 2025L), c("Vår", "Høst", "Høst")), index)
  expect_equal(index$code[m], c("BPL1001", "ITB3002", NA))
  df <- tibble::tibble(institution = "hfy", course_code = "BPL1001", course_code_raw = "BPL1001",
                       year = 2026L, semester_name = "Vår")
  expect_true(is.na(add_course_url(df)$url))
  # the plan's metadata lines are the header, and the plan's headings map
  text <- index$text[1]
  b <- page_blocks(NA_character_, text, .block_cfg(cfg))
  expect_equal(page_sections(b, text, .block_cfg(cfg))$section,
               c("course_content", "assessment", "reading_list"))
})
