# Tests for anonymize_text() — R/anonymize.R

source(here::here("R/anonymize.R"))

# --- Core behavior ---

test_that("NA and empty input returns NA", {
  expect_equal(anonymize_text("ntnu", NA_character_, .progress = FALSE), NA_character_)
  expect_equal(anonymize_text("ntnu", "", .progress = FALSE), NA_character_)
})

test_that("vectorized input works", {
  result <- anonymize_text(
    c("ntnu", "hivolda"),
    c("Some course text about programming", NA_character_),
    .progress = FALSE
  )
  expect_length(result, 2)
  expect_type(result, "character")
  expect_false(is.na(result[1]))
  expect_true(is.na(result[2]))
})

test_that("mismatched lengths error", {
  expect_error(anonymize_text("ntnu", c("a", "b"), .progress = FALSE))
})

test_that("whitespace-only input returns NA", {
  expect_true(is.na(anonymize_text("ntnu", "   \n\n  ", .progress = FALSE)))
})

# --- Generic anonymization ---

test_that("email addresses are removed", {
  input <- "Kontakt oss på kari.nordmann@university.no for info"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("kari\\.nordmann@university\\.no", result))
  expect_true(grepl("Kontakt oss", result))
})

test_that("IP addresses in OpenURL links are removed, also when wrapped", {
  input <- paste0("rft.pub=Cappelen&svc_dat=viewit&user_ip=10.16.56.12\n5&req.skin=primo\n",
                  "view=UBIS&us\ner_ip=109.189.203.220&req.skin=primo\n",
                  "Kapittel 6.4.6.1 og doi=10.1.1.462.7279")
  result <- anonymize_text("uis", input, .progress = FALSE)
  expect_false(grepl("10\\.16\\.56|109\\.189|user_ip", result))
  expect_match(result, "svc_dat=viewit&&req.skin=primo", fixed = TRUE)
  expect_match(result, "Kapittel 6.4.6.1 og doi=10.1.1.462.7279", fixed = TRUE)
})

test_that("page furniture: OpenURL links, uis PDF header, usn Leganto labels", {
  uis <- anonymize_text("uis", paste0(
    "Bracke, Sarah, 2008-11, 51-67,\nhttps://bibsys-ur.userservices.exlibrisgroup.com/view?ctx=1&rft.a=\n",
    "b&req.skin=primoVi\new online\n\nBok\nNeste tittel\n",
    "Emne LENG116_1, BOKMÅL, 2015 HØST, versjon 01.02.2015\nfortsatt"), .progress = FALSE)
  expect_equal(uis, "Bracke, Sarah, 2008-11, 51-67,\n\nBok\nNeste tittel\nfortsatt")
  usn <- anonymize_text("usn", paste(
    "Click to view interactive reading list in LegantoObligatorisk litteratur",
    "BookMøter med barnelitteratur", "View online", "Booking av rom", sep = "\n"), .progress = FALSE)
  expect_equal(usn, "Obligatorisk litteratur\nMøter med barnelitteratur\nBooking av rom")
})

test_that("uis PDF footer and a last steiner page number are removed", {
  expect_equal(anonymize_text("uis", paste(
    "Kunnskap om litteratur", "   LENG116_1 - Innføring i britisk og irsk litteratur",
    "og kultur.", "Se LENG115 - Introduksjon", sep = "\n"), .progress = FALSE),
    "Kunnskap om litteratur\nog kultur.\nSe LENG115 - Introduksjon")
  expect_equal(anonymize_text("steiner", "Eksamen tas opp igjen.\n15", .progress = FALSE),
               "Eksamen tas opp igjen.")
})

test_that("phone numbers with +47 are removed", {
  input <- "Ring oss: +47 22 85 50 00 for hjelp"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("22 85 50 00", result))
})

test_that("phone numbers with Tlf prefix are removed", {
  input <- "Tlf: 22855000 eller telefon: 22 85 50 00"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("22855000", result))
  expect_false(grepl("22 85 50 00", result))
})

test_that("administrative years after keywords are removed", {
  result <- anonymize_text("hivolda", "Opprettet 2020 og oppdatert 2023", .progress = FALSE)
  expect_false(grepl("2020|2023", result))
  expect_true(grepl("Opprettet", result))
  expect_true(grepl("oppdatert", result))
})

test_that("years after various admin keywords are removed", {
  cases <- list(
    c("Revidert 2022", "Revidert"),
    c("Vedtatt 2021", "Vedtatt"),
    c("Godkjent 2023", "Godkjent"),
    c("Gjeldende fra 2024", "Gjeldende fra"),
    c("Gyldig fra 2023", "Gyldig fra"),
    c("Sist endret 2022", "Sist endret"),
    c("Sist revidert 2021", "Sist revidert")
  )
  for (case in cases) {
    result <- anonymize_text("hivolda", case[1], .progress = FALSE)
    expect_false(grepl("\\d{4}", result), info = paste("Year not removed from:", case[1]))
    expect_true(grepl(case[2], result, ignore.case = TRUE),
                info = paste("Keyword lost from:", case[1]))
  }
})

test_that("cohort and programme-version years go after their label (nmh, fhs, khio); running-text years stay", {
  expect_equal(anonymize_text("nmh", "Studiepoeng\n\n10\n\nStartkull\n\n2022\nGjennomføres: To semestre."),
               "Studiepoeng\n\n10\n\nGjennomføres: To semestre.")
  expect_equal(anonymize_text("fhs", "Studiepoeng\n5\nStudieår\n2020\nUtdanninger\nBachelor i ingeniørfag"),
               "Studiepoeng\n5\nUtdanninger\nBachelor i ingeniørfag")
  expect_equal(anonymize_text("khio", paste0(
    "Inngår i studieprogram\nBachelorstudium i jazzdans (2020)\n",
    "Dobbelgrad Masterstudium i Comparative Dramaturgy and Performance Research (CDPR) (2021)\n",
    "Kort beskrivelse av emnet\nVerket (1913) og koreografien fra 2020 drøftes.")),
    paste0("Inngår i studieprogram\nBachelorstudium i jazzdans\n",
           "Dobbelgrad Masterstudium i Comparative Dramaturgy and Performance Research (CDPR)\n",
           "Kort beskrivelse av emnet\nVerket (1913) og koreografien fra 2020 drøftes."))
  # the label in running text, or at another institution, keeps its year
  for (x in c("Startkull 2022 hadde praksis i 2. studieår.", "Studieår 2020 var det første med digital eksamen."))
    expect_equal(anonymize_text("nmh", x), x)
  expect_equal(anonymize_text("fhs", "Studieår\nStudenten tok emnet i 2020"), "Studieår\nStudenten tok emnet i 2020")
  expect_equal(anonymize_text("uio", "Startkull\n\n2022"), "Startkull\n\n2022")
  expect_equal(anonymize_text("hivolda", "Bachelor i musikk (2022)"), "Bachelor i musikk (2022)")
})

test_that("academic year ranges are removed", {
  result <- anonymize_text("hivolda", "Pensum for 2023/2024 og 2024/25", .progress = FALSE)
  expect_false(grepl("2023/2024", result))
  expect_false(grepl("2024/25", result))
})

test_that("content years are preserved", {
  cases <- c(
    "Studenten skal kunne de viktigste utviklingene i Europa etter 1945",
    "Finanskrisen i 2008 er sentral",
    "Litteratur fra 2000-tallet",
    "Se NOU 2015:2 for bakgrunn",
    "Jf. LOV-2005-04-01-15",
    "Oppgaven skal være på 2000 ord"
  )
  for (input in cases) {
    result <- anonymize_text("hivolda", input, .progress = FALSE)
    expect_true(grepl("(19|20)\\d{2}", result), info = paste("Content year removed from:", input))
  }
})

test_that("dates dd.mm.yyyy are removed", {
  result <- anonymize_text("hivolda", "Eksamen 15.12.2023 kl 09:00", .progress = FALSE)
  expect_false(grepl("15\\.12\\.2023", result))
})

test_that("links, DOIs, citations and content ranges keep their numbers", {
  keep <- c("https://www.utdanningsnytt.no/files/2019/06/27/Bedre.pdf",
            "https://www.journals.uio.no/index.php/adno/article/view/1126/1005",
            "Piaget (1980/2005) og Vygotsky (1934/1986).",
            "Svartedauden 1349-50 og krigen 1944-45.",
            "Forskrift 28.10.2020 nr. 2474 om rammeplan.")
  for (x in keep) expect_equal(anonymize_text("uit", x, .progress = FALSE), x, info = x)
  expect_equal(anonymize_text("uit", "Studieåret 2023/24, gyldig 01.08.2023.", .progress = FALSE),
               "Studieåret, gyldig.")
})

test_that("Norwegian date-time format is removed", {
  result <- anonymize_text("hivolda", "Hentet 12. feb. 2026 02:50:04", .progress = FALSE)
  expect_false(grepl("feb", result))
  expect_false(grepl("02:50:04", result))
})

test_that("times HH:MM are removed", {
  result <- anonymize_text("hivolda", "Forelesning 08:15 til 10:00", .progress = FALSE)
  expect_false(grepl("08:15|10:00", result))
})

test_that("Sist hentet fra FS timestamp is removed", {
  input <- "Kursinnhold\nSist hentet fra FS (Felles studentsystem) 9. feb. 2026 11:30:35"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("Sist hentet", result))
  expect_true(grepl("Kursinnhold", result))
})

test_that("Sist henta frå FS (nynorsk) is removed", {
  input <- "Kursinnhold\nSist henta frå FS (Felles studentsystem) 9. feb. 2026 11:30:35"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("Sist henta", result))
})

test_that("season words with year are removed", {
  result <- anonymize_text("hivolda", "Oppstart Høst 2024 og Vår 2025", .progress = FALSE)
  expect_false(grepl("(?i)\\bhøst\\b", result, perl = TRUE))
  expect_false(grepl("(?i)\\bvår\\b", result, perl = TRUE))
})

test_that("a season after a semester label stays in course_plan", {
  # a fact of the course, in every language (course_plan_spec.md)
  keep <- c("Undervisningssemester: Vår\nEksamen: Høst", "Semester of instruction: Autumn",
            "Undervisningssemester:\nOppstart høst, undervisning over to semestere",
            "Teaching semester:\nStart in the autumn, teaching over to semesters")
  for (x in keep) expect_equal(anonymize_text("hivolda", x, .progress = FALSE), x)
})

test_that("the plan id and the sections leave a season after a semester label out", {
  an <- function(x) .drop_semester_values(anonymize_text("uib", x, .progress = FALSE))
  expect_equal(an("Undervisningssemester: Vår\nEksamen: Høst"), "Undervisningssemester:\nEksamen:")
  expect_equal(an("Undervisningssemester\nVår og haust\nInnhald"), "Undervisningssemester\n\nInnhald")
  expect_equal(an("Vurderingssemester\nHaustsemesteret, 6. semester i lektorutdanninga"),
               "Vurderingssemester\n6. semester i lektorutdanninga")
  expect_equal(an("Undervisningssemester\nHaustEmnet går første gong"), "Undervisningssemester\nEmnet går første gong")
  expect_equal(an("Gjeldende fra høstsemesteret 2021."), "Gjeldende fra.")
  # in a sentence the punctuation stays; the plan id drops it, as before
  x <- "Skrives over to semester, med oppstart høst. Det åpnes for Skoleeksamen høst, 4 timer"
  expect_equal(an(x), "Skrives over to semester, med oppstart. Det åpnes for Skoleeksamen, 4 timer")
  expect_equal(.drop_semester_values(x, keep_punct = FALSE),
               "Skrives over to semester, med oppstart Det åpnes for Skoleeksamen 4 timer")
  expect_equal(an("Undervisningssemester: Haust.\nOppstart høst og vår. Neste"),
               "Undervisningssemester:\nOppstart. Neste")
  # the start of another word stays
  expect_equal(an("Eksamen\nHøstpraksis: ny praksis. Semester\nVåre dokumenter"),
               "Eksamen\nHøstpraksis: ny praksis. Semester\nVåre dokumenter")
  expect_equal(.drop_semester_values(c("Undervisningssemester: Haust", NA, "Vår")),
               c("Undervisningssemester:", NA, "Vår"))
})

test_that("an academic year that sets a condition stays", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  keep <- c("Semester of education: Autumn. Exception for academic year 2020-2021: Spring.",
            "IKF132 Innføring i kvalitative forskningsmetoder, gjennomført studieåret 2019-2020.",
            "15 studiepoeng mot P301, når eksamen i P301 er avlagt studieåret 2013-2014 eller senere.",
            "studenter som ikke fullførte emnet i løpet av studieåret 2013/2014.")
  for (x in keep) expect_equal(an("nla", x), x)
  # an administrative academic year still goes
  expect_equal(an("nla", "Studieår: 2019 — 2020\nEmneplan for studieåret 2024/2025."),
               "Studieår:\nEmneplan for studieåret.")
})

test_that("vår meaning 'our' is preserved in prose", {
  result <- anonymize_text("hivolda", "Vår tilnærming til pedagogikk er viktig", .progress = FALSE)
  expect_true(grepl("tilnærming", result))
  expect_true(grepl("(?i)\\bvår\\b", result, perl = TRUE))
})

test_that("høst in prose context is preserved", {
  result <- anonymize_text("hivolda", "I løpet av høst og vinter jobber studentene", .progress = FALSE)
  expect_true(grepl("(?i)\\bhøst\\b", result, perl = TRUE))
})

test_that("2-digit season+year removed", {
  result <- anonymize_text("hivolda", "Oppstart Høst23 og Vår 22", .progress = FALSE)
  expect_false(grepl("Høst23|Vår 22", result))
})

test_that("JS artifacts are removed", {
  input <- 'Info function(x) { return y; } mer tekst'
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("function", result))
  expect_true(grepl("Info", result))
})

test_that("3+ newlines collapsed to 2", {
  input <- "Avsnitt 1\n\n\n\n\nAvsnitt 2"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("\n{3,}", result))
  expect_true(grepl("Avsnitt 1\n\nAvsnitt 2", result))
})

# --- NTNU ---

test_that("NTNU: contacts go; the unit and the exam tab stay", {
  an <- function(x) anonymize_text("ntnu", x, .progress = FALSE)
  input <- paste("Viktig tekst", "Kontaktinformasjon", "Emneansvarlig/koordinator", "Kari Nordmann",
                 "Faglærere", "Ola Nordmann", "Ansvarlig enhet", "", "Institutt for lærerutdanning", sep = "\n")
  expect_equal(an(input), "Viktig tekst\nAnsvarlig enhet\n\nInstitutt for lærerutdanning")
  # without a unit the contact block ends at the exam tab
  expect_equal(an("Tekst\nKontaktinformasjon\nFaglærere\nOla Nordmann\nEksamen\nVurderingsordning: Oppgave"),
               "Tekst\nEksamen\nVurderingsordning: Oppgave")
  expect_equal(an("Tekst\nKontaktinformasjon\nFaglærere\nOla Nordmann"), "Tekst")
  # the English page (`english_page`)
  expect_equal(an(paste("Duration 1 semester", "Course start Spring 2023", "Text", "Contact information",
                        "Course coordinator", "Kari Nordmann", "Department with academic responsibility",
                        "", "Department of Computer Science", "Examination", sep = "\n")),
               paste("Duration 1 semester", "", "Text", "Department with academic responsibility", "",
                     "Department of Computer Science", "Examination", sep = "\n"))
  # not a line that only starts so
  expect_equal(an("The course starts in week 2."), "The course starts in week 2.")
})

test_that("NTNU: course-details-portlet removed", {
  input <- "course-details-portlet ENG3901 Masteroppgave"
  result <- anonymize_text("ntnu", input, .progress = FALSE)
  expect_false(grepl("course-details-portlet", result))
  expect_true(grepl("Masteroppgave", result))
})

test_that("NTNU: Undervisningsstart line removed", {
  input <- "Nivå Master\nUndervisningsstart Høst 2024 / Vår 2025\nVarighet 2 semestre"
  result <- anonymize_text("ntnu", input, .progress = FALSE)
  expect_false(grepl("Undervisningsstart", result))
  expect_true(grepl("Varighet", result))
})

test_that("NTNU: Blackboard links removed", {
  input <- "Andre sider om emnet Blackboard - VÅR-2024 Fagområder"
  result <- anonymize_text("ntnu", input, .progress = FALSE)
  expect_false(grepl("Blackboard", result))
})

test_that("NTNU: the link label under 'Andre sider om emnet' and the next-time clause go", {
  an <- function(x) anonymize_text("ntnu", x, .progress = FALSE)
  expect_equal(an("Krav.\n\nAndre sider om emnet\nFaglærers emneside\nFagområder\nBiologi"),
               "Krav.\n\nFagområder\nBiologi")
  expect_equal(an("Other pages about the course\nLecturers page\nSubject areas"), "Subject areas")
  expect_equal(an("Emnet gis annethvert år, neste gang høsten 2018. Mer."), "Emnet gis annethvert år. Mer.")
  # "neste gang" without a date is plan text
  expect_match(an("Hele praksisen må tas opp igjen neste gang denne praksisen arrangeres."), "neste gang denne")
})

# --- UiT ---

test_that("UiT, UiS: HTML written out as text loses its tags, not its links", {
  expect_equal(anonymize_text("uit", paste0("<p>Kapittel 3</p>\n<div class=\"x\">Kap. 9 &amp; 10<br/>s. 1-25</div>\n",
                                            "Se <http://www.sami.uit.no/girji/n02/no/111dunfl.html>"), .progress = FALSE),
               "Kapittel 3\n\nKap. 9 & 10\ns. 1-25\n\nSe <http://www.sami.uit.no/girji/n02/no/111dunfl.html>")
  expect_equal(anonymize_text("uis", "Bok&nbsp;A p&aring; norsk", .progress = FALSE), "Bok A på norsk")
  expect_equal(anonymize_text("nmbu", "Kategori 2.\nHer finner du KI-kategoriene beskrevet.\nNeste", .progress = FALSE),
               "Kategori 2.\nNeste")
})

test_that("UiT: an exam part's date goes with its label", {
  an <- function(x) anonymize_text("uit", x, .progress = FALSE)
  expect_equal(an("Oppgave\tInnlevering: 15.05.2023 14:00 Vekting: 0/1\tKarakterregel: A–E, stryk F"),
               "Oppgave\tVekting: 0/1\tKarakterregel: A–E, stryk F")
  expect_equal(an("Oppgave\tInnlevering: 15.05.2023 14:00\tKarakterregel: A–E, stryk F"),
               "Oppgave\t\tKarakterregel: A–E, stryk F")
  expect_equal(an("Hjemmeeksamen\tInnlevering: 01.12.2023 12:00 Utlevering: 24.11.2023 09:00 Varighet: 1 Uker"),
               "Hjemmeeksamen\tVarighet: 1 Uker")
  expect_equal(an("Skoleeksamen\tDato: 02.12.2024 –06.12.2024 Varighet: 4 Timer"),
               "Skoleeksamen\tVarighet: 4 Timer")
})

test_that("UiT: Error rendering component removed", {
  input <- "Læringsutbytte Error rendering component Innhold"
  result <- anonymize_text("uit", input, .progress = FALSE)
  expect_false(grepl("Error rendering", result))
})

test_that("UiT: Kontaktperson + name line stripped", {
  input <- "Innhold\nKontaktperson:\nOla Nordmann\nPensum"
  result <- anonymize_text("uit", input, .progress = FALSE)
  expect_false(grepl("Ola Nordmann", result))
  expect_true(grepl("Pensum", result))
})

test_that("UiT: Foreleser + name line stripped", {
  input <- "Innhold\nForeleser:\nKari Hansen\nPensum"
  result <- anonymize_text("uit", input, .progress = FALSE)
  expect_false(grepl("Kari Hansen", result))
  expect_true(grepl("Pensum", result))
})

test_that("'Foreleser: <name>' in a schedule goes; prose about lecturers stays", {
  an <- \(x) anonymize_text("uit", x)
  expect_equal(an("15. januar - Framveksten av verdenssystemet.\nForeleser: Kari Nordmann\n\nForelesere: Ola Dahl og Kari Berg\nPensum"),
               "15. januar - Framveksten av verdenssystemet.\n\nPensum")
  expect_equal(an("Foreleser:Ola K. Dahl.\nPensum"), "Pensum")
  expect_equal(an("Tid seminarer: Mandager Foreleser: Ola Dahl Faglig ansvarlig: Kari Nordmann 18. august Grunnbegreper"),
               "Tid seminarer: Mandager Foreleser: Faglig ansvarlig: 18. august Grunnbegreper")
  expect_equal(an("Foreleser: Førsteamanuensis Ola Dahl\nPensum"), "Pensum")
  expect_equal(anonymize_text("hiof", "2. SAMFUNNSANSVAR. 25., 26. og 27. september. Foreleser: Kari Nordmann (med assistanse av Ola Dahl)."),
               "2. SAMFUNNSANSVAR. 25., 26. og 27. september. Foreleser:.")
  expect_equal(an("Forelesere fra praksis underviser i: Veiledning"), "Forelesere fra praksis underviser i: Veiledning")
})

test_that("a lecturer in brackets in a lecture schedule goes, the topic stays", {
  an <- \(x) anonymize_text("uit", x)
  expect_equal(an("Tuesday\nWhat is Sami history? (Kari Nordmann)\n\nTuesday\n\nInter-ethnic relations (Ola Dahl)"),
               "Tuesday\nWhat is Sami history?\n\nTuesday\n\nInter-ethnic relations")
  expect_equal(an("Tuesday 13.01.09 12.15-14.00\nWhat is Sami history? (Kari Nordmann)"), "Tuesday\nWhat is Sami history?")
  expect_equal(an("Tuesday Sami rights from the Lapp Codicil (1751) to the Finnmark Act (Kari Nordmann) Tuesday The rise (Ola Dahl) Week 19 essay"),
               "Tuesday Sami rights from the Lapp Codicil (1751) to the Finnmark Act Tuesday The rise Week 19 essay")
  expect_equal(an("Onsdag 14.1: Nasjonalstatar og demokrati (Kari Nordmann)\nPensum: kap. 13"),
               "Onsdag 14.1: Nasjonalstatar og demokrati\nPensum: kap. 13")
  expect_equal(an("2/3 Skiftematerialet som kjelde (Blix Hagen).\nLitt.: Dyrvik 1996."),
               "2/3 Skiftematerialet som kjelde.\nLitt.: Dyrvik 1996.")
  expect_equal(an("Week 34 (18 August): Kings and Vikings (Kari Nordmann) Week 35 (25 August): Society (Ola Dahl)"),
               "Week 34 (18 August): Kings and Vikings Week 35 (25 August): Society")
  # a list of topics naming two lecturers or more, with titles and pairs
  expect_equal(an("1. Etikk (Kari Nordmann)\n2. Globalisering (Ola Dahl og Kari Nordmann)\n\n3. Myter (Kari Nordmann)\nPensum"),
               "1. Etikk\n2. Globalisering\n\n3. Myter\nPensum")
  expect_equal(an("TMM4 Analyse av metallforming (Professor Ola Dahl).\nTMM16 Støperiteknikk (Professor II Kari Berg Nordmann)."),
               "TMM4 Analyse av metallforming.\nTMM16 Støperiteknikk.")
  expect_equal(an("Gjenvinningsteknikk (førsteamanuensis Kari Nordmann).\nGeologiske analysemetoder (førsteamanuensis Kari Nordmann)."),
               "Gjenvinningsteknikk.\nGeologiske analysemetoder.")
  expect_equal(an("- TIØ5 Optimering (Ola Dahl).\n- TIØ6 Planlegging (Kari Nordmann)."), "- TIØ5 Optimering.\n- TIØ6 Planlegging.")
})

test_that("brackets that are no lecturer stay: sources, terms, places, works", {
  keep <- c("Tekster: The Norton reading (Shorter Norton)\n\nPoems (Shorter Norton)",
            "William Shakespeare: Hamlet (Penguin Classics)\nBram Stoker: Dracula (Norton Critical Edition)",
            "- RTK (Real Time Kinematic)\n- PPP (Precise Point Positioning)",
            "10.5 Single Sample: Tests Concerning a Single Mean (Variance Known)",
            "2. Olaudah Equiano, The Interesting Narrative (Penguin Classics)\nPensum",
            "Rikets Sal (Jehovas Vitner). Krav om deltakelse på fredagsbønn.",
            "Fredag, 13. februar: Vi møtes på Statsarkivet: IKAT (Interkommunalt Arkiv Tromsø) viser oss rundt.",
            "Feedback etter metoden (Critical Response Process)",
            "Lesing: Kari Nordmann (2010). Boka. Oslo.\nOla Dahl, Tittel (red. Kari Berg)")
  expect_equal(anonymize_text(rep("uit", length(keep)), keep), keep)
})

# --- UiA ---

test_that("UiA: breadcrumb removed without eating content", {
  input <- "Forside > Studier > Emner > 2025 > Høst 2025 > EN-148 Fagdidaktikk (Høst 2025) Studiepoeng: 7.5"
  result <- anonymize_text("uia", input, .progress = FALSE)
  expect_false(grepl("Forside", result))
  expect_true(grepl("Studiepoeng", result))
})

test_that("UiA: (Høst/Haust YYYY) removed from title", {
  input <- "EN-148 Fagdidaktikk (Høst 2025) Studiepoeng"
  result <- anonymize_text("uia", input, .progress = FALSE)
  expect_false(grepl("\\(Høst", result))
})

test_that("UiA: Emneansvarlig + name on next line stripped", {
  input <- "Innhold\nEmneansvarlig:\nKari Nordmann\nUndervisningssemester:\nHøst"
  result <- anonymize_text("uia", input, .progress = FALSE)
  expect_false(grepl("Kari Nordmann", result))
})

test_that("UiA: Emneansvarlige + several name lines stripped", {
  input <- paste0("Ansvarlig avdeling:\nFakultet for humaniora og pedagogikk\nEmneansvarlige:\n",
                  "Kari Nordmann\nOla Smith-Hansen\nUndervisningssemester:\n\nUndervisningsspråk:\nNorsk")
  result <- anonymize_text("uia", input, .progress = FALSE)
  expect_false(grepl("Nordmann|Smith-Hansen|Emneansvarlige", result))
  expect_match(result, "pedagogikk\nUndervisningssemester:")
  # the role named in a sentence is not a label
  s <- "Emneansvarlig fastsetter evalueringsform.\nTilbys som enkeltemne"
  expect_equal(anonymize_text("uia", s, .progress = FALSE), s)
  # without a label after the names, the table of contents ends them, not
  # the page
  s <- paste0("Ansvarlig avdeling:\nFakultet for samfunnsvitenskap\nEmneansvarlig:\nKari Nordmann\n",
              "Innholdsfortegnelse\nLæringsutbytte\nThe student can reflect.")
  expect_equal(anonymize_text("uia", s, .progress = FALSE),
               "Ansvarlig avdeling:\nFakultet for samfunnsvitenskap\nInnholdsfortegnelse\nLæringsutbytte\nThe student can reflect.")
})

test_that("USN: 'Godkjent av' with the approver's name and title stripped", {
  input <- "Alle hjelpemidler tillatt.\n\nGodkjent av\nKari Nordmann\nInstituttnestleder\n\nLitteratur"
  result <- anonymize_text("usn", input, .progress = FALSE)
  expect_false(grepl("Nordmann|Godkjent av|Instituttnestleder", result))
  expect_match(result, "Litteratur")
})

test_that("USN: the table of contents goes from course_plan up to its first entry's heading", {
  toc <- "Emneplan for Norsk 1\n\nNO1\n\nInnholdsfortegnelse\n\nLæringsutbytte\nVurdering\n\nLæringsutbytte\n\nKan ting.\n\nVurdering\nEksamen."
  expect_equal(anonymize_text("usn", toc), "Emneplan for Norsk 1\n\nNO1\n\nLæringsutbytte\n\nKan ting.\n\nVurdering\nEksamen.")
  en <- "Table of contents\nLearning outcome\n\nLearning outcome\nKnows things."
  expect_equal(anonymize_text("usn", en), "Learning outcome\nKnows things.")
  # without the repeat it is no table of contents: the text stays
  s <- "Innholdsfortegnelse\n\nLæringsutbytte\n\nKan ting."
  expect_equal(anonymize_text("usn", s), s)
})

# --- HiOF ---

test_that("HiOF: Sist hentet fra FS removed", {
  input <- "Kursinnhold\nSist hentet fra FS (Felles studentsystem) 12. feb. 2026 02:50:04"
  result <- anonymize_text("hiof", input, .progress = FALSE)
  expect_false(grepl("Sist hentet fra FS", result))
})

test_that("HiOF English page: Course Leader and Last updated from FS removed", {
  input <- paste0("Campus:\nFredrikstad.\nCourse Leader:\nKari Nordmann\nTeaching language:\nEnglish.\n",
                  "Reading list\nLast updated from FS (Felles studentsystem) Oct. 28, 2026 2:53:08 AM")
  result <- anonymize_text("hiof", input, .progress = FALSE)
  expect_false(grepl("Nordmann|Last updated", result))
  expect_match(result, "Teaching language:\nEnglish.")
})

test_that("HiOF: Litteraturlista sist oppdatert removed", {
  input <- "Pensum\nLitteraturlista er sist oppdatert 16.08.2016\nAnnet"
  result <- anonymize_text("hiof", input, .progress = FALSE)
  expect_false(grepl("Litteraturlista er sist oppdatert", result))
})

test_that("HiOF: multiline Emneansvarlige block stripped", {
  input <- "Studiested:\nHalden\nEmneansvarlige:\nRagnhild Louise Næsje\nChristian Bjørn Bjerke\nUndervisningsspråk:\nNorsk"
  result <- anonymize_text("hiof", input, .progress = FALSE)
  expect_false(grepl("Ragnhild|Næsje|Bjerke", result))
  expect_true(grepl("Undervisningsspråk", result))
})

# --- HIVOLDA ---

test_that("HIVOLDA: Emneansvarleg + name on next line stripped", {
  input <- "Innhold\nEmneansvarleg:\nIngeborg Katrin Lid Berget\nPensum"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("Ingeborg|Berget", result))
  expect_true(grepl("Pensum", result))
})

test_that("HIVOLDA: Godkjent av + name on next line stripped", {
  input <- "Innhold\nGodkjent av:\nSilje Ims Lied"
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("Silje|Lied", result))
  expect_true(grepl("Innhold", result))
})

# --- INN ---

test_that("INN: placeholder pages return NA", {
  input <- "Emnesøket gjelder kun fra 2022. Noe annet"
  result <- anonymize_text("inn", input, .progress = FALSE)
  expect_true(is.na(result))
  # the notice that the page shows the latest version goes; the version's
  # start semester is `page_term`
  latest <- paste0("Statusmelding\nEmnebeskrivelsen for valgt semester er ikke publisert enda. ",
                   "Her er den siste versjonen vi har tilgjengelig.\nEmnets innhold\nTekst")
  expect_equal(anonymize_text("inn", latest, .progress = FALSE), "Emnets innhold\nTekst")
  # and so does the banner over a plan in English only, with or without the language
  english <- c("Statusmelding\nKun tilgjengelig på engelsk\nCourse content\nText",
               "Statusmelding\nKun tilgjengelig på\nCourse content\nText")
  for (x in english) expect_equal(anonymize_text("inn", x, .progress = FALSE), "Course content\nText")
})

test_that("INN: structural headings preserved for readability", {
  input <- "Emnekode\nABC123\nStudiepoeng\n15\nEmnets innhold\nViktig faglig innhold"
  result <- anonymize_text("inn", input, .progress = FALSE)
  expect_true(grepl("Emnekode", result))
  expect_true(grepl("Studiepoeng", result))
  expect_true(grepl("Emnets innhold", result))
  expect_true(grepl("Viktig faglig innhold", result))
})

test_that("INN: English structural headings preserved for readability", {
  input <- "Course code\nABC123\nNumber of credits\n15\nCourse content\nImportant content"
  result <- anonymize_text("inn", input, .progress = FALSE)
  expect_true(grepl("Course code", result))
  expect_true(grepl("Number of credits", result))
  expect_true(grepl("Course content", result))
  expect_true(grepl("Important content", result))
})

# --- OsloMet ---

test_that("OsloMet: error pages return NA", {
  input <- "Siden du leter etter finnes ikke, eller det har oppstått en feil."
  result <- anonymize_text("oslomet", input, .progress = FALSE)
  expect_true(is.na(result))
})

test_that("OsloMet: runs of semicolons are rendering artifacts", {
  expect_equal(anonymize_text("oslomet", "Klasseledelse -;;;; Klasseledelse og fag\n1);;; Kropp; og læring",
                              .progress = FALSE),
               "Klasseledelse - Klasseledelse og fag\n1) Kropp; og læring")
})

test_that("OsloMet: the Emneansvarlig block goes whole, up to Emneoverlapp", {
  an <- function(x) anonymize_text("oslomet", x, .progress = FALSE)
  overlap <- "\n\nEmneoverlapp\n\nIngen kjente emner gir full overlapp."
  for (block in c("Kari Nordmann", "Professor Kari Nordmann", "x",
                  "Kari Nordmann og Ola Dahl-Nordli.",
                  "Delemne Praksisstudium: Kari Nordmann\n\nDelemne Sosialt arbeid og helse: Ola Dahl",
                  paste0("Master thesis coordinator: assistant professor Kari Nordmann\n\n",
                         "Writing workshop coordinator: professor Ola Dahl"))) {
    input <- paste0("Sensorordning\n\nTo interne sensorer.\n\nEmneansvarlig\n\n", block)
    expect_equal(an(input), "Sensorordning\n\nTo interne sensorer.", label = block)
    expect_equal(an(paste0(input, overlap)),
                 paste0("Sensorordning\n\nTo interne sensorer.", overlap), label = block)
  }
  # the coordinators named in a sentence: the names and their roles go
  expect_equal(an("Emnet er for sosionomer.\n\nEmneansvarlige er: Kari Nordmann (sosionom) og Ola Dahl (pedagog).\n\nForkunnskapskrav"),
               "Emnet er for sosionomer.\n\nEmneansvarlige er:.\n\nForkunnskapskrav")
})

test_that("OsloMet: bare semicolons (2022 artifacts) are removed", {
  input <- "Innhold\n;\nMer tekst\n ; \nSlutt"
  result <- anonymize_text("oslomet", input, .progress = FALSE)
  expect_false(grepl("(?m)^\\s*;\\s*$", result, perl = TRUE))
  expect_true(grepl("Innhold", result))
  expect_true(grepl("Slutt", result))
})

test_that("OsloMet: content semicolons are preserved", {
  input <- "Tema1; Tema2 og ulike tilnærminger; Tema3"
  result <- anonymize_text("oslomet", input, .progress = FALSE)
  expect_true(grepl(";", result))
  expect_true(grepl("Tema1; Tema2", result))
})

# --- MF ---

test_that("MF: Emneansvarlig section stripped to end", {
  input <- "Kursinnhold viktig\nEmneansvarlig\nOla Nordmann\nola@mf.no\nStudentlivet"
  result <- anonymize_text("mf", input, .progress = FALSE)
  expect_true(grepl("viktig", result))
  expect_false(grepl("Ola Nordmann", result))
  expect_false(grepl("Studentlivet", result))
})

# --- UiS ---

test_that("UiS: Kontakt section stripped to end (HTML)", {
  input <- "Innhold\nKontakt\nEmneansvarlig:\nBerit Aarrestad\nFaglærer:\nSara Sedberg"
  result <- anonymize_text("uis", input, .progress = FALSE)
  expect_false(grepl("Kontakt|Aarrestad|Sedberg", result))
  expect_true(grepl("Innhold", result))
})

test_that("UiS: EMNE Versjon header stripped (PDF)", {
  input <- "EMNE LFYBAC_1 BOKMÅL Versjon 14.Jun.2019 15:15\nInnhold"
  result <- anonymize_text("uis", input, .progress = FALSE)
  expect_false(grepl("EMNE LFYBAC", result))
  expect_true(grepl("Innhold", result))
})

test_that("UiS: Fagpersoner section stripped (PDF)", {
  input <- "Innhold\nFagpersoner\n-Diana Lucia Quintero Castro (Faglærer)\n\nAnnet"
  result <- anonymize_text("uis", input, .progress = FALSE)
  expect_false(grepl("Diana|Quintero", result))
})

test_that("UiS: Powered by TCPDF stripped", {
  input <- "Innhold\nPowered by TCPDF (www.tcpdf.org)"
  result <- anonymize_text("uis", input, .progress = FALSE)
  expect_false(grepl("TCPDF", result))
})

test_that("UiS: Emnebeskrivelsen er hentet fra stripped", {
  input <- "Innhold\nEmnebeskrivelsen er hentet fra Felles studentsystem Versjon 1"
  result <- anonymize_text("uis", input, .progress = FALSE)
  expect_false(grepl("Emnebeskrivelsen er hentet", result))
})

# --- Steiner ---

# --- USN ---

test_that("USN: Godkjent emneplan heading stripped", {
  input <- "Innhold\nGodkjent emneplan\nLitteratur"
  result <- anonymize_text("usn", input, .progress = FALSE)
  expect_false(grepl("Godkjent emneplan", result))
})

test_that("USN: the Godkjent emneplan block goes with its stamps, up to a blank line or a heading", {
  an <- function(x) anonymize_text("usn", x, .progress = FALSE)
  stamps <- paste0("Godkjent emneplan\n\n23.11.23 Kari Nordmann\n21.11 22 Kari N. Nordmann\n",
                   " Ola A. Hansen, Instituttleder, Institutt for helse-, sosial- og velferdsfag\n",
                   "11.11 Kari Nordmann IHSV\n Kari Nordmann")
  out <- an(paste0("Annet\n\nEvalueres.\n\n", stamps, "\n\nLitteratur\n\nBok, 2020."))
  expect_false(grepl("Nordmann|Hansen|Godkjent", out))
  expect_match(out, "Evalueres.", fixed = TRUE)
  expect_match(out, "Litteratur\n\nBok, 2020.", fixed = TRUE)
  # a heading right under the stamps, without a blank line, stays
  out <- an(paste0(stamps, "\nLitteratur\nBok, 2020."))
  expect_false(grepl("Nordmann", out))
  expect_match(out, "Litteratur\nBok, 2020.", fixed = TRUE)
})

test_that("USN: Godkjent date line stripped", {
  input <- "Innhold\nGodkjent 22.11.2022.\nLitteratur"
  result <- anonymize_text("usn", input, .progress = FALSE)
  expect_false(grepl("Godkjent", result))
})

# --- UiB ---

test_that("UiB: Studierettleiar line stripped", {
  input <- "Innhold\nStudierettleiar: info@uib.no\nPensum"
  result <- anonymize_text("uib", input, .progress = FALSE)
  expect_false(grepl("Studierettleiar", result))
  expect_true(grepl("Pensum", result))
})

test_that("UiB: the date the reading list is published goes with its sentence", {
  an <- function(x) anonymize_text("uib", x, .progress = FALSE)
  expect_equal(an("Pensum er henta. Litteraturlista vil vere klar innan 01.06. for haustsemesteret og 01.12. for vårsemesteret."),
               "Pensum er henta.")
  expect_equal(an("Litteraturlista vil vere klar innan 01.12. Pensum utgjer om lag 750 sider."),
               "Pensum utgjer om lag 750 sider.")
  expect_true(is.na(an("Litteraturlistene vil vere klare innan 1. juni for haustsemesteret og 1. desember for vårsemesteret.")))
})

test_that("UiB: Kontakt line stripped", {
  input <- "Innhold\nKontakt: studieinfo@uib.no\nPensum"
  result <- anonymize_text("uib", input, .progress = FALSE)
  expect_false(grepl("Kontakt", result))
})

test_that("UiB: Eksamensadministrasjon line stripped", {
  input <- "Innhold\nEksamensadministrasjon: eksamen@uib.no\nPensum"
  result <- anonymize_text("uib", input, .progress = FALSE)
  expect_false(grepl("Eksamensadministrasjon", result))
})

# --- UiO ---

test_that("UiO: person name before parenthesized email stripped", {
  input <- "Ta kontakt med Per Hansen (per.hansen@math.uio.no) for info"
  result <- anonymize_text("uio", input, .progress = FALSE)
  expect_false(grepl("Per Hansen", result))
  expect_true(grepl("Ta kontakt med", result))
})

test_that("UiO: multi-word person name before email stripped", {
  input <- "kontakt med Ola Kristian Nordmann (o.k.nordmann@geo.uio.no) eller studieadmin"
  result <- anonymize_text("uio", input, .progress = FALSE)
  expect_false(grepl("Ola Kristian Nordmann", result))
  expect_true(grepl("studieadmin", result))
})

test_that("UiO: organizational name before email preserved", {
  input <- "studieadministrasjonen ved Matematisk institutt (studieinfo@math.uio.no) for info"
  result <- anonymize_text("uio", input, .progress = FALSE)
  expect_true(grepl("Matematisk institutt", result))
})

# --- NMBU ---

test_that("NMBU: Emneansvarlig:Name stripped", {
  input <- "Innhold\nEmneansvarlig: Kari Nordmann\nPensum"
  result <- anonymize_text("nmbu", input, .progress = FALSE)
  expect_false(grepl("Kari Nordmann", result))
  expect_true(grepl("Pensum", result))
})

# --- Unknown institution ---

test_that("unknown institution applies only generic anonymization", {
  input <- "Kurs med info@test.no oppdatert 2023"
  result <- anonymize_text("unknown_inst", input, .progress = FALSE)
  expect_false(grepl("info@test\\.no", result))
  expect_false(grepl("2023", result))
  expect_true(grepl("Kurs med", result))
})

# --- Smoke tests: no PII leaks ---

test_that("smoke test: no email-shaped strings in output", {
  inputs <- c(
    "Kontakt ola.nordmann@ntnu.no for info",
    "Send til student@hivolda.no eller veileder@uia.no",
    "Email: test.person@usn.no, backup: admin@example.com",
    "kontakt eventuelt studieinfo@math.uib.noStudieinfo@math.uib.no"
  )
  institutions <- c("ntnu", "hivolda", "uia", "uib")

  for (i in seq_along(inputs)) {
    result <- anonymize_text(institutions[i], inputs[i], .progress = FALSE)
    expect_false(
      grepl("[\\w.+-]+@[\\w.-]+\\.[a-zA-Z]{2,}", result, perl = TRUE),
      info = paste("Email leaked for", institutions[i])
    )
  }
})

test_that("smoke test: no phone numbers in output", {
  inputs <- c(
    "Ring +47 22 85 50 00",
    "Tlf: 73595000",
    "telefon: 55 58 00 00"
  )
  institutions <- c("ntnu", "hivolda", "uib")

  for (i in seq_along(inputs)) {
    result <- anonymize_text(institutions[i], inputs[i], .progress = FALSE)
    expect_false(
      grepl("\\d{8}", result),
      info = paste("Phone number leaked for", institutions[i])
    )
  }
})

test_that("smoke test: no dates in output", {
  input <- "Eksamen 15.12.2023 kl 09:00. Sist oppdatert 01.01.2024."
  result <- anonymize_text("hivolda", input, .progress = FALSE)
  expect_false(grepl("\\d{1,2}\\.\\d{1,2}\\.\\d{4}", result))
  expect_false(grepl("\\d{1,2}:\\d{2}", result))
})

# --- Staff name lists ---

test_that("uis Fagperson(er) staff list is removed, surrounding text kept", {
  input <- paste(
    "adgang til prøving nektes.",
    "Fagperson(er)",
    "- Per Olav Hansen Berg (Faglærer)",
    "- Kari Elisabeth Nordmann Lie (Studiekoordinator)",
    "- Åse Ødegård (Emneansvarlig)",
    "Arbeidsformer",
    "Forelesninger og seminar.",
    sep = "\n"
  )
  result <- anonymize_text("uis", input, .progress = FALSE)
  expect_equal(result, "adgang til prøving nektes.\nArbeidsformer\nForelesninger og seminar.")
})

test_that("Name (Role) lines are removed at any institution", {
  result <- anonymize_text("hvl", "Innhald\nKari Anne van der Nordmann (Faglærar)\nTekst.",
                           .progress = FALSE)
  expect_equal(result, "Innhald\nTekst.")
})

test_that("a role label followed by a name is removed", {
  expect_equal(anonymize_text("uit", "Pensum\nEmneleder Kari Nordmann kari.nordmann@uit.no\nFire fagbøker.",
                              .progress = FALSE), "Pensum\nFire fagbøker.")
  expect_equal(anonymize_text("uis", "Emneansvarlig Ola Nordmann\nInnhold", .progress = FALSE),
               "Innhold")
  expect_equal(anonymize_text("uib", "Emneansvarlig\nThe Programme Committee", .progress = FALSE),
               "Emneansvarlig\nThe Programme Committee")
})

test_that("parenthesised non-roles and prose are kept", {
  for (t in c("Vekting (SP): 15", "Reduksjon (SP)",
              "Studentene leser Ibsen og Hamsun (various episodes)",
              "Emneansvarlig informerer om detaljer knyttet til eksamen.")) {
    expect_equal(anonymize_text("uis", t, .progress = FALSE), t, label = t)
  }
})

test_that("approver name is removed but the role is kept", {
  result <- anonymize_text("usn", "Godkjent av dekan Ola Nordmann", .progress = FALSE)
  expect_equal(result, "Godkjent av dekan")
  expect_equal(anonymize_text("usn", "Godkjent av Dekan", .progress = FALSE),
               "Godkjent av Dekan")
})

# --- Signature lines ---

test_that("signature lines 'Name, dekan' are removed with their date stamp", {
  for (line in c("17.03.20 Ola Kristian Nordmann, dekan",
                 "19.11 2020 Ola Nordmann, dekan",
                 "21.03.2021\u00a0Ola Nordmann, dekan",
                 "Kari Nordmann Lie, prodekan",
                 "10.03.2021 Ola Kristian Nordmann, Dean",
                 "Per Hansen, instituttleder ")) {
    input <- paste("Vurdering skjer i samråd med student.", line, "", "Endringer", sep = "\n")
    result <- anonymize_text("usn", input, .progress = FALSE)
    expect_equal(result, "Vurdering skjer i samråd med student.\n\nEndringer", label = line)
  }
})

test_that("prose and references with a role after a comma are kept", {
  for (t in c("eit felles ansvarsområde for praksislærar, rektor og faglærar",
              "Nordmann, O. (2024). Rektor som rettsanvender. Oslo: Universitetsforlaget.",
              "Ordningen er godkjent av fakultetet, dekan og prodekan.")) {
    expect_equal(anonymize_text("usn", t, .progress = FALSE), t, label = t)
  }
})

test_that("steiner: bare PDF page numbers are removed, numbers in text kept", {
  input <- "kan gi tilbakemelding\n10\nkan anvende kunnskaper\nOmfang: 10 studiepoeng"
  expect_equal(anonymize_text("steiner", input, .progress = FALSE),
               "kan gi tilbakemelding\nkan anvende kunnskaper\nOmfang: 10 studiepoeng")
})

# --- Seasons, academic years, brackets, mf and uio tails, phone numbers ---

test_that("inflected and run-together season + year are removed", {
  expect_equal(anonymize_text("nih", "Kjernelitteratur\nPensumliste for høsten 2025 og våren2026.", .progress = FALSE),
               "Kjernelitteratur")
})

test_that("academic-year ranges go, content ranges stay", {
  expect_equal(anonymize_text("nih", "Se Studiehåndbok 2023-2024 og 2023- 24.", .progress = FALSE),
               "Se Studiehåndbok og.")
  expect_equal(anonymize_text("nih", "Perioden 1945-1970 og 1914-18.", .progress = FALSE),
               "Perioden 1945-1970 og 1914-18.")
})

test_that("brackets emptied by year removal go, code brackets stay", {
  expect_equal(anonymize_text("hiof", "Studiehåndbok (2016-2017) og print() i Python.", .progress = FALSE),
               "Studiehåndbok og print() i Python.")
})

test_that("a bracketed e-mail leaves no empty brackets", {
  expect_equal(anonymize_text("uio", "Ta kontakt med Per Hansen (per.hansen@uio.no) eller oss.", .progress = FALSE),
               "Ta kontakt med eller oss.")
})

test_that("mf exam-dates block and library notice are removed", {
  input <- paste("Skriftlig eksamen.", "", "Eksamensdatoer", "Eksamensdato:", "18. november 2026",
                 "", "Læringsutbytte", "Kunnskap", "", "Litteraturliste", "Litteraturlisten for vår 2026", "",
                 "Tilgang til litteratur", "Noe er digitalt.", "via ditt lokale folkebibliotek.", sep = "\n")
  expect_equal(anonymize_text("mf", input, .progress = FALSE),
               "Skriftlig eksamen.\n\nLæringsutbytte\nKunnskap\n\nLitteraturliste")
})

test_that("uio exam-links tail is cut, up to the facts box", {
  expect_equal(anonymize_text("uio", "Skriftlig eksamen.\nMer om eksamen ved UiO\nHvordan bruke KI som student", .progress = FALSE),
               "Skriftlig eksamen.")
  expect_equal(anonymize_text("uio", paste0("Skriftlig eksamen.\nMer om eksamen ved UiO\nTrekk fra eksamen\n\n",
                                            "Fakta om emnet\nNivå\nMaster"), .progress = FALSE),
               "Skriftlig eksamen.\n\nFakta om emnet\nNivå\nMaster")
})

test_that("phone numbers after 'Tlf.' are removed", {
  expect_equal(anonymize_text("uib", "Studieadministrasjonen. Tlf. 55 58 27 10", .progress = FALSE),
               "Studieadministrasjonen.")
})

# --- The shareable files (docs/data-files.md "Data Files: Published and Internal") ---

test_that("the personal-data check finds what the anonymizer removes", {
  f <- tempfile(fileext = ".RDS")
  saveRDS(tibble::tibble(id = 1:4, text = c(
    "Kontakt kari.nordmann@uit.no", "- Ola Nordmann (Emneansvarlig)\nInnhold", "Ingen",
    "Emneansvarlige:\nKari Nordmann\nUndervisningssemester:")), f)
  found <- personal_data_in(f)
  expect_setequal(found$pattern, c("email", "staff", "role_name", "role_heading_name"))
  # English labels, also with a title before the name
  saveRDS(tibble::tibble(text = c("Other lecturers: Kari Nordmann (PRIO)",
                                  "Administrative responsible: Head of administration Ola Dahl, SVT.")), f)
  found <- personal_data_in(f)
  expect_equal(found$n[found$pattern == "role_name_inline"], 2)
  # DBH's names are not scanned: a course, not a sensor
  saveRDS(tibble::tibble(course_name = "Sensor Innovation Project"), f)
  expect_equal(nrow(personal_data_in(f)), 0)
  saveRDS(tibble::tibble(text = anonymize_text(c("uit", "uit"), c(
    "Kontakt kari.nordmann@uit.no", "- Ola Nordmann (Emneansvarlig)\nInnhold"),
    .progress = FALSE)), f)
  expect_equal(nrow(personal_data_in(f)), 0)
})

test_that("a role and names inside a line: the names go, the role stays", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("usn", "Bøkene må avklares med faglærer Kari Nordmann."),
               "Bøkene må avklares med faglærer.")
  expect_equal(an("usn", "Godkjent emneplan av dekan Ola Nordmann"), "Godkjent emneplan av dekan")
  expect_equal(an("uis", "Studiepoeng 15 Emneansvarlig Ola Nordmann\nInnhold"),
               "Studiepoeng 15 Emneansvarlig\nInnhold")
  expect_equal(an("uio", "Ta kontakt med Kari K. Nordmann eller Ola Berg Dahl for mer informasjon."),
               "Ta kontakt med for mer informasjon.")
  expect_equal(an("usn", "Spørsmål til emneansvarlig: Kari Nordmann-Dahl"), "Spørsmål til emneansvarlig:")
  # a role in brackets after a name goes with it, an affiliation stays
  expect_equal(an("usn", "Endringer ønsket av faglærer Kari Nordmann (UiA), meddelt via epost."),
               "Endringer ønsket av faglærer (UiA), meddelt via epost.")
  expect_equal(an("nmh", "Faglærer i emnet: Kari Nordmann og Ola Dahl."), "Faglærer i emnet:.")
  # a role before a lower-case word or one capitalised word is prose
  expect_equal(an("usn", "Faglærer Kari gir veiledning. Veileder Universitetet i Oslo."),
               "Faglærer Kari gir veiledning. Veileder Universitetet i Oslo.")
  # uit 2008-2011 timetable block; hvl campus contact lines
  expect_equal(an("uit", "Pensum\nBok.\nUndervisning Høst 2010\tForeleserKari Nordmann\nGruppe 1\tOla Dahl"),
               "Pensum\nBok.")
  expect_equal(an("hvl", "Hjelpemidler ved eksamen\nBergen: Kari Nordmann\nStord: Ola Dahl\nSogndal: Oppgåve i to delar."),
               "Hjelpemidler ved eksamen\nSogndal: Oppgåve i to delar.")
  # "Sensor" in a title is the English word; a sensor named after a role
  # stays out, as do other capitalised roles after a capitalised word
  title <- "Multi Sensor Data Fusion - Using fuzzy logic and neural networks"
  expect_equal(an("usn", title), title)
  expect_equal(an("usn", "Ekstern sensor er Kari Nordmann."), "Ekstern sensor er.")
  expect_equal(an("usn", "Tekst. Sensor Kari Nordmann vurderer."), "Tekst. Sensor vurderer.")
  expect_equal(an("uit", "Academic Coordinator Kari Nordmann"), "Academic Coordinator")
  expect_equal(an("usn", "Tekst. Vice Dean Ola Dahl godkjente."), "Tekst. Vice Dean godkjente.")
  expect_equal(an("uit", "Forelesning\tFagansvarlig: Kari Nordmann"), "Forelesning\tFagansvarlig:")
  expect_equal(an("nmh", "Fagkoordinator i emnet: Kari Nordmann."), "Fagkoordinator i emnet:.")
  f <- tempfile(fileext = ".RDS")
  saveRDS(tibble::tibble(text = c(title, "Ta kontakt med Kari Nordmann for mer.")), f)
  expect_equal(personal_data_in(f)$pattern, "role_name_inline")
})

test_that("usn approval block and name + leader-role lines lose the name", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("usn", "Hjelpemidler.\n\nGodkjent\nNotodden 06.03.20\nKari Nordmann\nInstituttnestleder\n\nLitteratur"),
               "Hjelpemidler.\n\nGodkjent\nInstituttnestleder\n\nLitteratur")
  expect_equal(an("usn", "Godkjent\nNotodden 08.11.19\nKari Berg Nordmann (instiuttleder)\nLitteratur"),
               "Godkjent\nLitteratur")
  expect_equal(an("hvl", "Tekst\nKari Nordmann\nDekan\nMer tekst"), "Tekst\nMer tekst")
  # a committee or a title over a role heading stays (uib)
  uib <- "The Programme Committee for The Study of Religion\nEmneansvarlig"
  expect_equal(an("uib", uib), uib)
  # a role heading over a name line, also without a colon: both lines go;
  # a committee, a unit or a sentence under the heading stays
  expect_equal(an("uib", "Emneansvarlig\nOla Nordmann, Forskarskolen i klinisk medisin\nAdministrativt ansvarlig\nFakultetet"),
               "Administrativt ansvarlig\nFakultetet")
  expect_equal(an("uia", "Tekst.\nContact persons:\nKari Nordmann and Ola Dahl"), "Tekst.")
  # every name line under the heading goes, with blank lines between, and a
  # repeated heading (uib); a unit or a sentence after the names stays
  expect_equal(an("uib", paste0("Innhold\nEmneansvarlig\nEmneansvarlige:\n\nKari Nordmann\n\nOla Dahl\n\n",
                                "Anne-Kari Berg Hansen\n\nLæringsutbytte")), "Innhold\n\nLæringsutbytte")
  expect_equal(an("uib", "Emneansvarlig\n\nKari Nordmann\nOla Dahl\n\nInstitutt for biovitenskap"),
               "Institutt for biovitenskap")
  expect_equal(an("uib", "Emneansvarlig\nKari Nordmann\nOla Dahl\nEmnet gir innsikt i læring."),
               "Emnet gir innsikt i læring.")
  for (t in c("Emneansvarlig\nThe Programme Committee", "Emneansvarlig\nInstitutt for pedagogikk",
              "Emneansvarlig\nProgramstyret for nordisk", "Programansvarlig\nEmneansvarlig\nFagmiljøet i nordisk",
              "Sensor\n\nEkstern Sensor brukes jevnlig.")) {
    expect_equal(an("uib", t), t, label = t)
  }
  f <- tempfile(fileext = ".RDS")
  saveRDS(tibble::tibble(text = "Godkjent\nKari Nordmann\nInstituttnestleder"), f)
  expect_true("name_role_lines" %in% personal_data_in(f)$pattern)
})

test_that("the personal-data check finds coordinator blocks and sentences", {
  forms <- c(heading = "Emneansvarlig\n\nKari Nordmann",
             part = "Emneansvarlig\n\nDelemne Sosialt arbeid og helse: Kari Nordmann",
             title = "Emneansvarlig\n\nMaster thesis coordinator: assistant professor Kari Nordmann",
             unit = "Emneansvarlig\nOla Nordmann, Forskarskolen i klinisk medisin",
             english = "Contact persons:\nKari Nordmann and Ola Dahl",
             sentence = "Emneansvarlige er: Kari Nordmann (sosionom) og Ola Dahl (pedagog).")
  f <- tempfile(fileext = ".RDS")
  for (k in names(forms)) {
    saveRDS(tibble::tibble(text = forms[[k]]), f)
    expect_gt(nrow(personal_data_in(f)), 0, label = k)
  }
  saveRDS(tibble::tibble(text = anonymize_text(rep("oslomet", length(forms)), unname(forms),
                                               .progress = FALSE)), f)
  expect_equal(nrow(personal_data_in(f)), 0)
})

test_that("the personal-data check finds approvers in layouts no rule removes", {
  # usn approval lines before the whole block went (harvest of 2026-10-28)
  leak <- c("24.11.21 Kari A. Nordmann, Instituttleder, Institutt for helse-, sosial- og velferdsfag",
            "22/11-23, Ola Nordmann instituttleder IHSV", "Kari Nordmann, Programme Coordinator",
            "February 2024 Kari Nordmann, Program Coordinator", "Ola Dahl, Vice-Dean.",
            "Kari Berg Nordmann, Vice-Rector, Department of Education",
            "Notodden\nKari Berg Nordmann\nInstitutt for estetiske fag",
            "Emneplan godkjent 3.nov. 2023 Kari Berg Nordmann", "Godkjent av nestleder Ola Dahl",
            "Endring 2021 godkjent av visedekan for profesjonsutdanning, Ola Dahl, oktober 2021",
            "Akkreditert av viserektor for utdanning Kari Berg Nordmann.",
            "Revidert ved førstelektor Ola Dahl, USN Handelshøyskolen.", "Visedekan Ola Dahl, 27.02.2023",
            "Approved by the Dean Kari Nordmann 11.03.2019",
            "Godkjent emneplan\n\n23.11.23 Kari Nordmann\n Kari Nordmann",
            "Lagt inn i ny studie- og emneplanmal. /Kari Nordmann, programkoordinator.")
  # plan text and reading lists: a reviser, a committee, a table row, a pass mark
  keep <- c("Wadel, Cato (2014) Feltarbeid. Revidert av Kari Berg Nordmann og Ola Dahl. Oslo: Cappelen.",
            "The course description was approved by the Academic Affairs Committee",
            "The project has to be approved by the Programme Board", "Arbeidskrav, Godkjent / Ikke Godkjent",
            "Godkjent kalkulator Lovdata Pro", "godkjent og anbefalt av Norsk Resuscitasjonsråd",
            "Arbeidskravene må være godkjent for å få eksamensresultatet registrert. Se Forskrift",
            "Ved godkjent gjennomføring av ekskursjonane kan studentane få Norsk Fjellsportforum",
            "Godkjent seminardeltagelse\nStudiepoengreduksjon\nEmnekode\tReduksjon\tFra",
            "Midtbøen, Arnfinn, Institutt for samfunnsforskning, 2018.",
            "godkjent paper på ca 10 sider (12 punkts skrift, Times New Roman, linjeavstand 1,5)",
            "The course was approved by Harstad University College", "godkjent Norsk Fonemtest",
            "Delkarakter Godkjent/Ikke godkjent Eksamenssystem Inspera Assessment",
            # an author list with a first name that is a role word
            "Ola Dahl, Kari K. Berg, Dean Nordmann, Per Hansen (2017). Integrating Project Delivery")
  f <- tempfile(fileext = ".RDS")
  saveRDS(tibble::tibble(text = leak), f)
  hit <- vapply(leak, function(x) any(vapply(.personal_data_patterns, grepl, logical(1), x, perl = TRUE)),
                logical(1))
  expect_true(all(hit), label = paste(leak[!hit], collapse = " | "))
  expect_true(all(names(.approver_patterns) %in% personal_data_in(f)$pattern))
  saveRDS(tibble::tibble(text = keep), f)
  expect_equal(nrow(personal_data_in(f)), 0)
})

test_that("usn: stamp lines outside the block lose the name; a signed change-log entry keeps its change", {
  an <- function(x) anonymize_text("usn", x, .progress = FALSE)
  stamps <- c("Endring 2021 godkjent av visedekan for profesjonsutdanning, Kari Nordmann, oktober 2021" =
                "Endring 2021 godkjent av visedekan for profesjonsutdanning",
              "Visedekan for profesjonsutdanning, Kari Nordmann, november 2018." = "Visedekan for profesjonsutdanning.",
              "Endringer er godkjent av Kari Berg-Nordmann" = "Endringer er godkjent",
              "* Godkjent emneplan Emneplan godkjent av Ola Dahl 27.03.2023" = "* Godkjent emneplan Emneplan godkjent",
              "Godkjent av Dekan Ola Ludvig Dahl 15.12.22" = "Godkjent av Dekan",
              # anywhere in a line, a no-break space, an initial, a role after the name
              "Endringen er godkjent av dekan\u00a0Kari K Berg-Nordmann" = "Endringen er godkjent av dekan",
              " Akkreditert av viserektor for utdanning Kari Berg Nordmann." = " Akkreditert av viserektor for utdanning.",
              "Mindre endringer godkjent av visedekan Ola Dahl." = "Mindre endringer godkjent av visedekan.",
              "Godkjent av Ola Dahl, Dekan. 09.3.21" = "Godkjent av Dekan.",
              " Godkjent av Kari Nordmann/dekan" = " Godkjent av dekan")
  for (s in names(stamps)) {
    expect_equal(an(paste0("Ingen\n\n", s, "\n\nLitteratur")), paste0("Ingen\n\n", stamps[[s]], "\n\nLitteratur"), label = s)
  }
  log <- paste0("Endringsbeskrivelse\n\n15.12.15 Kari Nordmann, studiekoordinator videreutdanninger/Endret til nytt kull.\n",
                "19.10.18 Kari Nordmann, programkoordinator videreutdanninger/ Lagt inn i ny mal.\n",
                "26.02.24 Ola Dahl, Instituttnestleder. Endringer i faglige kriterier.\n\nLitteratur")
  expect_equal(an(log), paste0("Endringsbeskrivelse\n\nEndret til nytt kull.\nLagt inn i ny mal.\n",
                               "Endringer i faglige kriterier.\n\nLitteratur"))
  # a signature alone on its line, after the change, or by two signers
  expect_equal(an(paste0("Endringsbeskrivelse\n\n Kari Nordmann, studiekoordinator videreutdanninger\n\n",
                         "Lagt inn i ny mal/Kari Nordmann, programkoordinator videreutdanninger\n",
                         " Ola Dahl, fagansvarlig og Kari Nordmann, programkoordinator/ språklig forenkling\n\nLitteratur")),
               "Endringsbeskrivelse\n\nLagt inn i ny mal/\nspråklig forenkling\n\nLitteratur")
  # after a slash and a space, and with a full stop ending the line
  expect_equal(an(paste0("Endringsbeskrivelse\n\n Lagt inn i emneplanmal / Kari Nordmann, programkoordinator videreutdanninger.\n",
                         "Lagt inn i ny studie- og emneplanmal. /Kari Nordmann, programkoordinator.\n\nLitteratur")),
               "Endringsbeskrivelse\n\n Lagt inn i emneplanmal /\nLagt inn i ny studie- og emneplanmal. /\n\nLitteratur")
  # plan text with an approval and a name stays
  keep <- "Kurset er godkjent av Norsk Sykepleierforbund som tellende til spesialistutdanning."
  expect_equal(an(keep), keep)
})

test_that("admin dates go, government documents keep theirs", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  keep <- c("Meld. St. 28 (2015-2016) og St.meld. nr. 35 (2007–2008).",
            "Prop. 57 L (2022 – 2023)", "Kunnskapsdepartementet, 2015-2016,",
            "NB: Ny opplæringslov fra 01.08.24",
            "LOV-1998-07-17-61 (sist endret 1.1.2018)",
            "forskrift om rammeplan, fastsatt av Kunnskapsdepartementet 7. juni 2016",
            "Ny læreplan som trer i kraft høsten 2020.",
            "Riksadvokaten utga høsten 2023 retningslinjer for politiavhør av barn.",
            "https://www.stortinget.no/dokumentserien/2020-2021/dok3.pdf",
            "https://student.oslomet.no/m5glu-fagplan-engelsk-2018-2019",
            "rapporter/2016/ungkost-rapport-24.06.16.pdf")
  for (x in keep) expect_equal(an("usn", x), x, info = x)
  expect_equal(an("nla", "Studieår: 2019 — 2020"), "Studieår:")
  expect_equal(an("phs", "Etterforskning (Høst 2024)\nRiksadvokaten utga høsten 2023 retningslinjer."),
               "Etterforskning\nRiksadvokaten utga høsten 2023 retningslinjer.")
  expect_equal(an("usn", "Godkjent 9.3.21.\nEmneplan godkjent 25.03.25\nGodkjent av instituttleder 18.10.22"),
               "Godkjent\nEmneplan godkjent\nGodkjent av instituttleder")
  expect_equal(an("nord", "Oppsatt skoleeksamen 16.12.20 gjøres om."), "Oppsatt skoleeksamen gjøres om.")
  # an unpadded date in a table cell goes, not one in prose
  expect_equal(an("inn", "Navn\tStudiepoeng\tDato\n1MUA11 Menneske i utvikling\t15\t1.8.25\nFra 1.1.16 ble retten utvidet"),
               "Navn\tStudiepoeng\tDato\n1MUA11 Menneske i utvikling\t15\nFra 1.1.16 ble retten utvidet")
  expect_equal(an("oslomet", "Fagplanen ble godkjent i studieutvalget 14. november 2016.\nRedaksjonelle endringar lagt inn 3. juli 2017, 19. april og 7. juni 2018"),
               "Fagplanen ble godkjent i studieutvalget\nRedaksjonelle endringar lagt inn")
  expect_equal(an("oslomet", "Godkjent av fakultetets studieutvalg. Etablert av dekanen 3. juli 2013. Revidert emneplan"),
               "Godkjent av fakultetets studieutvalg. Etablert av dekanen. Revidert emneplan")
  # the year after week numbers goes, the weeks stay; a reference's year stays
  expect_equal(an("hivolda", paste("Samling 4: veke 3 (2023) - Om oppgåveskriving", "Samlinger. Uke 44 og uke 4 (2017).",
                                   "Samlingar veke 15 og 21 (2019).", "Kruse, Bjørn (1987). Jazzteori.", sep = "\n")),
               paste("Samling 4: veke 3 - Om oppgåveskriving", "Samlinger. Uke 44 og uke 4.",
                     "Samlingar veke 15 og 21.", "Kruse, Bjørn (1987). Jazzteori.", sep = "\n"))
  expect_equal(an("usn", "Naturfag (MG1NA1) H2018 Notodden\nPensumliste for H2025-V2026\ndidaktisk arbeid- H23"),
               "Naturfag (MG1NA1) Notodden\ndidaktisk arbeid")
  expect_equal(an("uis", "Tekst\nLENG145_1 Bokmål Versjon 20.Februar.2023\nMer"), "Tekst\nMer")
  expect_equal(an("usn", "Godkjent desember 2017.\nEmneplan godkjent mars 2022."),
               "Godkjent\nEmneplan godkjent")
  expect_equal(an("usn", paste("Endringsbeskrivelse", "November 2020: Endret karakterskala.",
                               "November 2021 - Endret på vurderingsform", "27.08.2020: Endring i forkunnskapskrav.",
                               sep = "\n")),
               "Endringsbeskrivelse\nEndret karakterskala.\nEndret på vurderingsform\nEndring i forkunnskapskrav.")
  # cohort and plan-version years are content
  for (x in c("April 1940: Tyskland angriper Norge", "Studieplan som gjelder fra og med 2013 (kull 2010-2012)"))
    expect_equal(an("uit", x), x, info = x)
})

test_that("the guard looks back from the date's start; ISO and reference dates stay", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  keep <- c("Utdanningsdirektoratets spørreundersøkelse til lærere høsten\n2020",
            paste("nasjonale retningslinjer for grunnskolelærerutdanningen trinn 1-7 av",
                  "1. september 2016, revidert 17. oktober 2018, og"),
            "Teaching children mathematics, 6, 7, 2001-02-01, Sidespenn 346-349,",
            "Oversettelse fra Russisk. Razsviet, 4.11.1923.", "Sabima, Sabima, 30.4.2018,",
            "utfyllende regler for realfagsstudiene av 01.08.2015 for gjentak")
  for (x in keep) expect_equal(an("usn", x), x, info = x)
  expect_equal(an("uit", "Studieår 2023-2024\nGodkjent 15.03.2024\nEksamen 15.12.2023"),
               "Studieår\nGodkjent\nEksamen")
})

test_that("handlers follow the pages: mf notice, inn titles, hvl notice, usn types", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  mf <- paste("Litteraturliste", "Litteraturlisten for dette emnet", "",
              "Litteraturlisten for emnet finner du via lenken under.", "",
              "Tilgang til litteratur:", "", "Noe er digitalt.", "via ditt lokale folkebibliotek.", "",
              "MERK: Sjekk at litteraturlisten viser riktig semester (oppdatering kan ta litt tid).",
              "Vurdering", sep = "\n")
  expect_equal(an("mf", mf), "Litteraturliste\n\nVurdering")
  expect_equal(an("inn", "2MEN171-1 Engelsk 1, emne 1\nUndervisnings- og eksamensspråk\nEngelsk"),
               "2MEN171-1 Engelsk 1, emne 1\nUndervisnings- og eksamensspråk\nEngelsk")
  expect_equal(an("hvl", "Om emnet\nEmnet tilbys ikke studieåret 2025/2026.\nInnhald"), "Om emnet\nInnhald")
  expect_equal(an("usn", "Government DocumentLæreplan i norsk\nVideoAntz\nOpenStreetMap"),
               "Læreplan i norsk\nAntz\nOpenStreetMap")
})

test_that("handler variants: hvl Nynorsk notice, usn labels, oslomet ';' glue and stamps", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("hvl", "Om emnet\nEmnet vert ikkje tilbydd studieåret 2025/2026.\nInnhald"), "Om emnet\nInnhald")
  # the English notice, and the notice in the semester field, go whole: without
  # the year they would say the course is never taught
  expect_equal(an("hvl", "Om emnet\nThe module is not offered in the academic year 2024/2025.\nInnhald"),
               "Om emnet\nInnhald")
  expect_equal(an("hvl", "Undervisningssemester: Vår. Emnet har ikke undervisning våren 2025.\nSpråk: Norsk"),
               "Undervisningssemester: Vår.\nSpråk: Norsk")
  expect_equal(an("usn", "ArticleiPed: Pedagogy\nArticle“Translanguaging”\nWebsitehttps://www.unhcr.org/"),
               "iPed: Pedagogy\n“Translanguaging”\nhttps://www.unhcr.org/")
  keep <- "Mappeinnlevering med to deler:\nVideoen vil bli lagt ut.\nArticles: se Canvas."
  expect_equal(an("usn", keep), keep)
  expect_equal(an("oslomet", "En;viktig del;av frister.;Det\n;Tema 2: Læreplanteori;;;\nomfang 1;000 ord. Godt; men"),
               "En viktig del av frister. Det\nTema 2: Læreplanteori\nomfang 1 000 ord. Godt; men")
  expect_equal(an("oslomet", paste("Revisjon godkjent av utdanningsutvalget 3. mai 2018 og på fullmakt av",
                                   "leder i utdanningsutvalget 4. mars 2019\nEmneplanen er godkjent 21. juni2021.")),
               paste("Revisjon godkjent av utdanningsutvalget og på fullmakt av leder i utdanningsutvalget",
                     "Emneplanen er godkjent", sep = "\n"))
})

test_that("a removal takes the space and separators that joined it", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("uio", "meldt til studieadministrasjonen studieinfo@ibv.uio.no, før forelesningen"),
               "meldt til studieadministrasjonen, før forelesningen")
  expect_equal(an("uit", "Emneplan godkjent 15.03.2024.\nFaget går høsten 2024."),
               "Emneplan godkjent.\nFaget går.")
  expect_equal(an("uit", "Pensumliste for LER-1402, 5-10, 15 stp, høst 2019 og vår 2020\nNaturfag 5-10 - høst 2020"),
               "Pensumliste for LER-1402, 5-10, 15 stp\nNaturfag 5-10")
  expect_equal(an("nord", "Muntlig eksamen\tDato: 27.05.2024 –31.05.2024 Varighet: 30 Minutter"),
               "Muntlig eksamen\tDato: Varighet: 30 Minutter")
  expect_equal(an("nla", "Avsluttende vurdering\nHøst 2024:\nMappe"), "Avsluttende vurdering\n\nMappe")
  expect_equal(an("nord", "Assessment Sprign 2026:\nOP: Assignment"), "Assessment\nOP: Assignment")
  expect_equal(an("uit", "MERK: Våren 2021: Skriftlig eksamen\nmasteroppgave vår 2025: For"),
               "MERK: Skriftlig eksamen\nmasteroppgave: For")
})

test_that("clock times go; durations, verses, ratios and credits stay", {
  an <- function(x) anonymize_text("uis", x, .progress = FALSE)
  keep <- c("A Monster Calls (2016). Lengde: 2:19", "22. juli-terroren [20:28]",
            "Masterstudenter i historie, 10:27, 2020,", "Sure 2:177, Sure 3:30-32",
            "ISBN-10:82-05-34802-8", "2018;24:40–45.", "Vektingen er 60:40.",
            "LER-2303 Naturfag 5-10 Høst 10 stp", "Modern Learners, Total Pages 1:00:09,")
  for (x in keep) expect_equal(an(x), x, info = x)
  expect_equal(an("Tid Utlevering 09:00 Innlevering 23:59. Onsdager 14:30-15:30."),
               "Tid Utlevering Innlevering. Onsdager.")
})

test_that("scripture references are no clock times", {
  an <- function(x) anonymize_text("fjellhaug", x, .progress = FALSE)
  keep <- c("Genesis (11:27-12:9)", "Les 1. Mos 12:1-9; 22:1-19 og Matt 13:10-17, 24:1.",
            "Sure 18:65", "Salme 23:1-6", "II Kings 17:24", "Joh 3:16 og 17:3", "Matt. 5:3-12",
            "Åp 21:1–22:5", "Rom 12:1-2", "Gen 1-11; 12:1-9", "Psalms 22:1", "2 Kor 5:17")
  for (x in keep) expect_equal(an(x), x, info = x)
  # a book's name without chapter:verse after it guards no time
  expect_equal(an("Rom 101, 12:15-14:00. Matteus-seminar fra 10:00"), "Rom 101. Matteus-seminar")
  expect_equal(an("Innlevering innen 23:59 i Canvas."), "Innlevering i Canvas.")
})

test_that("clock times after kl., with am/pm or dotted after at go, with their preposition", {
  an <- function(x) anonymize_text("nhh", x, .progress = FALSE)
  expect_equal(an("The exam starts on Monday at 12.00 and ends on Friday at 12.00."),
               "The exam starts on Monday and ends on Friday.")
  expect_equal(an("Classes are held 3-6pm CET. Titles available from 9.30am, Tuesday."),
               "Classes are held. Titles available, Tuesday.")
  expect_equal(an("Varighet fra mandag kl 12.00 til fredag kl 12.00. Innlevering innen kl. 14.00 i Canvas."),
               "Varighet fra mandag til fredag. Innlevering i Canvas.")
  expect_equal(an("Hver samling går over to dager, fra kl. 09.00 til 15.00. Økter kl 9.45-11.30, 12.15-14, og 14.15-16"),
               "Hver samling går over to dager. Økter")
  expect_equal(an("Forelesninger (2 x 45 minutter, kl. 1815 - 2000) og\nKl 09.00-09.45: Kliniske studier"),
               "Forelesninger (2 x 45 minutter) og\nKliniske studier")
  expect_equal(an("Handout at 09:00. Handin at 15:00 on Friday."), "Handout. Handin on Friday.")
  # a dotted range after a weekday (nmh)
  expect_equal(an("Veiledende undervisningstid: Tirsdager 9.30 – 16.30, samt noe undervisning på mandager."),
               "Veiledende undervisningstid: Tirsdager, samt noe undervisning på mandager.")
  expect_equal(an("Veiledende undervisningstid: Tirsdager 14.00 – 15.30."), "Veiledende undervisningstid: Tirsdager.")
  # dates, codes, a class and other numbers stay
  keep <- c("The reading list will be ready at 01.12. for the spring semester.",
            "The curriculum will be ready by 01.06 for autumn", "4PM42 Vitenskapelig metode",
            "Operativ samfunnssikkerhet / KL300S", "610.73 Kl", "Elever i 5. kl. 12 elever",
            "Measured at 30.00 meters", "6 sessions, from Monday, Aug 23rd to Monday, Sept 6th.")
  for (x in keep) expect_equal(an(x), x, info = x)
})

test_that("a time between 'between' and 'at'/'on' leaves no broken phrase", {
  expect_equal(anonymize_text("nhh", paste(
    "The three day take-home exam is held between 09:00 at the first day of examination and",
    "14:00 on the third day of examination."), .progress = FALSE),
    "The three day take-home exam is held between the first day of examination and the third day of examination.")
})

test_that("a year range in running text stays, an academic year goes", {
  an <- function(x) anonymize_text("nhh", x, .progress = FALSE)
  keep <- c("How did securitization contribute to the 2008-2009 financial crisis?",
            "Innføring i skatterett 2021-2022 studiebok", "The years until 1990/91 were characterized",
            "A new 2007 / 2008 edition might be available")
  for (x in keep) expect_equal(an(x), x, info = x)
  expect_equal(an("For studieåret 2019/20 er summen 300 kr. Fra 2026/2027 blir kravet skjerpet."),
               "For studieåret er summen 300 kr. Fra blir kravet skjerpet.")
  expect_equal(an("During the 2024-2025 academic year, the course runs. Studiehåndbok 2023-2024 for litteratur."),
               "During the academic year, the course runs. Studiehåndbok for litteratur.")
})

test_that("uio PhD courses: names under 'Administrative responsible' and 'Other lecturers' go", {
  expect_equal(anonymize_text("uio", paste0(
    "Teaching\n\nOther lecturers:\n\nKari Nordmann, Department of Political Science, University of Oslo\n",
    " Åse Dahl, Department of Political Science\nPreparations\n\nContact\n\nAdministrative responsible:\n\nOla Berg Dahl"),
    .progress = FALSE), "Teaching\n\nPreparations\n\nContact")
})

test_that("English staff labels with names on the line: the line or the names go, titles and prose stay", {
  an <- function(x) anonymize_text("uio", x, .progress = FALSE)
  expect_equal(an(paste0(
    "Teaching\nCourse leader: Kari Nordmann (UiO and PRIO)\nOther lecturers: Ola Dahl (PRIO) and Åse Berg (PRIO)\n",
    "Guest lecturers: Kari Nordmann, University of Cyprus, Ola Dahl, Södertörn University\n",
    "Administrative responsible: Head of administration Kari Nordmann, SVT.\n",
    "Module responsible and teacher: Kari Nordmann and Ola Dahl & Åse Berg from the University of the Arts.\n",
    "Teachers: Professor Kari Nordmann-Dahl, Associate professors Ola Dahl and Åse Berg\n",
    "TEACHER: Professor Ola L. Dahl\nCourse responsible: Kari Nordmann, Ola Dahl (contact person) and Åse Berg.\n",
    "Preparations")), "Teaching\nPreparations")
  expect_equal(an("Lectures. Lecturers are Kari Nordmann, Ola Dahl and Åse Berg. The course runs."),
               "Lectures. Lecturers are. The course runs.")
  expect_equal(an("The course coordinators are Associate Prof. Kari Nordmann and Prof. Ola L. Dahl."),
               "The course coordinators are.")
  expect_equal(an("To take this course, contact PhD program responsible Kari Nordmann Dahl."),
               "To take this course, contact PhD program responsible.")
  expect_equal(an("Teacher and module responsible: Kari Nordmann\nMondays to Course Leaders: Kari Nordmann/Ola Dahl/Åse Berg Week 34 (18 August)"),
               "Mondays to Course Leaders: Week 34 (18 August)")
  keep <- paste0(
    "Reinhardt, S. : Teaching Civics A Manual for Secondary Education Teachers: Barbara Budrich publishers. (2015).\n",
    "Responsible: Higher Education Institutions, partners in the Consortium.\n",
    "Faculty responsible: Nord University Business School & Norwegian School of Economics\n",
    "Responsible Property Investment : What the leaders are doing\nMarket Leader Upper Intermediate.\n",
    "Helping Teachers Move Beyond Show and Tell. Primary School Teacher Education\n",
    "The course leader will grade the essays. Course teachers are responsible for Teaching.")
  expect_equal(an(keep), keep)
})

test_that("data/processed holds no personal data", {
  files <- list.files(here::here("data/processed"), "\\.RDS$", recursive = TRUE, full.names = TRUE)
  skip_if(length(files) == 0, "built data not available")
  # The build scans the same files (target privacy_check, 20 minutes): its
  # result stands for files not written since. A new pattern is tried on them
  # by the next build.
  store <- here::here("_targets")
  checked <- if (dir.exists(store)) targets::tar_meta("privacy_check", fields = "time", store = store)$time
  found <- if (length(checked) && all(file.mtime(files) < checked)) {
    targets::tar_read(privacy_check, store = store)
  } else personal_data_in(files)
  expect(nrow(found) == 0, paste0(
    "Personal data in data/processed (every text there must come from ",
    "anonymize_text()):\n",
    paste(utils::capture.output(print(as.data.frame(found))), collapse = "\n")))
})

# --- Staff names left at hiof, uib, uit, usn (pilot audit 2026-10-21) ---

test_that("hiof: 'Foreleser studieåret' with the name on the line or under it", {
  a <- anonymize_text(rep("hiof", 2), c(
    "Vurdering\n\nForeleser studieåret 2019-2020: Kari Nordmann (kari@hiof.no)\n\nSist hentet fra FS (Felles studentsystem) 21. okt. 2026 06:36:46",
    "Vurdering\n\nForeleser studieåret 2018-2019:\nKari Nordmann (kari@hiof.no)\n\nLitteratur\nBok"),
    .progress = FALSE)
  expect_false(any(grepl("Nordmann|Foreleser", a)))
  expect_match(a[2], "Litteratur\nBok")
})

test_that("hiof: 'Lecturer'/'Foreleser' with a semester or none; a sentence with a colon stays", {
  an <- function(x) anonymize_text("hiof", x, .progress = FALSE)
  expect_equal(an("Bøker\n\nLecturer spring 2016: Kari Nordmann, Ola Dahl (Per Berg"), "Bøker")
  expect_equal(an("Bøker\n\nForeleser høst 2017:\nKari Nordmann\n\nLitteratur"), "Bøker\n\nLitteratur")
  expect_equal(an("Bøker\nForeleser: Ola Dahl"), "Bøker")
  expect_equal(an("Bøker\nLecturers autumn 2019 and spring 2020: Kari Nordmann"), "Bøker")
  keep <- "Forelesere fra praksisfeltet underviser i: Kommunikasjon og etikk."
  expect_equal(an(keep), keep)
})

test_that("uib: staff blocks under 'Faglig ansvar' and staff lines go, the next heading stays", {
  an <- function(x) anonymize_text("uib", x, .progress = FALSE)
  expect_equal(an(paste0("Total arbeidsinnsats: 76 timer\nFaglig ansvar\nHovedansvarlige:\n\nKari B. Nordmann\nOla Dahl\n\n",
                         "Innledere\nDr. Kari B. Nordmann\n\nDr. Ola Dahl\n\nSeminarer:\n\nInviterte forelesere")),
               "Total arbeidsinnsats: 76 timer\nSeminarer:\n\nInviterte forelesere")
  expect_equal(an("Opplegg\nFaglig ansvar\nPer Berg\n\nKurskoordinator\nInnledere\nTBA\nKjernelitteratur\nBok"),
               "Opplegg\nKjernelitteratur\nBok")
  expect_equal(an("Program\nFaglig ansvar\nKari Nordmann og Ola Dahl.\nKjernelitteratur"), "Program\nKjernelitteratur")
  expect_equal(an(paste0("Emneevaluering\nAcademic resposibility Neuro-SysMed: Kari Nordmann and Ola Dahl.\n",
                         "Academic responsibility CCBIO: Per Berg (CCBIO)..\n\nCourse coordinator Neuro-SysMed: Kari Nordmann (kari@uib.no).\n",
                         "Utfyllende kursomtale")),
               "Emneevaluering\n\nUtfyllende kursomtale")
  expect_equal(an("Programansvarlig\nStudieutvalget\n\nUndervisere: Kari Nordmann, Ola Dahl, Per Berg\nEksamen"),
               "Programansvarlig\nStudieutvalget\n\nEksamen")
  # a title, a unit after the name, a sub-label for the names' institution
  expect_equal(an("Opplegg\nFaglig ansvar\nPost doktor Kari Nordmann - UiT\n\nOla van der Dahl Senter for vitskapsteori\nKjernelitteratur"),
               "Opplegg\nKjernelitteratur")
  expect_equal(an("Opplegg\nInnledere\nFrå UiB:\n\nProfessor Kari Nordmann, Klinisk institutt 2\nKjernelitteratur"),
               "Opplegg\nKjernelitteratur")
  expect_equal(an("Programutvalget.\nEmneansvarlig: Prof. Kari Nordmann"), "Programutvalget.\nEmneansvarlig:")
  # a name after the unit goes from its line
  expect_equal(an("Faglig ansvar\nForskarskulen i klinisk medisin. Kari Nordmann\nKjernelitteratur"),
               "Faglig ansvar\nForskarskulen i klinisk medisin\nKjernelitteratur")
  # a unit or a sentence under the label stays
  for (x in c("Faglig ansvar\nInstitutt for klinisk medisin\nKjernelitteratur",
              "Faglig ansvar\nFaculty of Psychology, University of Bergen\nGraduate School for Clinical and Developmental Psychology",
              "Innledere\nVitskapleg tilsette ved Klinisk institutt 2.",
              "Undervisere: Faglærere ved instituttet underviser."))
    expect_equal(an(x), x, label = x)
  f <- tempfile(fileext = ".RDS")
  saveRDS(tibble::tibble(text = c("Faglig ansvar\nKari Nordmann\n\nOla Dahl", "Undervisere: Kari Nordmann, Ola Dahl")), f)
  expect_setequal(personal_data_in(f)$pattern, c("uib_staff_block", "uib_staff_line", "no_staff_label"))
})

test_that("usn: 'Course Owner' and 'Lecturer' with a title and a name go", {
  an <- function(x) anonymize_text("usn", x, .progress = FALSE)
  expect_equal(an("Miscellaneous\nCourse Owner: Professor Kari Nordmann Lecturer: Associate Professor Ola Dahl\nLiterature"),
               "Miscellaneous\nLiterature")
  expect_equal(an("The course is given by Senior Lecturer Kari Nordmann."), "The course is given by Senior Lecturer.")
  keep <- "Lecturer notes are available in Canvas."
  expect_equal(an(keep), keep)
})

test_that("uib: a name under 'Administrativt ansvarlig' goes, a unit stays", {
  a <- anonymize_text(rep("uib", 3), c(
    "Emneansvarlig\nInstitutt for global helse\nAdministrativt ansvarlig\nKari Nordmann \nStudiepoeng",
    "Emneansvarlig\nProgramstyret.\nAdministrativt ansvarlig\nDet psykologiske fakultet har det administrative ansvaret.\nStudiepoeng",
    "Administrativt ansvarlig\nInstitutt for framandspråk\nStudiepoeng"),
    .progress = FALSE)
  expect_false(grepl("Nordmann", a[1]))
  expect_match(a[1], "Institutt for global helse")
  expect_match(a[2], "Det psykologiske fakultet har det administrative ansvaret")
  expect_match(a[3], "Institutt for framandspråk")
})

test_that("uit: the 2009 administrator's signature goes, on its own lines or inline", {
  a <- anonymize_text(rep("uit", 2), c(
    "Tillatte hjelpemidler: Godkjent kalkulator.\n\nKari Nordmann (sign)\nkontorsjef\n",
    "Godkjent kalkulator. Emneansvarlig: Ola Dahl (sign) head of departmental administration"),
    .progress = FALSE)
  expect_false(any(grepl("Nordmann|Dahl|sign\\)|kontorsjef|head of departmental", a)))
  expect_match(a[1], "Godkjent kalkulator\\.")
  expect_match(a[2], "Godkjent kalkulator\\.")
})

test_that("uit: the English 2008-2011 timetable block goes, the unit line stays", {
  txt <- paste0("Recommended reading/syllabus\nAvailable on request\n",
                "Lectures Autumn 2008 First meeting: Sept. 2, room C-1005\t\n",
                "Seminar\tKursansvarligKariNordmann\t\nForelesning\tForeleserF.aman.Ola Dahl\n\n",
                "Responsible unit\nInstitutt for språkvitenskap \n")
  a <- anonymize_text(rep("uit", 2), c(txt, sub("Lectures Autumn", "Undervisning Høst", sub("Responsible unit", "Ansvarlig enhet", txt))),
                      .progress = FALSE)
  expect_false(any(grepl("Nordmann|Dahl|Lectures|Undervisning|Foreleser", a)))
  expect_match(a[1], "Responsible unit\nInstitutt for språkvitenskap")
  expect_match(a[2], "Ansvarlig enhet\nInstitutt for språkvitenskap")
  expect_match(a[1], "Available on request")
})

test_that("usn: approval stamps with a name go", {
  a <- anonymize_text(rep("usn", 5), c(
    "Godkjent emneplan\n\nGodkjent av programkoordinator Kari Nordmann, mars 2019.\n\nLitteratur",
    "Godkjent emneplan\n\nFørste gang godkjent høst 2018 ved professor Kari Nordmann, USN Handelshøyskolen.\n\nLitteratur",
    "Godkjent emneplan\n\nGodkjent 11. januar 2018 av Kari Nordmann\n\nLitteratur",
    "Approved course plan\n\nApproved by Kari Ola Nordmann, Dean, 30.01.2017\n\nChange description",
    "Approved course plan\n\nApproved by the Dean Kari Nordmann 11.03.2019\n\nChange description"),
    .progress = FALSE)
  expect_false(any(grepl("Nordmann|Kari|godkjent|Approved by", a)))
  expect_true(all(grepl("Litteratur|Change description", a)))
})

test_that("usn: change-log signatures go, a reference author with the same surname stays", {
  a <- anonymize_text("usn", paste0(
    "Endringsbeskrivelse\n\n23.03.18 Endret til nytt kull/ programkoordinator Kari Nordmann/ fagansvarlig Ola Dahl\n\n",
    "Litteratur\n\nStubhaug, Audun & Nordmann, T. M. (2010). Smerte."), .progress = FALSE)
  expect_false(grepl("Kari|Ola Dahl|Dahl", a))
  expect_match(a, "Endret til nytt kull")
  expect_match(a, "Stubhaug, Audun & Nordmann, T. M.")
  b <- anonymize_text("usn", "Dette avklares av fagansvarlig for emnet og programkoordinator.", .progress = FALSE)
  expect_match(b, "fagansvarlig for emnet og programkoordinator")
})

test_that("leftover admin dates: usn stamps, Leganto 'Journal', uia, uit, hiof, nih", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  # usn: odd approval dates and a stamp line that opens with its date
  expect_equal(an("usn", "Godkjent av Dekan 06.12..2018\nLitteratur"), "Godkjent av Dekan\nLitteratur")
  expect_equal(an("usn", "Godkjent av instituttleiar Godkjent av dekan 20.10. 2017\nLitteratur"),
               "Godkjent av instituttleiar Godkjent av dekan\nLitteratur")
  expect_equal(an("usn", "Alle hjelpemidler.\n\n27.01.2014/dekan- godkjent i ledermøte v/Fakultet\n\nLitteratur"),
               "Alle hjelpemidler.\n\nLitteratur")
  expect_match(an("usn", "Godkjent 5. januar 2018 av dekan\nHøst-18, Porsgrunn"), "^Godkjent\\nPorsgrunn|, Porsgrunn")
  expect_false(grepl("18", an("usn", "(NORVU103) Høst-18, Porsgrunn")))
  expect_match(an("usn", "(NORVU103) Høst-18, Porsgrunn"), "NORVU103")
  # plan text stays: the years of a change-log entry, a credits count after a season
  expect_match(an("usn", "pensumlista for 2021 erstatter lista fra 2020."), "2021 erstatter lista fra 2020")
  expect_match(an("usn", "Vår-10 stp"), "10 stp")
  # Leganto item types: cut before a title, not inside "Journalføring"
  expect_equal(an("usn", "Journalføring i barnehagen\nBookMøter med barn"), "Journalføring i barnehagen\nMøter med barn")
  expect_equal(an("usn", "JournalNordic Journal of Studies"), "Nordic Journal of Studies")
  # uia
  expect_equal(an("uia", "The PhD-course is offered 17 - 21 March, 2025.\nPhysical or digital."),
               "The PhD-course is offered.\nPhysical or digital.")
  expect_match(an("uia", "The group has 10 - 20 students in 2025."), "10 - 20 students in")
  # uit: session dates and the year of a deadline; the semester word before a year
  a <- an("uit", "Samling 1: Markedsstrategi - 28-30. nov. 2007 Samling 2: Økonomi - 30. jan. - 1. feb 2008 Samling 3: Endring 6-8. august 2008.")
  expect_equal(a, "Samling 1: Markedsstrategi Samling 2: Økonomi Samling 3: Endring.")
  expect_equal(an("uit", "Søknadsfrist\n15. mai 2019\nEksamen"), "Søknadsfrist\n\nEksamen")
  expect_equal(an("uit", "Søknadsfrist 11. august på UiTs Søknadsweb."), "Søknadsfrist 11. august på UiTs Søknadsweb.")
  expect_false(grepl("2009", an("uit", "fail early in the Spring semester 2009.")))
  expect_match(an("uit", "The spring semester is short."), "spring semester is short")
  # uib: reading-list date sentences and variants, a dated meeting schedule
  expect_equal(an("uib", "Litteraturliste\nLitteraturlista vil vere klar innan 1. Juni for haustsemesteret og 1. januar for vårsemesteret.\nEmneevaluering"),
               "Litteraturliste\n\nEmneevaluering")
  expect_equal(an("uib", "Litteraturlista vil vere tilgjengeleg på uib.no 1. juni for haustsemesteret og 1. desember for vårsemesteret.\nEmneevaluering"),
               "Emneevaluering")
  expect_equal(an("uib", "Pensum er 400 sider. Litteraturlista vil normalt vere klar innan 1. juni.\nEmneevaluering"),
               "Pensum er 400 sider.\nEmneevaluering")
  expect_equal(an("uib", "Litteraturlista vert tilgjengeleg 1. juni for haustsemesteret.\nX"), "X")
  expect_match(an("uib", "Litteraturlista vil vere tilgjengeleg i Leganto. Se emnesida."), "tilgjengeleg i Leganto. Se emnesida.")
  expect_match(an("uib", "Litteraturlista vert utarbeidd av instituttet og omfattar om lag 400 sider."), "400 sider")
  expect_equal(an("uib", "Følgende rom:\n\ntirsdag 18.feb 2025 - rom 8.1 og 8.2\ntirsdag 10. februar - rom 9.1/9.2\n\nAlle lunsjene er i Laboratory building"),
               "Følgende rom:\n\nAlle lunsjene er i Laboratory building")
  expect_match(an("uib", "Seminar tirsdag 18. februar om skriving"), "tirsdag 18. februar om skriving")
  # uib: the semester a course starts from is plan text
  expect_match(an("uib", "Emnet byrjar å gå frå våren 2024."), "Emnet byrjar å gå frå våren 2024")
  # nih: the line left bare by the removal of its semester
  expect_equal(an("nih", "Kjernelitteratur\nPensumlista for høsten 2025.\nReduksjon"), "Kjernelitteratur\nReduksjon")
  expect_match(an("nih", "Pensumlista for emnet finnes i Canvas."), "Pensumlista for emnet finnes i Canvas")
  # hiof
  expect_match(an("hiof", "hver ekskursjon vil i 2007/2008 koste om lag NOK 200"), "vil koste om lag NOK 200")
})

test_that("reading lists keep their link digits, reference dates and ranges; admin dates still go", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  # a link's digits: a date in a file name, a running time after a video link
  u <- "https://www.arkivverket.no/a/download/4f704db6:9ca43b8a/Noark5v4%20Standard%20(01.12.2016).pdf"
  expect_equal(an("oslomet", paste0("Riksarkivet. (2016). Noark 5 Standard.", u, "\nEksamen 12.12.2019 kl. 09:00")),
               paste0("Riksarkivet. (2016). Noark 5 Standard.", u, "\nEksamen"))
  expect_match(an("hiof", "Rapport http://x.no/wp-content/uploads/2016/06/Rapport_UDA_7.6.2011.pdf"), "Rapport_UDA_7.6.2011.pdf", fixed = TRUE)
  expect_equal(an("nla", "online video https://www.youtube.com/watch?v=2tOF698MRRw (16:00)\nMøte (16:00)"),
               "online video https://www.youtube.com/watch?v=2tOF698MRRw (16:00)\nMøte")
  # a date in brackets before a reference's title or source
  expect_equal(an("hiof", "Dann, Moshe (18.11.2014) Should Jews visit the Temple Mount?\nSSB (25.11.2016): SSB: Trus-\nInnlevering (01.03.2020)."),
               "Dann, Moshe (18.11.2014) Should Jews visit the Temple Mount?\nSSB (25.11.2016): SSB: Trus-\nInnlevering.")
  # a government document's date on the line after it, over a blank line; not further down
  expect_equal(an("nla", "Rammeplan. Nettside: https://www.udir.no/laring-og-trivsel/rammeplan\n\n(26.05.2017).\n\nInnlevering\n12.05.2017"),
               "Rammeplan. Nettside: https://www.udir.no/laring-og-trivsel/rammeplan\n\n(26.05.2017).\n\nInnlevering")
  # a range that ends a reference after a comma or stands in brackets stays, an academic year goes
  expect_equal(an("uis", "kvinner i Norge i alderen 18-70 år, 2010-11\nKotel.org. (2016-17) The Western Wall\nStudieplan 2019-20\nLitteraturliste (2016-17)\nfor studieåret (2018-19)\nÅrsstudium i kommunikasjon (2021-2022)"),
               "kvinner i Norge i alderen 18-70 år, 2010-11\nKotel.org. (2016-17) The Western Wall\nStudieplan\nLitteraturliste\nfor studieåret\nÅrsstudium i kommunikasjon")
  # hiof: the reading list's update stamp goes, the sentence after it stays
  expect_equal(an("hiof", paste0("Litteraturliste er sist oppdatert 3. desember 2015. Kompendium for emnet selges i bokhandel\n",
                                 "Litteraturlista er sist oppdatert 15.01.2016\n",
                                 "Litteraturlisten er sist oppdatert 15.juni 2011. Med forbehold om endringer fram til semesterstart. Samling 1\n",
                                 "Litteraturlista er sist oppdatert 29.06.10. Det tas forbehold om endringer før studiestart.\nPensum")),
               "Kompendium for emnet selges i bokhandel\n\nSamling 1\n\nPensum")
  expect_equal(an("hiof", "Litteraturliste for Kropp og natur del 2, 2011/2012\nX"), "Litteraturliste for Kropp og natur del 2,\nX")
  # the academic year a course is first taught stays, like its start semester
  expect_equal(an("nmbu", "Første gang emnet undervises er studieåret 2025/26.\nEmnet undervises studieåret 2025/26."),
               "Første gang emnet undervises er studieåret 2025/26.\nEmnet undervises studieåret.")
})

test_that("session dates go after their label, deadlines with a year; recurring deadlines and content dates stay", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("nih", "Påmeldingsfrist 13. september 2025.\nNeste"), "Påmeldingsfrist\nNeste")
  expect_equal(an("uib", "Undervisningsperiode\n23.-26. oktober 2023.\nDato: 4.-6. desember\nFrist 9. oktober 2023. Merk at"),
               "Undervisningsperiode\n\nDato:\nFrist. Merk at")
  expect_equal(an("uib", "Motivasjonsbrevet har frist 18. desember 2024."), "Motivasjonsbrevet har frist")
  expect_equal(an("uib", "Undervisningsperiode\n21. september – 2. oktober 2020\nStudiepoeng"), "Undervisningsperiode\n\nStudiepoeng")
  expect_equal(an("hvl", "The dates for the course are 15-16 September and 6-7 October.\n\nThe application deadline is 1th September 2018"),
               "The dates for the course\n\nThe application deadline")
  expect_equal(an("hvl", "Datoer for samlinger i:\n1. samling: 5.-6. september 2022"), "Datoer for samlinger i:\n1. samling:")
  expect_equal(an("hiof", "Litteratur vil være tilgjengelig innen 1. juni 2020.\nEmnet har oppstartsamling i oktober 2015, og foregår"),
               "Litteratur vil være tilgjengelig\nEmnet har oppstartsamling, og foregår")
  # a session start with an hour-only start of a kl. range
  expect_equal(an("hvl", "Oppstart med digital undervisning 9. februar 2021, kl. 17 - 20.00, med forbehold om endring."),
               "Oppstart med digital undervisning, med forbehold om endring.")
  expect_match(an("hvl", "Kl. 12 er det lunsj, 5 - 7 timer"), "Kl. 12 er det lunsj, 5 - 7 timer", fixed = TRUE)
  expect_equal(an("uib", "Frist 1. februar/1. september 2024.\nX"), "Frist\nX")
  # a yearless deadline recurs and stays (pending a decision), as do MF's
  # withdrawal deadline, a seminar day and a date before 2000 after a label
  for (keep in c("Innleveringsfrister: 1. juni og 15. desember", "Søknadsfrist\n1. juni for emner som tilbys i høstsemesteret",
                 "trekke sin vurderingsmelding til emnet innen trekkfristen 1. mai/1. november.",
                 "Seminar tirsdag 18. februar om skriving.", "Oppstart av krigen 9. april 1940.",
                 "Innleveringsfrist for masteroppgåva er 1. februar og 15. mai."))
    expect_equal(an("mf", keep), keep)
})

test_that("'Fall', a glued season, læreplan words in titles, a revision stamp and INN's ddmmyy go", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("nih", "Core literature for FRI301 Fall 2024.\nin the fall 2023 semester"),
               "Core literature for FRI301.\nin the semester")
  expect_equal(an("nih", "Core literature\nCore literature for fall 2024.\nBok"), "Core literature\nBok")
  expect_equal(an("usn", "The online version was started Fall 2016.\nSyllabus - Fall 2008"), "The online version was started.\nSyllabus")
  # the Norwegian word and a journal issue's season stay
  keep <- c("Murens fall 1989 og Frankrikes fall 1940.", "California Management Review, No. 1, Fall 1999, pp 109-122.",
            "World Policy Journal 16:3 (Fall 1999), 20-27.", "Grey Room 29 - Fall 2007, 1-8", "vol. 8, no. 3 & 4 Fall 1986.", "In Dissent. Fall 2003: 59-66.")
  for (k in keep) expect_equal(an("uit", k), k)
  expect_equal(an("hiof", "workshop ved Hebei Geo Universityvåren 2019, og en andre"), "workshop ved Hebei Geo University, og en andre")
  # "læreplan" in a course title's subject is no government document; the curriculum itself is
  expect_equal(an("nih", "LKI106 Profesjonsfag, læreplanteori og utdanningshistorie (Vår 2024)\nKRØ101 Læreplanarbeid og vurdering (Høst 2023)"),
               "LKI106 Profesjonsfag, læreplanteori og utdanningshistorie\nKRØ101 Læreplanarbeid og vurdering")
  expect_equal(an("nih", "Læreplanen i engelsk (høsten 2020) gjelder"), "Læreplanen i engelsk (høsten 2020) gjelder")
  expect_equal(an("hvl", "læreplanane som blei innført hausten 2020"), "læreplanane som blei innført hausten 2020")
  expect_equal(an("nla", "Seminars.\nRevised May 2019\nJurrat, N. (2016) Media, revised May 2019 edition"),
               "Seminars.\nJurrat, N. (2016) Media, revised May 2019 edition")
  expect_equal(an("inn", "Navn\tStudiepoeng\tDato\tKommentar\n2mped-1 Profesjonsrettet pedagogikk\t15\t150925\nISBN 150925"),
               "Navn\tStudiepoeng\tDato\tKommentar\n2mped-1 Profesjonsrettet pedagogikk\t15\nISBN 150925")
})

test_that("words stranded by a removal and leftover notices are tidied, plan text stays", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  # a literature line left bare by its semester; a line with more stays
  expect_equal(an("nih", "Kjernelitteratur\nKjernelitteratur for våren 2025.\nBok"), "Kjernelitteratur\nBok")
  expect_equal(an("nih", "Anbefalt litteratur for høsten2025.\nBok"), "Bok")
  expect_equal(an("nih", "Anbefalt litteratur for videre lesning.\nBok"), "Anbefalt litteratur for videre lesning.\nBok")
  # a preposition before a semester heading a label goes with it
  expect_equal(an("uib", "Tema for høst 2024: Diamonds and Rust in the AI Treasure Chest."),
               "Tema: Diamonds and Rust in the AI Treasure Chest.")
  expect_equal(an("uib", "Tema for kurset: kvantedatamaskiner."), "Tema for kurset: kvantedatamaskiner.")
  # brackets emptied after a closing bracket; a call in code and full brackets stay
  expect_equal(an("uib", "SAMPOL341 (10 ECTS)(spring 2014)\nKrav"), "SAMPOL341 (10 ECTS)\nKrav")
  expect_equal(an("uib", "Bruk print() og (a)(b) i Python."), "Bruk print() og (a)(b) i Python.")
  # "i" goes with a removed academic year; a content range keeps it
  expect_equal(an("nmbu", "Det vil imidlertid opprettes særskilt protokoll for vurdering også i 2026/27."),
               "Det vil imidlertid opprettes særskilt protokoll for vurdering også.")
  expect_equal(an("nmbu", "Norsk skole i 1945-1970."), "Norsk skole i 1945-1970.")
  # a season after "tidlig" or in "høst- og vår..." keeps its word, the year goes
  expect_equal(an("hiof", "Emnet foregår i høst- og tidlig vårsemester 2016."), "Emnet foregår i høst- og tidlig vårsemester.")
  expect_equal(an("hiof", "Emnet går over høst- og vårsemesteret 2016."), "Emnet går over høst- og vårsemesteret.")
  expect_equal(an("hiof", "Emnet går våren 2016."), "Emnet går.")
  # a malformed access date is no clock time and stays, as does a well-formed one
  expect_equal(an("hiof", "LOV-2011-06-24-30. (Lesedato: 12:05.20). URL: https://lovdata.no/x"),
               "LOV-2011-06-24-30. (Lesedato: 12:05.20). URL: https://lovdata.no/x")
  expect_equal(an("hiof", "Rundskriv (Lesedato: 12.05.20)"), "Rundskriv (Lesedato: 12.05.20)")
  expect_equal(an("hiof", "Forelesning 12:05 i aud."), "Forelesning i aud.")
  # two addresses glued by a full stop both go
  expect_equal(an("uib", "kontakt eventuelt studierettleiar på studieveileder@ift.uib.no.studieveileder@gfi.uib.no\nX"),
               "kontakt eventuelt studierettleiar på\nX")
  # uib: the reading-list notice without "innan" and in English; a description stays
  expect_equal(an("uib", "Litteraturliste\nLitteraturlista vil vere klar 1. august for haustsemesteret og 1. januar for vårsemesteret\nEmneevaluering"),
               "Litteraturliste\n\nEmneevaluering")
  expect_equal(an("uib", "Litteraturliste\nThe reading list will be ready before 1 June for the autumn semester and 1 Decemeber for the spring semester.\nEmneevaluering"),
               "Litteraturliste\n\nEmneevaluering")
  expect_equal(an("uib", "The reading list will be available in Leganto. It has 400 pages."),
               "The reading list will be available in Leganto. It has 400 pages.")
  # inn: the PHP error banner over a plan goes; a plan's own word stays
  expect_equal(an("inn", paste0("Feilmelding\nNotice: Undefined index: Norwegian Nynorsk i eac_cd_get_cd() (linje 127 av ",
                                "/var/www/websites/inn-2.15/sites/all/modules/custom/eac_cd/eac_cd.courses.inc).\nEmnetittel\nInnhold")),
               "Emnetittel\nInnhold")
  expect_equal(an("inn", "Feilmelding\nStudenten lærer å lese en feilmelding."), "Feilmelding\nStudenten lærer å lese en feilmelding.")
})

test_that("aho: teacher labels, track leaders and staff in prose go; content stays", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("aho", "Tema.\n\nLærere: Ola Nordmann (kursansvarlig), Kari Berg, Per Dahl og Anne Lie\nLæringsutbytte for emnet"),
               "Tema.\n\nLæringsutbytte for emnet")
  expect_equal(an("aho", "Prosjektoppgave.\n\nFlere undervisere: Ola Nordmann og Kari Berg.\nBeskrivelse av eksamen"),
               "Prosjektoppgave.\n\nBeskrivelse av eksamen")
  expect_equal(an("aho", "1. LAB: Design\n\nTrack responsible: Ola Nordmann\n\nMax amount of students: 8"),
               "1. LAB: Design\n\nMax amount of students: 8")
  expect_equal(an("aho", "Kurset holdes med KHIO og foreleser og kursansvarlig er Kari Berg Dahl."),
               "Kurset holdes med KHIO.")
  expect_equal(an("aho", "Part of the research project Circularity led by Kari Berg and Ola Dahl and is the second in a series."),
               "Part of the research project Circularity and is the second in a series.")
  expect_equal(an("aho", "A theme. The course will be led by Kari Berg, a game-designer working with VR. The course will look at games."),
               "A theme. The course will look at games.")
  expect_equal(an("aho", "Supervised by Professor Ola Dahl and OICL's PhD candidates, this course provides"),
               "Supervised by OICL's PhD candidates, this course provides")
  # a semester opening a sentence goes; a past event stays
  expect_equal(an("aho", "A new theme each year. In 2023 the course will focus on games."),
               "A new theme each year. The course will focus on games.")
  expect_equal(an("aho", "The second. In the fall of 2024, Re-Store explored a museum."), "The second. Re-Store explored a museum.")
  expect_equal(an("aho", "In the early months of 2025, fires raged across Los Angeles."),
               "In the early months of 2025, fires raged across Los Angeles.")
  expect_equal(an("aho", "Weekly seminars led by OCCAS teachers will present approaches."),
               "Weekly seminars led by OCCAS teachers will present approaches.")
  # without a colon the words are content
  expect_equal(an("uit", "Lærere og elever i skolen skal samarbeide."), "Lærere og elever i skolen skal samarbeide.")
  expect_equal(an("nord", "Undervisere i nettstudier vil ha andre utfordringer."), "Undervisere i nettstudier vil ha andre utfordringer.")
  expect_equal(an("uio", "Kontakt.\n\nAndre undervisere:\n\nOla Nordmann\nKari Berg (USN)\nKostnader ved å ta emnet"),
               "Kontakt.\n\nKostnader ved å ta emnet")
})

test_that("a cohort label, a quality system's period and a change's date go; a crisis's years stay", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  expect_equal(an("ldh", "BSY-221 Farmakologi\n\nGjelder BIS24\nOm emnet"), "BSY-221 Farmakologi\n\nOm emnet")
  expect_equal(an("barrattdue", "Emnet evalueres i henhold til Kvalitetssikringssystem for Høyskolen X 2023-2027\nNeste"),
               "Emnet evalueres i henhold til Kvalitetssikringssystem for Høyskolen X\nNeste")
  expect_equal(an("onh", "Emnets tittel ble endret i juni 2019. Tittel gjeldende frem til endring var Y."),
               "Emnets tittel ble endret. Tittel gjeldende frem til endring var Y.")
  expect_equal(an("onh", "ikke minst i etterkant av finanskrisen i 2007-08. I faget"),
               "ikke minst i etterkant av finanskrisen i 2007-08. I faget")
  expect_equal(an("onh", "Pensum gjelder i 2007-08. I faget"), "Pensum gjelder. I faget")
})

test_that("dated activities, deadlines with 'by', weekly hours and staff clauses go; yearless deadlines stay", {
  an <- function(inst, x) anonymize_text(inst, x, .progress = FALSE)
  # aho: a deadline after "by" with its year, and the date closing an activity line
  expect_equal(an("aho", "Preparation of Reading list. Minimum 50 titles by January 14, 2026\n\nNeste"),
               "Preparation of Reading list. Minimum 50 titles\n\nNeste")
  expect_equal(an("aho", "Preparation of Literature review by 30 April 2026."), "Preparation of Literature review.")
  expect_equal(an("aho", "Presentation of Research Design (final presentation), May 7 2026\nExamination"),
               "Presentation of Research Design (final presentation)\nExamination")
  expect_equal(an("aho", "Chairing the discussion in one session of the AHO Colloquium, 6 November.\nExamination"),
               "Chairing the discussion in one session of the AHO Colloquium.\nExamination")
  # a yearless deadline, a reference's date and a sentence opened by "By" stay
  expect_equal(an("aho", "Submit by 15 October."), "Submit by 15 October.")
  expect_equal(an("nord", "The thesis should be submitted by May 15th or November 1st."),
               "The thesis should be submitted by May 15th or November 1st.")
  expect_equal(an("aho", "Dezeen, 7 May 2021."), "Dezeen, 7 May 2021.")
  # a range of bare hours before a weekly weekday; a span of years or grades stays
  expect_equal(an("aho", "Forelesning fra 9-12 hver mandag formiddag i auditoriet."),
               "Forelesning hver mandag formiddag i auditoriet.")
  expect_equal(an("uib", "Elever fra 5-10 trinn hver mandag."), "Elever fra 5-10 trinn hver mandag.")
  # a staff clause closing a sentence goes whole; a role before other words stays
  expect_equal(an("nord", "Emnet gis i Tromsø, og emneansvarlig er Kari Nordmann.\nNeste"), "Emnet gis i Tromsø.\nNeste")
  expect_equal(an("nord", "Studentene og faglærer er i dialog."), "Studentene og faglærer er i dialog.")
  # a sentence that is only the clause goes whole
  expect_equal(an("uib", "Tema for hausten er \"Estetikk\". Emneansvarleg er Kari Nordmann.\nNeste"),
               "Tema for hausten er \"Estetikk\".\nNeste")
  expect_equal(an("uib", "Kursansvarlig er Kari Nordmann. Undervisning foregår i fellesskap med Ola Dahl."),
               "Undervisning foregår.")
  expect_equal(an("uib", "Emneansvarlig er instituttet."), "Emneansvarlig er instituttet.")
  # uib: names in capitals after "Lærere:"; a teacher the teaching is shared with
  expect_equal(an("uib", "Undervisning\nLærere: KARI NORDMANN, OLA DAHL-BERG\nNeste"), "Undervisning\nNeste")
  expect_equal(an("uib", "Undervisning foregår i fellesskap med Kari Nordmann."), "Undervisning foregår.")
  expect_equal(an("uib", "Undervisning foregår i fellesskap med MUSP123."), "Undervisning foregår i fellesskap med MUSP123.")
  # hiof: a part between role and colon; a revision's month and year
  expect_equal(an("hiof", "Innhold.\nKursansvarlig - engelsk del: Kari Nordmann\nNeste"), "Innhold.\nNeste")
  expect_equal(an("hiof", "Litteraturlisten er sist revidert i mars 2019. Bok"), "Litteraturlisten er sist revidert. Bok")
  expect_equal(an("hiof", "Forskriften ble sist revidert i mars 2019."), "Forskriften ble sist revidert i mars 2019.")
  # a title and a name alone in brackets go anywhere; a bracket without a title stays
  expect_equal(an("ntnu", "Velg to tema: Anvendt bergmekanikk (professor Kari Nordmann), Gruvedrift (førsteamanuensis Ola Dahl)."),
               "Velg to tema: Anvendt bergmekanikk, Gruvedrift.")
  expect_equal(an("uio", "Documentation should be sent to the course coordinator (professor Kari Nordmann)."),
               "Documentation should be sent to the course coordinator.")
  expect_equal(an("uio", "Read Hamlet (Penguin Classics) and FEM (Finite Element Method)."),
               "Read Hamlet (Penguin Classics) and FEM (Finite Element Method).")
})

test_that("names with an apostrophe or a lower-case particle go after staff labels; the words stay elsewhere", {
  an <- function(inst, x) anonymize_text(inst, x)
  # an apostrophe before a capital, typographic too, and particles between two parts
  expect_equal(an("uia", "Innhold\nCourse Leader: Sean O'Brien\nNeste"), "Innhold\nNeste")
  expect_equal(an("uia", "Innhold\nCourse Leader: Amara N’Diaye\nNeste"), "Innhold\nNeste")
  expect_equal(an("uib", "Innhold\nEmneansvarlig\nKari van der Berg\nNeste"), "Innhold\nNeste")
  expect_equal(an("uib", "Innhold\nEmneansvarlig\nSiobhan O'Neill\nNeste"), "Innhold\nNeste")
  expect_equal(an("nmbu", "Innhold\nEmneansvarlig:\nOla de Souza\nNeste"), "Innhold\n\nNeste")
  expect_equal(an("uio", "Spørsmål avklares med faglærer Ali ibn Rashid og Kari Nordmann."),
               "Spørsmål avklares med faglærer.")
  expect_equal(an("uit", "Innhold\nLecturers: Kari Nordmann and Ola de Vries.\nNeste"), "Innhold\nNeste")
  expect_equal(an("usn", "Godkjent av dekan Priya D'Souza."), "Godkjent av dekan.")
  expect_equal(an("usn", "Innhold\nKari van Dahl (Emneansvarlig)\nNeste"), "Innhold\nNeste")
  # particles and apostrophes in ordinary text, titles, places and references stay
  keep <- c("Elevene lærer om de Forente Nasjoner og om da Vinci.",
            "Lærere og elever i skolen arbeider med de Nordiske landene.",
            "Ekskursjon til Cerro de la Máscara og Rio de Janeiro.",
            "Van de Walle, J. (2015). Elementary and Middle School Mathematics.",
            "Teaching mathematics: L'Hôpital's rule and O'Neill's theorem.")
  expect_equal(an(rep("uib", length(keep)), keep), keep)
  expect_equal(an("uit", "Faglærer vil gi nærmere orientering om pensum."), "Faglærer vil gi nærmere orientering om pensum.")
})

test_that("a name before a unit under a role heading, 'lecturers will be' and 'led by' names go; units and groups stay", {
  an <- function(inst, x) anonymize_text(inst, x)
  # a role heading over a titled name followed by a unit without a comma
  expect_equal(an("uib", "Innhold\nEmneansvarlig\nProfessor Kari van der Berg Senter for vitskapsteori (SVT)\nNeste"),
               "Innhold\nNeste")
  expect_equal(an("uib", "Innhold\nEmneansvarlig\nSenter for vitskapsteori (SVT)\nNeste"),
               "Innhold\nEmneansvarlig\nSenter for vitskapsteori (SVT)\nNeste")
  # English "lecturers will be" before names; before a verb or a group it is prose
  expect_equal(an("uio", "The main lecturers will be Kari Nordmann, Ola Dahl and Per de Vries from the centre."),
               "The main lecturers will be from the centre.")
  expect_equal(an("uio", "Guest lecturers will be invited. The lecturer will be announced."),
               "Guest lecturers will be invited. The lecturer will be announced.")
  # "leia av" / "ledes av", with words between, before names; a group or a place stays
  expect_equal(an("uib", "Seminaret blir leia av kunstnarane Kari Nordmann og Ola Dahl frå KMD."),
               "Seminaret blir leia av kunstnarane frå KMD.")
  expect_equal(an("ntnu", "Kurset ledes av Dr. Kari Nordmann. Kurset består av forelesninger."),
               "Kurset ledes av. Kurset består av forelesninger.")
  keep <- c("Undervisningen ledes av lærere fra Høgskolen i Oslo og Akershus.",
            "Kurset ledes av Forskerskolens styre.",
            "Landet ble delt i to soner ledet av henholdsvis Sovjetunion og USA.",
            "Prosjektet er ledet av Norsk Sykepleierforbund.",
            "Gruppene blir leia av studentane sjølve.")
  expect_equal(an(rep("uib", length(keep)), keep), keep)
})

test_that("'innspel frå <profession>', '<role>, Dr.', 'taught by' and '<role> (<name>, <place>)' names go; groups and institutions stay", {
  an <- function(inst, x) anonymize_text(inst, x)
  # input from a profession and a name, twice; the words stay
  expect_equal(an("uib", "Det vil kome innspel frå kunstnaren Kari Nordmann og arkitekten Ola Dahl frå BAS, blant andre."),
               "Det vil kome innspel frå kunstnaren og arkitekten frå BAS, blant andre.")
  # a comma after the role word
  expect_equal(an("ntnu", "Individuell veiledning fra faglærer, Dr. Kari Nordmann. Videre seminarer."),
               "Individuell veiledning fra faglærer. Videre seminarer.")
  # "held/given/taught by" after a teaching word, with titles
  expect_equal(an("uit", "Lecturers will be held by Professor Kari Nordmann, Ola Dahl and others."),
               "Lecturers will be held by and others.")
  expect_equal(an("uio", "Lectures will be given by Prof. Dr. Kari Nordmann, Professor of Finance."),
               "Lectures will be given by, Professor of Finance.")
  expect_equal(an("uit", "The course will be taught by PhD student Ola Dahl of the institute."),
               "The course will be taught by PhD student of the institute.")
  # a list closing with ", and"
  expect_equal(an("usn", "The course will be taught by Kari Nordmann, Ola Dahl, and Per Hansen, at the institute."),
               "The course will be taught by, at the institute.")
  # a name in brackets after a role, with a place
  expect_equal(an("uit", "Den første dagen skal en invitert gjesteforeleser (Kari Nordmann, Roskilde) holde seminar."),
               "Den første dagen skal en invitert gjesteforeleser holde seminar.")
  keep <- c("Arbeidet dokumenteres i en felles tekst der innspill fra den enkelte inngår.",
            "Kulturen var sterkt preget av innspill fra den jødiske gruppen.",
            "Problemstillingen avtales med veileder, Handelshøgskolen ved UiT godkjenner den.",
            "The course is given by Sør-Trøndelag University College (HiST).",
            "Lectures will be held by Institute of Psychology employees and Yale Child Study Center staff.",
            "Seminars will be led by two teachers co-teaching.",
            "The civil rights movement led by Martin Luther King.",
            "Forelesninger (foreleser), seminar og veiledning (veileder).",
            "She is a Lecturer (Assistant Professor) in Climate Justice.",
            "Dean, Kenda Creasy (2004). Practicing Passion. Grand Rapids: Eerdmans.")
  expect_equal(an(rep("uit", length(keep)), keep), keep)
})

test_that("uib art pages: module and teacher labels, names in capitals and staff lists go; course text stays", {
  an <- function(inst, x) anonymize_text(inst, x)
  # nynorsk module label, singular and nynorsk teacher labels, guest teachers
  expect_equal(an("uib", "Kunst\nModulansvarleg: Kari María Nordmann Dahl\nLærer: Prof. Ola Dahl-Berg\nMål og innhold"),
               "Kunst\nMål og innhold")
  expect_equal(an("uib", paste0("Tekst\nLærarar: Kari O’Dahl (emneansvarleg), Ola Berg, Per Lie\n",
                                "Undervisar: Kari Nordmann (emneansvarleg), Ola Dahl (design)\n",
                                "Gjestelærere: Ola Dahl, professor i musikkterapi, KMD + andre\nNeste")), "Tekst\nNeste")
  # a name in capitals filling the line after a role and its colon
  expect_equal(an("uib", "Emnebeskrivelse\nEmneansvarlig: KARI NORDMANN-DAHL\nNeste"), "Emnebeskrivelse\nNeste")
  expect_equal(an("uib", "Emnebeskrivelse\nEmneansvarlig: PÄIVI NORDMANN\nNeste"), "Emnebeskrivelse\nNeste")
  # a teacher heading over name lines with a field, capitalised or not
  expect_equal(an("uib", "Form and Friction\n\nTeachers:\n\nKari Nordmann (kunst)\n\nOla Dahl, Professor in Performance\nMål og innhold"),
               "Form and Friction\n\nMål og innhold")
  expect_equal(an("uib", "Utflukt.\n\nUNDERVISNINGSPERSONALE:\n\nProfessor Kari Nordmann\n\nFørsteamanuensis Ola Dahl\n\nVurdering"),
               "Utflukt.\n\nVurdering")
  expect_equal(an("uib", "Module leader:\nKari Nordmann, Professor – Text-based Art\nMål og innhold"), "Mål og innhold")
  # a name and its title alone on a line: a staff list
  expect_equal(an("uib", paste0("An exchange project between Bergen and Poland, with:\n\nKari Nordmann, professor in textile\n\n",
                                "Ola Dahl, associate professor in sculpture/installation\n\nKari Berg, førsteamanuensis - skulptur\n\nMål")),
               "An exchange project between Bergen and Poland, with:\n\nMål")
  # "Professor II", "Professor, dr." and a name before a dash and an institution
  expect_equal(an("uib", "Emneansvarlig\nProfessor II Ola Dahl.\nAdministrativt ansvarlig"), "Administrativt ansvarlig")
  expect_equal(an("uib", "Emneansvarlig\nCourse leader: Professor, dr. Ola Dahl, PhD /\nAdministrativt ansvarlig"),
               "Administrativt ansvarlig")
  expect_equal(an("uib", "Emneansvarlig\nKari Nordmann - UiT\n\nOla Dahl - NTNU\nAdministrativt ansvarlig"),
               "Administrativt ansvarlig")
  # uit: an abbreviated title; in a flattened schedule the next session stays
  expect_equal(an("uit", "Kalkulator\n\nEmneansvarlig: Førsteaman. Kari Nordmann\n\nEksamen"), "Kalkulator\n\nEmneansvarlig:\n\nEksamen")
  expect_equal(an("uit", "Litt: Acton 1996.\nLærer: Ola Dahl 27/1 Det store spranget fremover.\nNeste"),
               "Litt: Acton 1996.\n27/1 Det store spranget fremover.\nNeste")
  keep <- c("Lærer: TBA", "Undervisar:TBA", "Faglærer: Utleverte kompendier",
            "Emneansvarlig: Fagseksjon for klaver, akkompagnement, gitar og akkordeon.",
            "Emneansvarlig: CEMPE.", "Focus area: PAINTING / VIDEO / PHOTOGRAPHY",
            "Inkludert HMS: KERAMIKK VERKSTED, GLASUR LAB",
            "Studenten lærer: Grunnleggende Teknikker i maling.",
            "Lærere og elever i skolen skal samarbeide.",
            "Teachers: the major players in the education process",
            "Rosalind Krauss, The Originality of the Avant-Garde. Cambridge: MIT Press, 1985.",
            "Roman. Kari Nordmann skrev boka.")
  expect_equal(an(rep("uib", length(keep)), keep), keep)
})
