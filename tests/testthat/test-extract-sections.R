# Tests for section extraction — R/section_heading_map.R, R/extract_sections.R

# --- Heading map ---

test_that("headings found unmapped in the 2026-10-01 audit are mapped", {
  expect_equal(match_heading_to_section("Obligatorisk aktivitet"), "coursework_requirements")
  expect_equal(match_heading_to_section("Knowledge"), "learning_outcomes")
  expect_equal(match_heading_to_section("Skills"), "learning_outcomes")
  expect_equal(match_heading_to_section("General competence"), "learning_outcomes")
  expect_equal(match_heading_to_section("Form of assessment"), "assessment")
  expect_equal(match_heading_to_section("Arbeids- og undervisingsformer"), "teaching_methods")
  expect_equal(match_heading_to_section("Arbeidsform og organisering"), "teaching_methods")
  expect_equal(match_heading_to_section("Faget i praksis"), "teaching_methods")
  expect_equal(match_heading_to_section("Innleiing"), "course_content")
})

test_that("headings of the English-only HVL pages are mapped", {
  expect_equal(match_heading_to_section("Compulsory learning activities"), "coursework_requirements")
  expect_equal(match_heading_to_section("Entry requirements"), "prerequisites")
  expect_equal(match_heading_to_section("Recommended previous knowledge"), "prerequisites")
})

test_that("headings of Nord's English pages are mapped", {
  expect_equal(match_heading_to_section("Course description"), "course_content")
  expect_equal(match_heading_to_section("Learning activities"), "teaching_methods")
  expect_equal(match_heading_to_section("Exam description"), "assessment")
  expect_true(is.na(match_heading_to_section("Course evaluation")))
})

test_that("headings of NTNU's English pages are mapped", {
  expect_equal(match_heading_to_section("Learning methods and activities"), "teaching_methods")
  expect_equal(match_heading_to_section("Further on evaluation"), "assessment")
  expect_equal(match_heading_to_section("Required previous knowledge"), "prerequisites")
  expect_equal(match_heading_to_section("Course materials"), "reading_list")
  expect_equal(match_heading_to_section("Compulsory assignments"), "coursework_requirements")
  expect_equal(match_heading_to_section("Department with academic responsibility"), ".drop")
  expect_true(is.na(match_heading_to_section("Contact information")))
})

test_that("headings of NLA's English pages are mapped like their Norwegian ones", {
  expect_equal(match_heading_to_section("Introduction"), "course_content")
  expect_equal(match_heading_to_section("Teaching and learning methods"), "teaching_methods")
  expect_equal(match_heading_to_section("Practice"), "teaching_methods")
  expect_equal(match_heading_to_section("Final assessment"), "assessment")
  expect_equal(match_heading_to_section("Assessment language"), "assessment")
  expect_equal(match_heading_to_section("Permitted aids under examination"), "assessment")
  expect_equal(match_heading_to_section("Syllabus"), "reading_list")
  expect_equal(match_heading_to_section("Progression requirements"), "prerequisites")
  expect_true(.is_label_heading("Assessment language"))
  expect_true(is.na(match_heading_to_section("Scope")))
})

test_that("headings of USN's English pages are mapped like their Norwegian ones", {
  expect_equal(match_heading_to_section("Course is part of these studies"), ".drop")
  expect_equal(match_heading_to_section("Approved course plan"), ".drop")
  expect_equal(match_heading_to_section("Change description"), ".drop")
  expect_equal(match_heading_to_section("Participation/Compulsory work"), "coursework_requirements")
  expect_equal(match_heading_to_section("Compulsory Activity"), "coursework_requirements")
  expect_equal(match_heading_to_section("Compulsory activity and compulsory attendance"),
               "coursework_requirements")
  expect_equal(match_heading_to_section("Forms of assessment"), "assessment")
  expect_equal(match_heading_to_section("Supervised professional training"), "teaching_methods")
  # like "Annet"
  expect_true(is.na(match_heading_to_section("Miscellaneous")))
})

test_that("short English sub-headings only match exactly", {
  expect_equal(match_heading_to_section("Required prerequisite knowledge"), "prerequisites")
  expect_true(is.na(match_heading_to_section("Digital skills course")))
})

test_that("a table of contents is not course content", {
  expect_equal(match_heading_to_section("Innholdsfortegnelse"), ".drop")
  expect_equal(match_heading_to_section("Innhold"), "course_content")
})

test_that("language metadata headings are not filed as assessment", {
  # the field of both languages is out by the heading map (inn); uit's
  # `section_headings` take its exam language to assessment (below)
  expect_equal(match_heading_to_section("Undervisnings- og eksamensspråk"), ".drop")
  expect_equal(match_heading_to_section("Language of instruction and examination"), ".drop")
  expect_true(is.na(match_heading_to_section("Language of instruction")))
  expect_equal(match_heading_to_section("Eksamensspråk"), "assessment")
})

test_that("uit: the exam language of 'Undervisnings- og eksamensspråk' joins assessment", {
  el <- function(x) .exam_language_text(paste0("Undervisnings- og eksamensspråk\n", x))
  # exam-language sentences and bare values stay, under the label
  keep <- c("Norsk", "Norsk.", "English", "Norwegian, or English by request", "Norsk og russisk.",
            "Skandinaviske språk.", "Bokmål", "Undervisnings- og eksamensspråket er norsk",
            "Eksamensspråket er norsk.", "Eksamen gis på norsk.",
            "Besvarelsen kan skrives på norsk eller engelsk.", "The exam can be answered in English.",
            "Language of instruction and examination: English.",
            "The thesis must be written in English.", "Mastergradsoppgaven kan skrives på engelsk eller på et skandinavisk språk.",
            "Det kan etter søknad tillates å levere på engelsk, svensk eller dansk.", "Testspråket er norsk.",
            "Undervisning og eksamensoppgaver vil gis på norsk, men pensumlitteraturen kan være på engelsk.")
  for (x in keep) expect_equal(el(x), paste0("Undervisnings- og eksamensspråk\n", x), label = x)
  # the teaching, supervision or syllabus language alone goes, and the label with it
  go <- c("Undervisningsspråket er norsk.", "The language of instruction is English.",
          "Samisk kan benyttes når alle parter er samiskspråklig.", "Emnet er norskspråklig.",
          "Pensum er skrevet på nordisk og engelsk.", "The curriculum is written in both Nordic languages and English.",
          "Undervisning/veiledning knyttet til bachelorgradsoppgaver i engelsk blir gitt på engelsk.",
          "Oppgaveseminaret foregår vanligvis på norsk.", "Error rendering component")
  for (x in go) expect_equal(el(x), "", label = x)
  # in one field, the exam sentence stays alone
  expect_equal(el(paste("The language of instruction is English and all of the syllabus material is in English.",
                        "Examination questions will be given in English, but may be answered either in English",
                        "or a Scandinavian language.")),
               paste("Undervisnings- og eksamensspråk\nExamination questions will be given in English, but may",
                     "be answered either in English or a Scandinavian language."))
  expect_equal(el("Det blir i hovedsak undervist på norsk. Samisk språk kan benyttes der alle forstår samisk.\nEksamensspråket er norsk."),
               "Undervisnings- og eksamensspråk\nEksamensspråket er norsk.")

  # on a page: after the page's own assessment, also as its only assessment;
  # the course plan does not change
  page <- function(lang) paste0(
    "<div id='maincontents'><h2>Undervisning og pensum</h2><p>Forelesninger og seminarer.</p>",
    "<h3>Undervisnings- og eksamensspråk</h3><p>", lang, "</p>",
    "<h2>Eksamen</h2><p>Skoleeksamen, 4 timer.</p></div>")
  cfg <- get_institution_config("uit")
  sec <- function(html) {
    s <- extract_sections(cfg, html, NA_character_, "X-1")
    stats::setNames(s$raw_text, s$section)
  }
  s <- sec(page("Norsk"))
  expect_equal(s[["assessment"]], "Skoleeksamen, 4 timer.\n\nUndervisnings- og eksamensspråk\nNorsk")
  expect_equal(s[["teaching_methods"]], "Forelesninger og seminarer.")
  s <- sec(page("Undervisningsspråket er norsk."))
  expect_equal(s[["assessment"]], "Skoleeksamen, 4 timer.")
  s <- sec(sub("<h2>Eksamen</h2><p>Skoleeksamen, 4 timer.</p>", "",
               sub("<h3>Undervisnings- og eksamensspråk</h3>", "<h3>Language of instruction and examination</h3>",
                   page("English"))))
  expect_equal(s[["assessment"]], "Language of instruction and examination\nEnglish")
  b <- page_blocks(page("Norsk"), NA, .block_cfg(cfg))
  expect_equal(.blocks_text(b), paste("Undervisning og pensum", "Forelesninger og seminarer.",
                                      "Undervisnings- og eksamensspråk", "Norsk", "Eksamen", "Skoleeksamen, 4 timer.",
                                      sep = "\n\n"))
  # elsewhere the field stays out (inn)
  s <- extract_sections(get_institution_config("inn"), sub("maincontents", "x", page("Norsk")), NA_character_, "X-1")
  expect_false(any(grepl("språk|Norsk", s$raw_text)))
})

# --- Placeholder rows ---

test_that("placeholder and pointer-only rows are dropped", {
  drop <- c("Ingen", "Ingen.", "Ingen Ingen", "Ingen krav", "Ingen spesielle krav.",
            "None", "-", "...", ".", "- -", "x x",
            "Se fagplanen.", "Se fagplanen. Se fagplanen.", "Ingen. Se fagplanen.",
            "Sjå fagplanen.", "Se programplan", "Se emnearkivet",
            "Ingen emner i programmet",
            "Ingen pensumliste tilgjengelig for dette emnet",
            "No reading list available for this course",
            "Gjeldende litteraturliste for 2024 Høst finner du i Leganto",
            "Gjeldende litteraturliste for HØST 2022 finner du i Leganto.",
            "Litteratur og faglige ressurser finner du her.",
            "Emnebeskrivelsen finnes kun på engelsk, gå til våre engelske nettsider ved å klikke \"English\" øverst i menyfeltet.",
            "Emnebeskrivelsen finnes kun på engelsk. Gå til våre engelske nettsider ved å klikke på \"English\" øverst i menyfeltet.",
            "Dette emnet er kun beskrevet på engelsk. Klikk på \"English\" for å få fram emneplanen",
            "Dette emner er kun beskrevet på engelsk. Klikk på \"English\" øverst til høgre for å få fram beskrivelsen.",
            "Dette emnet er berre skildra på engelsk. Klikk på knappen \"English\" oppe til høgre på sida, for å få fram den engelske visninga.",
            "Se engelske nettsider for mer informasjon",
            "Emnet foregår på engelsk. Se engelske nettsider ved å velge engelsk språk.",
            "See English version.", "See English Version", "se engelsk beskrivelse", "Se engelsk beskrivelse.",
            "Se engelsk tekst.", "Se engelsk versjon Se engelsk versjon", "Se engelsk versjon / See English version",
            "Emnet undervises på engelsk. Se engelsk versjon for emnebeskrivelse.",
            "Se emnets engelske nettside \u0096 International MSc", "See the course's English website - International MSc",
            "Se beskrivelse på engelsk.", "Cf. English description", "Vennligst se engelsk versjon",
            "Oppgis ved semesterstart. Se engelsk versjon.", "Emnebeskrivelsen er kun tilgjengelig på engelsk.",
            "Emneomtale finnast kunn på engelsk, gå til våre engelske heimesider ved å klikke \"English\" øvst i menyfeltet.",
            "Emneskildringa finst berre på engelsk. Denne finn du ved å velja språk øverst til høgre.",
            "Dette emnet er kun skildra på engelsk. Klikk på \"English\" øvst til høgre for å få fram skildringa.",
            "Dette emnet vert undervist på engelsk. For å sjå emneskildringa, klikk på \"English\" øvst til høgre.",
            "Dette emnet undervises på engelsk, klikk på \"English\" øverst til høgre for å få fram beskrivelsen.",
            "Dette emnet er på engelsk. Klikk på \"English\" øvst til høgre for å få fram emneskildringa!",
            "Dette emnet er bare beskrevet på engelsk.", "Emneplanen er kun tilgjengelig på engelsk.",
            "Dette emnet kan du lese om på dei engelske nettsidene våre.",
            "Du finn informasjon om dette emnet på dei engelske nettsidene våre.",
            "Informasjon om emnet finn du på dei engelske nettsidene våre.", "Sjå den engelske sida vår for meir informasjon.",
            "Gå til våre englske nettsider ved å klikke \"English \" øverst til høyre i menyfeltet.",
            "Kursinformasjon finnes kun på engelsk. Se informasjon på https://www.hvl.no/en/studies-at-hvl/study-programmes/courses/phdh913.",
            "You can read about this course on our English website.",
            "This course will be taught in English, please see the English version of the course description.",
            "To find information about the course you have to change language to English up in the right corner of the page.",
            "For English course descripton, choose \"English\" at the top of the menu bar .",
            "The course description is available in English only. Go to our English website by clicking \"English\" at the top of the menu bar.")
  for (t in drop) expect_false(.keep_section_row(t, "reading_list"), label = t)
  # a pointer after plan text stays (ntnu MACS490)
  expect_true(.keep_section_row("Bestått MACS4900\n\nSe engelsk beskrivelse for mer utfyllende informasjon.",
                                "prerequisites"))
  # the teaching language is not a pointer (hvl MGUEN201)
  expect_true(.keep_section_row("Emnet foregår på engelsk.", "course_content"))
  expect_true(.keep_section_row("Emnet undervises på engelsk om 3 eller flere utvekslingsstudenter velger emnet.",
                                "course_content"))
  expect_true(.keep_section_row(paste("All undervisning i emnet foregår på engelsk, og språkøvingsaspektet",
                                      "står sentralt i studentenes arbeid."), "course_content"))
})

test_that("rows with real content are kept", {
  keep <- c("Ingen utover opptakskravet.",
            "Ingen forkunnskaper, men emnet bygger på MGL101.",
            "Se fagplanen for detaljer. Studentene skriver en refleksjonslogg.",
            "Pensum er på opptil 500 sider.",
            "Forelesninger og seminarer.",
            "Litteraturliste finner du i Leganto. I tillegg: Imsen, G. (2020). Elevens verden.")
  for (t in keep) expect_true(.keep_section_row(t, "reading_list"), label = t)
})

# --- Sub-headings and .drop ---

html_cfg <- function(sub = NULL, heading = "h2") {
  list(reader = "html", container = "main", heading = heading, sub = sub)
}
sections_of <- function(html, cfg) {
  out <- page_sections(page_blocks(html, NA, cfg), NA, cfg)
  stats::setNames(out$raw_text, out$section)
}
text_sections <- function(txt, text_header = NULL) {
  cfg <- list(reader = "text", text_header = text_header)
  page_sections(page_blocks(NA, txt, cfg), txt, cfg)
}

test_that("nynorsk headings of Nord and USN are mapped like their bokmål ones (2026-12-01)", {
  expect_equal(match_heading_to_section("Læringsaktivitetar og undervisingsmetodar"), "teaching_methods")
  expect_equal(match_heading_to_section("Omtale av emnet"), "course_content")
  expect_equal(match_heading_to_section("Læringsaktivitetar"), "teaching_methods")
  expect_equal(match_heading_to_section("Obligatoriske aktivitetar"), "coursework_requirements")
  # the plural of the coursework heading is coursework, not teaching (hvl)
  for (h in c("Obligatoriske læringsaktivitetar i dette emnet:", "Obligatoriske læringsaktiviteter",
              "Deltaking i obligatoriske læringsaktivitetar", "Obligatorisk læringsaktivitet"))
    expect_equal(match_heading_to_section(h), "coursework_requirements")
  expect_equal(match_heading_to_section("Obligatoriske læringsaktiviteter", word_start = TRUE), "coursework_requirements")
  expect_equal(match_heading_to_section("Læringsaktiviteter"), "teaching_methods")
  # nord: the OD paragraph under the teaching methods moves to coursework
  s <- sections_of("<main><h2>Læringsaktivitetar og undervisingsmetodar</h2><p>Førelesingar og gruppearbeid.</p>
    <p>Obligatorisk deltaking (OD) tyder at du må delta på minst 80 % av undervisninga.</p></main>", html_cfg())
  expect_equal(s[["teaching_methods"]], "Førelesingar og gruppearbeid.")
  expect_equal(s[["coursework_requirements"]], "Obligatorisk deltaking (OD) tyder at du må delta på minst 80 % av undervisninga.")
})

test_that("uib: Utfyllende kursomtale is teaching, Utfyllende semesteromtale content (2026-12-01)", {
  expect_equal(match_heading_to_section("Utfyllende kursomtale"), "teaching_methods")
  expect_equal(match_heading_to_section("Utfyllende semesteromtale"), "course_content")
  s <- sections_of("<main><h2>Kursinnhold</h2><p>Kvalitative metodar.</p><h2>Utfyllende kursomtale</h2>
    <p>Undervisning: 15 timar seminar fordelt på 3 samlingar</p></main>", html_cfg())
  expect_equal(s[["course_content"]], "Kvalitative metodar.")
  expect_equal(s[["teaching_methods"]], "Undervisning: 15 timar seminar fordelt på 3 samlingar")
  # the module text not yet published, and the pointer to the English page,
  # are placeholders
  for (t in c("Utfyllande semesteromtale for komande semester vil bli publisert så snart som råd er.",
              "Utfyllande semesteromtale for våren 2026 vil bli publisert så snart som råd er.",
              "Sjå den engelske kursomtalen."))
    expect_true(.is_placeholder_text(t))
})

test_that("the grading scale (uib) and the AI category (nmbu) are assessment lines", {
  for (h in c("Karakterskala", "Om bruk av KI")) {
    expect_equal(match_heading_to_section(h), "assessment")
    expect_true(.is_label_heading(h))
  }
  s <- sections_of("<main><h2>Vurderingsformer</h2><p>Munnleg eksamen.</p>
    <h2>Karakterskala</h2><p>A-F</p></main>", html_cfg())
  expect_equal(s[["assessment"]], "Munnleg eksamen.\n\nKarakterskala\nA-F")
})

test_that("an emphasised paragraph that equals a heading starts a section", {
  html <- "<main>
    <h2>Innhold</h2><p>Motorisk utvikling.</p>
    <p><em>Faget i praksis</em></p><p>Studentene planlegger en økt.</p>
    <h2>Undervisningsformer</h2><p>Forelesninger.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(s[["course_content"]], "Motorisk utvikling.")
  expect_match(s[["teaching_methods"]], "^Studentene planlegger en økt\\.")
  expect_match(s[["teaching_methods"]], "Forelesninger\\.$")
  # Without a sub-heading selector the old behaviour is unchanged.
  s0 <- sections_of(html, html_cfg())
  expect_match(s0[["course_content"]], "Faget i praksis")
})

test_that("sentences and list items never act as sub-headings", {
  html <- "<main><h2>Innhold</h2>
    <p>Vurdering skjer ved eksamen.</p><ul><li><p>Vurdering</p></li></ul>
    <p>Klasseledelse.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(names(s), "course_content")
  expect_match(s[["course_content"]], "Klasseledelse")
})

test_that("paragraphs in an accordion <li> that holds a section heading split", {
  html <- "<main><ul>
    <li><h2>Arbeidskrav og obligatoriske aktiviteter</h2><div>
      <p>To innleveringer.</p><ul><li><p>Vurdering</p></li></ul></div></li>
    <li><h2>Vurdering og eksamen</h2><div>
      <p>Individuell munnleg eksamen.</p>
      <p><strong>Ny/utsatt eksamen</strong></p>
      <p>Ny eksamen blir arrangert som ved ordinær eksamen.</p></div></li>
    <li><h2>Hjelpemidler ved eksamen</h2><div><p>Ingen.</p></div></li></ul></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(s[["assessment"]], "Individuell munnleg eksamen.\n\nHjelpemidler ved eksamen\nIngen.")
  # A list item inside the section is still not a sub-heading.
  expect_match(s[["coursework_requirements"]], "To innleveringer\\.\\s+Vurdering$")
})

test_that("a bold label after a dropped sub-heading returns to the parent", {
  html <- "<main><ul><li><h2>Vurdering og eksamen</h2><div>
    <p><strong>Vurdering for studentar som tar faget 1. og 2. studieår</strong></p>
    <p>Individuell prøveforelesing.</p>
    <p><strong>Ny/utsett eksamen</strong></p><p>Som ved ordinær eksamen.</p>
    <p><strong>Vurdering for studentar som tar faget 3. studieår</strong></p>
    <p>Individuell FoU-oppgåve.</p></div></li></ul></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_false(grepl("ordinær", s[["assessment"]]))
  expect_match(s[["assessment"]], "^Vurdering for studentar som tar faget 1\\. og 2\\. studieår\n")
  expect_match(s[["assessment"]], "faget 3\\. studieår\nIndividuell FoU-oppgåve\\.$")
})

test_that("an emphasised lead that equals a heading splits its paragraph", {
  html <- "<main>
    <h2>Innhold</h2><p>Motorisk utvikling.</p>
    <p><em>Faget i praksis</em>I løpet av emnet planlegger studentene en økt.</p>
    <p><strong>Merk</strong> at dette ikke er en overskrift.</p>
    <h2>Vurdering</h2><p>Skriftlig eksamen.</p>
    <p><strong>Arbeidskrav:</strong> To innleveringer.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(s[["course_content"]], "Motorisk utvikling.")
  expect_match(s[["teaching_methods"]], "^I løpet av emnet planlegger studentene en økt\\.")
  expect_match(s[["teaching_methods"]], "Merk at dette ikke er en overskrift\\.$")
  expect_equal(s[["assessment"]], "Skriftlig eksamen.")
  expect_equal(s[["coursework_requirements"]], "To innleveringer.")
})

test_that("a heading on its own line inside a <p> splits it", {
  html <- "<main><h2>Innhold</h2>
    <p>Bærekraftig utvikling. <br>Faget i praksis </p>
    <p>I praksisperioden vektlegges utforskende arbeidsmåter.</p>
    <h2>Innhold</h2><p>Geografi.</p>
    <p>Faget i praksis<br>Emnet har et fagdidaktisk perspektiv.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(s[["course_content"]], "Bærekraftig utvikling.\n\nGeografi.")
  expect_match(s[["teaching_methods"]], "^I praksisperioden vektlegges")
  expect_match(s[["teaching_methods"]], "Emnet har et fagdidaktisk perspektiv\\.$")
})

test_that("the stock resit sentence is removed from assessment", {
  txt <- "Muntlig eksamen. Deleksamen 1: Ny/utsatt eksamen arrangeres som ved ordinær eksamen. Karakter A-F."
  out <- tibble::tibble(section = "assessment", raw_text = txt)
  expect_equal(.clean_sections(out, "oslomet")$raw_text, "Muntlig eksamen. Karakter A-F.")
})

test_that("an inline label for the open section stays as content", {
  html <- "<main><h2>Læringsutbytte</h2>
    <p><strong>Kunnskap</strong>Kandidaten har kunnskap om lesing.</p>
    <p><strong>Ferdigheter:</strong> Kandidaten kan planlegge.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_match(s[["learning_outcomes"]], "^Kunnskap\nKandidaten har kunnskap om lesing\\.")
  expect_match(s[["learning_outcomes"]], "\nFerdigheter:\nKandidaten kan planlegge\\.$")
})

test_that("sub-headings under an unmapped heading do not collect text", {
  html <- "<main><ul>
    <li><h2>Fagplan</h2><div><p>Læringsutbytte</p><p>Programmets mål.</p>
      <p>Arbeidskrav</p><p>Programmets krav.</p></div></li>
    <li><h2>Læringsutbytte</h2><div><p>Emnets mål.</p>
      <p>Kunnskap</p><p>Studenten kan lese.</p></div></li></ul></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(names(s), "learning_outcomes")
  # The group label naming the open section stays as content.
  expect_equal(s[["learning_outcomes"]], "Emnets mål.\nKunnskap\nStudenten kan lese.")
})

test_that("a section that points to the Fagplan takes its text from it", {
  html <- "<main><ul>
    <li><h2>Fagplan</h2><div><p><strong>Innledning</strong></p><p>Faget handler om kart.</p>
      <p><strong>Fagets arbeids- og undervisningsformer</strong></p>
      <p>Forelesninger og seminarer.</p><p>Ekskursjoner.</p>
      <p><strong>Vurdering</strong></p><p>Vurderingsformene er varierte.</p></div></li>
    <li><h2>Innhold</h2><div><p>Kart og klima.</p></div></li>
    <li><h2>Arbeids- og undervisningsformer</h2><div><p>Se fagplanen.</p></div></li>
    <li><h2>Arbeidskrav og obligatoriske aktiviteter</h2><div><p>Se fagplanen.</p></div></li>
    </ul></main>"
  cfg <- c(html_cfg("p"), list(pointer = list(
    heading = "Fagplan", lead = "Fagplanen sier:",
    sections = c(teaching_methods = "Fagets arbeids- og undervisningsformer"))))
  s <- sections_of(html, cfg)
  expect_equal(s[["teaching_methods"]],
               "Se fagplanen. Fagplanen sier:\nForelesninger og seminarer.\nEkskursjoner.")
  # sections without a sub-heading to read stay placeholders and are dropped
  expect_false("coursework_requirements" %in% names(s))
  expect_equal(s[["course_content"]], "Kart og klima.")
  # real teaching methods are left alone
  own <- sub("Se fagplanen.", "Gruppearbeid.", html, fixed = TRUE)  # the first is teaching methods
  expect_equal(sections_of(own, cfg)[["teaching_methods"]], "Gruppearbeid.")
})

test_that("the Fagplan's coursework rules join a coursework section of its own", {
  html <- "<main><ul>
    <li><h2>Fagplan</h2><div><p><strong>Innledning</strong></p><p>Faget handler om kart.</p>
      <p><strong>Arbeidskrav</strong></p><p>Gyldig fravær gir ikke fritak for arbeidskrav.</p>
      <p>Obligatorisk deltakelse</p><p>Det stilles krav om 80 % tilstedeværelse.</p>
      <p>Skikkethetsvurdering</p><p>Studenten vurderes gjennom hele studiet.</p></div></li>
    <li><h2>Innhold</h2><div><p>Kart og klima.</p></div></li>
    <li><h2>Arbeidskrav og obligatoriske aktiviteter</h2><div><p>To innleveringer.</p></div></li>
    </ul></main>"
  cfg <- c(html_cfg("p"), list(pointer = list(
    heading = "Fagplan", lead = "Fagplanen sier:",
    append = list(coursework_requirements = "Arbeidskrav"), stop = "^Skikkethetsvurdering")))
  rules <- paste0("Fagplanen sier:\nGyldig fravær gir ikke fritak for arbeidskrav.\n",
                  "Obligatorisk deltakelse\nDet stilles krav om 80 % tilstedeværelse.")
  # up to the stop label, not the suitability text after it
  expect_equal(sections_of(html, cfg)[["coursework_requirements"]],
               paste0("To innleveringer.\n\n", rules))
  # a course without coursework of its own, or with only a pointer, gets none
  # (practicum courses)
  for (own in c("", "<li><h2>Arbeidskrav og obligatoriske aktiviteter</h2><div><p>Se fagplanen.</p></div></li>")) {
    other <- sub("<li><h2>Arbeidskrav og obligatoriske aktiviteter</h2><div><p>To innleveringer.</p></div></li>",
                 own, html, fixed = TRUE)
    expect_false("coursework_requirements" %in% names(sections_of(other, cfg)))
    expect_equal(sections_of(other, cfg)[["course_content"]], "Kart og klima.")
  }
})

test_that("the Fagplan's practice parts make the practice section, pointers do not", {
  html <- "<main><ul>
    <li><h2>Fagplan</h2><div><p><strong>Praksistilknytning</strong></p><p>Studentene prøver ut kart i praksis.</p>
      <p><strong>Praksisopplæring</strong></p><p>Praksisopplæring er nærmere beskrevet i programplanen.</p>
      <p><strong>Skikkethetsvurdering</strong></p><p>Studenten vurderes gjennom hele studiet.</p></div></li>
    <li><h2>Innhold</h2><div><p>Kart og klima.</p></div></li></ul></main>"
  cfg <- c(html_cfg("p"), list(pointer = list(
    heading = "Fagplan", lead = "Fagplanen sier:",
    add = list(practice = c("Praksistilknytning", "Praksisopplæring")))))
  s <- sections_of(html, cfg)
  expect_equal(s[["practice"]], "Fagplanen sier:\nStudentene prøver ut kart i praksis.")
  expect_equal(s[["course_content"]], "Kart og klima.")
  # only the pointer: no practice
  ptr <- sub("Studentene prøver ut kart i praksis.", "Se programplanen.", html, fixed = TRUE)
  expect_false("practice" %in% names(sections_of(ptr, cfg)))
  # a page whose sections only point to the Fagplan gets none (practicum courses)
  shell <- sub("Kart og klima.", "Se fagplanen.", html, fixed = TRUE)
  expect_false("practice" %in% names(sections_of(shell, cfg)))
})

test_that("a Fagplan with plain-paragraph labels gives its parts too (oslomet 2020)", {
  html <- "<main><ul>
    <li><h2>Fagplan</h2><div><p>Innledning</p><p>Faget handler om kart.</p>
      <p>Praksistilknytning</p><p>Studentene prøver ut kart i praksis.</p>
      <p>Forskningsforankring</p><p>Undervisningen er forskningsbasert.</p>
      <p>Praksisopplæring</p><p>Studentene prøver ut kart i praksis.</p>
      <p>Fagets arbeids- og undervisningsformer</p>
      <p>Forelesninger og seminarer.</p>
      <p>Faste undervisningstimer er fordelt på:</p><p>Metodikk</p><p>Klassesang</p>
      <p>Studietur</p><p>Ekskursjoner.</p>
      <p>Arbeidskrav</p><p>Gyldig fravær gir ikke fritak for arbeidskrav.</p>
      <p>Faglig aktivitet med krav om deltakelse</p><p>Det stilles krav om 80 % tilstedeværelse.</p>
      <p>Vurderings-/eksamensformer</p><p>Se emneplanene.</p></div></li>
    <li><h2>Innhold</h2><div><p>Kart og klima.</p></div></li>
    <li><h2>Arbeids- og undervisningsformer</h2><div><p>Se fagplanen.</p></div></li>
    <li><h2>Arbeidskrav og obligatoriske aktiviteter</h2><div><p>To innleveringer.</p></div></li>
    </ul></main>"
  cfg <- c(html_cfg("p"), list(pointer = list(
    heading = "Fagplan", lead = "Fagplanen sier:",
    add = list(practice = c("Praksistilknytning", "Praksisopplæring")),
    sections = c(teaching_methods = "Fagets arbeids- og undervisningsformer"),
    append = list(coursework_requirements = c("Arbeidskrav", "Faglig aktivitet med krav om deltakelse")),
    stop = "^Vurderings-/eksamensformer", ends = "^(Innledning|Forskningsforankring)$")))
  s <- sections_of(html, cfg)
  # each part runs to the next part label (configured, `stop` or `ends`);
  # the short paragraphs a part lists stay in it; a text under two labels
  # goes in once
  expect_equal(s[["teaching_methods"]], paste0(
    "Se fagplanen. Fagplanen sier:\nForelesninger og seminarer.\n",
    "Faste undervisningstimer er fordelt på:\nMetodikk\nKlassesang\nStudietur\nEkskursjoner."))
  expect_equal(s[["practice"]], "Fagplanen sier:\nStudentene prøver ut kart i praksis.")
  expect_equal(s[["coursework_requirements"]],
               paste0("To innleveringer.\n\nFagplanen sier:\nGyldig fravær gir ikke fritak for arbeidskrav.\n",
                      "Det stilles krav om 80 % tilstedeværelse."))
  expect_equal(s[["course_content"]], "Kart og klima.")
  # with no configured label as a plain paragraph, plain paragraphs stay text
  # (a bold page's "Obligatorisk deltakelse" inside its Arbeidskrav part)
  bold <- sub("<p>Fagets arbeids- og undervisningsformer</p>",
              "<p><strong>Fagets arbeids- og undervisningsformer</strong></p>", html, fixed = TRUE)
  bold <- gsub("<p>(Praksis\\w+)</p>", "<p><strong>\\1</strong></p>", bold)
  cfg$pointer$append$coursework_requirements <- "Arbeidskrav"
  expect_match(sections_of(bold, cfg)[["coursework_requirements"]],
               "arbeidskrav\\.\nFaglig aktivitet med krav om deltakelse\nDet stilles krav")
})

test_that("admission text is dropped and h3 prerequisites are kept (uio)", {
  html <- "<main>
    <h2>Opptak til emnet</h2>
    <p>Studenter må hvert semester søke og melde seg til eksamen i Studentweb.</p>
    <h3>Obligatoriske forkunnskaper</h3><p>MAT1100.</p>
    <h2>Undervisning</h2><p>Seminarer.</p>
    <p>Obligatoriske aktiviteter:</p><p>To innleveringer.</p>
    <h2>Eksamen</h2><p>Skriftlig eksamen, 4 timer.</p>
    <h3>Mer informasjon</h3><p>A-F.</p></main>"
  s <- sections_of(html, html_cfg("h3, h4, p"))
  # the heading says the prior knowledge is required (2026-11-26)
  expect_equal(s[["prerequisites"]], "Obligatoriske forkunnskaper\nMAT1100.")
  expect_equal(s[["teaching_methods"]], "Seminarer.")
  expect_equal(s[["coursework_requirements"]], "To innleveringer.")
  # An unmapped h3 hands its text back to the enclosing section.
  expect_match(s[["assessment"]], "4 timer\\.\n\nMer informasjon\nA-F\\.$")
  expect_false(any(grepl("Studentweb", s)))
})

test_that("text_split ends a section at an admission heading and drops it", {
  txt <- "Forkunnskapskrav\nMAT1\n\nOpptakskrav\nGenerell studiekompetanse.\n\nVurdering\nSkriftlig eksamen."
  out <- text_sections(txt)
  s <- stats::setNames(out$raw_text, out$section)
  expect_equal(s[["prerequisites"]], "Forkunnskapskrav\nMAT1")
  expect_equal(s[["assessment"]], "Skriftlig eksamen.")
  expect_false(any(grepl("studiekompetanse", s)))
})

test_that("uis PDF: header skipped, intro kept, admin blocks and book titles handled", {
  txt <- paste(
    "MGL2050_1 Bokmål Versjon 20.Februar.2023", "",
    "Bevegelse og vurderinger i kroppsøvingsfaget",
    "Emnekode: MGL2050_1", "Vekting (SP): 30",
    "Tilbys av: Fakultet for utdanningsvitenskap og humaniora, Institutt for",
    "spesialpedagogikk", "",
    "Emnet gir innsikt i samfunnsfaget.", "",
    "Fagpersoner", "- Ola Nordmann (Faglærer)", "",
    "Arbeidsformer", "Seminarer.", "",
    "Emneevaluering", "Tidligdialog og sluttevaluering.", "",
    "Litteratur", "Nettside", "", "Kompetansemål og vurdering", "",
    "Utdanningsdirektoratet.", sep = "\n")
  out <- text_sections(txt, get_institution_config("uis")$section_text_header)
  s <- stats::setNames(out$raw_text, out$section)
  expect_equal(s[["course_content"]], "Emnet gir innsikt i samfunnsfaget.")
  expect_equal(s[["teaching_methods"]], "Seminarer.")
  expect_match(s[["reading_list"]], "Kompetansemål og vurdering\nUtdanningsdirektoratet\\.$")
  expect_false("assessment" %in% names(s))
  expect_false(any(grepl("Nordmann|Tidligdialog|Versjon", s)))
})

test_that("usn: table of contents skipped, stamp dropped, header 'litteratur' harmless", {
  txt <- paste(
    "Ansvarlig:", "", "Institutt for språk og litteratur", "",
    "Innholdsfortegnelse", "", "Faglig innhold i emnet", "", "Vurderingsformer", "",
    "Hjelpemidler til eksamen", "", "Annet", "", "Godkjent emneplan", "", "Litteratur", "",
    "Faglig innhold i emnet", "", "Språklæring.", "",
    "Vurderingsformer", "", "Muntlig eksamen.", "",
    "Hjelpemidler til eksamen", "", "Alle", "",
    "Annet", "", "Emnet evalueres jevnlig.", "",
    "Godkjent emneplan", "", "Godkjent av dekan 31.01.2018", "",
    "Litteratur", "", "Kompetansemål og vurdering", sep = "\n")
  out <- text_sections(txt)
  s <- stats::setNames(out$raw_text, out$section)
  expect_equal(s[["course_content"]], "Språklæring.")
  # an unmapped entry of the table of contents ("Annet") ends the section
  expect_equal(s[["assessment"]], "Muntlig eksamen.\n\nHjelpemidler til eksamen\nAlle")
  expect_equal(s[["reading_list"]], "Kompetansemål og vurdering")
})

test_that("ntnu: one exam session in assessment; contacts, scripts, timetable, dates, rooms are out", {
  html <- "<section id='content'><div id='omEmnet'><h1 class='tabTitle'>Om</h1><h2>Om emnet</h2>
    <h3>Læringsformer og aktiviteter</h3><p>Seminarer.</p>
    <script>function toggleRooms(id) { x(); }</script>
    <h3>Mer om vurdering</h3><p>Hjemmeeksamen.</p>
    <h3>Kontaktinformasjon</h3><h4>Faglærere</h4><p>Ola Nordmann</p>
    <h3>Ansvarlig enhet</h3><p>Institutt for lærerutdanning</p></div>
    <div id='timeplan' class='tab'><h1 class='tabTitle'>Timeplan</h1><h2>Timeplan</h2><p>Vis detaljert timeplan</p></div>
    <div id='omEksamen' class='tab'><h1 class='tabTitle'>Eksamen</h1><h2 class='course-exam-heading'>Eksamen</h2>
    <div class='exam-assessment-form-general'>Vurderingsordning: Skriftlig eksamen</div>
    <div class='grade-rule-heading'>Karakter: Bokstavkarakterer</div>
    <div class='exam-element'><h4 class='course-exam-heading2'>Utsatt eksamen - Vår 2026</h4>
      <h5 class='exam-form'>Muntlig eksamen</h5><div class='exam-container'>
      <span class='exam-item exam-fact-label'>Vekting</span> <span class='exam-item'>100/100</span></div></div>
    <div class='exam-element'><h4 class='course-exam-heading2'>Ordinær eksamen - Høst 2025</h4>
      <h5 class='exam-form'>Skriftlig eksamen</h5><div class='exam-container'>
      <span class='exam-item exam-fact-label'>Vekting</span> <span class='exam-item'>100/100</span>
      <span class='exam-item exam-fact-label'> Dato </span> <span class='exam-item'>29.11.2025</span>
      <span class='exam-item exam-fact-label'>Tid</span> <span class='exam-item'>09:00</span>
      <span class='exam-item exam-fact-label'>Varighet</span> <span class='exam-item'>4 timer</span>
      <span class='exam-item exam-fact-label'>Eksamenssystem</span> <span class='exam-item'>Inspera Assessment</span>
      <div class='exam-rooms'>Sted og rom <div class='room-list'>Rom SL120</div></div></div>
      <ul class='portlet-msg-info'><li>Øvrige kommentarer</li><li>Individuelt tidspunkt kommer senere</li></ul></div>
    <div class='exam-link'><p><a>Alt om eksamen ved NTNU</a></p></div></div></section>"
  ic <- get_institution_config("ntnu")
  s <- sections_of(html, .block_cfg(ic))
  expect_equal(s[["teaching_methods"]], "Seminarer.")
  expect_equal(s[["assessment"]], paste0(
    "Hjemmeeksamen.\n\nVurderingsordning: Skriftlig eksamen\nKarakter: Bokstavkarakterer\n",
    "Skriftlig eksamen\nVekting 100/100 Varighet 4 timer"))
  expect_false(any(grepl("toggleRooms|Nordmann|SL120|29.11|09:00|Inspera|Alt om|Muntlig|Timeplan|kommentarer", s)))
  # course_plan keeps both sessions, the exam system and the unit; no
  # contacts, timetable, tab titles, dates, rooms or comments
  cp <- anonymize_text("ntnu", page_fulltext(page_blocks(html, NA, .block_cfg(ic)), ic), .progress = FALSE)
  expect_match(cp, "Ansvarlig enhet\n+Institutt for lærerutdanning\n+Eksamen\nVurderingsordning: Skriftlig eksamen")
  expect_match(cp, "Utsatt eksamen\nMuntlig eksamen\nVekting 100/100\nOrdinær eksamen\nSkriftlig eksamen\n")
  expect_match(cp, "Vekting 100/100 Varighet 4 timer Eksamenssystem Inspera Assessment$")
  expect_false(grepl("Nordmann|Timeplan|SL120|Dato|Tid|kommentarer|Alt om|^Om\n", cp))
  # form widgets (uib semester picker) are not content either
  doc <- .read_doc("<div><label>Vel emnebeskrivelse for semester</label><select><option>2027 Vår</option></select><p>Mål.</p></div>")
  expect_equal(rvest::html_text2(doc), "Mål.")
})

test_that("ntnu: the English page's exam tab is read like the Norwegian one", {
  html <- "<section id='content'><div id='omEmnet'><h3>Further on evaluation</h3><p>Portfolio.</p>
    <h3>Contact information</h3><h4>Course coordinator</h4><p>Kari Nordmann</p>
    <h4>Department with academic responsibility</h4><p>Department of Computer Science</p></div>
    <div id='omEksamen' class='tab'><h2 class='course-exam-heading'>Examination</h2>
    <div class='exam-assessment-form-general'>Examination arrangement: Written examination</div>
    <div class='grade-rule-heading'>Grade: Letter grades</div>
    <div class='exam-element'><h4 class='course-exam-heading2'>Ordinary examination - Autumn 2021</h4>
      <h5 class='exam-form'>Written examination</h5><div class='exam-container'>
      <span class='exam-item exam-fact-label'>Weighting</span> <span class='exam-item'>100/100</span>
      <span class='exam-item exam-fact-label'> Date </span> <span class='exam-item'>2021-12-01</span>
      <span class='exam-item exam-fact-label'>Time</span> <span class='exam-item'>09:00</span>
      <span class='exam-item exam-fact-label'>Exam system</span> <span class='exam-item'>Inspera Assessment</span></div></div>
    <div class='exam-element'><h4 class='course-exam-heading2'>Re-sit examination - Autumn 2021</h4>
      <h5 class='exam-form'>Oral examination</h5><div class='exam-container'>
      <span class='exam-item exam-fact-label'>Weighting</span> <span class='exam-item'>100/100</span></div></div>
    </div></section>"
  ic <- get_institution_config("ntnu")
  s <- sections_of(html, .block_cfg(ic))
  expect_equal(s[["assessment"]], paste0("Portfolio.\n\nExamination arrangement: Written examination\n",
                                         "Grade: Letter grades\nWritten examination\nWeighting 100/100"))
  cp <- anonymize_text("ntnu", page_fulltext(page_blocks(html, NA, .block_cfg(ic)), ic), .progress = FALSE)
  expect_false(grepl("Nordmann|2021-12-01|09:00|Date|Time", cp))
  expect_match(cp, "Re-sit examination\nOral examination")
})

test_that("ntnu: banners are out; admission, credit reductions and subject areas are facts", {
  html <- "<section id='content'><div id='course-details'><span class='course-code'>MA2012</span>
    <h1 class='course-name'>Geometri</h1><p class='portlet-msg-alert mt-3'>Nytt fra studieåret 2025/2026</p>
    <div class='course-facts'><span>Studiepoeng</span> <span>7,5</span></div></div>
    <div id='omEmnet'><h3>Faglig innhold</h3><p>Geometri.</p>
    <div id='requirements-toggler'><h3>Spesielle vilkår</h3><div><p>Krever opptak til studieprogram:<br>
      <a>Lektorutdanning i realfag (MLREAL)</a></p></div></div>
    <div id='credit-reductions-toggler'><h3>Studiepoengreduksjon</h3><table><tr><td>MA0012</td><td>7,5 sp</td></tr></table>
      <span>Dette emnet har faglig overlapp med emnet i tabellen over.</span></div>
    <div class='course-card'><div class='course-card-header'><h3>Fagområder</h3></div>
      <div class='course-card-body'><ul class='subject-area-list'><li>Matematikk</li></ul></div></div></div></section>"
  ic <- get_institution_config("ntnu")
  b <- page_blocks(html, NA, .block_cfg(ic))
  txt <- page_fulltext(b, ic)
  expect_match(txt, "Spesielle vilkår.*Lektorutdanning i realfag.*overlapp.*Fagområder\\s+Matematikk$")
  expect_false(grepl("Nytt fra", txt))
  expect_equal(page_fulltext(b, ic, facts = FALSE), "Faglig innhold\n\nGeometri.")
})

test_that("more placeholders and list stamps are removed, exam-table headers kept", {
  for (t in c("Oppgis senere.", "Pensum-/litteraturliste er ikke publisert ennå.",
              "Litteratur vil være klart ved semesterstart.", "Pensumliste for høsten 2024.",
              "Pensumlista for høsten 2025-våren 2026.",
              "Litteraturlisten for høst 2026\n\nTilgang til litteratur\nNoe av litteraturen er digital.")) {
    expect_true(.is_placeholder_text(t), label = t)
  }
  # a long run of dashes before text is no placeholder, without PCRE's match limit
  expect_no_warning(expect_false(.is_placeholder_text(paste(strrep("_", 75), "Generelt"))))
  expect_true(.is_placeholder_text("___ ... –"))
  out <- tibble::tibble(
    section = c("assessment", "assessment", "reading_list"),
    raw_text = c("Vurderingsform Gruppering Varighet Karakterskala Andel Kommentar Mappe Individuell A-F 100",
                 "Skriftlig eksamen.\nVurderingsform Vekting Varighet Karakter Hjelpemiddel\nSkoleeksamen 100/100 4 timer A - F",
                 "Litteraturlisten er sist oppdatert 16. august 2018.\nBotten, G. (2016). Matematikk med mening."))
  res <- .clean_sections(out, "uis")$raw_text
  expect_equal(res[1:2], out$raw_text[1:2])
  expect_equal(res[3], "Botten, G. (2016). Matematikk med mening.")
})

test_that("first group label and one-line sections are kept, heading echo dropped", {
  out <- tibble::tibble(section = c("learning_outcomes", "learning_outcomes", "teaching_methods"),
                        raw_text = c("Kunnskap\nStudenten kan lese.", "Læringsutbytte\nStudenten kan lese.", "Seminarer"))
  expect_equal(.clean_sections(out)$raw_text,
               c("Kunnskap\nStudenten kan lese.", "Studenten kan lese.", "Seminarer"))
})

test_that("a colon-ended coursework lead-in starts coursework_requirements", {
  html <- "<main><h2>Undervisning</h2><p>Seminarer hver uke.</p>
    <p>Emnet inkluderer følgende obligatoriske aktiviteter, som må være godkjent før eksamen:</p>
    <ul><li>To innleveringer</li></ul>
    <h2>Eksamen</h2><p>Skriftlig eksamen.</p>
    <p>Merk at følgende gjelder:</p><p>Ingen hjelpemidler.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(s[["teaching_methods"]], "Seminarer hver uke.")
  expect_match(s[["coursework_requirements"]], "^Emnet inkluderer følgende obligatoriske aktiviteter.*\nTo innleveringer$")
  expect_match(s[["assessment"]], "Ingen hjelpemidler\\.$")
})

test_that("numbered coursework requirements leave teaching methods, with their own labels", {
  html <- "<main><h2>Undervisnings- og læringsformer</h2><ul><li>Workshop</li></ul>
    <p><strong>Arbeidskrav I: Pre/post klinikk</strong></p><p>Et intervju.</p>
    <p><strong>Arbeidskrav II: Helseundervisning</strong></p><p>Et fremlegg.</p>
    <p><strong>Vurderingskriterier:</strong></p><ul><li>Alle deltar</li></ul>
    <p>Vurdering av arbeidskravet er godkjent/ikke godkjent.</p>
    <h2>Eksamen</h2><p>Kliniske studier.</p>
    <p><strong>Vurdering for studentar som tar faget 3. studieår</strong></p><p>Oppgåve.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(s[["teaching_methods"]], "Workshop")
  # each requirement a paragraph group of its own
  expect_equal(s[["coursework_requirements"]], paste0(
    "Arbeidskrav I: Pre/post klinikk\nEt intervju.\n\nArbeidskrav II: Helseundervisning\n",
    "Et fremlegg.\nVurderingskriterier:\nAlle deltar\n",
    "Vurdering av arbeidskravet er godkjent/ikke godkjent."))
  # a heading ends the requirement: a bold label under it is the heading's again
  expect_match(s[["assessment"]], "^Kliniske studier\\.\n\nVurdering for studentar som tar faget 3\\. studieår\nOppgåve\\.$")
})

# --- details_mf ---

test_that("mf: intro is course_content, accordions are sections, contact card ignored", {
  html <- '<html><body><article class="template-study-subject"><div class="content-body">
    <hgroup class="course_title"><p>RL5045</p><h1>Kirkehistorie</h1></hgroup>
    <div class="template-study-subject__details"><h3>Emneinfo</h3><p>Emnekode: X</p>
      <div class="wp-block-group"><p class="text-sm">Studieprogramtilhørighet:</p><a>Lektorprogram</a>
      <button>Vis flere</button></div><div class="wp-block-button"><a>Timeplan</a></div></div>
    <div class="wp-block-group">
      <p>Dette emnet gir en innføring i identitet.</p>
      <p>Arbeidsform og organisering:</p><p>Forelesninger og seminarer.</p>
      <p>Delemne C: Kirkekunnskap (2,5 studiepoeng)</p>
    </div>
    <div class="template-study-subject__accordion"><h2>Om studiet</h2>
      <details><summary>Obligatoriske aktiviteter</summary><p>Godkjent fremmøte.</p></details>
      <details><summary>Avsluttende vurdering/eksamen</summary><p>Skoleeksamen, 4 timer.</p></details>
      <details><summary>Eksamensdatoer</summary><p>12. desember.</p></details>
      <details><summary>Læringsutbytte</summary><p>Studenten har</p><ul><li>kunnskap om makt</li></ul></details>
    </div>
    <div class="template-study-subject__contact"><h2>Emneansvarlig</h2>Ola Nordmann</div>
  </div></article></body></html>'
  cfg <- .block_cfg(get_institution_config("mf"))
  out <- page_sections(page_blocks(html, NA, cfg), NA, cfg)
  s <- stats::setNames(out$raw_text, out$section)
  expect_equal(s[["course_content"]], "Dette emnet gir en innføring i identitet.")
  expect_match(s[["teaching_methods"]], "^Forelesninger og seminarer\\.\nDelemne C")
  expect_equal(s[["coursework_requirements"]], "Godkjent fremmøte.")
  expect_equal(s[["assessment"]], "Skoleeksamen, 4 timer.")
  expect_match(s[["learning_outcomes"]], "^Studenten har\\s+kunnskap om makt$")
  expect_false(any(grepl("Nordmann|desember|Emnekode|RL5045|Studieprogram", s)))
  # the title and the facts box are in the text, their buttons are not
  # also in the 2026-04 layout (template-study-program__*)
  for (h in c(html, gsub("template-study-subject__", "template-study-program__", html))) {
    txt <- page_fulltext(page_blocks(h, NA, cfg), list())
    expect_match(txt, "^RL5045\\s+Kirkehistorie\\s+Emneinfo\\s+Emnekode: X\\s+Studieprogramtilhørighet:\\s+Lektorprogram")
    expect_false(grepl("Vis flere|Timeplan|Nordmann", txt))
    out <- page_sections(page_blocks(h, NA, cfg), NA, cfg)
    expect_equal(out$raw_text[out$section == "course_content"], "Dette emnet gir en innføring i identitet.")
  }
  # a paragraph sub-heading inside an accordion item switches section (RL1014)
  acc <- '<html><body><article><div class="content-body">
    <details class="wp-block-mf-accordion-item"><summary>Obligatoriske aktiviteter</summary>
      <div class="wp-block-mf-accordion-item__body"><p>For å kunne ta eksamen må studenten:</p>
      <ul><li>Delta i ekskursjon</li></ul><p>Arbeidsform og organisering</p>
      <p>Emnet organiseres i 6 moduler.</p><ul><li>1-2 forelesninger</li></ul></div></details>
  </div></article></body></html>'
  out <- page_sections(page_blocks(acc, NA, cfg), NA, cfg)
  s <- stats::setNames(out$raw_text, out$section)
  expect_match(s[["coursework_requirements"]], "^For å kunne ta eksamen må studenten:\\s+Delta i ekskursjon$")
  expect_match(s[["teaching_methods"]], "^Emnet organiseres i 6 moduler\\.\\s+1-2 forelesninger$")
})

test_that("uis: the facts box is in the text without its links, and in no section", {
  html <- '<html><body><div id="block-page-content"><div class="article course">
    <div class="factbox factbox--course"><h2>Fakta</h2>
      <p class="factbox__content-item"><strong>Emnekode</strong> MGL3038</p>
      <p class="factbox__content-item"><strong>Timeplan</strong> <a>Vis timeplan</a></p></div>
    <div><h2>Eksamen / vurdering</h2></div>
    <div class="factbox factbox--course factbox--exam"><h3>Skriftlig eksamen</h3>
      <p class="factbox__content-item"><strong>Vekt</strong> <a>1/1</a></p></div>
    <div class="course-footer"><h2>Kontakt</h2><p>Ola Nordmann</p></div></div></div></body></html>'
  cfg <- .block_cfg(get_institution_config("uis"))
  txt <- page_fulltext(page_blocks(html, NA, cfg), list())
  expect_match(txt, "Fakta\\s+Emnekode MGL3038")
  expect_false(grepl("timeplan|Nordmann", txt, ignore.case = TRUE))
  out <- page_sections(page_blocks(html, NA, cfg), NA, cfg)
  expect_equal(out$section, "assessment")
  expect_match(out$raw_text, "Vekt 1/1")
})

test_that("nord: the short description is course content, title and code are not", {
  page <- function(intro) paste0('<html><body><div class="node__content">
    <div class="for-mobile"><h1>Matematikk 4</h1></div><div class="main-content">
    <h1>Matematikk 4</h1><div class="field--name-field-subject-code">MAT5006</div>
    <div class="placeholder-text">', intro, '</div>
    <div class="accordion-container"><div class="ac"><button class="ac-trigger">Beskrivelse av emnet</button>
    <div class="ac-panel"><p>Masteroppgaven er et selvstendig forskningsarbeid i matematikkdidaktikk.</p>
    <p>Studenten mottar veiledning.</p></div></div></div></div>
    <section class="sidebar"><div class="semester-chooser">Velg semester</div>
    <div class="field--name-field-credits"><div>Studiepoeng</div><div>30</div></div>
    <div class="field--name-field-p-employees"><h2>Emneansvarlig</h2><div>Ola Nordmann</div></div>
    </section></div></body></html>')
  cfg <- .block_cfg(get_institution_config("nord"))
  cc <- function(intro) {
    b <- page_blocks(page(intro), NA, cfg)
    out <- page_sections(b, .blocks_text(b), cfg)
    out$raw_text[out$section == "course_content"]
  }
  expect_equal(cc("Emnet gir innsikt i aktuell forskning."), paste(
    "Emnet gir innsikt i aktuell forskning.",
    "Masteroppgaven er et selvstendig forskningsarbeid i matematikkdidaktikk.",
    "Studenten mottar veiledning.", sep = "\n\n"))
  # a pointer goes; a description that the section repeats is kept once
  only_body <- cc("")
  expect_equal(cc("Se kursinnhold."), only_body)
  expect_equal(cc("Masteroppgaven er et selvstendig forskningsarbeid i matematikkdidaktikk."),
               only_body)
  # the sidebar's facts are in the text, once, and in no section; staff and
  # the semester picker are not
  txt <- .blocks_text(page_blocks(page(""), NA, cfg))
  expect_match(txt, "^Matematikk 4\nMAT5006.*Studiepoeng\n30$")
  expect_false(grepl("Nordmann|Velg semester", txt))
  expect_false(grepl("Studiepoeng", cc("")))
})

test_that("a prerequisites label in course content moves what it names", {
  uit <- paste("Emnet er et fagvalg i grunnskolelærerutdanning.", "",
               "Forkunnskapskrav og anbefalte forkunnskaper:", "",
               "Jf. opptakskrav og progresjonskrav i studieplanen.", "",
               "Emnet består av naturfagdidaktikk.", sep = "\n")
  res <- .split_inline_prerequisites(tibble::tibble(section = "course_content", raw_text = uit))
  expect_equal(res$raw_text, c("Emnet er et fagvalg i grunnskolelærerutdanning.\n\nEmnet består av naturfagdidaktikk.",
                               "Jf. opptakskrav og progresjonskrav i studieplanen."))
  expect_equal(res$section, c("course_content", "prerequisites"))
  # the admission pointer alone leaves no prerequisites row
  expect_equal(.clean_sections(res)$section, "course_content")
  mf <- tibble::tibble(section = c("course_content", "prerequisites"),
                       raw_text = c("Praksis i skolen.\nForkunnskapskrav: 140 stp. emner inkl PED1010",
                                    "Opptak til lektorprogrammet."))
  res <- .split_inline_prerequisites(mf)
  expect_equal(res$raw_text, c("Praksis i skolen.",
                               "Opptak til lektorprogrammet.\n\n140 stp. emner inkl PED1010"))
  # a sentence about prerequisites is not a label; a list of headings names nothing
  txt <- tibble::tibble(section = "course_content",
                        raw_text = "Emnet bygger på forkunnskaper fra Norsk 1.")
  expect_equal(.split_inline_prerequisites(txt), txt)
  toc <- tibble::tibble(section = "course_content", raw_text = paste(
    "Undervisningssted", "Krav til forkunnskaper", "Anbefalte forkunnskaper",
    "Studiepoengsreduksjon", "Arbeids- og undervisningsformer", sep = "\n"))
  expect_equal(.split_inline_prerequisites(toc), toc)
})

test_that("section leftovers of the 2026-10-05 audit", {
  # an inline prerequisites label after a sentence starts its own line (uit)
  cc <- tibble::tibble(section = "course_content", raw_text = paste0(
    "Emnet kan ikke tas som enkeltemne.ForkunnskapskravJf. opptakskrav i studieplanen.\n",
    "Emnet tas som enkeltemne. Forkunnskapskrav: Avlagt bachelorgrad i sosiologi."))
  res <- .clean_sections(.split_inline_prerequisites(cc))
  expect_equal(res$raw_text, c("Emnet kan ikke tas som enkeltemne.\nEmnet tas som enkeltemne.",
                               "Avlagt bachelorgrad i sosiologi."))
  expect_equal(res$section, c("course_content", "prerequisites"))
  # uit 2020s gate table: the grading cell goes, the gate names stay
  cw <- tibble::tibble(section = "coursework_requirements", raw_text = paste0(
    "Følgende arbeidskrav må være godkjent\nTilstedeværelse\tKarakterregel:\n",
    "Godkjent – ikke godkjent\t\nProsjektskisse\tKarakterregel:\nGodkjent – ikke godkjent\t"))
  expect_equal(.clean_sections(cw, "uit")$raw_text,
               "Følgende arbeidskrav må være godkjent\nTilstedeværelse\nProsjektskisse")
  # himolde: the exam system, a deadline weekday and a start time go; the
  # form, the duration and the parts of an intensive week stay
  hm <- tibble::tibble(section = "assessment", raw_text = paste(
    "Vurderingsform: Digital skoleeksamen - Insperia", "Form of assessment:Digital school assessment-Inspera",
    "Group assignment (report)", "Duration: Due date on Thursday at 23:59", "Grouping: Group",
    "Duration: 30 minutes (per group) – Friday morning, starting at 9:15.",
    "Duration: 4 assignments are given to students every day (on Monday, Tuesday), deadline for all submissions is on Friday",
    sep = "\n"))
  expect_equal(.clean_sections(hm, "himolde")$raw_text, paste(
    "Vurderingsform: Digital skoleeksamen", "Form of assessment:Digital school assessment",
    "Group assignment (report)", "Grouping: Group", "Duration: 30 minutes (per group)",
    "Duration: 4 assignments are given to students every day (on Monday, Tuesday), deadline for all submissions is on Friday",
    sep = "\n"))
  expect_equal(.clean_sections(hm, "uit")$raw_text, hm$raw_text)
  # a Leganto tab bar goes; each list keeps its label
  rl <- tibble::tibble(section = "reading_list", raw_text = paste(
    "Norsk, emne 2 (MG1NO2) Drammen", "Norsk 1-7 (MG1NO2) Notodden",
    "Norsk, emne 2 (MG1NO2) Drammen", "Obligatorisk litteratur", "Bok A",
    "Norsk 1-7 (MG1NO2) Notodden", "Bok B", sep = "\n"))
  expect_equal(.clean_sections(rl)$raw_text, paste(
    "Norsk, emne 2 (MG1NO2) Drammen", "Obligatorisk litteratur", "Bok A",
    "Norsk 1-7 (MG1NO2) Notodden", "Bok B", sep = "\n"))
  # a row that only lists headings (uib shell page) is dropped
  shell <- tibble::tibble(section = "course_content", raw_text = paste(
    "Læringsutbytte", "Fulltid/deltid", "Krav til forkunnskaper", "Vurderingsformer",
    "Karakterskala", "Studienivå (studiesyklus)", sep = "\n"))
  expect_equal(nrow(.clean_sections(shell)), 0)
  expect_equal(nrow(.clean_sections(dplyr::mutate(shell, raw_text = paste0(
    raw_text, "\nEmnet gir en innføring i norsk språk.")))), 1)
})

# --- Exam logistics and notices ---

test_that("exam-logistics headings end the assessment section", {
  expect_equal(match_heading_to_section("Mer om eksamen ved UiO"), ".drop")
  expect_equal(match_heading_to_section("Sensorordning"), ".drop")
  # exact rows only: a combined heading is still assessment
  expect_equal(match_heading_to_section("Eksamen og sensorordning"), "assessment")
})

test_that("exam aids, exam language and absence rules keep their heading as a line", {
  expect_equal(match_heading_to_section("Hjelpemidler"), "assessment")
  expect_equal(match_heading_to_section("Hjelpemiddel ved eksamen"), "assessment")
  expect_equal(match_heading_to_section("Fravær fra obligatorisk aktivitet"),
               "coursework_requirements")
  # nord: an accordion of its own; hvl: a heading after the assessment
  html <- "<main><h2>Vurdering</h2><p>Skriftlig eksamen, 4 timer.</p>
    <h2>Hjelpemidler til eksamen</h2><p>Ingen</p>
    <h2>Eksamensspråk</h2><p>-</p>
    <h2>Innhold</h2><p>Algebra.</p></main>"
  s <- sections_of(html, html_cfg())
  expect_equal(s[["assessment"]], "Skriftlig eksamen, 4 timer.\n\nHjelpemidler til eksamen\nIngen")
  # a label with nothing under it, or a pointer, goes; a page of them has no section
  html <- "<main><h2>Hjelpemidler ved eksamen</h2><p>Se fagplanen.</p>
    <h2>Hjelpemiddel til eksamen</h2></main>"
  expect_length(sections_of(html, html_cfg()), 0)
  # hvl: a dash and the aids link go; "Ingen" stays without the link
  html <- "<main><h3>Vurdering</h3><p>Muntlig eksamen.</p>
    <h3>Hjelpemiddel ved eksamen</h3><p>-</p><p>Meir om hjelpemiddel</p>
    <h3>Hjelpemidler ved eksamen</h3><p>Ingen</p><p>Mer om hjelpemidler</p></main>"
  out <- page_sections(page_blocks(html, NA, html_cfg(heading = "h3")), NA,
                       c(html_cfg(heading = "h3"), institution = "hvl"))
  expect_equal(out$raw_text, "Muntlig eksamen.\n\nHjelpemidler ved eksamen\nIngen")
  # a label line in running text keeps its list after a blank line (uit)
  txt <- "Skoleeksamen.\n\nTillatte hjelpemidler til eksamen:\n\nKalkulator"
  expect_equal(.clean_sections(tibble::tibble(section = "assessment", raw_text = txt), "uit")$raw_text, txt)
  # text reader: the label line opens assessment and stays
  res <- text_sections("Innhold\nAlgebra.\n\nTillatte hjelpemidler\nKalkulator.")
  expect_equal(res$raw_text[res$section == "assessment"], "Tillatte hjelpemidler\nKalkulator.")
  # a label phrase in running text is no label heading (hiof)
  html <- "<main><h2>Eksamen</h2><p>Skriftlig eksamen, 5 timer<br>Tillatte hjelpemidler: Ordbok.</p></main>"
  expect_equal(sections_of(html, html_cfg())[["assessment"]],
               "Skriftlig eksamen, 5 timer\nTillatte hjelpemidler: Ordbok.")
})

test_that("nmh: English headings and lettered components keep their text", {
  # an unmapped component heading stays a line of the open section; a
  # lettered "D. Praksis" line opens the practice copy outside teaching methods
  html <- "<main><h2>Innhold</h2><h3>C. Gehørtrening</h3><p>Intervaller.</p>
    <h3>D. Praksis</h3><ul><li>Dirigering av øvingsensembler.</li></ul>
    <h2>D: Støtteemner</h2><p>Arrangering.</p>
    <h2>Arbeidskrav</h2><p>Deltakelse.</p><h2>D: Støtteemner</h2><p>To arrangementer.</p>
    <h2>Learning objectives</h2><p>Interpret music.</p>
    <h2>Overview</h2><p>Planning a concert.</p>
    <h2>Structure</h2><p>Rehearsals.</p>
    <h2>Course requirements</h2><p>A recorded performance.</p></main>"
  cfg <- utils::modifyList(html_cfg(), list(sub_map = get_institution_config("nmh")$section_headings))
  s <- sections_of(html, cfg)
  expect_match(s[["course_content"]], "D\\. Praksis.*D: Støtteemner\nArrangering\\..*Planning a concert\\.$")
  expect_equal(s[["practice"]], "Dirigering av øvingsensembler.")
  expect_equal(s[["coursework_requirements"]],
               "Deltakelse.\n\nD: Støtteemner\nTo arrangementer.\n\nA recorded performance.")
  expect_equal(s[["learning_outcomes"]], "Interpret music.")
  expect_equal(s[["teaching_methods"]], "Rehearsals.")
})

test_that("nmh: h3s in the body open a section only by their whole text", {
  cfg <- .block_cfg(get_institution_config("nmh"))
  page <- function(x) paste0("<main id='main'><section><div class='text__content text-content'>", x,
                             "</div></section></main>")
  # KUNSTHO71B: the exam after the numbered requirements; ALEX20: the reading list
  s <- sections_of(page(paste0(
    "<h2>Innhold</h2><p>Folkemusikk.</p><h3>Orgelkunnskap</h3><p>Registrering.</p>",
    "<h2>Arbeidskrav</h2><h3>1. Offentlige fremføringer</h3><p>45 minutter.</p>",
    "<h3>Avsluttende vurdering</h3><p>Vurdering fra faglærer.</p>",
    "<h3>Pensumlitteratur</h3><ul><li>F. M. Alexander, The Use of the Self</li></ul>",
    "<h3>Anbefalt litteratur</h3><ul><li>M. Gelb, Body Learning</li></ul>")), cfg)
  expect_equal(s[["course_content"]], "Folkemusikk.\nOrgelkunnskap\nRegistrering.")
  expect_equal(s[["coursework_requirements"]], "1. Offentlige fremføringer\n45 minutter.")
  expect_equal(s[["assessment"]], "Vurdering fra faglærer.")
  expect_match(s[["reading_list"]], "^F. M. Alexander.*\nAnbefalt litteratur\nM. Gelb")
  # UTHO20: numbered requirements under an h3 "Arbeidskrav" inside "Organisering" stay with it
  s <- sections_of(page(paste0(
    "<h2>Organisering</h2><p>Ukentlig veiledning.</p><h3>Arbeidskrav</h3>",
    "<h3>1. Obligatorisk deltagelse på forum</h3><p>Det forventes aktiv deltagelse.</p>",
    "<h3>2. Levere hovedinstrumentrapport</h3><p>Innen 15. april.</p>")), cfg)
  expect_equal(s[["teaching_methods"]], "Ukentlig veiledning.")
  expect_match(s[["coursework_requirements"]], "1. Obligatorisk deltagelse på forum\nDet forventes.*2. Levere")
  # PERFPRAK20: h3s and no h2 are no sub-headings (the page is read from its text)
  b <- page_blocks(page("<h3>Learning Objectives</h3><p>Interpret.</p><h3>Final assessment</h3><p>Pass.</p>"), NA, cfg)
  expect_false(any(b$role == "sub"))
})

test_that("nmh: the summary list's fields (section_label_selector)", {
  cfg <- .block_cfg(get_institution_config("nmh"))
  summary <- paste0(
    "<ul><li><strong>Gjennomføres</strong>: 3. og 4. studieår.</li>",
    "<li><strong>Avsluttende vurdering</strong>: Eksamenskonsert.</li>",
    "<li><strong>Forhåndskrav</strong>: Bestått 1. avdeling i kandidatstudiet. Opptak til masterstudiet i utøving.</li>",
    "<li>Undervisningsspråk: Norsk.<br></li><li><strong>Pensum</strong>: 5-600 sider</li></ul>")
  body <- paste0("<h2>Kort om emnet</h2><p>Emnet gjelder sang.</p><p>Emnet bygger på Hovedinstrument I (UTHO13).</p>",
                 "<h2>Læringsmål</h2><ul><li><strong>Del 1</strong>: Tolke musikk.</li></ul>",
                 "<h2>Avsluttende vurdering</h2><p>Konsert på 60 minutter.</p>")
  page <- function(x) paste0("<main id='main'><section><div class='text__content text-content'>", x,
                             "</div></section></main>")
  for (html in c(page(paste0(summary, body)),
                 # VEILED53: a "Kort om emnet" heading over the summary too
                 sub("<section>", "<section><h2>Kort om emnet</h2>", page(paste0(summary, body))))) {
    s <- sections_of(html, cfg)
    expect_equal(s[["prerequisites"]], "Emnet bygger på Hovedinstrument I (UTHO13).\n\nBestått 1. avdeling i kandidatstudiet.")
    expect_equal(s[["reading_list"]], "Pensum: 5-600 sider")
    expect_equal(s[["course_content"]], "Emnet gjelder sang.")
    expect_equal(s[["assessment"]], "Avsluttende vurdering: Eksamenskonsert.\n\nKonsert på 60 minutter.")
    expect_false(any(grepl("Gjennomføres|Undervisningsspråk", s)))
    # a list in a later section is no summary
    expect_equal(s[["learning_outcomes"]], "Del 1: Tolke musikk.")
    # the fulltext reads the fields as one list, as without them
    expect_equal(.blocks_text(page_blocks(html, NA, cfg)),
                 .blocks_text(page_blocks(html, NA, utils::modifyList(cfg, list(labels = NULL)))))
  }
  # "Opptak til ..." alone gives no prerequisites; a two-digit code is prior knowledge
  s <- sections_of(page(paste0("<ul><li>Forhåndskrav: Opptak til masterstudiet i musikkteori.</li></ul>", body)), cfg)
  expect_false(grepl("Opptak", s[["prerequisites"]]))
  s <- sections_of(page(paste0("<ul><li>Forhåndskrav: DIG10/MUSTEK10 eller tilsvarende.</li></ul>", body)), cfg)
  expect_match(s[["prerequisites"]], "\n\nDIG10/MUSTEK10 eller tilsvarende\\.$")
  expect_equal(.admission_prerequisites(paste("Opptak til et av studieprogrammene emnet kan inngå i samt bestått",
                                              "opptaksprøve til ordningen. Bestått ENSLED10.")), "Bestått ENSLED10.")
})

test_that("practicum headings are teaching methods", {
  expect_equal(match_heading_to_section("Praksis"), "teaching_methods")
  expect_equal(match_heading_to_section("Gjennomføring av praksis"), "teaching_methods")
  # exact rows only: other headings that mention praksis are unchanged
  expect_true(is.na(match_heading_to_section("Praksisrapport")))
})

test_that("text under a practice heading is also the practice section", {
  html <- "<main><h2>Innhold</h2><p>Geometri.</p>
    <p><em>Faget i praksis</em>I praksis planlegger studentene en økt.</p>
    <p>Studentene observerer.</p>
    <p>Arbeidskrav</p><p>To innleveringer.</p>
    <h2>Praksis</h2><p>Tre uker praksis i 2. semester.</p>
    <h2>Vurdering</h2><p>Skriftlig eksamen.</p></main>"
  s <- sections_of(html, html_cfg("p"))
  expect_equal(s[["practice"]], paste(
    "I praksis planlegger studentene en økt.\nStudentene observerer.",
    "Tre uker praksis i 2. semester.", sep = "\n\n"))
  # the text stays in teaching methods; other sections are unchanged
  expect_match(s[["teaching_methods"]], "^I praksis planlegger.*Tre uker praksis i 2\\. semester\\.$")
  expect_equal(s[["coursework_requirements"]], "To innleveringer.")
  expect_equal(s[["assessment"]], "Skriftlig eksamen.")
})

test_that("practice: a Praksis line in teaching methods, oslomet's headings, no pointers or labels", {
  # uit: "Praksis" as a paragraph of the teaching methods
  html <- "<main><h2>Undervisning og pensum</h2><p>Forelesninger.</p>
    <p>Praksis</p><p>Fire uker høstpraksis med prosjektarbeid.</p>
    <h3>Pensum</h3><p>Bok.</p></main>"
  s <- sections_of(html, html_cfg("h3"))
  expect_equal(s[["practice"]], "Fire uker høstpraksis med prosjektarbeid.")
  expect_equal(s[["teaching_methods"]], "Forelesninger.\nFire uker høstpraksis med prosjektarbeid.")
  expect_equal(s[["reading_list"]], "Bok.")
  # ntnu: "Praksis" as an item of the learning-forms list, followed by more
  # items or a label, opens no practice copy
  for (after in c("<p><b>Veiledning</b></p><p>Utfyllende informasjon:</p><ul><li>Simulering.</li></ul>",
                  "<p>Forelesning<br/>Gruppearbeid<br/>Veiledet praksis</p>",
                  "<p>ForelesningGruppearbeidSimuleringNettstøttet læringSeminarVeiledet praksis</p>",
                  "<p>Obligatoriske arbeidskrav:</p><p>Godkjent oppmøte.</p>",
                  "<p>Observasjonspraksis 1 (høst)<br/>Barnehagepraksis (vår)</p>")) {
    html <- sprintf("<main><h2>Læringsformer og aktiviteter</h2><p><b>Praksis </b></p>%s</main>", after)
    s <- sections_of(html, html_cfg())
    expect_false("practice" %in% names(s))
  }
  # ntnu: "Praksis:" before a paragraph is practice
  s <- sections_of("<main><h2>Læringsformer og aktiviteter</h2><p>Forelesninger.</p>
    <p><b>Praksis:</b></p><p>Emnet inkluderer minimum 50 timers ekstern praksis.</p></main>", html_cfg())
  expect_equal(s[["practice"]], "Emnet inkluderer minimum 50 timers ekstern praksis.")
  # uis: "Praksis" before a content line with a number, no full stop, is practice
  s <- sections_of("<main><h2>Læringsformer og aktiviteter</h2><p>Forelesninger.</p>
    <p>Praksis</p><p>15 dager veiledet praksis</p></main>", html_cfg())
  expect_equal(s[["practice"]], "15 dager veiledet praksis")
  s <- sections_of("<main><h2>Læringsformer og aktiviteter</h2><p>Forelesninger.</p>
    <p>Praksis</p><p>Praksis: 15 dager</p></main>", html_cfg())
  expect_equal(s[["practice"]], "Praksis: 15 dager")
  # a pointer alone is no practice section
  html <- "<main><h2>Undervisning og pensum</h2><p>Forelesninger.</p>
    <p>Praksis</p><p>For nærmere informasjon om praksis, se egen praksisplan.</p></main>"
  expect_false("practice" %in% names(sections_of(html, html_cfg("h3"))))
  # nor a line that says there is none or points to the practice plan, which
  # stays in teaching methods (hiof, nla, nord, usn, oslomet, uit)
  for (none in c("Det er ingen veiledet praksis i emnet.", "Det er ikkje knytt praksis til emnet.",
                 "Ingen praksis.", "Se praksisplan for MGLU5.",
                 "Studentar som tar emnet som ein del av grunnskulelærerutdanning 1-7 følgjer eigen praksisplan.",
                 "For studenter i grunnskolelærerutdanningen: Se plan for praksisstudiet i grunnskolelærerutdanningen for trinn 5-10.",
                 "Se Kompetanseguiden og emnebeskrivelse for praksis 1. studieår", "Fremgår av studieprogramplan.",
                 "Se egen emneplan for praksis for en nærmere beskrivelse.", "Det er ingen praksisopplæring knyttet til emnet.",
                 "For info om praksis se egen praksisplan.",
                 # 2026-12-01: semester-bound "no practice" lines, pointers to the
                 # Plan for praksis, the Kompetanseguide or the emnebeskrivelse
                 "Det er ikke veiledet praksis i 7. semester (høst). Se nærmere informasjon i programplan for Grunnskolelærerutdanning 1-7 og Plan for praksis (1-7).",
                 "Det er ikke veiledet praksis knyttet til 7. semester. Se nærmere informasjon i programplan for Grunnskolelærerutdanning 5-10 og Plan for praksis (5-10).",
                 "Det er ikkje rettleidd praksis i 10. semester. Sjå nærmare informasjon i programplan for Grunnskolelærarutdanning 5-10 og Plan for praksis (5-10).",
                 "Det er ingen praksis i 7. semester. Se nærmere informasjon i Plan for praksis (5-10).",
                 "Sjå relevante læringsutbytteformuleringar og elles eigen praksisplan foe MGLU 5-10.",
                 "Sjå eigen praksisplan for MGLU 1-7.",
                 "Se plan for praksisstudiet i grunnskolelærerutdanningen for trinn 5-10. For årstudium inngår ikke praksis.",
                 "Se egen emneplan for GLU praksis", "Se emnebeskrivelse for praksis og Kompetanseguiden",
                 "Se Kompetanseguide for praksis og emnebeskrivelse for praksis.",
                 "Sjå \"Kompetanseguide for praksis\" og emnebeskriving for praksis.",
                 "Se i Kompetanseguiden for nærmere beskrivelse av praksis.", "Det er ingen praksis 5.semester.",
                 "Det inngår ingen praksis i deltidskurset dette semesteret.",
                 "Krav om tilstedeværelse i praksis fremgår av emneplanen for praksis.",
                 # 2026-12-05: the programme's practice, not the course's (nord)
                 "Ingen praksis ut over obligatorisk praksis knyttet til 3. studieår i utdanningen")) {
    s <- sections_of(sprintf("<main><h2>Praksis</h2><p>%s</p></main>", none), html_cfg())
    expect_false("practice" %in% names(s))
    # usn's pointers alone are placeholders and make no section (2026-11-29)
    if (.is_placeholder_text(none)) expect_false("teaching_methods" %in% names(s))
    else expect_equal(s[["teaching_methods"]], none)
  }
  # a no-break space after "Sjå" (nla, 2026-12-01)
  expect_equal(stringr::str_remove_all("Sjå\u00a0eigen praksisplan for MGLU 1-7.", .no_practice_regex), "")
  # an amount with a pointer is practice
  s <- sections_of("<main><h2>Praksis</h2><p>Studenten har to uker praksis, se Plan for praksis.</p></main>", html_cfg())
  expect_equal(s[["practice"]], "Studenten har to uker praksis, se Plan for praksis.")
  # a pointer or a "no practice" line with something more stays practice
  for (t in c("Se praksisplan for MGLU5.Et arbeidskrav er tilknyttet praksis.", "Se praksisplan for MGLU5. Naturfaglig praksis.",
              "Det er tre uker praksis i 6. semester. Se nærmere informasjon i programplan for Grunnskolelærerutdanning 1-7 og Plan for praksis (1-7).",
              "Praksis er ein integrert del av KRLE-faget. Viktige tema er heim-skulesamarbeid. Sjå elles eigen praksisplan.",
              "Se emnebeskrivelsen for praksis i tredjeåret. Det er mulig å gjennomføre praksis i utlandet i tredjeåret.")) {
    s <- sections_of(sprintf("<main><h2>Praksis</h2><p>%s</p></main>", t), html_cfg())
    expect_equal(s[["practice"]], t)
  }
  # a practice heading over a bare value is no practice; the value keeps its
  # label in teaching methods (usn, 2026-12-01). A length of time is practice.
  for (v in c("Videregående skole", "Videregående skole.", "1.-7. trinn", "Trinn 1-13")) {
    s <- sections_of(sprintf("<main><h2>Undervisningsformer</h2><p>Forelesninger.</p><h2>Praksis</h2><p>%s</p>
      <h2>Arbeidskrav</h2><p>To innleveringer.</p></main>", v), html_cfg())
    expect_false("practice" %in% names(s))
    expect_equal(s[["teaching_methods"]], paste0("Forelesninger.\n\nPraksis: ", v))
  }
  s <- text_sections("Innhold\nAlgebra.\n\nPraksis\nVideregående skole\n\nArbeidskrav\nTo innleveringer.")
  expect_false("practice" %in% s$section)
  expect_equal(s$raw_text[s$section == "teaching_methods"], "Praksis: Videregående skole")
  for (v in c("20 dager", "3 veker.", "Naturfaglig praksis.")) {
    s <- sections_of(sprintf("<main><h2>Praksis</h2><p>%s</p></main>", v), html_cfg())
    expect_equal(s[["practice"]], v)
  }
  # a label ("Praksisstudier: Ja") or a heading that only mentions praksis is not
  # practice, nor a Praksis line outside teaching methods (an exam row)
  html <- "<main><h2>Praksisstudier</h2><p>Ja</p><h2>Praksisrapport</h2><p>Rapport.</p>
    <h2>Vurdering</h2><p>Praksis</p><p>Bestått/ikke bestått.</p></main>"
  expect_false("practice" %in% names(sections_of(html, html_cfg())))
})

test_that("resit heading variants are dropped", {
  for (h in c("Vilkår for ny/utsatt eksamen", "Ny/utsett eksamen",
              "Ny eller utsatt eksamen", "Kontinuasjonseksamen")) {
    expect_equal(match_heading_to_section(h), ".drop", label = h)
  }
})

test_that("uio: exam language and the grading scale stay in assessment", {
  html <- "<main><h2>Eksamen</h2><p>Skriftlig eksamen, 4 timer.</p>
    <h3>Eksamensspråk</h3><p>Nynorsk.</p>
    <h3>Karakterskala</h3><p>Bestått/ikke bestått.</p>
    <p>Sensurordning:</p><p>To sensorer.</p><p>Sensurering:</p><p>Deleksamen 1 vektes 60 %.</p></main>"
  s <- sections_of(html, html_cfg("h3, h4, p"))
  expect_equal(s[["assessment"]], paste0("Skriftlig eksamen, 4 timer.\nEksamensspråk\nNynorsk.",
                                         "\nKarakterskala\nBestått/ikke bestått.",
                                         "\n\nDeleksamen 1 vektes 60 %."))
})

test_that("notices about the assessment stay in it", {
  txt <- paste("Skriftlig eksamen, 4 timer.",
               "Å generere besvarelse ved hjelp av ChatGPT er å regne som fusk.",
               "MERK: Skriftlig skoleeksamen endres til hjemmeeksamen.",
               "3 timers skoleeksamen erstattes av hjemmeeksamen pga. koronapandemien.",
               "Oppgaver blir sjekket for plagiat.",
               "Vurderingsform\tGruppering\tVarighet\tKarakterskala",
               "Mappe\tIndividuell\t\tA-F", sep = "\n")
  out <- tibble::tibble(section = "assessment", raw_text = txt)
  expect_equal(.clean_sections(out, "nord")$raw_text, txt)
  # a pointer to the AI page with no rule of its own goes
  out <- tibble::tibble(section = "assessment", raw_text = paste0(
    "Er å regne som fusk. Informasjon om ChatGPT/kunstig intelligens mm. finner du her.\n",
    "Alle hjelpemidler er tillatt. For informasjon om bruk av kunstig intelligens (KI) se ",
    "Innlevering av heimeeksamen og oppgåver - Høgskulen på Vestlandet (hvl.no)."))
  expect_equal(.clean_sections(out, "nord")$raw_text,
               sub(" Informasjon om ChatGPT[^\n]*", "", out$raw_text))
  # and the links to the aids page and the exam guidelines
  nd <- tibble::tibble(section = "assessment", raw_text = paste(
    "Hjelpemidler til eksamen", "Alle hjelpemidler tillatt. Generell informasjon om hjelpemidler til eksamen finner du her.",
    "", "Praktisk informasjon og retningslinjer for eksamen.", "Les meir om retningslinjer og praktisk informasjon om eksamen",
    sep = "\n"))
  expect_equal(.clean_sections(nd, "nord")$raw_text, "Hjelpemidler til eksamen\nAlle hjelpemidler tillatt.")
  nd$raw_text <- "Karakter A-F.\n\nHjelpemidler til eksamen\nGenerell informasjon om hjelpemidler til eksamen finner du her.\n\nÅ generere besvarelse ved hjelp av ChatGPT er fusk."
  expect_equal(.clean_sections(nd, "nord")$raw_text, "Karakter A-F.\n\nÅ generere besvarelse ved hjelp av ChatGPT er fusk.")
  expect_equal(.clean_sections(out, "hvl")$raw_text, paste0(
    "Er å regne som fusk. Informasjon om ChatGPT/kunstig intelligens mm. finner du her.\n",
    "Alle hjelpemidler er tillatt."))
  # a dated change-log entry goes, the text under it stays (hiof)
  for (s in c("assessment", "coursework_requirements")) {
    out <- tibble::tibble(section = s, raw_text = paste(
      "13.03.2023: Eksamensform våren 2023 er endret etter vurdering av programansvarlig.",
      "Muntlig eksamen, 30 minutter.", "26.09.2018: Endret arbeidskrav knyttet til praksis.",
      "Arbeidskrav må være godkjent.", sep = "\n"))
    expect_equal(.clean_sections(out, "hiof")$raw_text,
                 "Muntlig eksamen, 30 minutter.\nArbeidskrav må være godkjent.", info = s)
  }
})

test_that("hvl: exam logistics and costs leave every section, the rest of the line stays", {
  out <- tibble::tibble(
    section = c("assessment", "teaching_methods", "coursework_requirements", "course_content"),
    raw_text = c(
      paste("Skriftlig skoleeksamen, 5 timer. Tid og sted for eksamen blir opplyst på Studentweb.",
            "Tid og stad for eksamen blir gitt på Canvas.", "Karakterskala A-F.", sep = "\n"),
      paste("Forelesningar og reknetimar.",
            "Emnet undervisast i haustsemesteret. Eksamen blir avholdt i starten av Januar.",
            "Kr 400 i materialpenger betales inn ved studiestart (150 for naturfag).",
            "En ekskursjon om vinteren med to overnattinger. Pris ca. kr 1600.",
            "I forbindelse med ekskursjoner må studenter ved HVL være forberedt på å betale en egenandel. Det blir lagt til rette for kompensatorisk arbeidskrav.",
            sep = "\n"),
      # a sentence that also names a coursework requirement stays
      "Fag 3: Eit arbeidskrav om digital kompetanse I samband med ekskursjonar må studentar betale ein eigenandel.",
      "Studenten betalar materialpengar (sum framgår i semesterplanen)"))
  res <- .clean_sections(out, "hvl")
  expect_equal(res$raw_text, c(
    "Skriftlig skoleeksamen, 5 timer.\nKarakterskala A-F.",
    paste("Forelesningar og reknetimar.", "Emnet undervisast i haustsemesteret.",
          "En ekskursjon om vinteren med to overnattinger.",
          "Det blir lagt til rette for kompensatorisk arbeidskrav.", sep = "\n"),
    out$raw_text[3]))
  # other institutions keep them
  expect_equal(.clean_sections(out[1, ], "nla")$raw_text, out$raw_text[1])
})

test_that("examiner, resit, appeal and admin sentences leave the sections; the design stays", {
  cl <- function(inst, text, section = "assessment")
    .clean_sections(tibble::tibble(section = section, raw_text = text), inst)$raw_text
  # the examiner arrangement alone goes; with the scale, the criteria or an
  # exam form as its subject it stays
  expect_equal(cl("hvl", paste(
    "Bacheloroppgave, 100 %.", "Intern og ekstern sensor benyttes.",
    "Sensur gjennomføres av to sensorer, hvorav en ekstern. Karakterskala A-F.",
    "Vurdering av bacheloroppgåva blir gjort av ein intern og ein ekstern sensor.",
    "Oppgaven vurderes av intern og ekstern sensor på grunnlag av læringsutbyttebeskrivelser for emnet.",
    "FoU-oppgaven blir vurdert av intern og ekstern sensor med karakterskala A – F.",
    "Muntlig eksamen vurderes av to sensorer.",
    "Ved ikke bestått karakter på bacheloroppgaven, gis gruppen anledning til å levere en forbedret versjon i påfølgende semester.",
    sep = "\n")), paste(
    "Bacheloroppgave, 100 %.", "Karakterskala A-F.",
    "Oppgaven vurderes av intern og ekstern sensor på grunnlag av læringsutbyttebeskrivelser for emnet.",
    "FoU-oppgaven blir vurdert av intern og ekstern sensor med karakterskala A – F.",
    "Muntlig eksamen vurderes av to sensorer.", sep = "\n"))
  expect_equal(cl("hvl", "Studieprogram: Bachelor i ingeniørfag, Bygg\nBacheloroppgaven er det avsluttende emnet.",
                  "course_content"), "Bacheloroppgaven er det avsluttende emnet.")
  # mf: the withdrawal rule goes, the gate before it stays
  expect_equal(cl("mf", paste("Studenter som ikke oppfyller studiekravene, kan ikke gå opp til eksamen i emnet.",
                              "For ikke å bruke et eksamensforsøk, må studenten aktivt trekke sin vurderingsmelding",
                              "til emnet innen trekkfristen 1. mai."), "coursework_requirements"),
               "Studenter som ikke oppfyller studiekravene, kan ikke gå opp til eksamen i emnet.")
  # oslomet: who may resit goes; what the resit consists of stays
  expect_equal(cl("oslomet", paste(
    "Studenter som på grunn av gyldig fravær ikke avlegger eksamen, eller som får vurderingen F, kan melde seg opp til ny/utsatt eksamen.",
    "Ved framstilling til ny/utsatt eksamen kan en bearbeidet versjon av oppgaven leveres.",
    "Kandidater som ikke består eller har gyldig fravær fra ordinær eksamen kan levere en omarbeidet versjon til ny/utsatt eksamen.",
    "Siste frist for innlevering vil fremgå av eksamensplanen.")), paste(
    "Ved framstilling til ny/utsatt eksamen kan en bearbeidet versjon av oppgaven leveres.",
    "Kandidater som ikke består eller har gyldig fravær fra ordinær eksamen kan levere en omarbeidet versjon til ny/utsatt eksamen."))
  # oslomet: the pointer to the course whose page holds the Fagplan goes (2026-11-29)
  expect_equal(cl("oslomet", paste(
    "Fagplanen tilhørende dette emnet er lagt på emne MGMU4100 Musikk og musikkdidaktikk 1.",
    "Emnet handler om musikk."), "course_content"), "Emnet handler om musikk.")
  expect_equal(cl("oslomet", paste0(
    "Fagplanen som høyrer til dette emnet er lagt på emne M1GNO1100 Norsk 1, emne 1.\n",
    "Emnet handlar om lesing."), "course_content"), "Emnet handlar om lesing.")
  expect_equal(cl("oslomet", "Fagplanen bygger på rammeplanen.", "course_content"), "Fagplanen bygger på rammeplanen.")
  expect_equal(cl("vid", "Utsatt eksamen er tilsvarende ordinær eksamen.\nUtsatt eksamen er en individuell skriftlig hjemmeeksamen.\nVeileder er ikke sensor."),
               "Utsatt eksamen er en individuell skriftlig hjemmeeksamen.")
  expect_equal(cl("hiof", paste("Grades: A-F.", "In the case of a Fail, the group may improve the portfolio and resubmit it at a new exam.",
                                "If the candidates wish to appeal about the result, all group members must sign the letter of appeal.",
                                "At a new exam it is only necessary to retake one of the parts.", sep = "\n")),
               "Grades: A-F.\nAt a new exam it is only necessary to retake one of the parts.")
  expect_equal(cl("inn", "Bestått/Ikke bestått. Sensureres av faglærer og én ekstern sensor.\na. leveres som et produkt. Eksamensresultatet kan påklages."),
               "Bestått/Ikke bestått.\na. leveres som et produkt.")
  expect_equal(cl("uio", "Undervisningen er bundet 4 timer per uke.\nAdgang til undervisning: Undervisningen er kun åpen for studenter med opptak i emnet.",
                  "teaching_methods"), "Undervisningen er bundet 4 timer per uke.")
  # uis: the workload budget goes with its lines of hours, the teaching stays
  expect_equal(cl("uis", paste("Forelesning og gruppearbeid.", "Forventet timeinnsats (413 timer): Undervisning: 77 timer",
                               "Forberedelse + etterarbeid: 214 timer", "FOU-oppgave: 100 timer",
                               "Studentane skal ha 5 dagar med praksis.", sep = "\n"), "teaching_methods"),
               "Forelesning og gruppearbeid.\nStudentane skal ha 5 dagar med praksis.")
  # steiner (wrapped PDF lines): examiner, diploma and resubmission go, the scale stays
  expect_equal(cl("steiner", paste(
    "FoU-oppgaven blir vurdert av intern og ekstern sensor med karakterskala A – F. Veileder er vanligvis",
    "intern sensor. Tittel og karakter på FoU-oppgaven noteres på vitnemålet.",
    "Hvis oppgaven vurderes til karakteren F, ikke bestått, kan kandidaten levere ny oppgave til angitt frist.", sep = "\n")),
    "FoU-oppgaven blir vurdert av intern og ekstern sensor med karakterskala A – F.")
  expect_equal(cl("uib", "Intern sensur med minst to sensorar.\nIntern sensur med nytt vurderingsuttrykk : Bestått / ikke bestått."),
               "Intern sensur med nytt vurderingsuttrykk : Bestått / ikke bestått.")
  # other institutions keep them
  expect_equal(cl("nla", "Intern og ekstern sensor benyttes."), "Intern og ekstern sensor benyttes.")
})

test_that("uib footer and error banner are removed", {
  txt <- paste("Mappevurdering.",
               "Vi opplever problemer med å hente inn eksamensinformasjon for dette emnet.",
               "Lukk", "Fagdidaktikk i spansk 3",
               "Dette bør du vite om eksamen", "Institutt for fremmedspråk", "Til toppen",
               sep = "\n")
  res <- .clean_sections(tibble::tibble(section = "assessment", raw_text = txt), "uib")
  expect_equal(res$raw_text, "Mappevurdering.")
})

# --- Inline coursework lines ---

test_that("nord-style gate lines move from assessment to coursework_requirements", {
  out <- tibble::tibble(section = "assessment", raw_text = paste(
    "Obligatorisk deltakelse (OD): Minst 80 % av undervisningen.",
    "Arbeidskrav (AK): Tre skriftlige arbeider. Må være godkjent.",
    "Eksamen",
    "Skriftlig individuell skoleeksamen, 4 timer.", sep = "\n"))
  res <- .split_inline_coursework(out)
  s <- stats::setNames(res$raw_text, res$section)
  expect_equal(s[["assessment"]], "Eksamen\nSkriftlig individuell skoleeksamen, 4 timer.")
  expect_match(s[["coursework_requirements"]], "^Obligatorisk deltakelse \\(OD\\).*\nArbeidskrav \\(AK\\)")
})

test_that("uit 2008: 'Beskriving av arbeidskrav' and a numbered gate point move out", {
  split <- function(x) {
    res <- .split_inline_coursework(tibble::tibble(section = "assessment", raw_text = x))
    stats::setNames(res$raw_text, res$section)
  }
  s <- split(paste("Beskriving av arbeidskrav: Eit munnleg innlegg. Vurderast som godkjent/ikke godkjent.",
                   "Beskriving av eksamen: 1 essay på 10-12 sider. Vurderes etter karakterskalaen A-F."))
  expect_match(s[["coursework_requirements"]], "^Beskriving av arbeidskrav: Eit munnleg innlegg")
  expect_equal(s[["assessment"]], "Beskriving av eksamen: 1 essay på 10-12 sider. Vurderes etter karakterskalaen A-F.")
  s <- split(paste("1) Ved semesterstart får studenter beskjed om krav til antall godkjente oppgaver",
                   "for å gå opp til eksamen. 2) Skriftlig eksamen utgjør 100 % av sluttkarakter."))
  expect_match(s[["coursework_requirements"]], "godkjente oppgaver for å gå opp til eksamen\\.$")
  expect_equal(s[["assessment"]], "2) Skriftlig eksamen utgjør 100 % av sluttkarakter.")
  # the same point split by a blank line in the source
  s <- split(paste0("1) Ved semesterstart får studenter beskjed fra faglærer om obligatoriske\n\n",
                    "skal løses og leveres inn, og om krav til antall godkjente oppgaver for å gå opp til ",
                    "skriftlig eksamen.\n\n2) Skriftlig eksamen utgjør 100 % av sluttkarakter."))
  expect_match(s[["coursework_requirements"]], "^1\\) Ved .*obligatoriske\n\nskal løses .*eksamen\\.$")
  expect_equal(trimws(s[["assessment"]]), "2) Skriftlig eksamen utgjør 100 % av sluttkarakter.")
  # not a numbered point, or one that ends in a full stop
  expect_equal(.unwrap_lines(c("Ved semesterstart", "", "skal")), c("Ved semesterstart", "", "skal"))
  expect_equal(.unwrap_lines(c("1) Eksamen.", "", "skal")), c("1) Eksamen.", "", "skal"))
  expect_equal(.unwrap_lines(c("2. studieår", "", "muntlig presentasjon")), c("2. studieår", "", "muntlig presentasjon"))
})

test_that("khio English: the gate sentence and 'The course requirements are' move out", {
  res <- .split_inline_coursework(tibble::tibble(section = "assessment", raw_text = paste(
    "All course requirements must be approved in order for a student to receive a final course assessment.",
    "The course is graded pass/fail.")), labels = FALSE)
  s <- stats::setNames(res$raw_text, res$section)
  expect_equal(s[["coursework_requirements"]],
               "All course requirements must be approved in order for a student to receive a final course assessment.")
  expect_equal(s[["assessment"]], "The course is graded pass/fail.")
  # a graded part of the exam is no gate (nla)
  expect_no_match(paste("The semester assignment must be considered as passed (A - E) in order for the students",
                        "to be able to present themselves to the oral exam."), .gate_sentence_regex, perl = TRUE)
  txt <- paste("Teacher-led instruction will take place as lectures and seminars.", "The course requirements are",
               "mandatory attendance and active participation in the course", "completed reading", sep = "\n")
  res <- .split_inline_coursework(tibble::tibble(section = "teaching_methods", raw_text = txt), "heading", "teaching_methods")
  s <- stats::setNames(res$raw_text, res$section)
  expect_equal(s[["teaching_methods"]], "Teacher-led instruction will take place as lectures and seminars.")
  expect_match(s[["coursework_requirements"]], "^The course requirements are\nmandatory attendance .*\ncompleted reading$")
  # a sentence that opens with a share moves by itself (uia)
  txt <- paste("Forelesninger og seminar. Individuelt arbeid og praktisk utprøving. 70% obligatorisk fremmøte i emnet.",
               "Sentralt i emnet er arbeidet med å videreutvikle studentenes digitale kompetanse.")
  res <- .split_inline_coursework(tibble::tibble(section = "teaching_methods", raw_text = txt), "heading", "teaching_methods")
  s <- stats::setNames(res$raw_text, res$section)
  expect_equal(s[["coursework_requirements"]], "70% obligatorisk fremmøte i emnet.")
  expect_match(s[["teaching_methods"]], "Individuelt arbeid og praktisk utprøving\\. Sentralt i emnet")
  # a share "av disse" that is a gate only with the sentence it names takes it along (uit)
  txt <- paste("Vår. I løpet av kurset blir det gitt kortere oppgaver/øvelser som skal forberedes hjemme.",
               "70 % av disse skal være besvart for å kunne gå opp til eksamen. Oppgaven kan besvares på norsk.")
  res <- .split_inline_coursework(tibble::tibble(section = "teaching_methods", raw_text = txt), "heading", "teaching_methods")
  s <- stats::setNames(res$raw_text, res$section)
  expect_match(s[["coursework_requirements"]], "^I løpet av kurset .* 70 % av disse skal .*eksamen\\.$")
  expect_equal(trimws(s[["teaching_methods"]]), "Vår. Oppgaven kan besvares på norsk.")
  # attendance in the course up to the placement is no placement attendance (uia)
  expect_match(paste("Grunnskolelærerstudenter må ha 70% obligatorisk tilstedeværelse i emnet frem til praksis",
                     "(inkludert fellessamlinger) og etter praksis deltagelse i obligatoriske aktiviteter."),
               .attendance_sentence_regex, perl = TRUE)
  expect_no_match("For å bestå praksis må studenten ha 100 % oppmøte i praksisperioden.", .attendance_sentence_regex, perl = TRUE)
  # but not one after an abbreviation
  for (x in c("Deltakelse på seminar, min. 80% fremmøte.", "For å få godkjent en oppgave må ca. 50% være riktig.",
              "Studenten må ha fått godkjent prøven, dvs. 100% riktig.", "Fravær på maks. 20 % aksepteres."))
    expect_length(stringr::str_split_1(x, .sentence_end), 1)
})

test_that("a gate label takes the paragraph it names along", {
  split <- function(...) {
    res <- .split_inline_coursework(tibble::tibble(section = "assessment",
                                                   raw_text = paste(..., sep = "\n")))
    stats::setNames(res$raw_text, res$section)
  }
  # uit: colon-ended lead-in, then a list of short items
  s <- split("Følgende arbeidskrav må være godkjent før man kan framstille seg for eksamen:", "",
             "70 % deltakelse på all undervisning", "25 minutters framlegg", "",
             "Eksamen består av:", "", "Individuell muntlig eksamen.")
  expect_equal(s[["coursework_requirements"]], paste(
    "Følgende arbeidskrav må være godkjent før man kan framstille seg for eksamen:",
    "70 % deltakelse på all undervisning", "25 minutters framlegg", sep = "\n"))
  expect_match(s[["assessment"]], "^\\s*Eksamen består av:\n\nIndividuell muntlig eksamen\\.$")
  # ... a participation item that names an exam stays in the list (uit, 2026-12-01)
  items <- c("Utstillingsdeltakelse", "Deltakelse på medstudenters fagteoretiske/fagdidaktiske eksamensframlegg",
             "Deltaking på medstudentar sine eksamensframlegg", "70 % deltakelse på undervisning")
  s <- split("Følgende arbeidskrav må være gjennomført og godkjent før man kan framstille seg til eksamen:",
             paste(items, collapse = "\n"), "", "Eksamen består av:", "", "Muntlig eksamen i gruppe.")
  expect_equal(s[["coursework_requirements"]], paste(
    "Følgende arbeidskrav må være gjennomført og godkjent før man kan framstille seg til eksamen:",
    paste(items, collapse = "\n"), sep = "\n"))
  expect_match(s[["assessment"]], "^\\s*Eksamen består av:\n\nMuntlig eksamen i gruppe\\.$")
  # nord: a label without a colon takes a body paragraph, not another label
  s <- split("Sammensatt vurdering.", "", "Obligatorisk deltakelse (OD)", "",
             "Det kreves 80 prosent deltakelse. Teller 0/100.", "", "Eksamen", "",
             "Inntil 4 arbeidskrav (AK). Teller 0/100 av karakter.", "",
             "Obligatorisk arbeid (OA)", "", "Mappe (MA)", "", "Skriftlig eksamen.")
  expect_equal(s[["coursework_requirements"]], paste(
    "Obligatorisk deltakelse (OD)", "Det kreves 80 prosent deltakelse. Teller 0/100.",
    "Inntil 4 arbeidskrav (AK). Teller 0/100 av karakter.", "Obligatorisk arbeid (OA)",
    sep = "\n"))
  expect_match(s[["assessment"]], "Eksamen\n+Mappe \\(MA\\)\n+Skriftlig eksamen\\.$")
  # a label stops at the next assessment component; "Arbeidskrav 3: x" is no label
  s <- split("Arbeidskrav (AK):", "AK1 Skriftlig arbeid. Teller 0/100.",
             "Praktisk eksamen (PE): Individuell. Teller 100/100.", "",
             "Arbeidskrav 3: utvikle undervisningsdesign", "",
             "Individuell presentasjon (MU), teller 100/100 av karakteren")
  expect_equal(s[["coursework_requirements"]], paste(
    "Arbeidskrav (AK):", "AK1 Skriftlig arbeid. Teller 0/100.",
    "Arbeidskrav 3: utvikle undervisningsdesign", sep = "\n"))
  expect_match(s[["assessment"]], "^Praktisk eksamen \\(PE\\).*\n+Individuell presentasjon")
  # gate and assessment on one line (uit master theses)
  s <- split("Arbeidskrav: Prosjektskissen skal godkjennes. Vurdering: Oppgaven vurderes A-F.")
  expect_equal(s[["coursework_requirements"]], "Arbeidskrav: Prosjektskissen skal godkjennes.")
  expect_equal(s[["assessment"]], "Vurdering: Oppgaven vurderes A-F.")
  # ... but the gate's own pass/fail stays with it (nord)
  s <- split("Obligatorisk deltakelse (OD): Krav om 80 %. Vurdering: Godkjent/ikke godkjent.",
             "Obligatorisk arbeid (OA): Tre oppgaver. Vurdering:", "", "Godkjent/ikke godkjent.",
             "", "Skriftlig eksamen (S).")
  expect_equal(trimws(s[["assessment"]]), "Skriftlig eksamen (S).")
  # ... and the paragraphs after it that still speak of a gate, no more
  s <- split("Obligatorisk deltakelse (OD)", "", "Aktivt samarbeid er nødvendig.", "",
             "Det er derfor obligatorisk oppmøte.", "", "Skriftlig skoleeksamen, 6 timer.")
  expect_equal(s[["coursework_requirements"]], paste("Obligatorisk deltakelse (OD)",
    "Aktivt samarbeid er nødvendig.", "Det er derfor obligatorisk oppmøte.", sep = "\n"))
  expect_equal(trimws(s[["assessment"]]), "Skriftlig skoleeksamen, 6 timer.")
  s <- split("ARBEIDSKRAV: En presentasjon.EKSAMEN: Semesteroppgave.")
  expect_equal(s[["assessment"]], "EKSAMEN: Semesteroppgave.")
  s <- split("Arbeidskrav: 12 av 18 oppgaver. Emnet evalueres med skoleeksamen.")
  expect_equal(s[["assessment"]], "Emnet evalueres med skoleeksamen.")
})

test_that("a gate heading takes its block, up to a heading or the exam (ntnu)", {
  split <- function(...) {
    res <- .split_inline_coursework(tibble::tibble(section = "assessment",
                                                   raw_text = paste(..., sep = "\n")))
    stats::setNames(res$raw_text, res$section)
  }
  # numbered requirements across blank lines, up to the next heading
  s <- split("OBLIGATORISKE ARBEIDSKRAV:", "1. Delta på innføring i kartlegging.", "",
             "2. Prøve ut materiell i gruppe. Arbeidskravet skal utføres i gruppe.", "",
             "Obligatoriske arbeidskrav vurderes som godkjent/ikke godkjent.", "",
             "Individuell fordypningsoppgave",
             "Oppgaven skal være et individuelt faglig arbeid.", "",
             "Vurderingsordning: Oppgave", "Karakter: Bokstavkarakterer")
  expect_equal(s[["coursework_requirements"]], paste(
    "OBLIGATORISKE ARBEIDSKRAV:", "1. Delta på innføring i kartlegging.",
    "2. Prøve ut materiell i gruppe. Arbeidskravet skal utføres i gruppe.",
    "Obligatoriske arbeidskrav vurderes som godkjent/ikke godkjent.", sep = "\n"))
  expect_match(s[["assessment"]], "^\\s*Individuell fordypningsoppgave\nOppgaven skal.*Karakter: Bokstavkarakterer$")
  # without a blank line, a paragraph on the thesis ends the block (MGLU5222-A)
  s <- split("Obligatoriske arbeidskrav:", "- Midtveisseminar",
             "Obligatoriske arbeidskrav må være godkjent før en kan framstille seg til eksamen.",
             "Masteroppgaven skrives normalt i monografiform.", "Vurderingsordning: Masteroppgave")
  expect_equal(s[["assessment"]], "Masteroppgaven skrives normalt i monografiform.\nVurderingsordning: Masteroppgave")
  # short items without blank lines, then the exam with no blank line before it
  s <- split("Obligatoriske aktiviteter", "Muntlig gruppepresentasjon", "Inntil 8 skriftlige oppgaver",
             "Alle må være godkjent før eksamen.", "Inntil 2 obligatoriske arbeidskrav",
             "Muntlig eksamen.", "Evaluering", "Skriftlig hjemmeeksamen (5 dager).")
  expect_equal(s[["coursework_requirements"]], paste(
    "Obligatoriske aktiviteter", "Muntlig gruppepresentasjon", "Inntil 8 skriftlige oppgaver",
    "Alle må være godkjent før eksamen.", "Inntil 2 obligatoriske arbeidskrav", sep = "\n"))
  expect_equal(s[["assessment"]], "Muntlig eksamen.\nEvaluering\nSkriftlig hjemmeeksamen (5 dager).")
  # over a colon lead-in the heading is a label: the lead-in takes its list (uit)
  s <- split("Arbeidskrav:", "", "Følgende arbeidskrav må være godkjent før eksamen:", "",
             "Et muntlig framlegg", "En kortere skriftlig oppgave", "",
             "Alle skriftlige arbeider skal ha 1,5 linjeavstand.", "", "Eksamen består av:")
  expect_equal(s[["coursework_requirements"]], paste("Arbeidskrav:",
    "Følgende arbeidskrav må være godkjent før eksamen:", "Et muntlig framlegg",
    "En kortere skriftlig oppgave", sep = "\n"))
  # a colon lead-in stops at the assessment proper
  s <- split("Følgende arbeidskrav må være godkjent før eksamen:", "To innleveringer",
             "Eksamen: Mappe", "Vurdering gis med bokstavkarakter.")
  expect_equal(s[["assessment"]], "Eksamen: Mappe\nVurdering gis med bokstavkarakter.")
})

test_that("nord abbreviations, number words and English labels are gates", {
  split <- function(...) {
    res <- .split_inline_coursework(tibble::tibble(section = "assessment",
                                                   raw_text = paste(..., sep = "\n")))
    stats::setNames(res$raw_text, res$section)
  }
  # "OD:"/"AK:" and "• OD"/"• AK" without a number (NOR5005, AKV6000)
  s <- split("OD: Obligatorisk deltakelse, min. 80% oppmøte. Godkjent/ikke godkjent.", "",
             "AK: Studenten skal ha godkjent inntil tre faglige arbeidskrav.", "",
             "• AK Arbeidskrav, godkjent / ikke godkjent.", "",
             "Oppgave med justerende muntlig (OMU). A-F. Vektes 100 % av karakteren.")
  expect_equal(s[["coursework_requirements"]], paste(
    "OD: Obligatorisk deltakelse, min. 80% oppmøte. Godkjent/ikke godkjent.",
    "AK: Studenten skal ha godkjent inntil tre faglige arbeidskrav.",
    "• AK Arbeidskrav, godkjent / ikke godkjent.", sep = "\n"))
  expect_match(s[["assessment"]], "^\\s*Oppgave med justerende muntlig")
  # a number word (ORG2007)
  s <- split("To arbeidskrav. Godkjent/Ikke godkjent.", "", "Oppgave, individuelt. Karakter A-F.")
  expect_equal(s[["coursework_requirements"]], "To arbeidskrav. Godkjent/Ikke godkjent.")
  expect_equal(trimws(s[["assessment"]]), "Oppgave, individuelt. Karakter A-F.")
  # English: the label takes its requirement, not the graded part (PRO9011)
  s <- split("Coursework requirements:", "",
             "Individual presentation; represents 0/100 of the grade. Approved/not approved.",
             "Individual written assignment, represents 100/100 of the grade. Pass/fail")
  expect_equal(s[["coursework_requirements"]], paste("Coursework requirements:",
    "Individual presentation; represents 0/100 of the grade. Approved/not approved.", sep = "\n"))
  expect_equal(trimws(s[["assessment"]]), "Individual written assignment, represents 100/100 of the grade. Pass/fail")
  # an English heading stops at the evaluation (ntnu)
  s <- split("Compulsory assignments", "A one-week field course.", "Further on evaluation",
             "Oral exam (30%): Presentation.")
  expect_equal(s[["coursework_requirements"]], "Compulsory assignments\nA one-week field course.")
  expect_equal(s[["assessment"]], "Further on evaluation\nOral exam (30%): Presentation.")
  # a line naming a gate and an exam part stays in assessment too (SOS5003)
  s <- split("Arbeidskrav og hjemmeeksamen (3 dager)")
  expect_equal(s[["assessment"]], "Arbeidskrav og hjemmeeksamen (3 dager)")
  expect_equal(s[["coursework_requirements"]], "Arbeidskrav og hjemmeeksamen (3 dager)")
  # ... as does a gate line that counts towards the grade
  s <- split("AK og refleksjonsnotat. Bestått/ikke bestått. Vektes 50 %.")
  expect_equal(s[["assessment"]], "AK og refleksjonsnotat. Bestått/ikke bestått. Vektes 50 %.")
  # not a gate: lowercase "od", a word that starts with AK, a gate merely before the exam
  out <- tibble::tibble(section = "assessment", raw_text = paste(
    "AKV6000 vurderes med mappe.", "od: ikke en etikett", "Eksamen etter arbeidskrav og seminar.",
    sep = "\n"))
  expect_equal(.split_inline_coursework(out), out)
})

test_that("a gate sentence moves to coursework_requirements, at every institution", {
  split <- function(..., labels = TRUE) {
    res <- .split_inline_coursework(tibble::tibble(section = "assessment",
                                                   raw_text = paste(..., sep = "\n")), labels)
    stats::setNames(res$raw_text, res$section)
  }
  # one sentence among others moves alone (uit 2008)
  s <- split("Kurset avsluttes med 4 t skriftlig eksamen. Tilgang til slutteksamen forutsetter godkjente øvelser. Bokstavkarakterer (A-F).")
  expect_equal(s[["assessment"]], "Kurset avsluttes med 4 t skriftlig eksamen. Bokstavkarakterer (A-F).")
  expect_equal(s[["coursework_requirements"]], "Tilgang til slutteksamen forutsetter godkjente øvelser.")
  # without the label split (uib), only the sentence moves
  s <- split("Skriftleg skuleeksamen, 4 timar.", "Godkjend obligatorisk arbeid er ein føresetnad for å gå opp til eksamen.",
             labels = FALSE)
  expect_equal(s[["assessment"]], "Skriftleg skuleeksamen, 4 timar.")
  expect_equal(s[["coursework_requirements"]], "Godkjend obligatorisk arbeid er ein føresetnad for å gå opp til eksamen.")
  for (x in c("Arbeidskravene må være utført innen fastsatt frist og godkjent av faglærer før studenten kan fremstille seg til eksamen.",
              "Alle definerte arbeidskrav i emnet, må være forevist og godkjent av faglærer før avsluttende vurdering.",
              "Arbeidskrav inngår ikke i karakteren, men må utføres eller være godkjent innen satte frister for at emnet skal være bestått.",
              "For å kunne gå opp til eksamen må alle obligatoriske arbeidskrav være bestått.",
              "Obligatoriske innleveringer og terminprøve (juleprøve) må være bestått for å få adgang til avsluttende eksamen.",
              "Approval of this assignment is required in order to take the final exam.",
              "1 individual assignment must be approved in order to be allowed to take the written examination.",
              # a condition for handing in, presenting or grading the assessed work
              "For å kunne fremstille prosjektoppgaven til vurdering må deltakerne ha fått godkjent på mellomperiodearbeidet.",
              "Arbeidskrav må være godkjent for å få endelig karakter i emnet.",
              "For å kunne få endelig vurdering i emnet, må både OD og AK være vurdert til godkjent.",
              "Dei obligatoriske arbeidskrava må vere godkjende før ein kan få oppgåva vurdert.",
              "Alle oppgaver i kurset må være gjennomført og godkjent for at eksamensoppgaven skal kunne innleveres.",
              "All obligatorisk aktivitet må være bestått for å kunne levere bacheloroppgaven.",
              "Arbeidskrav og obligatorisk deltakelse må være bestått for fremstilling til hjemmeeksamen.",
              "The teacher must approve all three work requirements before the student can submit the semester paper.")) {
    expect_equal(split("Skriftlig eksamen.", x, labels = FALSE)[["coursework_requirements"]], x)
  }
  # usn's hard-wrapped sentence moves whole, line break and all
  s <- split("For at studenten skal kunne gå opp til eksamen, må obligatoriske skriftlige og muntlige",
             "arbeidskrav være godkjent. Omfang og form på arbeidskravene oppgis ved semesterstart.",
             "Skriftlig eksamen, 4 timer.")
  expect_equal(s[["coursework_requirements"]], paste(
    "For at studenten skal kunne gå opp til eksamen, må obligatoriske skriftlige og muntlige",
    "arbeidskrav være godkjent.", sep = "\n"))
  expect_equal(s[["assessment"]], "Omfang og form på arbeidskravene oppgis ved semesterstart.\nSkriftlig eksamen, 4 timer.")
  # uit English: "Assignments:" heads the paragraphs that speak of the gate
  s <- split("Assignments:", "", "Online students: Assignments to teacher-supplied questions. The assignments have to be approved by the teacher(s) before students are allowed to sit the final exam.",
             "", "Bachelor students: 3 written assignments. The assignments have to be approved before students are allowed to sit the final exam.",
             "", "Exam:", "", "A final written, home exam (3 days).")
  expect_match(s[["coursework_requirements"]], "^Assignments:\nOnline students: .*\nBachelor students: ")
  expect_match(s[["assessment"]], "^\\s*Exam:\n+A final written, home exam \\(3 days\\)\\.$")
  # a gate sentence ending in a colon takes its list across blank lines, and
  # "Requirements" goes with it
  s <- split("Requirements", "", "The following coursework requirements must be approved in order to take the exam:", "",
             "- A presentation.", "", "- An analysis of a text.", "", "Assessment method:", "A 4-hour school exam.")
  expect_equal(s[["coursework_requirements"]], paste("Requirements",
    "The following coursework requirements must be approved in order to take the exam:",
    "- A presentation.", "- An analysis of a text.", sep = "\n"))
  # ... and stops at a label naming other information (ntnu)
  s <- split("Obligatoriske aktiviteter:",
             "De følgende obligatoriske aktivitetene må være godkjent for å kunne levere eksamensoppgaven:",
             "En skriftlig refleksjon", "Annen relevant informasjon", "Samarbeid med en institusjon.")
  expect_equal(s[["assessment"]], "Annen relevant informasjon\nSamarbeid med en institusjon.")
  # ... but no line about the exam
  s <- split("Følgende arbeidskerav må være godkjent før man kan fremstille seg til eksamen:", "",
             "Eksamen og vurdering", "Muntlig eksamen.")
  expect_equal(s[["assessment"]], "\nEksamen og vurdering\nMuntlig eksamen.")
})

test_that("a gate sentence moved after the FS timestamp is kept (uia)", {
  out <- tibble::tibble(section = c("assessment", "coursework_requirements"), raw_text = c(
    "Vurderes til Bestått/Ikke bestått.\nFor at de kliniske studiene skal vurderes til Bestått, må studenten ha oppfylt kravet om tilstedeværelse.",
    "Studenten må ha fått godkjent to refleksjonsnotat.\nSist hentet fra FS (Felles studentsystem) 16. okt. 2026 11:44:59"))
  res <- .clean_sections(.split_inline_coursework(out, FALSE), "uia")
  expect_equal(res$raw_text[2], paste("Studenten må ha fått godkjent to refleksjonsnotat.",
    "For at de kliniske studiene skal vurderes til Bestått, må studenten ha oppfylt kravet om tilstedeværelse.", sep = "\n\n"))
})

test_that("requirements under the teaching or content heading move to coursework", {
  split <- function(section, ...) {
    out <- tibble::tibble(section = c(section, "assessment"),
                          raw_text = c(paste(..., sep = "\n"), "Skriftlig eksamen."))
    res <- .split_inline_coursework(out, "heading", section)
    stats::setNames(res$raw_text, res$section)
  }
  # a gate sentence, and the sentence a pointing-back gate names (nord)
  s <- split("teaching_methods", "Forelesninger og øvinger. Det blir gitt 2 øvinger som skal leveres i Excel. Begge disse kreves godkjent for adgang til eksamen.")
  expect_equal(s[["teaching_methods"]], "Forelesninger og øvinger.")
  expect_equal(s[["coursework_requirements"]],
               "Det blir gitt 2 øvinger som skal leveres i Excel. Begge disse kreves godkjent for adgang til eksamen.")
  s <- split("teaching_methods", "Studenten skal skrive ei seminaroppgåve. Dei obligatoriske arbeidskrava må vere godkjende før ein kan få oppgåva vurdert.")
  expect_equal(s[["teaching_methods"]], "Studenten skal skrive ei seminaroppgåve.")
  s <- split("teaching_methods", "Lectures: 40 h. Three mandatory homework sets. A passing grade is required of two homework sets for permission to take the exam.")
  expect_equal(s[["coursework_requirements"]], "A passing grade is required of two homework sets for permission to take the exam.")
  s <- split("teaching_methods", "Seminars and supervision. Mandatory course work: Attendance is mandatory in all seminars. Teaching and exam terms: A thesis seminar is offered.")
  expect_equal(s[["teaching_methods"]], "Seminars and supervision. Teaching and exam terms: A thesis seminar is offered.")
  expect_equal(s[["coursework_requirements"]], "Mandatory course work: Attendance is mandatory in all seminars.")
  s <- split("course_content", "Statistikk.", "The student must pass the project assignment before (s)he can take the exam.")
  expect_equal(s[["course_content"]], "Statistikk.")
  # a gate heading takes its block (ntnu), a line with nord's abbreviation moves
  s <- split("teaching_methods", "Forelesninger.", "", "Obligatoriske aktiviteter:", "Deltakelse på tre seminar",
             "75% oppmøte på seminar", "", "Undervisningen foregår på campus.")
  expect_equal(s[["coursework_requirements"]],
               "Obligatoriske aktiviteter:\nDeltakelse på tre seminar\n75% oppmøte på seminar")
  expect_match(s[["teaching_methods"]], "^Forelesninger\\.\n+Undervisningen foregår på campus\\.$")
  s <- split("teaching_methods", "Laboratoriekurs.", "Obligatorisk deltakelse (OD) på laboratorieøvelser")
  expect_equal(s[["coursework_requirements"]], "Obligatorisk deltakelse (OD) på laboratorieøvelser")
  # a line stating the assessment form moves to assessment, with the exam
  # labels under it (ntnu masters, nord)
  s <- split("teaching_methods", "Forelesninger, seminar, framlegg av deltakerne.",
             "Vurderingsform: Deltakelse, paper.", "Karakter: Bokstavkarakter (A-F)", "Undervisningen er på engelsk.")
  expect_equal(s[["teaching_methods"]], "Forelesninger, seminar, framlegg av deltakerne.\nUndervisningen er på engelsk.")
  expect_equal(s[["assessment"]], "Skriftlig eksamen.\n\nVurderingsform: Deltakelse, paper.\nKarakter: Bokstavkarakter (A-F)")
  expect_false("coursework_requirements" %in% names(s))
  res <- .split_inline_coursework(tibble::tibble(section = "teaching_methods",
    raw_text = "Vurderingsform: Masteroppgaven, samt 1 times muntlig eksamen."), "heading", "teaching_methods")
  expect_equal(res$raw_text[res$section == "assessment"], "Vurderingsform: Masteroppgaven, samt 1 times muntlig eksamen.")
  s <- split("teaching_methods", "Veiledning i apoteket.", "Vurderingsinnhold:  Kriterier for praksis",
             "Vurderingsform:    Midtveisvurdering og sluttvurdering")
  expect_equal(s[["teaching_methods"]], "Veiledning i apoteket.")
  # not: a teaching form named "Assignments", a mention of obligatory subjects,
  # a description of the arbeidskrav, a gate label that only says something
  out <- tibble::tibble(section = "teaching_methods", raw_text = paste(
    "Lectures", "Assignments", "Project work", "Det forutsettes at studentene deltar aktivt.",
    "Arbeidskravene har som forutsetning at studentene arbeider selvstendig.",
    "Arbeidskrav: 20 timer", "Vurdering: Godkjend/ ikkje godkjend.", "Eksamen: 6 timer", sep = "\n"))
  expect_equal(.split_inline_coursework(out, "heading", "teaching_methods"), out)
  out <- tibble::tibble(section = "course_content", raw_text = paste(
    "Studentene skal utvikle kompetanse for å kunne undervise og veilede elever i de obligatoriske programfagene."))
  expect_equal(.split_inline_coursework(out, "heading", "course_content"), out)
})

test_that("compulsory attendance stated alone moves from assessment, praksis attendance stays", {
  out <- tibble::tibble(section = "assessment", raw_text = paste(
    "Deltakelse på 80 % av undervisning. Deltakelse telles time for time.",
    "70 % obligatorisk deltakelse på seminarundervisning",
    "Hjemmeeksamen, 1 uke.", sep = "\n"))
  res <- .split_inline_coursework(out, FALSE)
  s <- stats::setNames(res$raw_text, res$section)
  expect_equal(s[["assessment"]], "Deltakelse telles time for time.\nHjemmeeksamen, 1 uke.")
  expect_equal(s[["coursework_requirements"]],
               "Deltakelse på 80 % av undervisning.\n70 % obligatorisk deltakelse på seminarundervisning")
  for (x in c("For å bestå praksis må studenten ha 100 % oppmøte.", "Det er krav om 100 % tilstedeværelse i praksis.")) {
    out <- tibble::tibble(section = "assessment", raw_text = x)
    expect_equal(.split_inline_coursework(out, FALSE), out)
  }
})

test_that("a uit lead-in takes its list though an item names the exam", {
  res <- .split_inline_coursework(tibble::tibble(section = "assessment", raw_text = paste(
    "Følgende arbeidskrav må være godkjent før man kan framstille seg til eksamen:",
    "framlegg av utkast til eksamensarbeid (hjemmeeksamen) i emnet", "utkast til bacheloroppgaven",
    "70 % deltakelse på undervisning", "", "Eksamen i emnet består av:", "en hjemmeoppgave", sep = "\n")))
  s <- stats::setNames(res$raw_text, res$section)
  expect_match(s[["coursework_requirements"]], "framlegg av utkast.*\n70 % deltakelse på undervisning$")
  expect_match(s[["assessment"]], "^\\s*Eksamen i emnet består av:\nen hjemmeoppgave$")
})

test_that("exam parts, exam tables and graded components stay in assessment", {
  keep <- function(x, labels = FALSE) {
    out <- tibble::tibble(section = "assessment", raw_text = x)
    expect_equal(.split_inline_coursework(out, labels), out)
  }
  # the exam's own parts or a pass of the exam, not a gate
  keep("Begge deleksamener må være bestått for å få samlet karakter i emnet (A-F).")
  keep("Mappen må som helhet være vurdert til bestått før studenten kan fremstille seg til muntlig eksamen.")
  keep("Studenten leverer ein tekst. Begge må vere bestått for å få godkjent eksamen.")
  keep("Alle delene må være godkjent/bestått for å få endelig karakter i emnet.")
  keep("Praksis må være bestått før eksamen kan avlegges.")
  keep("Emnet har en sammensatt vurdering som betyr at alle delene må være godkjent og bestått for å få endelig karakter i emnet.")
  keep("Friluftsliv, skikurs og kanotur er deleksamen som må være godkjent for å få karakter i emnet.")
  keep("Alle de 4 elementene i vurderingsmappen må vurderes som bestått for at kandidaten skal få godkjent vurderingsmappen.")
  keep("For å bestå en modul må man bestå modulens test og levere et godkjent inkrement av prosjektet.")
  # a sentence without a subject names its gate in the sentence before (uis)
  keep("Mappe bestående av 6 mindre arbeider. Må være godkjent for å kunne gå opp til eksamen.")
  # a row of an exam table (hivolda)
  keep(paste("Praktisk eksamen\tIndividuell\t4-6 Veker\tA-F\t40\tFramsyning. Framsyninga og",
             "forskingsoppgåva må begge vere godkjend for å få gjennomføre den munnlege eksamenen."))
  # timing, not a condition
  keep("48 timer før eksamen trekker kandidaten en undervisningsøkt, utarbeidet i arbeidskrav.")
  # usn: "Obligatorisk arbeid (40%)" counts towards the grade: it stays (and is copied)
  s <- .split_inline_coursework(tibble::tibble(section = "assessment", raw_text = paste(
    "Skriftlig eksamen 3 timer (60%)",
    "Obligatorisk arbeid (40%) bestående av fire like store deler gjennom semesteret.", sep = "\n")))
  expect_equal(s$raw_text[s$section == "assessment"], paste("Skriftlig eksamen 3 timer (60%)",
    "Obligatorisk arbeid (40%) bestående av fire like store deler gjennom semesteret.", sep = "\n"))
  expect_true(grepl(.graded_component_regex, "Obligatorisk arbeid (40%)", perl = TRUE))
  expect_false(grepl(.graded_component_regex, "Obligatorisk frammøte (80%)", perl = TRUE))
  expect_false(grepl(.graded_component_regex, "Obligatorisk deltakelse i laboratoriearbeid (100%).", perl = TRUE))
  # a gate sentence that counts towards the grade stays as well
  s <- .split_inline_coursework(tibble::tibble(section = "assessment", raw_text =
    "Hjemmeeksamen. Arbeidskravet må være godkjent før eksamen og teller 40 % av karakteren."), FALSE)
  expect_equal(s$raw_text[1], "Hjemmeeksamen. Arbeidskravet må være godkjent før eksamen og teller 40 % av karakteren.")
  expect_equal(s$raw_text[2], "Arbeidskravet må være godkjent før eksamen og teller 40 % av karakteren.")
})

test_that("usn's reading list loses the stock line after a list or a note", {
  out <- tibble::tibble(section = c("reading_list", "teaching_methods"),
                        raw_text = c("Egenvalgt litteratur\n\nPensum-/litteraturliste er ikke publisert ennå. ",
                                     "Forelesninger."))
  expect_equal(.clean_sections(out, "usn")$raw_text[1], "Egenvalgt litteratur")
  out$raw_text[1] <- "Ikke bestemt.\n\nPensum-/litteraturliste er ikke publisert ennå."
  expect_equal(.clean_sections(out, "usn")$section, "teaching_methods")
})

test_that("leading placeholders and praksis pointers go, content stays", {
  out <- tibble::tibble(
    section = c("prerequisites", "teaching_methods", "coursework_requirements"),
    raw_text = c("Ingen\n\nNOLI102 er tilrådd.",
                 paste("Forelesninger og seminarer.", "Praksis",
                       "For nærmere informasjon om praksis, se egen praksisplan.",
                       "Det er tre uker praksis i 6. semester. Se programplanen.", sep = "\n"),
                 "Ingen arbeidskrav."))
  s <- stats::setNames(.clean_sections(out)$raw_text, .clean_sections(out)$section)
  expect_equal(s[["prerequisites"]], "NOLI102 er tilrådd.")
  expect_equal(s[["teaching_methods"]], paste("Forelesninger og seminarer.",
    "Det er tre uker praksis i 6. semester. Se programplanen.", sep = "\n"))
  expect_false("coursework_requirements" %in% names(s))
})

test_that("uio: a lead-in naming obligatory parts opens coursework, admin labels close it", {
  html <- "<main><h2>Undervisning</h2><p>Seminarer hver uke.</p>
    <p>Obligatoriske forhold i undervisningen:</p><ul><li>Deltagelse i undervisning</li></ul>
    <p>Undervisningssted:</p><p>Universitetet i Oslo.</p></main>"
  s <- sections_of(html, html_cfg("h3, h4, p"))
  expect_equal(s[["teaching_methods"]], "Seminarer hver uke.")
  expect_equal(s[["coursework_requirements"]],
               "Obligatoriske forhold i undervisningen:\nDeltagelse i undervisning")
})

test_that("sentences that merely mention arbeidskrav stay in assessment", {
  out <- tibble::tibble(section = "assessment",
                        raw_text = "Mappen består av tre arbeidskrav og vurderes samlet.")
  expect_equal(.split_inline_coursework(out), out)
})

test_that("nmbu exam-table line stays in assessment", {
  txt <- "Muntlig eksamen.\nMuntlig eksamen Karakterregel: Bokstavkarakterer Hjelpemiddelkode: A1"
  res <- .clean_sections(tibble::tibble(section = "assessment", raw_text = txt), "nmbu")
  expect_equal(res$raw_text, txt)
})

test_that("an admission line that continues an either/or entry condition stays (oslomet)", {
  txt <- paste("Bestått første og andre studieår eller tilsvarende i bachelorstudium i bioingeniørfag, eller",
               "Opptak til kompletterende utdanning for bioingeniører", sep = "\n")
  expect_equal(.strip_admission_lines(txt), txt)
  # an admission line on its own still goes
  expect_equal(.strip_admission_lines("Opptak til lærerutdanningen.\nEmnet bygger på Norsk 1."),
               "Emnet bygger på Norsk 1.")
  # a conjunction left dangling by a dropped paragraph goes; one before a
  # kept paragraph stays
  expect_equal(trimws(.strip_admission_lines("Bestått MGL101, eller\n\nOpptak til lærerutdanningen.")), "Bestått MGL101")
  expect_equal(trimws(.strip_admission_lines("Bestått MGL101\n\neller\n\nOpptak til lærerutdanningen.")), "Bestått MGL101")
  expect_equal(trimws(.strip_admission_lines("Opptak til lærerutdanningen.\n\neller\n\nBestått MGL101")), "Bestått MGL101")
  txt <- "Bestått MGL101, eller\n\nBestått MGL102\n\nOpptak til lærerutdanningen."
  expect_equal(trimws(.strip_admission_lines(txt)), "Bestått MGL101, eller\n\nBestått MGL102")
  # a line after a comma is its own line (nord: a graded exam after a gate)
  lines <- c("Obligatorisk deltakelse (OD): Minimum 80% deltagelse. Teller 0/100 av karakteren,",
             "Praktisk eksamen (PE): Individuell, varighet 30 minutter. Teller 100/100 av karakteren.")
  expect_equal(.unwrap_lines(lines), lines)
})

test_that("admission sentences are removed from prerequisites, real ones kept", {
  txt <- paste("Opptak skjer på bakgrunn av generell studiekompetanse eller realkompetanse.",
               "Kan tas som frittstående fag i lærerutdanning.",
               "Bestått MGL101 og opptak til lærerutdanningen.",
               "Emnet bygger på Norsk 1.", sep = "\n")
  res <- .clean_sections(tibble::tibble(section = "prerequisites", raw_text = txt), "nord")
  expect_equal(res$raw_text, "Bestått MGL101 og opptak til lærerutdanningen.\nEmnet bygger på Norsk 1.")
})

test_that("recommendations that mention admission are kept", {
  txt <- paste("I tillegg til generell studiekompetanse bør studenten ha engelsk.",
               "Generell studiekompetanse inklusive lulesamisk fra videregående skole.",
               "Kan tas som frittstående fag i lærerutdanning. Bygger på 1A 1-7",
               "Generell studiekompetanse", sep = "\n")
  res <- .clean_sections(tibble::tibble(section = "prerequisites", raw_text = txt), "nord")
  expect_equal(res$raw_text, paste(c(strsplit(txt, "\n")[[1]][1:2], "Bygger på 1A 1-7"),
                                   collapse = "\n"))
})

test_that("admission, study right and pointers to them leave prerequisites", {
  clean <- function(txt) {
    res <- .clean_sections(tibble::tibble(section = "prerequisites", raw_text = txt))
    if (nrow(res) == 0) NA_character_ else res$raw_text
  }
  for (t in c("Forutsetter opptak til femårig lektorutdanning med master i språkfag, studieretning tysk.",
              "Opptak på 5-årig lærerutdanning i samfunnsfag",
              "Se fagplanen under Opptakskrav.",
              "Jf. Opptakskrav og progresjonskrav i studieplanen.",
              "Som opptakskrav til studieprogrammet, se studiets studieplan.",
              "Det er ingen forkunnskaper utover opptakskrav i studieplanen for Master grunnskolelærerutdanning, 5-10.",
              "Se forkunnskapskrav\n\nEmnet et forbeholdt studenter på femårig lektorutdanning i kroppsøving og idrettsfag",
              paste("Emnet er forebeholdt studenter på følgende studieprogram:", "",
                    "Lektorutdanning i kroppsøving og idrettsfag", "Grunnskolelærerutdanning 1-7", "",
                    "Det kreves ingen forkunnskaper utover opptakskravet.", sep = "\n"))) {
    expect_true(is.na(clean(t)), label = t)
  }
  # the prerequisite stays, with its spacing; a label over a removed pointer goes
  expect_equal(clean("Fullført 52,5 sp. geografi. Emnet er forbeholdt studenter tatt opp til femårig lektorutdanning i geografi."),
               "Fullført 52,5 sp. geografi.")
  expect_equal(clean("Bestått PEL 1 eller tilsvarende.Gjennomført betyr eksamensklar. Emnet er forbeholdt studenter med studierett ved grunnskolelærerutdanningen"),
               "Bestått PEL 1 eller tilsvarende.Gjennomført betyr eksamensklar.")
  expect_equal(clean("Gode engelskkunnskaper\n\nForkunnskapskrav:\nSom opptakskrav til studieprogrammet, se studiets studieplan."),
               "Gode engelskkunnskaper")
  expect_equal(clean("Nei. Forutsetter opptak på grunnskolelærerutdanningen.\n\nMå ha bestått sikkerhetskurs."),
               "Må ha bestått sikkerhetskurs.")
  expect_equal(clean("Se forkunnskapskrav\n\nIDR3038 eller tilsvarende."), "IDR3038 eller tilsvarende.")
  expect_equal(clean("Det anbefales Engelsk 1.\n\nKrever opptak til studieprogram: Grunnskolelærerutdanning 5.-10. trinn (MGLU5-10)"),
               "Det anbefales Engelsk 1.")
  # mixed sentences and recommendations stay
  for (t in c("Opptak til femårig lektorutdanning og beståtte eksamener i henhold til forskrift.",
              "For opptak til emnet kreves fullført minst del 1 av praktisk-pedagogisk utdanning.",
              "Ingen utover opptakskravet, men det er en fordel å kunne lese noter.",
              "Generell studiekompetanse Det blir venta at studentane meistrar begge målformer.")) {
    expect_equal(clean(t), t, label = t)
  }
})

test_that("nla: sections are read from the EmneplanPage JSON in a <script>", {
  f <- harvest_files("nla", test_path("../../data/raw"))
  skip_if_not(length(f) > 0, "harvested nla data not available")
  d <- read_raw(f)
  d <- d[!is.na(d$html), ][1:20, ]
  out <- extract_sections(get_institution_config("nla"), d$html, d$extracted_text, d$course_id)
  expect_gt(nrow(out), 0)
})

test_that("extract_sections returns its columns when there are no pages", {
  out <- extract_sections(get_institution_config("samas"), character(), character(), character())
  expect_named(out, c("course_id", "institution", "section", "raw_text"))
  expect_equal(nrow(out), 0)
})

test_that("facts: the title and facts box are in the text, not in a section or the plan text", {
  html <- "<main><h1>MAT101 Algebra</h1><aside class='f'><p>Studiepoeng: 10</p><h2>Innhold</h2>
    <span class='c'>Campus Bodø</span></aside><h2>Innhold</h2><p>Grupper og ringer.</p></main>"
  cfg <- c(html_cfg(), list(facts = c("main > h1", "aside.f")))
  b <- page_blocks(html, NA, cfg)
  expect_equal(b$facts, c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_match(page_fulltext(b, list()), "^MAT101 Algebra\\s+Studiepoeng: 10\\s+Innhold\\s+Campus Bodø\\s+Innhold")
  expect_equal(page_fulltext(b, list(), facts = FALSE), "Innhold\n\nGrupper og ringer.")
  # a heading inside the facts box opens no section
  expect_equal(sections_of(html, cfg), c(course_content = "Grupper og ringer."))
})

test_that("the text fallback stands only with a section that no heading on the page names", {
  # ntnu's terse plans: the html reader saw "Om emnet" and "Eksamen"; under
  # "Om emnet" there are only admission and subject areas
  html <- "<main><h2>Om emnet</h2><h3>Spesielle vilkår</h3><div>Krever opptak.</div>
    <h2>Eksamen</h2><div>Avhandling</div></main>"
  cfg <- html_cfg(heading = "h2, h3")
  text <- "Om emnet\nSpesielle vilkår\nKrever opptak.\n\nEksamen\nAvhandling"
  out <- page_sections(page_blocks(html, NA, cfg), text, cfg)
  expect_equal(out$section, "assessment")
  # a heading the html reader missed: the fallback's sections
  html <- "<main><p>Innhold</p><p>Tall.</p><p>Vurdering</p><p>Eksamen.</p></main>"
  out <- page_sections(page_blocks(html, NA, cfg), "Innhold\nTall.\n\nVurdering\nEksamen.", cfg)
  expect_equal(out$section, c("course_content", "assessment"))
})

test_that("usn: reading-list placeholder and the generic fitness notice are dropped", {
  out <- tibble::tibble(
    section = c("reading_list", "coursework_requirements", "assessment"),
    raw_text = c("The reading list is not published yet.",
                 paste0("Arbeidskrav 1: Praksis.\nSkikkethetsvurdering\nKunnskapsdepartementet fastsatte 30. juni 2006 Forskrift.\n",
                        "Kriterier ved vurdering av om en student ikke er skikket i utdanningen er at studenten:\n",
                        "a) viser manglende vilje\nh) viser manglende vilje til å endre adferd\n"),
                 "Mappevurdering."))
  res <- .clean_sections(out, "usn")
  expect_equal(res$section, c("coursework_requirements", "assessment"))
  expect_equal(trimws(res$raw_text[1]), "Arbeidskrav 1: Praksis.")
})

test_that("pointers to the admission rules and admission statements leave prerequisites", {
  clean <- function(txt) {
    res <- .clean_sections(tibble::tibble(section = "prerequisites", raw_text = txt))
    if (nrow(res) == 0) NA_character_ else res$raw_text
  }
  for (t in c("Studenter må oppfylle gjeldene opptakskrav ved tilhørende studieprogram.",   # nord
              "Studiets opptakskrav.", "Generelle opptakskrav.",                              # hvl, usn
              "Ingen. Sjå opptakskrav i studieplanen.",                                       # hivolda
              "View the admission requirements for the MA programme in Global Journalism.",   # nla
              "Admission to the MA Programme in Global Journalism",
              "Studenten må være tatt opp på studiet.",
              "Det kreves generell studiekompetanse for å tas opp på innføringsstudiet.\n\nIngen",
              # a line that opens with the admission rule or the applicants goes whole (oslomet)
              paste("Opptakskrav er bestått lærerutdanning eller tilsvarende (15 studiepoeng).",
                    "I tillegg kreves minst tre års yrkeserfaring.\nSøkere som mangler fag kan også søke.",
                    "Slike søkere må i tillegg oppfylle kravet til generell studiekompetanse."))) {
    expect_true(is.na(clean(t)), label = t)
  }
  expect_equal(clean("Studiets opptakskrav.\n\nØAO002 Markedsføring I"), "ØAO002 Markedsføring I")
  expect_equal(clean(paste("No formal requirements over and above the admission requirements.",
                           "Some knowledge of building physics is an advantage.")),
               "Some knowledge of building physics is an advantage.")
  # uia: study places, ranking and conditional admission go; the recommendation stays
  expect_equal(clean(paste("Utdanningsdirektoratet fordeler studieplassene, og du søker opptak via udir.no.",
                           "Søkere til studiet kan rangeres av oppdragsgiver.",
                           "Det gis ikke betinget opptak til studiet.", "",
                           "Det anbefales gode kunnskaper i engelsk.", sep = "\n")),
               "Det anbefales gode kunnskaper i engelsk.")
  # a requirement next to the admission pointer stays
  for (t in c("Studiets opptakskrav, med vekt på termodynamikk og grunnleggende kjemi",
              "Studenten må være tatt opp på masterstudiet i helsevitenskap og ha autorisasjon som fysioterapeut.",
              "Admission to the programme is based upon a completed bachelor's degree.")) {
    expect_equal(clean(t), t, label = t)
  }
})

test_that("parts that only say they are empty or elsewhere are not sections", {
  drop <- c("_", "Ingen info", "Ja", "Ja, vert spesifisert i semesterplan ved semesterstart",
            "Ja (spesifiseres i undervisningsplanen ved semesterstart).",
            "Sjå pensumliste for emnet her", "Litteratur og faglige ressurser finnes her.",
            "Follow this link for reading list and academic resources.",
            "Ta kontakt med instituttet/fakultetet", "Se hjemmeside.", "Available on request",
            "Ny pensumbok vurderes.", "Ingen arbeidskrav i emnet.",
            "Det er ingen arbeidskrav knyttet til emnet.", "Ingen arbeidskrav eller obligatorisk aktivitet.",
            "Ingen arbeidskrav/obligatorisk aktivitet.", "No coursework requirements or compulsory activities.")
  for (t in drop) expect_false(.keep_section_row(t, "reading_list"), label = t)
  expect_true(.keep_section_row("Ingen arbeidskrav, men 80 % oppmøte.", "coursework_requirements"))
  # uit: Leganto's notice and the list's title, with no list
  rl <- "Du kan se og få tilgang til deler av pensum via Leganto.\nPensumliste for LER-3101 Masteremne: norskdidaktikk"
  expect_equal(nrow(.clean_sections(tibble::tibble(section = "reading_list", raw_text = rl), "uit")), 0)
  # nla: an empty part after the section's own text goes, not in assessment
  out <- tibble::tibble(section = c("teaching_methods", "assessment", "coursework_requirements"),
                        raw_text = c("Forelesninger og seminarer.\n\nIngen.",
                                     "Muntlig eksamen.\n\nIngen.",
                                     "Obligatorisk deltakelse\n\nIngen"))
  expect_equal(.clean_sections(out)$raw_text,
               c("Forelesninger og seminarer.", "Muntlig eksamen.\n\nIngen.",
                 "Obligatorisk deltakelse\n\nIngen"))
})

test_that("a learning-outcome group label as a heading of its own stays (inn)", {
  html <- "<main><h2>Læringsutbytte</h2><p>Ved bestått emne:</p>
    <div class=\"label\">Kunnskap</div><p>Studenten</p><p>har kunnskap om regi</p>
    <div class=\"label\">Ferdigheter</div><p>Studenten</p><p>kan regissere</p>
    <div class=\"label\">Arbeids- og undervisningsformer</div><p>Seminarer.</p></main>"
  s <- sections_of(html, html_cfg(heading = "h2, div.label"))
  expect_equal(s[["learning_outcomes"]],
               "Ved bestått emne:\n\nKunnskap\nStudenten\nhar kunnskap om regi\n\nFerdigheter\nStudenten\nkan regissere")
  expect_equal(s[["teaching_methods"]], "Seminarer.")
})

test_that("resit rights, the fitness pointer, the form reservation and approval stamps leave the sections", {
  a <- paste0("Muntlig eksamen.\nStudentens retter og plikter ved ny/utsatt eksamen fremgår av forskrift ",
              "om studier og eksamen ved OsloMet. Studenter er selv ansvarlige for å melde seg opp til ",
              "eventuell ny/utsatt eksamen.\n\nSkikkethetsvurdering\nSe programplanen for bachelorstudium i ",
              "barnehagelærerutdanning (180 studiepoeng) heltid eller https://student.oslomet.no/skikkethetsvurdering\n\n",
              "Gradert skala A-F.")
  cc <- paste0("Vedtatt i avdelingsstyret. Godkjent av rektor. Siste revisjon godkjent av studieutvalget ved ",
               "fakultet LUI. Redaksjonell endring foretatt\nEmnet gir en innføring i tolking.")
  out <- .clean_sections(tibble::tibble(section = c("assessment", "course_content"), raw_text = c(a, cc)), "oslomet")
  expect_equal(out$raw_text, c("Muntlig eksamen.\n\nGradert skala A-F.", "Emnet gir en innføring i tolking."))
  n <- paste0("Skoleeksamen, 4 timer, karakterregel Bokstavkarakterer. Det tas forbehold om endringer i ",
              "vurderingsform. Korrekte vurderingsform vises i StudentWeb ved oppmelding til aktuelt emne.")
  expect_equal(.clean_sections(tibble::tibble(section = "assessment", raw_text = n), "nord")$raw_text,
               "Skoleeksamen, 4 timer, karakterregel Bokstavkarakterer.")
  st <- paste0("Godkjent av studieutvalget ved fakultet LUI. Etablert av fakultetsstyret 10. april 2014. ",
               "Revidert versjon godkjent av studieutvalget ved LUI. Pensum oppdatert. Gjeldende fra 1. august 2020.")
  expect_equal(.strip_sentences(paste0(st, "\nEmnet gir kunnskap."), .approval_sentence_regex), "Emnet gir kunnskap.")
  # an approval in coursework stays
  cw <- "Arbeidskravet må være godkjent av faglærer."
  expect_equal(.clean_sections(tibble::tibble(section = "coursework_requirements", raw_text = cw), "oslomet")$raw_text, cw)
})

test_that("the course evaluation leaves the teaching methods, uit's coursework item stays", {
  tm <- paste0("Studenten arbeider i bedriften.\n\nEmneevaluering – kvalitetssystem\n\n",
               "Til vanlig skal det gjennomføres evaluering av alle emner.")
  expect_equal(.clean_sections(tibble::tibble(section = "teaching_methods", raw_text = tm), "inn")$raw_text,
               "Studenten arbeider i bedriften.")
  cw <- "Emneevaluering\tKarakterregel: Godkjent – ikke godkjent\nGodkjent labjournal."
  expect_equal(.clean_sections(tibble::tibble(section = "coursework_requirements", raw_text = cw), "uit")$raw_text, cw)
})

test_that("a reading list that only says it comes later or elsewhere is not a section", {
  drop <- c("Endelig pensumliste legges ut på Blackboard før studiestart.",
            "Endelig pensumliste legges ut på Blackboard før studiestart. Den kan også søkes opp på Innsida.",
            "Endelig semesterplan og pensumliste legges ut på den digitale læringsplattformen før studiestart.",
            "Oppgis ved semesterstart", "Pensumliste oppgis ved semesterstart.", "Se pensumliste. Oppgis ved semesterstart")
  for (t in drop) expect_false(.keep_section_row(t, "reading_list"), label = t)
  keep <- c("Litteraturen er basert på matematikkdidaktiske forskningsartikler og oppgis ved semesterstart.",
            "Kursmaterialet er hovedsakelig vitenskapelige artikler skrevet på engelsk. Endelig pensumliste legges ut på Blackboard før studiestart.",
            "Oppgis ved semesterstart. Læreboka må leses.")
  for (t in keep) expect_true(.keep_section_row(t, "reading_list"), label = t)
})

test_that("fhs: its own sub-headings of Hva lærer du (section_headings)", {
  p <- function(x, bold = FALSE) sprintf('<p><span style="%s">%s</span></p>', if (bold) "font-weight:bold" else "", x)
  html <- paste0('<div id="main-container"><article><h1>Emne</h1>',
    p("Hva lærer du"), p("Emnet handler om etterretning."),
    p("Målgruppe", TRUE), p("Emnet tilbys studenter med opptak til bachelorstudiet."),
    p("Opptakskrav", TRUE), p("Emnet forutsetter bestått eksamen i SPR1720 og SPR1721."),
    p("Emnets oppbygning", TRUE), p("Emnet gjennomføres i femte semester."),
    p("Arbeidsformer og læringsaktiviteter", TRUE), p("Forelesninger og seminarer."),
    '<ul><li class="accordion__panel"><h3 class="accordion__panel-title">Læringsutbytte</h3>',
    p("Studenten kan analysere."), '</li></ul></article></div>')
  out <- extract_sections(get_institution_config("fhs"), html, NA_character_, "x")
  sec <- setNames(out$raw_text, out$section)
  expect_equal(unname(sec["prerequisites"]), "Emnet forutsetter bestått eksamen i SPR1720 og SPR1721.")
  expect_match(sec["teaching_methods"], "^Emnet gjennomføres i femte semester\\.\\s+Arbeidsformer og læringsaktiviteter\\s+Forelesninger")
  expect_false(grepl("opptak til bachelorstudiet", sec["course_content"]))
  expect_false(any(grepl("opptak til bachelorstudiet", out$raw_text)))
})

test_that("phs: attendance, feedback on the arbeidskrav, workload, the portfolio's assessment, the outcomes' intro", {
  h2 <- function(x) paste0("<h2>", x, "</h2>")
  p <- function(x) paste0("<p>", x, "</p>")
  html <- paste0('<div id="vrtx-content"><h1>Emne</h1>',
    h2("Innledning"), p("Emnet handler om instruksjon."),
    h2("Læringsutbytte"), p("Pedagogikk i instruktørutdanningen vektlegger planlegging."),
    p("Etter gjennomført emne har studenten følgende læringsutbytte:"),
    h2("Kunnskap"), p("Studenten har kunnskap om didaktikk."),
    h2("Organisering og læringsaktiviteter"),
    p(paste("Studiet gjennomføres over 12 måneder. Omfanget på videreutdanningen er anslått til ca. 560 timer.",
            "Samlingene utgjør inntil 320 timer. Det er 100 % obligatorisk deltakelse på samlingene.")),
    p("Det er ikke obligatorisk deltakelse på nettmøtene."),
    p("Studenten jobber med mappen. Deler av mappen vil være gjenstand for en avsluttende vurdering."),
    h2("Obligatorisk aktivitet"), p("Et skriftlig notat."),
    h2("Vurdering"),
    p(paste("Studentene blir vurdert underveis gjennom arbeidskrav, og får tilbakemeldinger på disse.",
            "Noen av tilbakemeldingene vil gjennomføres som en utviklingssamtale med studentene.")),
    p("Studiet avsluttes med en muntlig eksamen."), "</div>")
  out <- extract_sections(get_institution_config("phs"), html, NA_character_, "x")
  sec <- setNames(out$raw_text, out$section)
  expect_equal(unname(sec["teaching_methods"]), paste0(
    "Studiet gjennomføres over 12 måneder. Samlingene utgjør inntil 320 timer.\n",
    "Det er ikke obligatorisk deltakelse på nettmøtene.\nStudenten jobber med mappen."))
  expect_match(sec["coursework_requirements"], paste0(
    "^Et skriftlig notat\\.\\s+Det er 100 % obligatorisk deltakelse på samlingene\\.\\s+",
    "Studentene blir vurdert underveis gjennom arbeidskrav.*utviklingssamtale med studentene\\.$"))
  expect_equal(unname(sec["assessment"]), paste0(
    "Studiet avsluttes med en muntlig eksamen.\n\nDeler av mappen vil være gjenstand for en avsluttende vurdering."))
  expect_match(sec["course_content"], "^Emnet handler om instruksjon\\.\\s+Pedagogikk i instruktørutdanningen")
  expect_match(sec["learning_outcomes"], "^Etter gjennomført emne har studenten følgende læringsutbytte:\\s+Kunnskap")
  # the attendance sentence with "Det er" or "All ... er obligatorisk" moves at
  # every institution; not without an obligation
  att <- c("Det er obligatorisk deltakelse på samlingene.", "Det er krav om minimum 80 prosent deltakelse på samlingene.",
           "Det er hundre prosent obligatorisk deltagelse på samlingene.", "Det er obligatorisk å delta på samlingene.",
           "All undervisning er obligatorisk, med krav om aktiv deltakelse.")
  for (a in att) expect_match(a, .attendance_sentence_regex, perl = TRUE)
  for (a in c("Det er ikke obligatorisk deltakelse på samlingene.",
              "Studiearbeidet omfatter gruppearbeid og deltakelse i undervisning."))
    expect_no_match(a, .attendance_sentence_regex, perl = TRUE)
  # the other forms: an obligation before the attendance, attendance or
  # teaching that is compulsory, a rule for absence
  att <- c("Det er derfor obligatorisk oppmøte i undervisningen.",
           "Det vil derfor være krav om obligatorisk deltakelse i undervisningen, inkludert oppstartskurs.",
           "Undervisningen er obligatorisk, og krever minimum 80 % oppmøte.", "80% obligatorisk oppmøte.",
           "Attendance to lectures and seminars is mandatory.", "Deler av undervisningen er obligatorisk.",
           "Det er pliktig fremmøte på alle forelesninger og gruppearbeid.",
           paste("Det er obligatorisk oppmøte til all timeplanfesta aktivitet, jamfør Forskrift om opptak,",
                 "studium og eksamen ved Høgskulen i Volda §4-6."),
           "Dersom fravær overstiger 20 prosent, mister studenten retten til å fremstille seg til eksamen.")
  for (a in att) expect_match(a, .attendance_sentence_regex, perl = TRUE)
  for (a in c("Det vil ikke være noe obligatorisk oppmøte gjennom semestret.",
              "Undervisningen krever aktiv deltakelse fra studentenes side.",
              "Undervisninga baserer seg på studentaktive arbeidsmåtar som krev deltaking og medansvar.",
              "Det er obligatorisk tilstedeværelse i kliniske studier.",
              "Det er obligatorisk frammøte under hele eksamen for alle studentene.",
              "Gis tidlig i undervisningsfritt semester, dersom emnet er obligatorisk i studieplanen.",
              "Given early in teaching free semester, if the subject is compulsory in the study plan.",
              "Forelesninger, teoriøvinger og laboratoriearbeid med obligatorisk tilstedeværelse.",
              "Det kreves minimum 90% oppmøte i praksis for å få praksisemnet vurdert til bestått."))
    expect_false(grepl(.attendance_sentence_regex, a, perl = TRUE) || grepl(.gate_sentence_regex, a, perl = TRUE))
  # with "kreves" and a condition it is a gate
  expect_match("Det kreves 75 % oppmøte for å kunne fremstille seg til eksamen.", .gate_sentence_regex, perl = TRUE)
  expect_match(paste("For å kunne fremstille seg til eksamen forutsettes det at obligatoriske aktiviteter",
                     "er godkjent og praksis er bestått."), .gate_sentence_regex, perl = TRUE)
  # all learning activities compulsory, attendance at teaching within praksis,
  # an absence limit exceeded; not attendance in the placement itself
  for (a in c("Alle læringsaktiviteter er obligatoriske.",
              "Som ein del av praksisen i emnet er det obligatorisk å delta i minst 8 av 10 undervisningssamlingar.",
              paste("Should a student exceed the maximum limit for absence, extra assignments will be required",
                    "to compensate for his/her absence as far as possible.")))
    expect_match(a, .attendance_sentence_regex, perl = TRUE)
  for (a in c("Det er obligatorisk oppmøte i praksis.", "Det er obligatorisk deltakelse på praksisseminarer.",
              "Det er 100 % obligatorisk deltakelse i praksisperioden og på samlingene.",
              paste("If a student exceeds the maximum limit for absence during a period of practical training,",
                    "it will be considered whether the period can be extended.")))
    expect_no_match(a, .attendance_sentence_regex, perl = TRUE)
  # attendance "på disse" takes the sentence that names them
  out <- tibble::tibble(section = "teaching_methods", raw_text = paste(
    "Emnet har forelesninger.", "Det blir arrangert to seminarer.", "Det er krav om 80 % oppmøte på disse seminarene."))
  out <- .split_inline_coursework(out, "heading", "teaching_methods")
  expect_equal(out$raw_text[out$section == "teaching_methods"], "Emnet har forelesninger.")
  expect_match(out$raw_text[out$section == "coursework_requirements"], "^Det blir arrangert to seminarer\\. Det er krav")
})

test_that("nord: Adgangsregulering gives its prerequisites, not its admission text", {
  adm <- paste0("Opptak til Grunnskolelærerutdanningen 5 - 10 og masterfaget matematikk. ",
                "Bestått 90 stp. i masterfaget og bestått FoU-oppgave.\n",
                "Emnet er kun åpent for studenter på studieprogrammet MBA i strategi og ledelse.\n",
                "Det tas forbehold om ledig kapasitet på emnet. Søker må ha fullført en bachelorgrad på 180 studiepoeng.\n",
                "Eventuelle forkunnskapskrav til emnet må være oppfylt.\n",
                "Opptakskrav: Generell studiekompetanse samt bestått eksamen i emnet NO106L.")
  expect_equal(.admission_prerequisites(adm),
               "Bestått 90 stp. i masterfaget og bestått FoU-oppgave.\nGenerell studiekompetanse samt bestått eksamen i emnet NO106L.")
  expect_equal(.admission_prerequisites(adm, "Bestått 90 stp. i masterfaget og bestått FoU-oppgave."),
               "Generell studiekompetanse samt bestått eksamen i emnet NO106L.")
  out <- .clean_sections(tibble::tibble(section = c(".admission", "prerequisites"),
                                        raw_text = c(adm, "Kurset bygger på Matematikk 1, 2 og 3")))
  expect_equal(out$section, "prerequisites")
  expect_match(out$raw_text, "^Kurset bygger på Matematikk 1, 2 og 3\\n\\nBestått 90 stp\\.")
  expect_equal(get_institution_config("nord")$section_headings[["adgangsregulering"]], ".admission")
  # the English pages' heading likewise (2026-12-01)
  cfg <- utils::modifyList(html_cfg(), list(sub_map = get_institution_config("nord")$section_headings))
  s <- sections_of("<main><h2>Access regulation</h2><p>Only for students accepted at the Bachelor program Film and TV production</p>
    <h2>Prerequisites</h2><p>Basic knowledge of film editing.</p></main>", cfg)
  expect_equal(names(s), "prerequisites")
  expect_equal(s[["prerequisites"]], "Basic knowledge of film editing.")
})

test_that("uia, nih: the admission field gives its prerequisites, not its admission text", {
  for (inst in c("uia", "nih")) expect_true(all(get_institution_config(inst)$section_headings == ".admission"))
  expect_equal(unname(get_institution_config("uia")$section_headings["admission requirement if given as a free-standing course"]),
               ".admission")
  expect_equal(unname(get_institution_config("nih")$section_headings[c("hvem kan ta dette emnet?", "admission to the course")]),
               c(".admission", ".admission"))
  ap <- .admission_prerequisites
  # required courses and credits stay, also next to the entrance qualification
  for (x in c("BE-110 Introduction to management Accounting or equivalent in addition to Higher Education entrance qualifications.",
              "Generell studiekompetanse og bestått årsstudium i idrett eller IDR116 Idrettsfaglig basisemne eller tilsvarende.",
              "For enkeltemnestudenter: fullført lærerutdanning rettet inn mot grunnskolen/videregående opplæring, og minst 60 stp i engelsk.",
              "Bestått minst 45 studiepoeng fra første år i bachelorprogrammet i kommunikasjon eller tilsvarende."))
    expect_equal(ap(x), x)
  expect_equal(ap(paste("Programstudents BA FRI and international exchange students. Individual course students upon application.",
                        "Individual course applicants must have completed 60 ECTS credits in outdoor studies to qualify for admission.",
                        "\n\nThe course will be conducted with a minimum of 10 students.")),
               "Individual course applicants must have completed 60 ECTS credits in outdoor studies to qualify for admission.")
  expect_equal(ap("Programstudenter TI. Bygger på TI310 Idrettspsykologi 2."), "Bygger på TI310 Idrettspsykologi 2.")
  expect_equal(ap("Opptakskrav for enkeltemnestudenter: Fullført 60 studiepoeng i matematikk"), "Fullført 60 studiepoeng i matematikk")
  # admission alone goes: the entrance qualification, the programme, the
  # degree or teacher education the applicants hold, a pointer to the
  # prerequisites, who is pre-approved
  for (x in c("Higher Education Entrance Qualification", "Programstudenter LUPE",
              "The same admission requirements as for the Master's Programme in Political Science and Management.",
              paste("Opptakskrav er bachelorgrad eller tilsvarende utdanning av minimum tre års omfang (180 studiepoeng).",
                    "I tillegg kreves minst 2 års relevant yrkespraksis etter avsluttet utdanning."),
              "Krav til opptak er bachelorgrad (180 studiepoeng) i helse- og sosialfag.",
              "Generelt opptakskrav er en samfunnsvitenskapelig bachelorgrad eller tilsvarende utdanning av minimum tre års omfang (180 studiepoeng).",
              "For enkeltemnestudenter: fullført lærerutdanning rettet inn mot grunnskolen/videregående opplæring, samt ordinære forkunnskapskrav.",
              "Opptakskrav for enkeltemnestudenter er fullført lærerutdanning rettet mot grunnskolen/ videregående opplæring, samt ordinære forkunnskapskrav.",
              "Tar eller har fullført lærarutdanning retta mot grunnskulen/vidaregåande opplæring. I tillegg må eventuelle forkunnskapskrav vere oppfylte.",
              "I tillegg må det avklares at studentene har tilstrekkelig tid i løpet av studiet til å gjennomføre den praksis som kreves.",
              "Det er også personer som har en personlig trener-utdanning som gir rett til studiepoeng."))
    expect_equal(ap(x), "")
  # in the page: the field joins the prerequisites, no longer dropped whole
  page <- paste0('<div id="right-main"><h2>Innhold</h2><p>Om bedrifter.</p>',
                 "<h2>Admission Requirement if given as a free-standing course</h2>",
                 "<p>ORG109 Organisation Theory, or equivalent in addition to Higher Education entrance qualifications.</p>",
                 "<h2>Learning outcomes</h2><p>The student can analyse firms.</p></div>")
  s <- extract_sections(get_institution_config("uia"), page, NA, "uia_X")
  expect_equal(s$raw_text[s$section == "prerequisites"],
               "ORG109 Organisation Theory, or equivalent in addition to Higher Education entrance qualifications.")
})

test_that("nmbu: a compulsory course for a programme's students is admission", {
  pre <- "Emnet er obligatorisk for studenter tatt opp til studieprogrammet LUR. Dette emnet forutsetter at studenten har bestått emnene PPXP100 og PPRA200."
  expect_equal(.strip_admission_lines(pre), "Dette emnet forutsetter at studenten har bestått emnene PPXP100 og PPRA200.")
})

test_that("outgoing progression rules leave every section; incoming ones stay", {
  out <- tibble::tibble(
    section = c("prerequisites", "assessment", "course_content"),
    raw_text = c("Norsk 1.\n\nEmnet må være bestått for å kunne fortsette på Norsk 2.",
                 "Hjemmeeksamen. Emnet må være bestått for å kunne starte på avsluttende praktisk-teologisk utdanning (APTU).",
                 paste("Emnet handler om sjelesorg.", "Studenter kan, ved å gjennomføre dette emnet og emnet",
                       "\"Sjelesorg i møte med livsutfordringer\" gå videre til siste året av årsstudiet i sjelesorg.")))
  s <- .clean_sections(out, "nla")
  expect_equal(s$raw_text, c("Norsk 1.", "Hjemmeeksamen.", "Emnet handler om sjelesorg."))
  # a colon-ended rule takes the list it introduces
  pre <- paste("P101-104 Pedagogiske grunnlagsproblemer (40 sp), eller tilsvarende.",
               "Emnet må være bestått for å kunne fortsette på:", "P261 Innføring i spesialpedagogisk arbeid.\nP291 Bacheloroppgave.",
               "Begrenset antall plasser.", sep = "\n\n")
  expect_equal(.strip_progression(pre), paste("P101-104 Pedagogiske grunnlagsproblemer (40 sp), eller tilsvarende.",
                                              "Begrenset antall plasser.", sep = "\n\n"))
  for (x in c("Må tas for å fortsette med masterfag Profesjonsrettet pedagogikk.",
              "Studenten må stå i emnet for å kunne fortsette på Grunnskolelærarutdanning 1-7, Master i norsk.",
              "Studentene må bestå dette for å kunne starte på masteroppgaven 5. studieår."))
    expect_true(.is_progression_sentence(x))
  # a course named first is this one only by the title
  ko <- "En må ha fulgt Kunst og håndverk 1 for å kunne fortsette på Kunst og håndverk 2 (GLU 5-10)."
  expect_true(.is_progression_sentence(ko, "Kunst og håndverk 1 (GLU 5-10)"))
  expect_false(.is_progression_sentence(ko, "Kunst og håndverk 2 (GLU 5-10)"))
  expect_false(.is_progression_sentence(ko, "Kunst og håndverk 10"))
  expect_false(.is_progression_sentence(ko))
  sp <- paste("Studenten må ha fulgt undervisning og fått godkjent arbeidskravene i 4MGLSPES101 Spesialpedagogiske",
              "grunnlagsspørsmål for å kunne fortsette på 4MGLSPES102 Spesialpedagogikk – ulike funksjonsnedsettelser.")
  expect_true(.is_progression_sentence(sp, "Spesialpedagogiske grunnlagsspørsmål"))
  expect_false(.is_progression_sentence(sp, "Spesialpedagogikk – ulike funksjonsnedsettelser"))
  expect_true(.is_progression_sentence("Studenten må ha fulgt undervisningen i emnet for å kunne fortsette videre i studiet"))
  # incoming conditions stay
  for (x in c("Studenten må ha bestått Norsk 1 og gjennomført Norsk 2 for å kunne starte på emner i syklus 2.",
              "Studenten bør ha gjennomført Engelsk 1 eller tilsvarende for å kunne starte på Engelsk 2.",
              "For å starte på emnet kreves gjennomført første studieår i lektorutdanningen."))
    expect_false(.is_progression_sentence(x, "Norsk 2"))
})

test_that("nmh and khio: stock admin text leaves the sections; the design stays", {
  out <- tibble::tibble(
    section = c("teaching_methods", "course_content", "assessment"),
    raw_text = c(paste("Undervisningen gis individuelt. For oversikt over veiledende undervisningsmengde og organisering,",
                       "se ”Organisering” under beskrivelsen av det enkelte studieprogram.",
                       "\nStudenten meldes automatisk opp til undervisning/veiledning og vurdering i emnet, i henhold til",
                       "den progresjon som er fastsatt i utdanningsplanen."),
                 "Emneansvarlig: Fagseksjon for stryk og harpe.\nEmnet handler om kammermusikk.",
                 paste0("Bestått/ikke bestått.\nNy vurdering\nFor ny vurdering gjelder samme ordning som for ordinær vurdering.\n",
                        "Inngår i studieprogram\nBACHELOR - Bachelorstudiet i utøving – klassisk\nMASTER - Masterstudiet i utøving")))
  expect_equal(.clean_sections(out, "nmh")$raw_text,
               c("Undervisningen gis individuelt.", "Emnet handler om kammermusikk.", "Bestått/ikke bestått."))
  # a resit rule that says what the resit consists of keeps its heading
  rs <- tibble::tibble(section = "assessment", raw_text = "Konsert.\nNy vurdering\nVed ikke bestått vurdering må emnet tas på nytt.")
  expect_equal(.clean_sections(rs, "nmh")$raw_text, rs$raw_text)
  kh <- tibble::tibble(
    section = c("course_content", "assessment", "assessment"),
    raw_text = c(paste("OBS: det kan komme mindre endringer i emnebeskrivelsen, som ikke påvirker det samlede læringsutbyttet.",
                       "Endringene publiseres så fort som mulig.\nStudenten velger eget prosjekt."),
                 paste("Vurderingen gjøres på grunnlag av læringsmål. Vurderingen foretas av emneansvarlig og kan eventuelt",
                       "gjøres i samarbeid med interne faglærere og/eller eksterne gjestelærere.",
                       "Emnet vurderes av lærerne/koreografene i samråd med programansvarlig og/eller emneansvarlig.",
                       "\nBestått semester er en forutsetning for å fortsette studiet."),
                 "Studenten vurderes av pedagogen kontinuerlig gjennom hele semesteret i forhold til emnets læringsutbytte."))
  expect_equal(.clean_sections(kh, "khio")$raw_text,
               c("Studenten velger eget prosjekt.", "Vurderingen gjøres på grunnlag av læringsmål.", kh$raw_text[3]))
})

test_that("the workload leaves the sections (uia, ntnu, uit); the hours of the teaching stay", {
  drop <- c("Emnet har et forventet arbeidsomfang på rundt 200 timer.", "Forventet arbeidsinnsats i emnet er 135-150 timer.",
            "Forventet arbeidsbelastning for gjennomsnittsstudenten er 27 timer pr studiepoeng.",
            "Estimated workload is about 200 hours.", "Emnet har eit venta arbeidsomfang på 400 timar.",
            "Emnet har et forventet arbeidsomfang på 540 timer fordelt på to semestre.",
            paste("For å nå læringsmålene i emnet forventes det at studentene arbeider 200 timer",
                  "inkludert forelesninger, seminar, oppgaver og selvstudium."),
            "Students are expected to work 280 hours.")
  for (s in drop) expect_match(s, .workload_sentence_regex, perl = TRUE)
  keep <- c("Maximum workload for the supervisor is 20 hours, you will receive supervision within these limits.",
            "Forventet arbeidsbelastning per uke er 4 timer forelesninger, 2 timer kollokvier, 6 timer selvstudier.",
            "Emnet har en forventet arbeidsmengde på ca. 400 timer, der organisert undervisning utgjør: Forelesninger (inntil 40 x 2 timer).",
            "Samlet arbeidsomfang utgjør 270 timer fordelt slik:", "Forventet arbeidsomfang er 200 timer, hvorav 40 timer er praksis.",
            "Emnet har et forventet arbeidsomfang på ca. 270 timer. 80% av undervisningen er obligatorisk.",
            "Lectures: 40 hours Exercises: 30 hours", "Samlingene utgjør inntil 320 timer.",
            "Det blir lagt vekt på studentaktive arbeidsformer som gruppearbeid og skriftlige studentarbeid.")
  for (s in keep) expect_no_match(s, .workload_sentence_regex, perl = TRUE)
  out <- tibble::tibble(section = "teaching_methods",
                        raw_text = "Forelesninger og gruppearbeid. Emnets forventede arbeidsomfang er 200 timer.")
  expect_equal(.clean_sections(out, "uia")$raw_text, "Forelesninger og gruppearbeid.")
  expect_equal(.clean_sections(out, "hvl")$raw_text, out$raw_text)
})

test_that("uit: placeholders, admission in the course content, the law programme's progression rules", {
  for (t in c("Contact the department/faculty.", "Contact the departement/faculty.", "Please contact the faculty.",
              "Se fagbeskrivelse med pensum", "Se Fagbeskrivelse med pensumfor 4. avdeling.",
              "Se vår hjemmeside: Fagplan med pensum.", "Se vår hjemmeside:"))
    expect_false(.keep_section_row(t, "learning_outcomes"), label = t)
  expect_true(.keep_section_row("The exam form varies. Contact the department/faculty.", "assessment"))
  out <- tibble::tibble(
    section = c("course_content", "assessment"),
    raw_text = c(paste0("Emnet kan ikke tas som enkeltemne.\n\n",
                        "Før studentene kan begynne på 4. avdeling, må de ha bestått 3. avdeling.\n\n",
                        "Emnet tar for seg forvaltningsrett. Emnet er forbeholdt studenter med studierett ved ",
                        "bachelor i sykepleie.\n\nSe fagbeskrivelse med pensum"),
                 paste0("Ex. fac. (JUR-0500) må være bestått før studenten får avlegge avsluttende eksamen på avdelingen.\n\n",
                        "Eksamen består av: Skriftlig skoleeksamen over seks timer.")))
  res <- .clean_sections(.move_sentences(out, "uit"), "uit")
  sec <- setNames(res$raw_text, res$section)
  expect_equal(unname(sec["course_content"]), "Emnet tar for seg forvaltningsrett.")
  expect_equal(unname(sec["assessment"]), "Eksamen består av: Skriftlig skoleeksamen over seks timer.")
  expect_equal(unname(sec["prerequisites"]), paste0(
    "Ex. fac. (JUR-0500) må være bestått før studenten får avlegge avsluttende eksamen på avdelingen.\n\n",
    "Før studentene kan begynne på 4. avdeling, må de ha bestått 3. avdeling."))
  # a sentence that names a prerequisite too, or says something else about
  # the course, stays whole
  stay <- c("Kan tas som enkeltemne for studenter med bestått FIL-0700.",
            "Emnet utgjør praksisdelen i utdanningen og kan ikke tas som enkeltemne.",
            "Theoretical. (Åpen for UiT sine ph.d.-studenter (kategori 1) og åpen for følgende kategorier av enkeltemnestudenter:",
            "Masteroppgaven er et selvstendig arbeid forbeholdt studenter som er tatt opp på studiet Master i rettsvitenskap.",
            "Oppgaven er det største enkeltemnet i masterprogrammet, og gir et sammenfattende uttrykk for læringsutbytte.",
            "Masteroppgaven kan være et frittstående arbeid eller inngå i et forskningsprosjekt.",
            "Emnet kan tas som enkeltemne, men man må ha jobb i skolen for å gjennomføre arbeidskrav i praksis.",
            "Emnet kan tas som enkeltemne og undervises nettbasert.")
  expect_false(any(.uit_admission_sentence(stay)))
  go <- c("Emnet kan ikke tas som enkeltemne.", "Kan tas som enkeltemne",
          "Emnet er forbeholdt studenter med studierett ved Bachelorutdanningen i sykepleie og kan ikke tas som enkeltemne.",
          "Emnet kan ikke tas som enkeltemne, men er forbeholdt studenter som er tatt opp på masterprogrammet i spansk.",
          "This course may be taken as a single course by students who meet the admission requirements for the MA programme.")
  expect_true(all(.uit_admission_sentence(go)))
  # the reading list only on the learning platform or at the bookshop
  for (t in c("Syllabus and reading list are available in Fronter, or by contacting the teacher or the student adviser.",
              paste("Pensumlitteratur oppgis i UiTs digitale læringsplattform ved semesterstart eller fås ved henvendelse",
                    "til bokhandelen Akademika Tromsø eller Narvik. Bøkene kan kjøpes på www.akademika.no"),
              "Opplyses ved semesterstart eller fås ved henvendelse til Akademisk kvarter."))
    expect_false(.keep_section_row(t, "reading_list"), label = t)
  expect_true(.keep_section_row("Pensumlitteratur oppgis i Fronter ved semesterstart.\nHansen, K. (2010). Rett.", "reading_list"))
})

test_that("uit: prior knowledge, intake capacity, programme placement, course evaluation, project contact", {
  out <- tibble::tibble(
    section = c("course_content", "learning_outcomes", "teaching_methods", "reading_list", ".admission"),
    raw_text = c(paste0("Emnet tar for seg matvaretrygghet. Det forutsettes grunnleggende kunnskaper i kjemi.\n",
                        "Det forutsettes opptak av minimum 10 studenter for oppstart. Det tas opp maksimum 22 studenter.\n",
                        "Det forutsettes ingen forkunnskaper utover generell studiekompetanse for å ta dette emnet."),
                 "Valgfritt masteremne. Kan blant annet brukes som støtteemne i historie og religionsvitenskap",
                 paste0("Forelesninger og seminarer. Praksis gjennomføres i grupper på inntil fire studenter.\n",
                        "Kvalitetssikring\nEmnet evalueres i henhold til instituttets retningslinjer.\n",
                        "Alle emner evalueres en gang i løpet av programperioden. Programstyret avgjør hvilke emner ",
                        "som skal evalueres av studenter og lærer per år.\n",
                        "Kvalitetssikring av emnet: Emnet sluttevalueres hvert tredje år.\n",
                        "Studentene evaluerer hverandres tekster."),
                 "Kontakt studiekonsulenten for informasjon om tilgjengelige prosjektoppgaver.",
                 paste0("Generell studiekompetanse eller realkompetanse.\nSøknadskode 9371 - enkeltemner på masternivå.\n",
                        "bestått 1-årig forkurs for ingeniørutdanning, eller\n2-årig teknisk fagskole etter rammeplan\n",
                        "Avlagt bachelorgrad hvor det inngår en fordypning på minimum 80 studiepoeng sosiologi.\n",
                        "Karakteren beregnes som et vektet gjennomsnitt. Emner med vurderingsuttrykk «bestått» telles ikke.\n",
                        "Anbefalte forkunnskaper:\nAnbefalte forkunnskaper er MAT-1001 Kalkulus 1 eller tilsvarende.\n",
                        "For studenter som tar emnet som videreutdanning er forkunnskapskravet fullført ",
                        "lærerutdanning med minimum 60 studiepoeng i norsk.")))
  res <- .clean_sections(.move_sentences(out, "uit"), "uit")
  sec <- setNames(res$raw_text, res$section)
  expect_setequal(names(sec), c("course_content", "teaching_methods", "prerequisites"))
  expect_equal(unname(sec["course_content"]), paste0(
    "Emnet tar for seg matvaretrygghet.\n",
    "Det forutsettes ingen forkunnskaper utover generell studiekompetanse for å ta dette emnet."))
  expect_equal(unname(sec["teaching_methods"]), paste0(
    "Forelesninger og seminarer. Praksis gjennomføres i grupper på inntil fire studenter.\n",
    "Studentene evaluerer hverandres tekster."))
  expect_equal(unname(sec["prerequisites"]), paste0(
    "Det forutsettes grunnleggende kunnskaper i kjemi.\n\n",
    "Anbefalte forkunnskaper:\nAnbefalte forkunnskaper er MAT-1001 Kalkulus 1 eller tilsvarende.\n",
    "For studenter som tar emnet som videreutdanning er forkunnskapskravet fullført ",
    "lærerutdanning med minimum 60 studiepoeng i norsk."))
  # a grade, or a placement sentence that goes on about the course, stays
  expect_false(grepl(.evaluation_sentence_regex, "Emnet evalueres med bokstavkarakterer (A-F).", perl = TRUE))
  expect_false(grepl(.uit_placement_regex, paste("Emnet er obligatorisk for mastergrad i religionsvitenskap og er en",
                                                 "videreføring av kursene REL-1050 og REL-2050."), perl = TRUE))
})

test_that("hivolda and fhs: the prior course in coursework or course content is a prerequisite", {
  out <- tibble::tibble(section = "coursework_requirements",
                        raw_text = "Bestått didaktikkemne 1.\n\nFrammøtekrav:\n\nDet er obligatorisk frammøte.")
  res <- .clean_sections(.move_sentences(out, "hivolda"), "hivolda")
  expect_equal(setNames(res$raw_text, res$section)[c("coursework_requirements", "prerequisites")],
               c(coursework_requirements = "Frammøtekrav:\n\nDet er obligatorisk frammøte.",
                 prerequisites = "Bestått didaktikkemne 1."))
  cc <- tibble::tibble(section = "course_content", raw_text = paste(
    "Emnet gir en innføring i signalbehandling. Emnet bygger på ING1502 Matematiske metoder 1.\n",
    "Emnet bygger på ING1502 Matematiske metoder 1 og skal gi studentene grunnlag for videre studier.\n",
    "Emnet bygger på kadettenes grunnlag fra første året ved Krigsskolen."))
  res <- .move_sentences(cc, "fhs")
  expect_equal(res$raw_text[res$section == "prerequisites"], "Emnet bygger på ING1502 Matematiske metoder 1.")
  expect_false(grepl("bygger på ING1502 Matematiske metoder 1\\.", res$raw_text[res$section == "course_content"]))
  expect_match(res$raw_text[res$section == "course_content"], "og skal gi studentene .*Krigsskolen\\.$")
})

test_that("hvl, usn and nla: stock sentences about teaching or the grade join their section", {
  sec <- function(res) setNames(res$raw_text, res$section)
  res <- sec(.move_sentences(tibble::tibble(section = c("course_content", "teaching_methods"), raw_text = c(
    paste("Studentene skal gjennomføre en selvstendig oppgave. Arbeidet utføres normalt i grupper og kan være et",
          "samarbeid med en bedrift eller en offentlig etat."), "Veiledning.")), "hvl"))
  expect_equal(res[["course_content"]], "Studentene skal gjennomføre en selvstendig oppgave.")
  expect_match(res[["teaching_methods"]], "^Veiledning\\.\n+Arbeidet utføres normalt i grupper .*etat\\.$")
  tm <- paste("Praksis har en gradvis progresjon fra observasjonspraksis til individuell undervisningspraksis.",
              "Praksis vurderes til bestått/ikke bestått.")
  res <- sec(.move_sentences(tibble::tibble(section = "teaching_methods", raw_text = tm), "usn"))
  expect_equal(res[["assessment"]], "Praksis vurderes til bestått/ikke bestått.")
  # a grade with a condition stays
  cond <- "Praksis vurderes til godkjent dersom studenten har utført arbeid som angitt og fravær ikke overstiger 10 % av praksistiden."
  expect_equal(.move_sentences(tibble::tibble(section = "teaching_methods", raw_text = cond), "usn")$raw_text, cond)
  # the empty Praksis part ("Ingen.") that ended the teaching methods goes
  res <- sec(.clean_sections(.move_sentences(tibble::tibble(
    section = c("course_content", "teaching_methods"), raw_text = c(paste0(
      "Emnet handler om lesing.\nGrunnet Covid-19 situasjoen kan deler av (evt. hele) undervisningen bli gjennomført ",
      "digitalt. Dette vil bli spesifisert i undervisningsplanen for emnet."), "Forelesninger.\n\nIngen.")), "nla"), "nla"))
  expect_equal(res[["course_content"]], "Emnet handler om lesing.")
  expect_equal(res[["teaching_methods"]], paste(
    "Forelesninger.\n\nGrunnet Covid-19 situasjoen kan deler av (evt. hele) undervisningen bli gjennomført digitalt.",
    "Dette vil bli spesifisert i undervisningsplanen for emnet."))
  expect_equal(.move_sentences(tibble::tibble(section = "course_content", raw_text = paste(
    "Grunnet Covid-19 situasjoen kan deler av (evt. hele) undervisningen bli gjennomført digitalt.",
    "Dette vil bli spesifisert i undervisningsplanen for emnet.")), "nla")$raw_text[2], paste(
    "Grunnet Covid-19 situasjoen kan deler av (evt. hele) undervisningen bli gjennomført digitalt.",
    "Dette vil bli spesifisert i undervisningsplanen for emnet."))
})

test_that("hiof: teaching hours under 'Undervisningssemester' go to teaching, the semester stays out", {
  cfg <- .block_cfg(get_institution_config("hiof"))
  sections <- function(sem) {
    html <- paste0('<html><body><div id="vrtx-fs-emne-content"><h2>Innhold</h2><p>Databaser.</p>',
                   '<h2>Undervisningssemester</h2><div>', sem, '</div>',
                   '<h2>Arbeids- og undervisningsformer</h2><p>Prosjektarbeid.</p></div></body></html>')
    out <- page_sections(page_blocks(html, NA, cfg), NA, cfg)
    stats::setNames(out$raw_text, out$section)
  }
  s <- sections("Bachelorstudiet i informatikk: 4. semester (vår).<br><br>4 timer forelesning + øvinger pr. uke.")
  expect_equal(s[["teaching_methods"]], "Prosjektarbeid.\n\n4 timer forelesning + øvinger pr. uke.")
  expect_false(any(grepl("semester", s)))
  expect_equal(sections("Timer pr. uke: 4 t plenum")[["teaching_methods"]], "Prosjektarbeid.\n\nTimer pr. uke: 4 t plenum")
  # the workload, a semester label on the line and the semester alone stay out
  for (sem in c("5. semester (høst).<br>Minimum 12 timer pr. uke.", "Timer pr. uke: 4",
                "Vår 2006/ ett semester. 4 timer forelesning per uke", "1. semester (høst)."))
    expect_equal(sections(sem)[["teaching_methods"]], "Prosjektarbeid.")
})

test_that("hiof, oslomet and uib: rows of pointers only go, pointers next to content stay or are trimmed", {
  drop <- c(
    paste("Felleslitteratur (pedagogikk og fagdidaktikk) fremgår av emnebeskrivelsen for Pedagogikk i",
          "praktisk-pedagogisk utdanning.\nLitteratur spesifikt for emnet: Opplyses ved studiestart og gis til dels i kompendium."),
    "Oppdatert litteraturliste vil være tilgjengelig i Leganto ved semesterstart.",
    "Oppdatert litteraturliste vil vera tilgjengeleg i Leganto ved semesterstart.",
    "Se omtale av praksis i programplanen", "Se omtale av praksisi programplanen\n\nSe omtale av praksis i programplanen",
    "Se omtale i emneplanen", "Se omtale av arbeids- og undervisningsformer i programplandelen",
    "Se nærmere omtale av praksis i programplanen",
    "Se omtale av praksis i programplanen og i praksisguide for PPU-Y",
    "SSe mer utfyllende informasjon om praksis i programplanen og i praksisguiden for PPU-Y",
    "Se utfyllende informasjon om praksis i programplanen og i; praksisguiden for PPU-Y",
    "Se informasjon i program- og emneplan\n\nSe praksisguiden for trafikklærerutdanningen",
    "Se forkunnskapskrav beskrevet under Innhold og oppbygging i programplanen.",
    "Informasjonen fins ikkje på norsk.", "TInformasjonen fins ikkje på norsk.",
    "Informasjonen fins ikkje på norsk. Sjå dei engelske nettsidene.",
    "For informasjon om mål og innhald i emnet - sjå dei engelske nettsidene.",
    "Not relevant.")
  for (t in drop) expect_false(.keep_section_row(t, "reading_list"), label = t)
  out <- tibble::tibble(
    section = c("reading_list", "course_content", "coursework_requirements", "prerequisites"),
    raw_text = c(paste("Felleslitteratur (pedagogikk og fagdidaktikk) fremgår av emnebeskrivelsen for Pedagogikk i",
                       "praktisk-pedagogisk utdanning.\nLitteratur spesifikt for emnet:\nFjørtoft, H. (2014). Norskdidaktikk."),
                 paste("Se omtale av praksisstudiet i programplanen. Du finner praksiskalenderen,",
                       "retningslinjer for praksis med mer her."),
                 "Første praksisperiode består av 25 dager pedagogisk praksis.\n\nSe nærmere omtale av praksis i programplanen",
                 "Skal ha bestått EMNE101.\n\nNot relevant."))
  s <- stats::setNames(.clean_sections(out)$raw_text, .clean_sections(out)$section)
  # the leading pointer line goes, the list stays
  expect_equal(s[["reading_list"]], "Litteratur spesifikt for emnet:\nFjørtoft, H. (2014). Norskdidaktikk.")
  # a pointer with more in the same paragraph stays whole
  expect_equal(s[["course_content"]], out$raw_text[2])
  expect_equal(s[["coursework_requirements"]], "Første praksisperiode består av 25 dager pedagogisk praksis.")
  expect_equal(s[["prerequisites"]], "Skal ha bestått EMNE101.")
})

test_that("a section that repeats an earlier section's whole text goes; practice copies stay", {
  tm <- paste("Arbeidsformene i emnet vil bestå av lærerstyrt undervisning og selvstendig arbeid.",
              "Undervisningen organiseres som forelesning, praktiske oppgaver, seminarer og eget arbeid.")
  # khio RE305: the teaching methods again under "Vurdering"
  out <- tibble::tibble(section = c("course_content", "teaching_methods", "assessment"),
                        raw_text = c("Emnet gir kunnskap om dramaturgi.", tm, paste0(" ", sub(" i ", "\n i ", tm))))
  expect_equal(.clean_sections(out, "khio")$section, c("course_content", "teaching_methods"))
  # a section that only begins with the other's text stays
  out$raw_text[3] <- paste(tm, "Vurderes til bestått/ikke bestått.")
  expect_equal(.clean_sections(out, "khio")$section, out$section)
  # practice holds its heading's text by design: neither it nor the section goes
  pr <- tibble::tibble(section = c("practice", "teaching_methods"), raw_text = c(tm, tm))
  expect_equal(.clean_sections(pr)$section, pr$section)
  # a short value each section states itself stays (ntnu "Individuelt.")
  iv <- tibble::tibble(section = c("prerequisites", "reading_list"), raw_text = c("Individuelt.", "Individuelt."))
  expect_equal(.clean_sections(iv)$section, iv$section)
})

test_that("barrattdue: prerequisites from the facts column, the description column and sub-courses", {
  cfg <- .block_cfg(get_institution_config("barrattdue"))
  col <- function(h, x) paste0("<div class='info-column'><h4>", h, "</h4>", x, "</div>")
  acc <- function(h, x) paste0("<div class='accordion'><h3><button>", h, "</button></h3>",
                               "<div class='accordion-content'><div class='inner'>", x, "</div></div></div>")
  page <- function(pre) paste0(
    "<main id='main'><div class='hero-text'><h1>HIST2100</h1><p>Norsk musikkhistorie</p></div>",
    col("Kort om emnet", paste0("<ul><li>Studiepoeng: 5</li><li>Krav til forkunnskaper: ", pre, "</li>",
                                "<li>Krav til studierett: Bachelorprogram i utøvende musikk</li>",
                                "<li>Bestått KAM3300 Ensemblesang og kammermusikk 2</li>",
                                "<li>Avsluttende vurdering: Eksamen</li></ul>")),
    col("Læringsutbytte", "<p>Studenter som har fullført emnet</p><ul><li>har kunnskap om repertoar</li></ul>"),
    col("Undervisning og læringsformer", "<p>Emnet omfatter norsk kunstmusikk.</p>"),
    "<h2>Mer om emnet</h2>",
    acc("Delemner", paste0("<h4>Generell musikkdidaktikk 1</h4><p>Delemnet omfatter planlegging.</p>",
                           "<p>Obligatorisk kurs: instrumentalteknikk og kroppsbevissthet</p>")),
    acc("Organisering og arbeidsformer", paste0("<p>Gruppeundervisning.</p><p>Gjennomført undervisning og arbeidskrav ",
                                               "er gyldige i to semestre etter ordinær eksamen.</p>")),
    acc("Vurderingsformer", paste0("<p>Muntlig skoleeksamen.</p><h4>1: Eksamensmappe</h4><p>Et hefte.</p>",
                                  "<p>Sensur med to interne sensorer, normalt seksjonsleder og hovedinstrumentlærer.</p>",
                                  "<p>Frist for innlevering av årsrapport 15.mai</p>",
                                  "<p>Eksamen må være bestått for at studenten skal kunne fortsette PPU-studiet 2. år.</p>")),
    acc("Ny vurdering", "<p>Studenten må gjennomføre hele eller deler av emnet på nytt. Dette avgjøres individuelt av faglærer.</p>"),
    "</main>")
  s <- sections_of(page("Bestått HIST11 Musikkhistorie og repertoarkunnskap"), cfg)
  # the unlabelled "Bestått KAM3300 ..." field joins too, not the study right
  # the field's label stays (2026-11-26)
  expect_equal(s[["prerequisites"]], paste0("Krav til forkunnskaper: Bestått HIST11 Musikkhistorie og repertoarkunnskap\n",
                                            "Bestått KAM3300 Ensemblesang og kammermusikk 2"))
  expect_equal(s[["course_content"]], paste0("Emnet omfatter norsk kunstmusikk.\n\nGenerell musikkdidaktikk 1\n",
                                             "Delemnet omfatter planlegging."))
  expect_equal(s[["teaching_methods"]], "Gruppeundervisning.")
  expect_equal(s[["coursework_requirements"]],
               paste0("Gjennomført undervisning og arbeidskrav er gyldige i to semestre etter ordinær eksamen.\n\n",
                      "Obligatorisk kurs: instrumentalteknikk og kroppsbevissthet"))
  # the final assessment of the facts column opens assessment
  # the stock resit rule goes (2026-11-23)
  expect_equal(s[["assessment"]], "Avsluttende vurdering: Eksamen\n\nMuntlig skoleeksamen.\n1: Eksamensmappe\nEt hefte.")
  expect_false(any(grepl("Studiepoeng|studierett", s)))
  # a completed study year is a prerequisite
  expect_equal(sections_of(page("Gjennomført 1.studieår bachelor i utøvende musikk."), cfg)[["prerequisites"]],
               "Krav til forkunnskaper: Gjennomført 1.studieår bachelor i utøvende musikk.\nBestått KAM3300 Ensemblesang og kammermusikk 2")
  expect_equal(.admission_prerequisites("Krav til forkunnskaper: Normalt gjennomført 1. og 2. studieår"),
               "Krav til forkunnskaper: Normalt gjennomført 1. og 2. studieår")
  # an admission is no prerequisite, nor a bare degree
  for (x in c("Bestått opptaksprøve til bachelorprogram i utøvende musikk",
              "Opptak til Praktisk-pedagogisk utdanning", "Bachelorgrad i musikk"))
    expect_equal(sections_of(page(x), cfg)[["prerequisites"]], "Bestått KAM3300 Ensemblesang og kammermusikk 2")
  # a degree in a subject next to the admission names both and stays whole
  # (2026-11-23)
  expect_equal(sections_of(page("Bachelorgrad i musikk og Opptak til Praktisk-pedagogisk utdanning"), cfg)[["prerequisites"]],
               paste0("Krav til forkunnskaper: Bachelorgrad i musikk og Opptak til Praktisk-pedagogisk utdanning\n",
                      "Bestått KAM3300 Ensemblesang og kammermusikk 2"))
  expect_equal(.admission_prerequisites("Krav til forkunnskaper: Bachelorgrad i musikk og Opptak til Praktisk-pedagogisk utdanning"),
               "Krav til forkunnskaper: Bachelorgrad i musikk og Opptak til Praktisk-pedagogisk utdanning")
  expect_equal(.admission_prerequisites("Bachelorgrad og opptak til studiet."), "")
})

test_that("barrattdue: stock resit rules leave assessment, the elective admission rule course content", {
  cl <- function(section, x) {
    out <- .clean_sections(.move_sentences(tibble::tibble(section = section, raw_text = x), "barrattdue"), "barrattdue")
    stats::setNames(out$raw_text, out$section)
  }
  # the PPU plans' resit rule, the repeat rule and who assesses the resit go;
  # what the resit consists of stays
  for (x in c("Den delen som ikke er bestått må gjennomføres på nytt. Deretter gis det ny samlet vurdering.",
              "Studenten må gjennomføre hele eller deler av emnet på nytt. Dette avgjøres individuelt av faglærer(e).",
              "Individuell vurdering av faglærer/seksjonsleder."))
    expect_equal(cl("assessment", paste0("De to delene teller 50% hver.\n\n", x))[["assessment"]], "De to delene teller 50% hver.")
  for (x in c("Ny innlevering av refleksjonsnotat, repertoarrapport og ny praktisk eksamen.", "Ny muntlig eksamen.",
              "Studenten må gjennomføre ny praktisk eksamen"))
    expect_equal(cl("assessment", paste0("Mappevurdering.\n\n", x))[["assessment"]], paste0("Mappevurdering.\n\n", x))
  # the elective's admission rule goes; what the course is stays
  s <- cl("course_content", paste0("Studenten får praktisk erfaring med en reell kammermusikalsk situasjon.\n",
                                   "Opptak i emnet forutsetter at kriterier som besetning og repertoar oppfylles på bakgrunn av ",
                                   "søkermasse og tilgjengelig undervisningsressurs.\n",
                                   "Emnet er et valgemne og kommer i tillegg til regulær kammermusikkundervisning."))
  expect_equal(s[["course_content"]], paste0("Studenten får praktisk erfaring med en reell kammermusikalsk situasjon.\n",
                                             "Emnet er et valgemne og kommer i tillegg til regulær kammermusikkundervisning."))
  expect_false(".drop" %in% names(s))
})

test_that("aho: prerequisites of the access field, coursework of the exam description, its logistics", {
  cfg <- get_institution_config("aho")
  expect_equal(unname(cfg$section_headings[c("generell adgangsinformasjon for emnet", "admission requirements")]),
               c(".admission", ".admission"))
  expect_true(cfg$section_inline_coursework)
  # prior courses and credits stay, with aho's codes and their lead-in;
  # admission and study right go; recommended knowledge stays whole, with its
  # label (2026-11-26), without a link
  expect_equal(.admission_prerequisites("Bestått alle emner i GK1 og GK2. Bestått studiodelen av GK3 og GK4."),
               "Bestått alle emner i GK1 og GK2. Bestått studiodelen av GK3 og GK4.")
  expect_equal(.admission_prerequisites("61 110\n\n61 120"), "61 110\n61 120")
  expect_equal(.admission_prerequisites("Gjennomført:\n\n70 111 GK1 Introduksjon til design"),
               "Gjennomført:\n70 111 GK1 Introduksjon til design")
  expect_equal(.admission_prerequisites(paste(
    "Passed foundation level (BA-level) at AHO or equivalent education with 180 ECTS.\n\nStudents who have taken",
    "Service Design 1 will be preferred.\n\nRecommended previous knowledge.\n\nPrototyping\n\n",
    "Upload portfolio here: https://example.org/a")),
    "Passed foundation level (BA-level) at AHO or equivalent education with 180 ECTS.\nRecommended previous knowledge.\nPrototyping")
  expect_equal(.admission_prerequisites("Det kreves ingen forkunnskaper utover opptakskrav i studieprogrammet."), "")
  expect_equal(.admission_prerequisites("Completed 240 ECTS (5 year degree) or 90 ECTS (2 year degree) in total."),
               "Completed 240 ECTS (5 year degree) or 90 ECTS (2 year degree) in total.")
  expect_no_match("20 000 kroner", .real_prerequisite_regex, perl = TRUE)

  ic <- function(x, inst = "aho") {
    out <- .split_inline_coursework(tibble::tibble(section = "assessment", raw_text = x), labels = TRUE)
    out <- .clean_sections(.move_sentences(out, inst), inst)
    stats::setNames(out$raw_text, out$section)
  }
  s <- ic(paste0("Obligatorisk arbeidskrav\n\nØvinger: Innlevering av mappe med tekst- og skisseøvelser\n\n",
                 "Vurderingsform\n\nHjemmeeksamen: Fem timers skriftlig hjemmeeksamen i Wiseflow. Alle hjelpemidler tillatt.\n\n",
                 "Karakterskala: A-F"))
  expect_equal(s[["coursework_requirements"]],
               "Obligatorisk arbeidskrav\nØvinger: Innlevering av mappe med tekst- og skisseøvelser")
  expect_equal(s[["assessment"]], paste0("Hjemmeeksamen: Fem timers skriftlig hjemmeeksamen i Wiseflow. ",
                                         "Alle hjelpemidler tillatt.\n\nKarakterskala: A-F"))
  # two gate headings in a row (one misspelt): each takes its own paragraph
  s <- ic(paste0("Compulasory attendance requirements:\n\nStudents will be assessed on their active participation.\n\n",
                 "Compulsory work requirements:\n\nStudents are required to present their work at the end of each module.\n\n",
                 "Form of assessment: Assessment folder\n\nGrading scale: Pass/fail"))
  expect_equal(s[["coursework_requirements"]], paste(
    "Compulasory attendance requirements:", "Students will be assessed on their active participation.",
    "Compulsory work requirements:", "Students are required to present their work at the end of each module.", sep = "\n"))
  expect_equal(s[["assessment"]], "Form of assessment: Assessment folder\n\nGrading scale: Pass/fail")
  # the condition for being assessed and the attendance block move; the
  # parts of the portfolio stay; the exam system, the source-use notice and
  # the Moodle pointer go
  s <- ic(paste0("Vurderingsform: Vurderingsmappe\n\nKommentar: Hver modul blir vurdert separat. For å få semesterkarakter må ",
                 "sluttleveranse av alle moduler være innlevert. Students need to present and submit all projects in order ",
                 "to be assessed for the course. Besvarelsen leveres i Wiseflow. Du må gjøre deg kjent med innlogging og ",
                 "innleveringsmåte i forkant av frist for innlevering av besvarelse. Ved brudd på reglene kan du bli mistenkt ",
                 "for fusk/forsøk på fusk. Eksakt frist for innlevering er opplyst på Moodle.\n\nOppmøte\n\n",
                 "Kurset er praksisbasert der høyt oppmøte og stor egeninnsats er en forutsetning for gjennomføring av kurset."))
  expect_equal(s[["assessment"]], paste0("Vurderingsform: Vurderingsmappe\n\nKommentar: Hver modul blir vurdert separat. ",
                                         "For å få semesterkarakter må sluttleveranse av alle moduler være innlevert."))
  expect_equal(s[["coursework_requirements"]], paste0(
    "Students need to present and submit ",
    "all projects in order to be assessed for the course.\nOppmøte\nKurset er praksisbasert der høyt oppmøte og stor ",
    "egeninnsats er en forutsetning for gjennomføring av kurset."))
  # gates in the teaching text and the exam comment move: a requirement, a
  # consequence or an attendance threshold; a bare expectation, the
  # assessment design, the final work and a lead-in stay
  mv <- function(x, from) {
    out <- .move_sentences(tibble::tibble(section = from, raw_text = x), "aho")
    stats::setNames(trimws(out$raw_text), out$section)
  }
  s <- mv(paste0("Attendance:\n\nAttendance is expected. Final reviews are mandatory\n\nExcursion:\n\n",
                 "Fysisk oppmøte til undervisning, veiledning og andre undervisningsaktiviteter er forventet og ",
                 "nødvendig for å oppfylle læringsutbytte. Det forventes av studentene at de er aktivt deltakende, ",
                 "og det forventes 80 % oppmøte på forelesninger. Students are required to attend weekly seminars."),
          "teaching_methods")
  expect_equal(s[["teaching_methods"]], paste0(
    "Attendance:\n\nAttendance is expected.\n\nExcursion:\n\nFysisk oppmøte til undervisning, veiledning og andre ",
    "undervisningsaktiviteter er forventet og nødvendig for å oppfylle læringsutbytte."))
  expect_equal(s[["coursework_requirements"]], paste0(
    "Final reviews are mandatory\nDet forventes av studentene at de er aktivt deltakende, og det forventes 80 % ",
    "oppmøte på forelesninger. Students are required to attend weekly seminars."))
  # the label goes with a paragraph that all moves, and stays over one that stays
  expect_equal(mv("Oppmøte:\n\nStudenter må delta på minimum 50 % av forelesningene.\n\nVeiledning", "teaching_methods"),
               c(teaching_methods = "Veiledning",
                 coursework_requirements = "Oppmøte:\nStudenter må delta på minimum 50 % av forelesningene."))
  expect_equal(mv("Oppmøte\n\nDet er forventet tilstedeværelse på sal.", "assessment"),
               c(assessment = "Oppmøte\n\nDet er forventet tilstedeværelse på sal."))
  s <- mv(paste0("Obligatorisk innleveringer av en del mindre skriftlige oppgaver underveis i kurset. Alle oppgaver må ",
                 "være levert for å bli sensurert i kurset.\n\nEt avsluttende obligatorisk essay på slutten av kurset ",
                 "må leveres.\n\nComment: The students will be assessed on the quality of submitted design projects. ",
                 "The student must submit all assignments in the course to receive final assessment. Assessment ",
                 "criteria: Students are assessed based on two mandatory coursework assignments. Deliveries from all ",
                 "three phases are required. Alle prosjektoppgavene må leveres. Oppmøte påkrevd: Ja\n\n",
                 "In order to be assessed in this course, the student must have completed the following activities ",
                 "and assignments:\n\nThe portfolio consists of individual and group work."), "assessment")
  expect_equal(s[["assessment"]], paste0(
    "Et avsluttende obligatorisk essay på slutten av kurset må leveres.\n\nComment: The students will be assessed ",
    "on the quality of submitted design projects. Assessment criteria: Students are assessed based on two mandatory ",
    "coursework assignments. Deliveries from all three phases are required. Alle prosjektoppgavene må leveres.\n\n",
    "In order to be assessed in this course, the student must have completed the following activities and ",
    "assignments:\n\nThe portfolio consists of individual and group work."))
  expect_equal(s[["coursework_requirements"]], paste0(
    "Obligatorisk innleveringer av en del mindre skriftlige oppgaver underveis i kurset. Alle oppgaver må være ",
    "levert for å bli sensurert i kurset.\nThe student must submit all assignments in the course to receive final ",
    "assessment. Oppmøte påkrevd: Ja"))
  for (x in c("The course is run as a design studio, so it requires a high degree of studio work and presence from the students.",
              "In addition, students must work independently on research and assignments between sessions.",
              "Du må gjøre deg kjent med innlogging og innleveringsmåte i forkant av frist for innlevering av besvarelse."))
    expect_false(.aho_gate_sentence(x))
  # the exam form in Wiseflow stays; elsewhere the logistics stay
  expect_equal(ic("Hjemmeeksamen: Fem timers skriftlig hjemmeeksamen i Wiseflow.")[["assessment"]],
               "Hjemmeeksamen: Fem timers skriftlig hjemmeeksamen i Wiseflow.")
  expect_equal(ic("Besvarelsen leveres i Wiseflow. Karakterskala: A-F", "ntnu")[["assessment"]],
               "Besvarelsen leveres i Wiseflow. Karakterskala: A-F")
  # the Leganto notice alone is a placeholder
  for (x in c("Pensumlisten publiseres i Leganto.", "Litteraturliste vil være tilgjengelig i Leganto.",
              "Litteraturlisten vil være tilgjengelig i Leganto."))
    expect_true(.is_placeholder_text(x))
  # a requirement stated twice is added once, also with a label
  out <- .append_section(tibble::tibble(section = "coursework_requirements",
                                        raw_text = "Kurset er praksisbasert der høyt oppmøte er en forutsetning."),
                         "coursework_requirements", "Oppmøte: Kurset er praksisbasert der høyt oppmøte er en forutsetning.")
  expect_equal(out$raw_text, "Kurset er praksisbasert der høyt oppmøte er en forutsetning.")
})

test_that("dmmh: coursework codes and gates after the exam table move; the graded exam stays", {
  cw <- function(x) {
    out <- .split_inline_coursework(tibble::tibble(section = "assessment", raw_text = x), labels = TRUE)
    out <- .clean_sections(out, "dmmh")
    stats::setNames(out$raw_text, out$section)
  }
  s <- cw(paste0("Vurderingsform:\tPraktisk eksamen\t\nMerknader:\tDagene inneholder følgende obligatoriske aktiviteter: ",
                 "- oppstart - veiledning\t\nKode:\tPEK1\t\nSensorordning:\tIntern og ekstern\n\nKarakterskala\nA-F\n\n",
                 "(P) betyr at arbeidskravet bygger på oppgaver som gjøres i praksisstudiet.\n\n",
                 "Arbeidskrav som være bestått for å få gå opp til eksamen:\n\nPEK1: K1-DR1 og K1-DR2\n\n",
                 "PEK2: K1-MU, K1-TF2 og OBLTS\n\nArbeidskrav er ekvivalent med tidligere arbeidskrav fra BKKKK1010\n\n",
                 "K1-TF2 ekvivalent til K1-TF1\nIngen ekvivalente til N1-NA1 og N1-NA2"))
  expect_equal(s[["assessment"]], paste0("Vurderingsform:\tPraktisk eksamen\t\nMerknader:\tDagene inneholder følgende ",
                                         "obligatoriske aktiviteter: - oppstart - veiledning\t\nKode:\tPEK1\t\n\nKarakterskala\nA-F"))
  expect_equal(s[["coursework_requirements"]], paste(
    "(P) betyr at arbeidskravet bygger på oppgaver som gjøres i praksisstudiet.",
    "Arbeidskrav som være bestått for å få gå opp til eksamen:", "PEK1: K1-DR1 og K1-DR2", "PEK2: K1-MU, K1-TF2 og OBLTS",
    "Arbeidskrav er ekvivalent med tidligere arbeidskrav fra BKKKK1010", "K1-TF2 ekvivalent til K1-TF1",
    "Ingen ekvivalente til N1-NA1 og N1-NA2", sep = "\n"))
  # a label under the gate's list ends it; the resubmission rules go
  s <- cw(paste0("Karakterskala\nBestått/Ikke bestått\n\nArbeidskrav som må godkjennes for å starte i praksis:\n- PL1\n",
                 "Midtveisvurdering:\nMidtveisvurdering skal gjennomføres midt i praksisperioden.\n",
                 "Egenvurderingen skal leveres innen 6 virkedager. Ved ikke godkjent egenvurdering gis det mulighet til å ",
                 "levere en gang til. Om egenvurderingen ikke er levert innen fastsatt innleveringsfrist, regnes dette som ",
                 "ett forsøk. Studenter med restpraksis grunnet gyldig fravær vil få ny frist for innlevering av egenvurderingen."))
  expect_equal(s[["coursework_requirements"]], "Arbeidskrav som må godkjennes for å starte i praksis:\n- PL1")
  expect_equal(s[["assessment"]], paste0("Karakterskala\nBestått/Ikke bestått\n\nMidtveisvurdering:\nMidtveisvurdering ",
                                         "skal gjennomføres midt i praksisperioden.\nEgenvurderingen skal leveres innen 6 virkedager."))
  # a grade scale is no code
  expect_no_match("A-F", .coursework_code_row_regex, perl = TRUE)
  expect_match("MUN: L-TF1 og OBLTS", .coursework_code_row_regex, perl = TRUE)
})

test_that("dmmh and ldh: pointers and 'none' are placeholders; dmmh's practice prerequisites", {
  for (x in c("Se avsnittet «Arbeids-, lærings- og vurderingsformer» i studieplanens generelle del.",
              "Se avsnittet \"Arbeids-, lærings-og vurderingsformer\" i studieplanens generelle del.",
              "Se studieplanens generelle del.", "I emnet inngår ingen obligatorisk aktivitet.",
              "Her finner du pensumliste for studieåret", "Her finner du pensumliste for studieåret 2019-2020.",
              paste("Pensumlister finnes i Leganto og er lenket til under.\n\nObs! For å få tilgang til kompendiefiler,",
                    "må du gå inn i pensumlistene via emnet i Canvas.\nKjernelitteratur finner du her.",
                    "\nEmnespesifikk litteratur finner du her.")))
    expect_true(.is_placeholder_text(x))
  # the label over a reading list stays with it
  expect_false(.is_placeholder_text("Her finner du pensumliste for studieåret\nNordmann, K. (2019). Barnehagen. Oslo: Forlag."))
  out <- .move_sentences(tibble::tibble(section = "prerequisites", raw_text = paste(
    "All undervisning i kunnskapsområdene bidrar til studentens forberedelse til praksis, så tilstedeværelse i",
    "undervisningen er en forutsetning for studentens faglige utbytte av praksis. Ved overflytting fra annet",
    "studieprogram vil det bli foretatt en særskilt faglig vurdering av om tidligere gjennomførte praksisemner",
    "oppfyller forkunnskapskravene for dette emnet.\n\nBLPRA100")), "dmmh")
  expect_equal(stats::setNames(trimws(out$raw_text), out$section)[c("prerequisites", "coursework_requirements")],
               c(prerequisites = "BLPRA100", coursework_requirements = paste(
                 "All undervisning i kunnskapsområdene bidrar til studentens forberedelse til praksis, så tilstedeværelse i",
                 "undervisningen er en forutsetning for studentens faglige utbytte av praksis.")))
})

test_that("uia, nih: English gates, placeholders and logistics of both trees", {
  # losing the right to the exam is a gate condition; losing feedback is not
  for (x in c(paste("The students shall participate actively and sufficiently in the classes and forfeit the right to take",
                    "the final examination (see below) if the group assignments are unsatisfactory."),
              paste("The student forfeits the right to take the final examination (see below) if the given group",
                    "assignment has not been conducted by set deadline, or if conducted assignment are not approved."),
              paste("Studentene skal delta aktivt og tilstrekkelig i undervisningen og mister retten til å gå opp til",
                    "avsluttende eksamen dersom arbeidskravene ikke er tilfredsstilt."),
              "Student som ikke oppfyller arbeidskrav mister retten til å framstille seg til eksamen."))
    expect_match(x, .gate_sentence_regex, perl = TRUE)
  for (x in c("Studenter som ikke leverer læringsmapper og/eller møter på gjennomganger, mister retten til å få tilbakemelding.",
              "Studenter som har et fravær på mer enn 20% mister retten til aktiv deltagelse i undervisningen og til kontinuerlig veiledning."))
    expect_no_match(x, .gate_sentence_regex, perl = TRUE)
  res <- .split_inline_coursework(tibble::tibble(section = "teaching_methods", raw_text = paste(
    "Week 1 and 2 comprise lectures and group coursework.",
    "The students shall participate actively and sufficiently in the classes and forfeit the right to take",
    "the final examination (see below) if the group assignments are unsatisfactory.")), "heading", "teaching_methods")
  s <- stats::setNames(res$raw_text, res$section)
  expect_equal(s[["teaching_methods"]], "Week 1 and 2 comprise lectures and group coursework.")
  expect_match(s[["coursework_requirements"]], "^The students shall participate")

  # English placeholders
  for (x in c("No", "No.", "No subjects.", "No subjects in the program", "No subjects at program level.",
              "Core reading for.", "Reading list for",
              paste("As we are in a transition phase between two systems, we refer to the Study Handbook for literature",
                    "for courses in the academic year: https://www.nih.no/studier/program-og-emneplan-arkiv/2023-2024/")))
    expect_true(.is_placeholder_text(x), label = x)
  for (x in c("No prior knowledge is required, but MA-100 is recommended.", "Core reading\nSmith, J. (2020). Sport. Oslo."))
    expect_false(.is_placeholder_text(x), label = x)
  # a label over "No" says something, as over "None"
  expect_false(.empty_label_text("No"))

  cl <- function(section, x, inst) {
    out <- .clean_sections(tibble::tibble(section = section, raw_text = x), inst)
    stats::setNames(out$raw_text, out$section)
  }
  # UiA's Canvas pointers alone go, on both trees; a sentence that says more stays
  for (x in c("More information will be given in Canvas at the start of the semester.",
              "Please refer to Canvas for more information.", "Nærmere informasjon gis i Canvas ved semesterstart.",
              "Se Canvas for nærmere informasjon om eksamen.", "Nærmere informasjon om krav til mappen blir gitt i Canvas."))
    expect_equal(cl("coursework_requirements", paste("Two approved assignments.", x), "uia")[["coursework_requirements"]],
                 "Two approved assignments.")
  for (x in c("Approved mandatory assignment, further information will be given in Canvas at the start of the semester.",
              "Alle obligatoriske øvelser, oppgaver og seminararbeid må være godkjent, se Canvas for mer informasjon.",
              "Students must use Canvas, which is the university's learning support system."))
    expect_equal(cl("coursework_requirements", x, "uia")[["coursework_requirements"]], x)
  # the exam held both semesters for the auditors' grade requirement
  for (x in c("Due to grade requirements for state authorised auditors, a regular examination will be held both autumn and spring.",
              "Av hensyn til karakterkrav for statsautoriserte revisorer arrangeres det ordinær eksamen i dette emnet både høst og vår."))
    expect_equal(cl("assessment", paste("Written exam, 4 hours.", x), "uia")[["assessment"]], "Written exam, 4 hours.")
  expect_equal(cl("assessment", "Det er mulig å levere masteroppgaven i både vår og høstsemesteret.", "uia")[["assessment"]],
               "Det er mulig å levere masteroppgaven i både vår og høstsemesteret.")
  # NIH's submission period in Wiseflow
  for (x in c("The project assignment must be submitted in Wiseflow during a designated submission period at the end of the semester.",
              "Prosjektoppgaven leveres i Wiseflow i en oppgitt innleveringsperiode på slutten av semestret."))
    expect_equal(cl("assessment", paste("Project assignment, graded A-F.", x), "nih")[["assessment"]], "Project assignment, graded A-F.")
  expect_equal(cl("assessment", "Tasks submitted via Wiseflow will be run through plagiarism control.", "nih")[["assessment"]],
               "Tasks submitted via Wiseflow will be run through plagiarism control.")
})

test_that("fjellhaug: the final assessment and exam table after the arbeidskrav, attendance, English layout, aid lists", {
  cfg <- .block_cfg(get_institution_config("fjellhaug"))
  fj <- function(body) sections_of(paste0('<main id="main"><section class="hero"><h1>BTM1002 Kirkehistorie</h1></section>',
                                          body, "<h4>Pensumlitteratur</h4><p>Sødal, H. K. (2026). Kristendommens historie.</p></main>"), cfg)
  s <- fj(paste0("<h4>Hjelpemiddeliste ved eksamen</h4><p>Liste A</p>",
                 "<h4>Vurdering og eksamen</h4><p><strong>Arbeidskrav</strong></p>",
                 "<p>I tillegg til sluttvurdering er det tre (3) arbeidskrav i emnet.</p>",
                 "<ol><li>Delta på ekskursjonsdag.</li></ol>",
                 "<p><strong>Sluttvurdering<br /></strong>Skriftlig skoleeksamen med varighet på 5 timer.</p>",
                 "<p>Ved karakterfastsettelse benyttes en gradert karakterskala fra A til F.</p>",
                 "<h4>Oppmøte og fravær</h4><p>For å kunne få sluttvurdering i emnet må studenten ha fullført følgende krav til oppmøte:</p>",
                 "<ol><li>Delta i den obligatoriske undervisningen. Fraværet skal ikke overstige 30 %.</li></ol>"))
  # the aid list keeps its label
  expect_match(s[["assessment"]], "^Hjelpemiddeliste ved eksamen\nListe A\n")
  expect_match(s[["assessment"]], "Skriftlig skoleeksamen med varighet på 5 timer\\.\nVed karakterfastsettelse")
  expect_match(s[["coursework_requirements"]], "^I tillegg til sluttvurdering er det tre \\(3\\) arbeidskrav i emnet\\.\nDelta på ekskursjonsdag\\.")
  expect_match(s[["coursework_requirements"]], "Fraværet skal ikke overstige 30 %\\.$")
  expect_no_match(s[["coursework_requirements"]], "skoleeksamen|karakterskala")

  # the exam table and a sentence opening with "Sluttvurdering" leave the coursework
  s <- fj(paste0("<h4>Vurdering og eksamen</h4><p><strong>Arbeidskrav</strong></p>",
                 "<p>For å kunne ta eksamen må følgende arbeidskrav være godkjent.</p><ol><li>10 minutters muntlig presentasjon.</li></ol>",
                 "<table><tr><td>Vurderingsform</td><td>Varighet</td></tr><tr><td>Muntlig eksamen</td><td>20 minutter</td></tr></table>",
                 "<p>Ved karakterfastsettelse benyttes en gradert karakterskala fra A til F.</p>",
                 "<p><strong>Studiekrav</strong></p><p>Levere en logg.</p>",
                 "<p>Sluttvurdering i emnet er mappevurdering, der mappen skal inneholde to oppgaver.</p>"))
  expect_equal(s[["coursework_requirements"]],
               "For å kunne ta eksamen må følgende arbeidskrav være godkjent.\n10 minutters muntlig presentasjon.\n\nLevere en logg.")
  expect_match(s[["assessment"]], "^Vurderingsform\tVarighet\nMuntlig eksamen\t20 minutter\nVed karakterfastsettelse")
  expect_match(s[["assessment"]], "Sluttvurdering i emnet er mappevurdering, der mappen skal inneholde to oppgaver\\.$")

  # the English layout: "Exam and Assessment" with its sub-headings, "Attendance and absence"
  s <- fj(paste0("<h4>Exam and Assessment</h4><p>All course requirements and exams are individual.</p>",
                 "<p><strong>Course Requirements:</strong></p><ul><li>Submit two papers.</li></ul>",
                 "<p><strong>Final Assessment:</strong></p>",
                 "<table><tr><td>Form of assessment</td><td>Duration</td></tr><tr><td>Oral Exam</td><td>15 minutes</td></tr></table>",
                 "<h4>Attendance and absence</h4><p>Attendance at 70 % of the teaching is required.</p>"))
  expect_match(s[["assessment"]], "^All course requirements and exams are individual\\.\n\nForm of assessment\tDuration\nOral Exam")
  expect_equal(s[["coursework_requirements"]], "Submit two papers.\n\nAttendance at 70 % of the teaching is required.")

  # another institution's paragraphs are not read so
  b <- tibble::tibble(role = c("heading", "text"), text = c("Arbeidskrav", "Sluttvurdering i emnet er en oppgave."),
                      section = c("coursework_requirements", NA), keep = FALSE, tag = c("h2", "p"), facts = FALSE)
  expect_identical(.text_subheadings(b, "uia"), b)
  for (h in c("Hjelpemiddelliste ved eksamen", "Hjelpemiddeliste ved eksamen", "Exam and Assessment"))
    expect_equal(match_heading_to_section(h), "assessment")
})

test_that("nhh: assessment labels, the coursework validity rule, the regulations pointer and logistics", {
  for (h in c("Grading Scale", "Permitted Support Material", "Vurderingsuttrykk")) {
    expect_equal(match_heading_to_section(h), "assessment")
    expect_true(.is_label_heading(h), label = h)
  }
  expect_false(.is_label_heading("Vurderingsordning"))
  cfg <- .block_cfg(get_institution_config("nhh"))
  valid <- "Compulsory activities (work requirements) is valid for one semester after the semester it was obtained."
  s <- sections_of(paste0('<main id="mainContent"><h1>BEA512 Stochastic programming</h1>',
                          "<h2>Compulsory Activity</h2><p>Attendance is required.</p><p>", valid, "</p>",
                          "<h2>Assessment</h2><p>Each student must hand in an essay. Submission deadline is 7 weeks after the last lecture.</p>",
                          "<p>", valid, "</p><h2>Grading Scale</h2><p>Pass/Fail</p>",
                          "<h2>Permitted Support Material</h2><p>Calculator</p><p>All in accordance with Supplementary provisions to the ",
                          "Regulations for Full-time Study Programmes at the Norwegian School of Economics Ch.4 Permitted support material ",
                          "https://www.nhh.no/en/for-students/regulations/</p></main>"), cfg)
  expect_equal(s[["coursework_requirements"]], paste0("Attendance is required.\n", valid))
  expect_equal(s[["assessment"]], "Each student must hand in an essay.\n\nGrading Scale\nPass/Fail\n\nPermitted Support Material\nCalculator")
  # under an aids heading with nothing else, the pointer takes the heading with it
  s <- sections_of(paste0('<main id="mainContent"><h1>BED2</h1><h2>Vurderingsordning</h2><p>Skriftlig skoleeksamen, 4 timer.</p>',
                          "<h2>Hjelpemidler til eksamen</h2><p>Alt i henhold til Utfyllende bestemmelser til Forskrift om fulltidsstudiene ",
                          "ved Norges Handelshøyskole Kap 4 https://www.nhh.no/for-studenter/forskrifter/ og informasjonen som er gitt her: ",
                          "https://www.nhh.no/for-studenter/eksamen/</p></main>"), cfg)
  expect_equal(s[["assessment"]], "Skriftlig skoleeksamen, 4 timer.")

  cl <- function(x) .clean_sections(tibble::tibble(section = "assessment", raw_text = x), "nhh")$raw_text
  for (x in c("The assignment will be distributed in January.", "The submission deadline will be in April.",
              "Submission deadline approximately 3 weeks after the final lecture.",
              "Re-take is offered the semester after the course was offered for students with valid compulsory activities (work requirements).",
              "Re-take is offered for the final course paper the semester after the course was offered for students with valid compulsory activities (work requirements)"))
    expect_equal(cl(paste("Term paper in groups of 3-4 students (100%).", x)), "Term paper in groups of 3-4 students (100%).", label = x)
  for (x in c("3-day group home exam (30%).", "The assignment will be distributed after the final lecture and must be submitted within three weeks.",
              "The term paper will be handed out towards the end of the teaching period, and students have 4 weeks to complete it.",
              "The final course grade is determined by an individual written term paper (100%).",
              "Calculator approved by NHHs exam regulations"))
    expect_equal(cl(x), x)
  # another institution keeps them
  expect_equal(.clean_sections(tibble::tibble(section = "assessment", raw_text = "The submission deadline will be in April."), "uia")$raw_text,
               "The submission deadline will be in April.")
})

test_that("prerequisite headings that say required or recommended stay as label lines", {
  for (h in c("Krav til forkunnskaper", "Krav til forkunnskapar", "Anbefalte forkunnskaper", "Anbefalte forkunnskapar",
              "Tilrådde forkunnskapar", "Anbefalt forkunnskap", "Absolutte forkunnskaper", "Obligatoriske forkunnskaper",
              "Obligatorisk forkunnskapskrav", "Forutsatte forkunnskaper", "Forkunnskapskrav",
              "Forkunnskapskrav utover opptakskrav", "Recommended prerequisites", "Required prerequisite knowledge",
              "Recommended previous knowledge", "Formal prerequisite knowledge", "Entry requirements")) {
    expect_equal(match_heading_to_section(h), "prerequisites", label = h)
    expect_true(.is_label_heading(h), label = h)
  }
  # headings that only name the section are no labels
  for (h in c("Forkunnskaper", "Forkrav", "Prerequisites", "Progresjonskrav"))
    expect_false(.is_label_heading(h), label = h)
  # hvl: "Ingen" under the required heading goes with it; the recommended
  # list keeps its heading
  s <- sections_of("<main><h2>Krav til forkunnskapar</h2><p>Ingen</p>
    <h2>Tilrådde forkunnskapar</h2><p>Engelsk 1, 2, 3 og 4</p><h2>Læringsutbytte</h2><p>Kan drøfte.</p></main>",
    html_cfg())
  expect_equal(s[["prerequisites"]], "Tilrådde forkunnskapar\nEngelsk 1, 2, 3 og 4")
  s <- sections_of("<main><h2>Krav til forkunnskaper</h2><p>Bestått ENG101.</p>
    <h2>Anbefalte forkunnskaper</h2><p>-</p></main>", html_cfg())
  expect_equal(s[["prerequisites"]], "Krav til forkunnskaper\nBestått ENG101.")
  s <- sections_of("<main><h2>Forkunnskapskrav</h2><p>Ingen</p><h2>Anbefalte forkunnskaper</h2><p>Ingen</p>
    <h2>Innhold</h2><p>Grammatikk.</p></main>", html_cfg())
  expect_false("prerequisites" %in% names(s))
  # a label whose text the cleanup took (an admission sentence) goes too
  s <- sections_of("<main><h2>Krav til forkunnskaper</h2><p>Opptak til studieprogrammet.</p>
    <h2>Anbefalte forkunnskaper</h2><p>Engelsk 1</p></main>", html_cfg())
  expect_equal(s[["prerequisites"]], "Anbefalte forkunnskaper\nEngelsk 1")
  expect_equal(.drop_empty_labels("Krav til forkunnskaper\n\nAnbefalte forkunnskaper\nENG101", "prerequisites"),
               "Anbefalte forkunnskaper\nENG101")
  expect_equal(.drop_empty_labels("Anbefalte forkunnskaper\nIngen", "prerequisites"), "")
  expect_equal(.drop_empty_labels("Hjelpemidler\nIngen", "assessment"), "Hjelpemidler\nIngen")
  # and a label whose text the anonymizer took: uis's PDF page break under it
  txt <- paste0("Arbeidsformer\n  Forelesning og gruppearbeid.\n\nForkunnskapskrav\n  Ingen\n\n",
                "                    side 1\n\n          MHIS100_1 - Moderne historie 1914-2000\n\n",
                "Eksamen/vurdering\n Skriftlig eksamen, 2 timer.\n\nLitteratur\n Furre, Berge: Norsk historie.\n")
  s <- partition_sections(tibble::tibble(page_id = character(), .empty_blocks()),
                          tibble::tibble(page_id = "uis/1", plan_text = NA_character_, extracted_text = txt),
                          get_institution_config("uis"), "uis/1")
  expect_true("assessment" %in% s$section)
  expect_false("prerequisites" %in% s$section)
  # short values under labels are no heading list (ntnu)
  expect_true(.keep_section_row(paste0("Anbefalte forkunnskaper\nEtter avtale med Instituttet\n\n",
                                       "Forkunnskapskrav\nVurderes etter avtale med instituttet"), "prerequisites"))
  # a phrase with the word is no label line
  expect_false(.label_line("Studiets forkunnskapskrav."))
  expect_true(.label_line("Recommended previous knowledge."))
  # the admission field keeps its label with what it keeps (ldh)
  expect_equal(.admission_prerequisites("Krav til forkunnskaper: BSY-100 Anatomi"),
               "Krav til forkunnskaper: BSY-100 Anatomi")
  expect_equal(.admission_prerequisites("Krav til forkunnskaper\nBSY-100 Anatomi"),
               "Krav til forkunnskaper\nBSY-100 Anatomi")
})

test_that("himolde: numbered requirements as list items keep their bold titles in coursework", {
  s <- sections_of(paste0(
    "<main><h2>Undervisnings- og læringsformer</h2><ul><li>Forelesninger</li></ul><p>Arbeidskrav</p>",
    "<ul><li>Arbeidskrav I</li></ul><p><strong>Det nyfødte barnet </strong></p><p>En oppgavebesvarelse.</p>",
    "<ul><li>Arbeidskrav II</li></ul><p><strong>Forberedelse til workshop</strong></p><p>Presenteres muntlig.</p>",
    "<h2>Eksamen</h2><p>Skriftlig skoleeksamen.</p></main>"), html_cfg("p"))
  expect_equal(s[["teaching_methods"]], "Forelesninger")
  expect_equal(s[["coursework_requirements"]], paste0(
    "Arbeidskrav I\nDet nyfødte barnet\nEn oppgavebesvarelse.\nArbeidskrav II\nForberedelse til workshop\n",
    "Presenteres muntlig."))
})

test_that("nmh: an h3 Praksis inside Arbeidskrav stays coursework, and is practice", {
  html <- "<main><h2>Organisering</h2><p>Individuell undervisning.</p>
    <h2>Arbeidskrav</h2><h3>Praksis</h3><p>Deltagelse i praksisaktiviteter er obligatorisk.</p>
    <h2>Avsluttende vurdering</h2><p>Rapport.</p></main>"
  s <- sections_of(html, utils::modifyList(html_cfg("h3"), list(sub_exact = TRUE)))
  expect_equal(s[["teaching_methods"]], "Individuell undervisning.")
  expect_equal(s[["coursework_requirements"]], "Praksis\nDeltagelse i praksisaktiviteter er obligatorisk.")
  expect_equal(s[["practice"]], "Deltagelse i praksisaktiviteter er obligatorisk.")
  # elsewhere a practice sub-heading opens teaching methods, as before
  s <- sections_of(html, html_cfg("h3"))
  expect_match(s[["teaching_methods"]], "Deltagelse i praksisaktiviteter")
})

test_that("a list of teaching forms 'i form av ... med obligatorisk oppmøte' describes the teaching (fjellhaug)", {
  f <- function(x) grepl(.attendance_sentence_regex, x, perl = TRUE)
  expect_false(f(paste("Emnet består av totalt 40 undervisningstimer i form av forelesninger og seminarer med",
                       "obligatorisk oppmøte, der kildetekstene blir gjennomgått og diskutert.")))
  expect_true(f("Undervisningen gis i form av seminarer, og det er obligatorisk oppmøte på minst 80 % av seminarene."))
  expect_true(f("Det er obligatorisk oppmøte i undervisningen."))
})

test_that("bare reading-list labels, the English pointer and an unfilled template are placeholders", {
  for (t in c("Pensum.", "Pensum", "PENSUM.", "Litteraturliste", "Pensumliste.", "Pensumlitteratur", "Reading list",
              "Se de engelske sidene for emnebeskrivelse", "Læringsutbytte på bokmål\n\nTekst om hva du lærer"))
    expect_false(.keep_section_row(t, "reading_list"), label = t)
  for (t in c("Pensum er 800 sider.", "Pensum: Hansen, A. (2020). Didaktikk."))
    expect_true(.keep_section_row(t, "reading_list"), label = t)
})

test_that("a reading list that comes later or is elsewhere, or none, is a placeholder; a list after it stays", {
  for (t in c("Pensumliste vil foreligge innen 15. juni", "Vil foreligge innen 15. juni",
              "Pensum er tilgjengelig innen 15. juni.", "Vil foreligge før 15.6.", "Pensumliste vil foreligge fra15. juni.",
              paste("For emner som starter om høsten, vil pensumliste foreligge 15. juni.",
                    "For emner som starter om våren, vil pensumliste foreligge 15. desember."),
              "Det er ikke pensum knyttet til mastergradsoppgaven.",
              "Det er ikke noe pensum knytta til mastergradsoppgaven.", "Pensum er tilgjengelig i Fronter",
              "Pensum publiseres i Blackboard ved oppstart av emnet", "Litteraturliste foreligger ved semesterstart.",
              "Pensum kommer senere.", "Publiseres ved semesterstart Lenke til pensumliste i Leganto",
              "Reading list will be published in Leganto.", "Reading list will be published in December.",
              "The required reading list will be available at the beginning of the semester.",
              "Syllabus and reading list will be announced prior to course start."))
    expect_false(.keep_section_row(t, "reading_list"), label = t)
  # more than where and when: the size, a reference, a condition
  for (t in c("Pensumliste vil foreligge før studiestart. Pensum er på ca. 1000 sider.",
              "Pensumliste vil foreligge ved semesterstart Hansen, A. (2020) Didaktikk",
              "Pensum foreligger i kompendier og bøker:",
              "Pensumliste foreligger ved semesterstart. Utvalgte deler av Fennema's Food Chemistry, 5th edition",
              paste("Det er ikke pensum knyttet til faget, men studenten må i rapporten bringe inn",
                    "faglig litteratur som er relevant for studieprogrammet")))
    expect_true(.keep_section_row(t, "reading_list"), label = t)
  out <- tibble::tibble(section = "reading_list",
    raw_text = "Pensumliste vil foreligge innen 15. juni.\nHansen, A. (2020). Didaktikk. Oslo: Forlag.")
  expect_equal(.clean_sections(out)$raw_text, "Hansen, A. (2020). Didaktikk. Oslo: Forlag.")
})

test_that("stock resit, appeal and exam-system lines leave uit, ntnu, uis and usn; the design stays (2026-11-29)", {
  cl <- function(inst, text, section = "assessment")
    .clean_sections(tibble::tibble(section = section, raw_text = text), inst)$raw_text
  # uit: the stock resit, postponement and deadline sentences go, and the
  # label over them; what the resit consists of stays under its label
  expect_equal(cl("uit", paste(
    "Skriftlig hjemmeeksamen, 5 dager. Karakterskala A-F.", "",
    "Kontinuasjonseksamen",
    paste("Ved karakter F/ikke bestått tilbys kontinuasjonseksamen i begynnelsen av påfølgende semester.",
          "Ved gyldig forfall tilbys utsatt eksamen i begynnelsen av påfølgende semester.",
          "Frist for oppmelding til kontinuasjonseksamen er 15. januar for eksamen i høstsemesteret og 15. august for eksamen i vårsemesteret."),
    "Innleveringsfrist er 15. mai i vårsemesteret og 1. november i høstsemesteret.", sep = "\n")),
    "Skriftlig hjemmeeksamen, 5 dager. Karakterskala A-F.")
  expect_equal(cl("uit", paste(
    "Mappe.", "Kontinuasjonseksamen:",
    "Ved karakteren F/ikke bestått tilbys kontinuasjonseksamen i begynnelsen av påfølgende semester. Arbeidene kan fremlegges for ny sensur i bearbeidet eller supplert form.",
    "Ved kontinuasjonseksamen leverer en inn samme oppgave i revidert form.",
    "Ved karakteren F/ikke bestått på gruppeeksamen, er det individuell kontinuasjonseksamen.",
    "Ved karakter F/ikkje bestått blir det tilbydt kontinuasjonseksamen i byrjinga av påfølgande semester.",
    "Ved karakteren F/ikkje bestått kan ein ta kontinuasjonseksamen i byrjinga av påfølgjande semester.",
    "Kontinuasjonseksamen: Ved karakteren F/ikke bestått til ordinær eksamen, har studenten anledning til å kontinuere.",
    "Det tilbys ikke kontinuasjonseksamen.", sep = "\n")), paste(
    "Mappe.", "Kontinuasjonseksamen:", "Arbeidene kan fremlegges for ny sensur i bearbeidet eller supplert form.",
    "Ved kontinuasjonseksamen leverer en inn samme oppgave i revidert form.",
    "Ved karakteren F/ikke bestått på gruppeeksamen, er det individuell kontinuasjonseksamen.",
    "Det tilbys ikke kontinuasjonseksamen.", sep = "\n"))
  # ntnu: the appeal rules and the resit pointer go; the parts as separate
  # assessments stay
  expect_equal(cl("ntnu", paste(
    "Mappevurdering og muntlig eksamen.",
    paste("Delvurderinger kan tas opp eller forbedres enkeltvis. For å bestå emnet, må alle deler være bestått.",
          "Studenten kan framsette klage på sensur når sluttkarakteren for emnet er kunngjort.",
          "Forutsatt at studenten har gjennomført alle delene i emnet, kan studenten velge å framsette klagen i enkeltdeler."),
    "En student kan ikke klage på vurderingsresultat i praksis. Studenten kan derimot klage på formelle feil i vurderingsprosessen.",
    "Det er anledning til å klage på delvurderinger i emnet (gjelder ikke muntlig/praktisk eksamen).  Ny/utsatt eksamen blir gjennomført i samsvar med gjeldende studieforskrift ved NTNU.",
    "Masteroppgave Ny/utsatt eksamen blir gjennomført i samsvar med gjeldende studieforskrift ved NTNU.", sep = "\n")), paste(
    "Mappevurdering og muntlig eksamen.",
    "Delvurderinger kan tas opp eller forbedres enkeltvis. For å bestå emnet, må alle deler være bestått.",
    "Masteroppgave", sep = "\n"))
  # uis: the exam system line goes, unless it says what the exam is
  expect_equal(cl("uis", "Hjemmeeksamen\n\nVekt 1/1\n\nKarakter Bokstavkarakterer\n\nEksamenssystem WISEflow"),
               "Hjemmeeksamen\n\nVekt 1/1\n\nKarakter Bokstavkarakterer")
  expect_equal(cl("uis", "Skoleeksamen\nEksamenssystem Papirbasert"), "Skoleeksamen\nEksamenssystem Papirbasert")
  # usn: the examiners alone go, the scale before them stays; the notice on
  # the record and the practice-plan pointer go from every section
  expect_equal(cl("usn", "Det benyttes gradert karakterskala på masteroppgaven, A-F. Intern og ekstern sensur."),
               "Det benyttes gradert karakterskala på masteroppgaven, A-F.")
  expect_equal(cl("usn", paste("Emnet gir en innføring i engelskdidaktikk.",
                               "Emnet skal gjennomføres i samsvar med emneplan i praksis.",
                               "Endringer i emneplanen kan forekomme.", sep = "\n"), "course_content"),
               "Emnet gir en innføring i engelskdidaktikk.")
})

test_that("usn's practice pointers and nord's placement and none-beyond-admission go (2026-11-29)", {
  for (t in c("Fremkommer av studieprogramplan.", "Framgår av studieprogramplanen.", "Følger utdanningens praksisplan.",
              "Praksis i kunst og håndverk følger utdanningens praksisplan.", "- Praksis følger utdanningens praksisplan",
              "Se egen emneplan for praksis for en nærmere beskrivelse.", "Emnet er relatert til egen praksisplan.",
              "Emneplanen skal gjennomføres i samsvar med emneplan i praksis.", "Ikke relevant.",
              "Det er forøvrig ingen formelle forkunnskapskrav bortsett fra generell studiekompetanse."))
    expect_true(.is_placeholder_text(t), label = t)
  expect_false(.is_placeholder_text("Praksis i emnet følger studiets praksisplan, med tre uker i 5. semester."))
  # the pointer after the teaching methods goes, and the practice section of only a pointer
  out <- tibble::tibble(section = c("teaching_methods", "practice"), raw_text = c(
    "Forelesninger og seminarer.\nIKT inngår.\n\nFremkommer av studieprogramplan.", "Fremkommer av studieprogramplan."))
  res <- .clean_sections(out, "usn")
  expect_equal(res$section, "teaching_methods")
  expect_equal(res$raw_text, "Forelesninger og seminarer.\nIKT inngår.")
  # nord: the placement sentence alone goes; with a prior course it stays whole
  cl <- function(text, section = "prerequisites")
    .clean_sections(tibble::tibble(section = section, raw_text = text), "nord")
  expect_equal(nrow(cl("Emnet er en integrert del av Sørsamisk grunnskolelærerutdanning 1-7.")), 0)
  expect_equal(nrow(cl(paste("Emnet inngår som valgemne i Nord universitets lærerutdanning, høst 3. studieår.",
                             "Det er forøvrig ingen formelle forkunnskapskrav bortsett fra generell studiekompetanse."))), 0)
  keep <- paste("Faget er en integrert del av Grunnskolelærerutdanning 1-7, og Norsk 1B (NOR1003) er en",
                "fortsettelse av Norsk 1A (NOR1002) for 1-7.")
  expect_equal(cl(keep)$raw_text, keep)
  expect_equal(cl("Praksis er en integrert del av faget.", "teaching_methods")$raw_text, "Praksis er en integrert del av faget.")
})

test_that("uia's lab share, uit's FoU group size and a near-duplicate move as they should (2026-11-29)", {
  # a list of teaching forms that is the subject of a share required moves
  expect_match("Praktisk undervisning i form av lab, felt og prosjektarbeid krever minimum 80 % deltakelse.",
               .attendance_sentence_regex, perl = TRUE)
  expect_no_match("Forelesninger, teoriøvinger og laboratoriearbeid med obligatorisk tilstedeværelse.",
                  .attendance_sentence_regex, perl = TRUE)
  # uit: the FoU thesis's group size moves from course content to assessment
  out <- tibble::tibble(section = c("course_content", "assessment"), raw_text = c(
    "Emnet handler om skolen.\nFoU-oppgaven skal normalt skrives i gruppe på inntil tre personer. Det kan søkes om å få skrive individuell oppgave.",
    "Hjemmeeksamen."))
  res <- .move_sentences(out, "uit")
  expect_equal(res$raw_text[res$section == "course_content"], "Emnet handler om skolen.")
  expect_equal(res$raw_text[res$section == "assessment"], paste0(
    "Hjemmeeksamen.\n\nFoU-oppgaven skal normalt skrives i gruppe på inntil tre personer. ",
    "Det kan søkes om å få skrive individuell oppgave."))
  alone <- tibble::tibble(section = "course_content", raw_text = "Det kan søkes om å få skrive individuell oppgave.")
  expect_equal(.move_sentences(alone, "uit"), alone)
  # a sentence the target has with another comma is not appended again
  cw <- tibble::tibble(section = "coursework_requirements",
                       raw_text = "Av den grunn vil flere undervisningsøkter som inneholder dette ha obligatorisk oppmøte.")
  expect_equal(.append_section(cw, "coursework_requirements",
                               "Av den grunn vil flere undervisningsøkter som inneholder dette, ha obligatorisk oppmøte."), cw)
})

test_that("uis: 'Kildehenvisning og KI' inside the coursework block opens assessment (2026-11-29)", {
  b <- tibble::tibble(page_id = NA, role = c("heading", "text", "heading", "text"),
                      text = c("Vilkår for å gå opp til eksamen/vurdering",
                               paste("To oppgaver må godkjennes.", "", "Kildehenvisning og KI", "",
                                     "Alle innleveringsoppgaver skal være resultat av studentens selvstendige arbeid.", sep = "\n"),
                               "Eksamen / vurdering", "Hjemmeeksamen"),
                      section = c("coursework_requirements", NA, "assessment", NA), keep = FALSE,
                      tag = c("h2", "div", "h2", "div"), facts = FALSE)
  s <- sectionize(.text_subheadings(b, "uis"))
  s <- stats::setNames(s$raw_text, s$section)
  expect_equal(s[["coursework_requirements"]], "To oppgaver må godkjennes.")
  expect_match(s[["assessment"]], "Kildehenvisning og KI\n\nAlle innleveringsoppgaver skal være resultat")
  # "Om KI:" and nynorsk too, also as headings; the arbeidskrav after the AI
  # text stays in coursework (2026-12-15)
  for (h in c("Om KI:", "Kjeldehenvising og KI", "Kjeldetilvisingar og KI")) {
    b$text[2] <- paste("To oppgaver må godkjennes.", h, "Om eksamen: https://www.uis.no/oppgaveskriving-og-eksamen",
                       "Forberedelser og gjennomføring av praksis er obligatorisk.", sep = "\n\n")
    s <- sectionize(.text_subheadings(b, "uis"))
    s <- stats::setNames(s$raw_text, s$section)
    expect_match(s[["coursework_requirements"]], "^To oppgaver må godkjennes\\.\\s+Forberedelser og gjennomføring av praksis er obligatorisk\\.$")
    expect_match(s[["assessment"]], paste0("^", h, "\n\nOm eksamen: \\S+\\s+Hjemmeeksamen$"))
  }
  for (h in c("Kildehenvisning og KI", "Kjeldehenvising og KI", "Kjeldetilvising og KI", "Om KI", "Om KI:")) {
    expect_equal(match_heading_to_section(h), "assessment")
    expect_true(.is_label_heading(h))
  }
  expect_equal(match_heading_to_section("Method of work"), "teaching_methods")
})

test_that("uis: AI as study support is teaching methods, whole and with its heading (2026-12-15)", {
  ai <- "KI kan brukes som læringsstøtte. All bruk av KI i vurdert arbeid skal følge emnets retningslinjer."
  for (h in c("Bruk av KI som studiestøtte i studiearbeidet", "Using AI to support learning and study activities")) {
    page <- function(before) sections_of(paste0("<main><h2>Vurdering</h2><p>Skriftlig eksamen.</p>", before, "<h2>", h,
                                                "</h2><p>", ai, "</p><h2>Åpent for</h2><p>Fysikk - master</p></main>"), html_cfg())
    s <- page("<h2>Arbeidsformer</h2><p>Forelesninger.</p>")
    expect_equal(s[["teaching_methods"]], paste0("Forelesninger.\n\n", h, "\n", ai))
    expect_equal(s[["assessment"]], "Skriftlig eksamen.")
    expect_equal(page("")[["teaching_methods"]], paste0(h, "\n", ai))   # no "Arbeidsformer" on the page
  }
})
