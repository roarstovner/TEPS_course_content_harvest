# R/section_heading_map.R
# Heading-to-section mapping table and matcher function for section extraction.

#' Heading pattern table
#'
#' Each row maps a pattern (substring) to a canonical section name, or to
#' ".drop" for headings whose text is not course content.
#' Patterns are matched case-insensitively against heading text.
#' Ordered by specificity (longer/more specific patterns first within each section)
#' so that the first match wins.
section_heading_patterns <- tibble::tribble(
  ~pattern,                                ~section,                 ~exact,
  # --- coursework_requirements ---
  # NB: placed BEFORE assessment on purpose. The matcher returns the first
  # substring match scanning top-to-bottom, so gate headings that also contain
  # "eksamen" (e.g. "Arbeidskrav - vilkår for å avlegge eksamen" (hiof),
  # "Vilkår for å gå opp til eksamen" (uis, uia)) must be tested before the
  # assessment "eksamen" pattern, otherwise they leak into assessment.
  "vilkår for å gå opp til eksamen",       "coursework_requirements", FALSE,
  "vilkår for å gå opp til eksamen/vurdering", "coursework_requirements", TRUE, # uis PDFs
  "vilkår for å avlegge eksamen",          "coursework_requirements", FALSE,
  "vilkår for å framstille seg til eksamen", "coursework_requirements", FALSE,
  "faglige krav for å kunne avlegge eksamen", "coursework_requirements", FALSE,
  "obligatorisk læringsaktivitet",         "coursework_requirements", FALSE,
  # the plural, before teaching_methods' "læringsaktiviteter" (hvl's
  # "Obligatoriske læringsaktivitetar", "Deltaking i obligatoriske
  # læringsaktivitetar"; 2026-12-01)
  "obligatoriske læringsaktivitet",        "coursework_requirements", FALSE,
  "obligatorisk undervisningsaktivitet",   "coursework_requirements", FALSE,
  "obligatoriske aktiviteter",             "coursework_requirements", FALSE,
  "obligatoriske aktivitetar",             "coursework_requirements", FALSE,  # usn nynorsk
  "compulsory activity",                   "coursework_requirements", TRUE,   # usn English pages
  "fravær fra obligatorisk aktivitet",     "coursework_requirements", FALSE,  # uio label
  "obligatorisk aktivitet",                "coursework_requirements", FALSE,
  "compulsory activity and compulsory attendance", "coursework_requirements", TRUE, # usn English pages
  "compulsory learning activities",        "coursework_requirements", FALSE,  # hvl English pages
  "compulsory assignments",                "coursework_requirements", TRUE,   # ntnu English pages
  "obligatoriske arbeidskrav",             "coursework_requirements", TRUE,   # uit label
  "participation/compulsory work",         "coursework_requirements", TRUE,   # usn English pages
  # fhs: the accordion of both, with "Arbeidskrav" and "Eksamen" (or only
  # "Vurderingsform: ...") inside; its gate sentences move alone
  "arbeidskrav og vurdering",              "assessment",             TRUE,
  "arbeidskrav",                           "coursework_requirements", FALSE,
  "studiekrav",                            "coursework_requirements", FALSE,
  "compulsory activities",                 "coursework_requirements", FALSE,
  "work requirements",                     "coursework_requirements", FALSE,
  "coursework requirements",               "coursework_requirements", FALSE,
  "course requirements",                   "coursework_requirements", TRUE,   # nmh English pages
  "examination requirements",              "coursework_requirements", TRUE,   # uia English pages ("Vilkår for å gå opp til eksamen")

  # --- .drop: exam logistics (before assessment, which "eksamen" would hit) ---
  # The codebook keeps assessment design and excludes exam logistics.
  # Most rows are exact (whole heading only), and exact matches win over
  # substrings, so "Eksamen og sensorordning" still maps to assessment.
  # inn, uit (whose `section_headings` take its exam language to assessment)
  "undervisnings- og eksamensspråk",       ".drop",                  TRUE,
  "language of instruction and examination", ".drop",               TRUE,
  "eksamensdato",                          ".drop",                  FALSE,
  "dato for eksamen",                      ".drop",                  TRUE,   # uit 2008-2011
  "dato for skoleeksamen",                 ".drop",                  TRUE,
  "date for examination",                  ".drop",                  TRUE,
  "mer om eksamen ved uio",                ".drop",                  TRUE,
  "meir om eksamen ved uio",               ".drop",                  TRUE,
  "more about examinations at uio",        ".drop",                  TRUE,
  "adgang til ny eller utsatt eksamen",    ".drop",                  TRUE,
  "resit an examination",                  ".drop",                  TRUE,
  "ny/utsatt eksamen",                     ".drop",                  TRUE,
  "ny/utsett eksamen",                     ".drop",                  TRUE,
  "ny og utsatt eksamen",                  ".drop",                  TRUE,
  "ny og utsett eksamen",                  ".drop",                  TRUE,
  "ny eller utsatt eksamen",               ".drop",                  TRUE,
  "vilkår for ny/utsatt eksamen",          ".drop",                  TRUE,
  "syk på eksamen / utsatt eksamen",       ".drop",                  TRUE,
  "kontinuasjonseksamen",                  ".drop",                  TRUE,
  "re-sit examination",                    ".drop",                  TRUE,   # uit English pages
  "dette bør du vite om eksamen",          ".drop",                  TRUE,
  "sensorordning",                         ".drop",                  TRUE,
  "sensurordning",                         ".drop",                  TRUE,   # uio
  "vurderingssemester",                    ".drop",                  TRUE,   # uib: exam timing
  # a table of contents ("innhold" would map it to course_content; hiof, uia)
  "innholdsfortegnelse",                   ".drop",                  TRUE,
  "innhaldsliste",                         ".drop",                  TRUE,   # uia nynorsk
  "innholdsliste",                         ".drop",                  TRUE,
  "table of contents",                     ".drop",                  TRUE,

  # --- assessment ---
  # Exam aids and exam language are assessment design. These headings stay
  # as a line of the section (`label` below).
  "hjelpemidler til eksamen",              "assessment",             FALSE,
  "hjelpemiddel til eksamen",              "assessment",             FALSE,
  "hjelpemidler ved eksamen",              "assessment",             FALSE,
  "hjelpemiddel ved eksamen",              "assessment",             FALSE,
  "hjelpemiddelliste ved eksamen",         "assessment",             TRUE,   # fjellhaug
  "hjelpemiddeliste ved eksamen",          "assessment",             TRUE,   # fjellhaug (sic)
  "tillatte hjelpemidler",                 "assessment",             FALSE,  # nla
  "tillatte hjelpemiddel",                 "assessment",             FALSE,
  "permitted aids under examination",      "assessment",             TRUE,   # nla English pages
  "hjelpemidler",                          "assessment",             TRUE,
  "hjelpemiddel",                          "assessment",             TRUE,
  "examination support material",          "assessment",             TRUE,   # uio
  "permitted support material",            "assessment",             TRUE,   # nhh English pages
  "grading scale",                         "assessment",             TRUE,   # nhh English pages
  "karakterskala",                         "assessment",             TRUE,   # uib, uio sub-heading
  # nmbu: the AI category of the course (K1-K4), which says what aids the
  # exam allows; the spec puts AI rules in assessment design
  "om bruk av ki",                         "assessment",             TRUE,
  # uis: the source-use and AI rules after the coursework (2026-11-29)
  # "Om KI:" and the nynorsk forms since 2026-12-15
  "kildehenvisning og ki",                 "assessment",             TRUE,
  "kjeldehenvising og ki",                 "assessment",             TRUE,
  "kjeldetilvising og ki",                 "assessment",             TRUE,
  "kjeldetilvisingar og ki",               "assessment",             TRUE,
  "om ki",                                 "assessment",             TRUE,
  "om ki:",                                "assessment",             TRUE,
  "exam",                                  "assessment",             TRUE,   # himolde English pages
  "eksamensspråk",                         "assessment",             TRUE,   # uio, nla
  "language of examination",               "assessment",             TRUE,
  "assessment language",                   "assessment",             TRUE,   # nla English pages
  "vurdering og eksamen",                  "assessment",             FALSE,
  "exam and assessment",                   "assessment",             TRUE,   # fjellhaug English pages
  "avsluttende vurdering",                 "assessment",             FALSE,
  "final assessment",                      "assessment",             TRUE,   # nla English pages
  "mer om vurdering",                      "assessment",             FALSE,
  "spesielle forhold knyttet til vurderingene", "assessment",          TRUE,   # fhs intro
  "vurderingsordning",                     "assessment",             FALSE,
  "vurderingsformer",                      "assessment",             FALSE,
  "forms of assessment",                   "assessment",             TRUE,   # usn English pages
  "vurderingsform",                        "assessment",             FALSE,
  "eksamen/vurdering",                     "assessment",             TRUE,   # uis PDFs
  "assessment/exam",                       "assessment",             TRUE,   # nih English pages
  "vurderingsuttrykk",                     "assessment",             TRUE,   # steiner
  "eksamensformer",                        "assessment",             FALSE,
  "vurdering",                             "assessment",             FALSE,
  "eksamen",                               "assessment",             FALSE,
  "assessment methods",                    "assessment",             FALSE,
  "form of assessment",                    "assessment",             FALSE,
  "examination",                           "assessment",             FALSE,
  "assessment",                            "assessment",             TRUE,
  "exam description",                      "assessment",             TRUE,   # nord English pages
  "further on evaluation",                 "assessment",             TRUE,   # ntnu English pages
  "sensurering",                           "assessment",             TRUE,   # uio: weighting

  # --- prerequisites ---
  # Whether prior knowledge is required or recommended: these headings stay
  # as a line of the section (`label` below); "Forkunnskaper", "Forkrav"
  # and "Prerequisites" only name it.
  "krav til forkunnskaper",                "prerequisites",          FALSE,
  "krav til forkunnskapar",                "prerequisites",          FALSE,
  "anbefalte forkunnskaper",               "prerequisites",          FALSE,
  "anbefalte forkunnskap",                 "prerequisites",          FALSE,  # -ar, fjellhaug's -åer
  "anbefalt forkunnskap",                  "prerequisites",          FALSE,
  "tilrådde forkunnskap",                  "prerequisites",          FALSE,
  "tilrådd forkunnskap",                   "prerequisites",          FALSE,
  "absolutte forkunnskap",                 "prerequisites",          FALSE,  # hiof
  "obligatoriske forkunnskap",             "prerequisites",          FALSE,  # uio, fjellhaug, uit
  "obligatorisk forkunnskap",              "prerequisites",          FALSE,  # uit
  "forutsatte forkunnskap",                "prerequisites",          FALSE,  # nmbu
  "forkunnskapskrav",                      "prerequisites",          FALSE,
  "forkunnskaper",                         "prerequisites",          FALSE,
  "forkunnskap",                           "prerequisites",          FALSE,
  "forkrav",                               "prerequisites",          FALSE,
  "progresjonskrav",                       "prerequisites",          FALSE,  # nla
  "progression requirements",              "prerequisites",          TRUE,   # nla English pages
  "required prerequisite knowledge",       "prerequisites",          FALSE,
  "recommended prerequisite knowledge",    "prerequisites",          FALSE,
  "required prerequisite",                 "prerequisites",          FALSE,  # nhh
  "recommended prerequisite",              "prerequisites",          FALSE,  # nhh, nord, nmbu, uit
  "obligatory prerequisite",               "prerequisites",          FALSE,  # uit
  "formal prerequisite knowledge",         "prerequisites",          TRUE,
  "recommended previous knowledge",        "prerequisites",          TRUE,
  "required previous knowledge",           "prerequisites",          TRUE,   # ntnu English pages
  "recommended knowledge",                 "prerequisites",          TRUE,   # himolde English pages
  # hvl English pages: their "Krav til forkunnskapar". Exact, since elsewhere
  # "entry requirements" can be admission text.
  "entry requirements",                    "prerequisites",          TRUE,
  "prerequisites",                         "prerequisites",          FALSE,
  "prerequisite",                          "prerequisites",          TRUE,   # nih English pages ("Forkrav")

  # --- .drop: headings that end a section but carry no course content ---
  # Text under them is discarded by .clean_sections(). Admission and
  # study-right headings: the codebook excludes admission text from
  # prerequisites. Placed after prerequisites so a mixed heading such as
  # "Opptakskrav og forkunnskaper" stays prerequisites.
  "opptakskrav",                           ".drop",                  FALSE,
  "opptak til emnet",                      ".drop",                  FALSE,
  "admission to the course",               ".drop",                  FALSE,
  "admission requirement if given as a free-standing course", ".drop", TRUE, # uia English pages (uia: .admission)
  "hvem kan ta dette emnet",               ".drop",                  FALSE,
  "krav til studierett",                   ".drop",                  FALSE,
  # Programme list in the page footer (usn, hivolda).
  "emnet inngår i følgende studier",       ".drop",                  FALSE,
  "course is part of these studies",       ".drop",                  TRUE,   # usn English pages
  "emnet inngår i følgande studieprogram", ".drop",                  FALSE,
  # Admin blocks (uis, usn): evaluation, staff, who may take the
  # course, overlapping courses, approval stamp, change log.
  "emneevaluering",                        ".drop",                  TRUE,
  "fagperson(er)",                         ".drop",                  TRUE,
  "fagpersoner",                           ".drop",                  TRUE,
  "fagpersonar",                           ".drop",                  TRUE,
  "åpent for",                             ".drop",                  TRUE,
  "åpen for",                              ".drop",                  TRUE,
  "ope for",                               ".drop",                  TRUE,
  "overlapping",                           ".drop",                  TRUE,
  "overlapping med andre emner",           ".drop",                  TRUE,   # nhh
  "credit reduction due to overlap",       ".drop",                  TRUE,   # nhh English pages
  "reduction of credits",                  ".drop",                  TRUE,   # himolde English pages
  "fakta",                                 ".drop",                  TRUE,
  "kontakt",                               ".drop",                  TRUE,
  "ansvarlig enhet",                       ".drop",                  TRUE,   # ntnu, uit: the unit
  "responsible unit",                      ".drop",                  TRUE,
  "department with academic responsibility", ".drop",                TRUE,   # ntnu English pages
  # usn approval stamp and change log
  "godkjent emneplan",                     ".drop",                  TRUE,
  "approved course plan",                  ".drop",                  TRUE,   # usn English pages
  "endringsbeskrivelse",                   ".drop",                  TRUE,
  "change description",                    ".drop",                  TRUE,   # usn English pages
  "utgifter i emnet",                      ".drop",                  TRUE,   # usn
  "undervisningssted",                     ".drop",                  TRUE,   # uio labels
  "eventuelle utgifter i forbindelse med undervisning", ".drop",    TRUE,
  "arbeidsmengd",                          ".drop",                  TRUE,   # uis workload boilerplate
  "arbeidsmengde",                         ".drop",                  TRUE,

  # --- learning_outcomes ---
  "læringsutbytte",                        "learning_outcomes",      FALSE,
  "læringsmål",                            "learning_outcomes",      FALSE,
  "lærer du",                              "learning_outcomes",      FALSE,
  # læringsutbytte sub-headings (knowledge/skills/general competence) — these
  # appear as their own heading nodes at some institutions (e.g. inn's
  # div.label), so map them to learning_outcomes rather than dropping them.
  # NB: ordered AFTER prerequisites so "forkunnskap" still wins over "kunnskap".
  "generell kompetanse",                   "learning_outcomes",      FALSE,
  "kunnskaper",                            "learning_outcomes",      FALSE,
  "kunnskapar",                            "learning_outcomes",      FALSE,
  "kunnskap",                              "learning_outcomes",      FALSE,
  "ferdigheter",                           "learning_outcomes",      FALSE,
  "ferdigheiter",                          "learning_outcomes",      FALSE,
  "ferdighetsmål",                         "learning_outcomes",      FALSE,  # inn
  "ferdigheitsmål",                        "learning_outcomes",      FALSE,
  "learning outcomes",                     "learning_outcomes",      FALSE,
  "learning outcome",                      "learning_outcomes",      FALSE,
  "objectives of the course",              "learning_outcomes",      TRUE,
  "objective of the course",               "learning_outcomes",      TRUE,   # uit 2008-2011
  "learning objectives",                   "learning_outcomes",      TRUE,   # nmh English pages
  "mål",                                   "learning_outcomes",      TRUE,
  # English sub-headings (inn English plans). Exact, so "Prerequisite
  # knowledge" and the like are not caught.
  "knowledge",                             "learning_outcomes",      TRUE,
  "skills",                                "learning_outcomes",      TRUE,
  "general competence",                    "learning_outcomes",      FALSE,

  # --- teaching_methods ---
  "arbeids- og undervisningsformer",       "teaching_methods",       FALSE,
  "undervisnings- og arbeidsformer",       "teaching_methods",       FALSE,
  "undervisnings- og læringsformer",       "teaching_methods",       FALSE,
  "læringsformer og aktiviteter",          "teaching_methods",       FALSE,
  "læringsaktiviteter og undervisningsmetoder", "teaching_methods",  FALSE,
  "læringsaktivitetar og undervisingsmetodar", "teaching_methods",   FALSE,  # nord nynorsk
  "undervisningsformer",                   "teaching_methods",       FALSE,
  "forms of teaching and learning",        "teaching_methods",       TRUE,   # himolde English pages
  "organisering",                          "teaching_methods",       TRUE,   # nmh
  "undervisningsform",                     "teaching_methods",       TRUE,   # uit 2008-2011
  "undervisningsopplegg",                  "teaching_methods",       FALSE,
  "læringsaktiviteter",                    "teaching_methods",       FALSE,
  # usn nynorsk; exact, so that only the bare heading is teaching
  "læringsaktivitetar",                    "teaching_methods",       TRUE,
  "læringsformer",                         "teaching_methods",       FALSE,
  "undervisingsformer",                    "teaching_methods",       FALSE,
  # uib's ph.d. courses: the field after "Kursinnhold" holds the organisation
  # and teaching (seminars, lectures, hours), at times a description of the
  # content; the pages have no other teaching heading (2026-12-01)
  "utfyllende kursomtale",                 "teaching_methods",       TRUE,
  # Whole phrases too, so <p> sub-headings (exact match only) are caught (mf).
  "arbeidsform og organisering",           "teaching_methods",       FALSE,
  "arbeidsformer",                         "teaching_methods",       TRUE,   # uis PDFs
  "arbeidsform",                           "teaching_methods",       FALSE,
  "method of work",                        "teaching_methods",       TRUE,   # uis English pages
  "arbeidsmåter",                          "teaching_methods",       FALSE,
  "arbeidsmåtar",                          "teaching_methods",       FALSE,
  "praktisk organisering",                 "teaching_methods",       FALSE,
  # uis: AI as study support, after "Arbeidsformer", also when the block ends
  # in a sentence on assessed work (2026-12-15); stays as a line (`label`)
  "bruk av ki som studiestøtte i studiearbeidet", "teaching_methods", TRUE,
  "using ai to support learning and study activities", "teaching_methods", TRUE,
  # uia: what students do with the subject during placement. Practicum is a
  # teaching method in the codebook, so praksis stays there; the text under
  # these headings is also the overlay section practice (`practice` below).
  "faget i praksis",                       "teaching_methods",       FALSE,
  "praksis",                               "teaching_methods",       TRUE,
  "supervised professional training",      "teaching_methods",       TRUE,   # usn English pages
  "practice",                              "teaching_methods",       TRUE,   # nla English pages
  "gjennomføring av praksis",              "teaching_methods",       TRUE,
  # vid: whether the course has practicum and how much ("Ja", "240 timer");
  # labels, so a bare yes or no goes and an amount stays with its heading
  "praksisstudier",                        "teaching_methods",       TRUE,
  "omfang av praksisstudier",              "teaching_methods",       TRUE,
  "undervisningstider",                    "teaching_methods",       TRUE,   # nmbu
  "læringsstøtte",                         "teaching_methods",       TRUE,
  "undervisning",                          "teaching_methods",       TRUE,
  "teaching",                              "teaching_methods",       TRUE,
  "teaching and working methods",          "teaching_methods",       FALSE,
  "teaching and learning activities",      "teaching_methods",       FALSE,
  "teaching and learning methods",         "teaching_methods",       TRUE,   # nla English pages
  "teaching methods",                      "teaching_methods",       FALSE,
  "teaching and organization",             "teaching_methods",       FALSE,
  "learning activities",                   "teaching_methods",       TRUE,   # nord English pages
  "learning methods and activities",       "teaching_methods",       TRUE,   # ntnu English pages
  # uit: teaching and language, then an h3 "Pensum" (reading_list)
  "undervisning og pensum",                "teaching_methods",       TRUE,

  # --- reading_list ---
  "pensumlitteratur",                      "reading_list",           FALSE,
  "pensum",                                "reading_list",           FALSE,
  # nla English pages: their "Pensum" (a reading list, not course content)
  "syllabus",                              "reading_list",           TRUE,
  "kursmateriell",                         "reading_list",           FALSE,
  "lesestoff",                             "reading_list",           FALSE,
  "læremidler",                            "reading_list",           FALSE,
  "litteratur",                            "reading_list",           FALSE,
  "reading list",                          "reading_list",           FALSE,
  "recommended reading",                   "reading_list",           FALSE,  # uit 2008-2011
  "course materials",                      "reading_list",           TRUE,   # ntnu English pages
  "literature",                            "reading_list",           TRUE,   # nhh English pages
  "core literature",                       "reading_list",           TRUE,   # nih English pages

  # --- course_content ---
  "mål og innhold",                        "course_content",         FALSE,
  "emnets innhold",                        "course_content",         FALSE,
  "innhald og oppbygging",                 "course_content",         FALSE,
  "beskrivelse av emnet",                  "course_content",         FALSE,
  "detaljert emnebeskrivelse",             "course_content",         FALSE,  # usn, under "Annet"
  "emnebeskrivelse",                       "course_content",         FALSE,
  "kort om emnet",                         "course_content",         FALSE,
  "omtale av emnet",                       "course_content",         FALSE,  # nord nynorsk
  "om dette emnet",                        "course_content",         FALSE,
  "om studiet",                            "course_content",         FALSE,
  "faginnhold",                            "course_content",         FALSE,
  "innhold",                               "course_content",         FALSE,
  "innhald",                               "course_content",         FALSE,
  "innledning",                            "course_content",         FALSE,
  "innleiing",                             "course_content",         FALSE,
  "introduksjon",                          "course_content",         TRUE,
  "introduction",                          "course_content",         TRUE,   # nla English pages
  "om emnet",                              "course_content",         TRUE,   # uit
  "utfyllende informasjon om emnet",       "course_content",         TRUE,   # fhs: topics, organisation
  "utfyllende semesteromtale",             "course_content",         TRUE,   # uib (KMD): the semester's module and theme
  "hovedtemaer",                           "course_content",         TRUE,   # vid: list of topics
  "about the course",                      "course_content",         TRUE,
  "course content",                        "course_content",         FALSE,
  "topics",                                "course_content",         TRUE,   # nhh English pages
  "course description",                    "course_content",         TRUE,   # nord English pages
  "content",                               "course_content",         FALSE
)

# Headings that name one part of their section (exam aids, exam language, rules
# for absence, the grading scale, the AI category or guidance, whether prior
# knowledge is required or recommended) stay as a line of it (sectionize()),
# since the text under them ("Ingen", "Alle", "Norsk.", "A-F", "K3", "Liste
# A", "Calculator", "Engelsk 1, 2, 3 og 4") says nothing without them.
# "Grading scale", "Vurderingsuttrykk", "Permitted support material" and
# fjellhaug's aid lists since 2026-11-26, and the prerequisite headings (the
# coding of the plans asked whether a prerequisite is required or
# recommended).
section_heading_patterns$label <- section_heading_patterns$pattern %in% c(
  "hjelpemidler til eksamen", "hjelpemiddel til eksamen", "hjelpemidler ved eksamen",
  "hjelpemiddel ved eksamen", "tillatte hjelpemidler", "tillatte hjelpemiddel",
  "hjelpemidler", "hjelpemiddel", "examination support material", "eksamensspråk",
  "language of examination", "permitted aids under examination", "assessment language",
  "undervisnings- og eksamensspråk", "language of instruction and examination",
  "fravær fra obligatorisk aktivitet", "praksisstudier", "omfang av praksisstudier",
  "karakterskala", "om bruk av ki", "kildehenvisning og ki", "grading scale", "vurderingsuttrykk",
  "kjeldehenvising og ki", "kjeldetilvising og ki", "kjeldetilvisingar og ki", "om ki", "om ki:",
  "bruk av ki som studiestøtte i studiearbeidet", "using ai to support learning and study activities",
  "permitted support material", "hjelpemiddelliste ved eksamen", "hjelpemiddeliste ved eksamen",
  "krav til forkunnskaper", "krav til forkunnskapar", "anbefalte forkunnskaper", "anbefalte forkunnskap",
  "anbefalt forkunnskap", "tilrådde forkunnskap", "tilrådd forkunnskap", "absolutte forkunnskap",
  "obligatoriske forkunnskap", "obligatorisk forkunnskap", "forutsatte forkunnskap", "forkunnskapskrav",
  "required prerequisite knowledge", "recommended prerequisite knowledge", "required prerequisite",
  "recommended prerequisite", "obligatory prerequisite", "formal prerequisite knowledge",
  "recommended previous knowledge", "required previous knowledge", "recommended knowledge",
  "entry requirements")

# Practice headings: the whole heading (minus a closing colon) is one of
# these. The text under them stays in their section and is also the overlay
# section `practice` (sectionize()). Not the labels "Praksisstudier" and
# "Omfang av praksisstudier" (vid: "Ja", "240 timer"), nor a heading that
# only contains the word.
section_heading_patterns$practice <- section_heading_patterns$pattern %in% c(
  "faget i praksis", "praksis", "gjennomføring av praksis", "practice",
  "supervised professional training")

# A lettered or numbered component of a course ("D: Støtteemner", "D.
# Praksis", "II. Bruksinstrument"; nmh): an unmapped heading of this form is a
# sub-heading of the open section (.html_blocks()), and the practice tests
# read the heading after it.
.component_prefix <- "^(?:[A-H]|[IVX]{1,4})[.:]\\s+(?=\\p{L})"

.is_practice_heading <- function(heading) {
  h <- sub("[:：]\\s*$", "", tolower(stringr::str_squish(heading)))
  h <- sub(.component_prefix, "", h, perl = TRUE, ignore.case = TRUE)
  h %in% section_heading_patterns$pattern[section_heading_patterns$practice]
}


#' Match a heading text to a canonical section name
#'
#' Performs case-insensitive substring matching against the pattern table.
#' Returns the section name for the first matching pattern, or NA if no match.
#'
#' @param heading Character string — the heading text to match.
#' @param word_start If TRUE, a substring pattern must start at a word
#'   boundary, so "elevkunnskap" does not match "kunnskap" (the heading
#'   counts of pages read as text, partition_headings()).
#' @return Character string — canonical section name, or NA_character_.
match_heading_to_section <- function(heading, word_start = FALSE) {
  section_heading_patterns$section[heading_pattern(heading, word_start)]
}

# Whether a heading (with or without a closing colon) is a `label` heading;
# heading_pattern() only for a heading that holds a label pattern.
.is_label_heading <- function(heading) {
  h <- sub("[:：]\\s*$", "", tolower(trimws(heading)))
  lab <- section_heading_patterns$pattern[section_heading_patterns$label]
  any(stringr::str_detect(h, stringr::fixed(lab))) &&
    isTRUE(section_heading_patterns$label[heading_pattern(h)])
}

#' The row of section_heading_patterns a heading matches
#'
#' An exact match first, then the first substring pattern in table order;
#' NA when none matches. Used by match_heading_to_section() and to count how
#' often each pattern is used (target `heading_use`).
#'
#' @inheritParams match_heading_to_section
#' @return Integer row index, or NA_integer_.
heading_pattern <- function(heading, word_start = FALSE) {
  if (is.na(heading) || !nzchar(trimws(heading))) return(NA_integer_)
  heading_lower <- tolower(trimws(heading))

  eq <- which(section_heading_patterns$pattern == heading_lower)
  if (length(eq)) return(eq[1])

  # Denylist: language/expression metadata fields whose text collides with a
  # real pattern (e.g. "Undervisnings- og eksamensspråk" contains "eksamen")
  # but which are NOT the section (nla json; inn's "Language of
  # instruction and examination" would hit "examination"). A bare
  # "Eksamensspråk" is the exact .drop row above.
  if (grepl("eksamensspråk|vurderingsspråk|language of instruction", heading_lower)) {
    return(NA_integer_)
  }

  exact <- section_heading_patterns$exact %||% rep(FALSE, nrow(section_heading_patterns))
  for (i in seq_len(nrow(section_heading_patterns))) {
    if (isTRUE(exact[i])) next
    pattern <- section_heading_patterns$pattern[i]
    hit <- if (word_start) {
      grepl(paste0("(?<!\\p{L})\\Q", pattern, "\\E"), heading_lower, perl = TRUE)
    } else {
      grepl(pattern, heading_lower, fixed = TRUE)
    }
    if (hit) return(i)
  }
  NA_integer_
}
