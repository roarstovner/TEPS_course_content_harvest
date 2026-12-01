# R/anonymize.R

#' Anonymize course text
#'
#' Removes PII (names, emails, phone numbers), administrative dates and years,
#' semester labels (a season with its year) and institution-specific
#' boilerplate. A season alone ("Undervisningssemester: Høst") is plan text
#' and stays (.drop_semester_values()). Preserves case and paragraph structure.
#' Used on extracted_text (-> course_plan) and on section text (plan_sections).
#' The institution step runs per text; the generic step (.anon_generic()) runs
#' once per institution on all its texts, so its regexes compile once, not
#' once per text (2026-11-02: page_text and the sections 1.5-3.5x faster, the
#' output identical).
#'
#' @param institution Character vector of institution short names.
#' @param text Character vector of raw text (extracted_text or a section).
#' @param .progress Ignored; kept so that existing calls work.
#' @return Character vector of anonymized text. NA input -> NA output.
anonymize_text <- function(institution, text, .progress = FALSE) {
  stopifnot(length(institution) == length(text))
  out <- rep(NA_character_, length(text))
  keep <- !is.na(text) & nzchar(text)
  for (inst in unique(institution[keep])) {
    i <- which(keep & institution %in% inst)
    txt <- vapply(text[i], \(x) .anon_institution(inst, x), "", USE.NAMES = FALSE)
    out[i] <- .anon_generic(txt)
  }
  out[is.na(out) | !nzchar(trimws(out))] <- NA_character_
  out
}


# --- Institution-specific anonymization ---

.anon_institution <- function(inst, txt) {
  switch(inst,
    ntnu    = .anon_ntnu(txt),
    uit     = .anon_uit(txt),
    uia     = .anon_uia(txt),
    hiof    = .anon_hiof(txt),
    hivolda = .anon_hivolda(txt),
    inn     = .anon_inn(txt),
    mf      = .anon_mf(txt),
    oslomet = .anon_oslomet(txt),
    steiner = .anon_steiner(txt),
    uis     = .anon_uis(txt),
    usn     = .anon_usn(txt),
    uib     = .anon_uib(txt),
    nmbu    = .anon_nmbu(txt),
    uio     = .anon_uio(txt),
    hvl     = .anon_hvl(txt),
    nmh     = .anon_label_year(txt, "Startkull"),
    fhs     = .anon_label_year(txt, "Studieår"),
    khio    = .anon_khio(txt),
    aho     = .anon_aho(txt),
    ldh     = .anon_ldh(txt),
    txt
  )
}

# AHO names staff in English prose (2026-11-21, pilot audit): "The course
# will be led by <name>, a game-designer ..." goes whole; a research project
# "led by <name> and <name> and is ..." loses the names; "Supervised by
# Professor <name> and OICL's PhD candidates" keeps the rest. A semester
# opening a sentence goes, the next word capitalised: "In 2023 the course
# will focus on games" -> "The course will focus on games", "In the fall of
# 2024, Re-Store: ..." -> "Re-Store: ...". "In the early months of 2025,
# fires raged across Los Angeles" is content and stays.
.anon_aho <- function(txt) {
  txt |>
    stringr::str_remove_all(paste0("(?<=^|\\n|[.!?][ \\t])[ \\t]*The (?:course|studio|seminar|workshop) (?:will be|is) ",
                                   "led by ", .names_regex, "[^.\\n]*\\.[ \\t]*")) |>
    stringr::str_remove_all(paste0("[ \\t]+led by[ \\t]+", .names_regex)) |>
    stringr::str_replace_all(paste0("((?i:supervised|taught) by)[ \\t]+", .names_regex, "[ \\t]+and(?=[ \\t])"), "\\1") |>
    stringr::str_replace_all(paste0("(?<=^|\\n|[.!?][ \\t])In (?:the (?:fall|spring|autumn) of |)20\\d{2},?[ \\t]+",
                                    "(?=(?:the (?:course|studio|seminar|workshop)\\b|\\p{Lu}))(\\p{L})"),
                             \(m) toupper(stringr::str_sub(m, -1L))) |>
    # The date closing an entry of a PhD course's activity list, after a
    # comma (2026-11-23): "Presentation of Research Design (final
    # presentation), May 7 2026", "Chairing ... one session of the AHO
    # Colloquium, 6 November."; the activity and the full stop stay. A
    # session's date goes without a year, as after a session label. Only a
    # line opened by one of these activity words, so a reference ending in a
    # date ("Dezeen, 7 May 2021") stays.
    stringr::str_replace_all(paste0("(?m)^((?:Presentation|Preparation|Submission|Chairing)\\b[^\\n]*?),[ \\t]*(?:",
                                    .month_regex, "[ \\t]+\\d{1,2}(?:st|nd|rd|th)?|\\d{1,2}(?:st|nd|rd|th)?\\.?[ \\t]+",
                                    .month_regex, ")(?![\\p{L}\\d])(?:,?[ \\t]+20\\d{2}\\b)?(?=[ \\t]*\\.?[ \\t]*$)"), "\\1")
}

# The cohort a course page belongs to ("Gjelder BIS24", the bachelor in
# nursing's cohort pages): one course's plan would differ per cohort by its
# label alone, so the line goes (2026-11-21).
.anon_ldh <- function(txt) {
  stringr::str_remove_all(txt, "(?m)^[ \\t]*Gjelder[ \\t]+\\p{Lu}{2,6}\\d{2}[ \\t]*(?:\\n|$)")
}

# A facts-box label on its own line with only a year on the next: the
# cohort ("Startkull\n\n2022", nmh) or the year of the programme plan
# ("Studieår\n2020", fhs) is an administrative year; label and year go
# (user decision 2026-11-14). A year in running text stays.
.anon_label_year <- function(txt, label) {
  stringr::str_remove_all(txt, paste0("(?m)^[ \\t]*", label, "[ \\t]*\\n\\s*(?:19|20)\\d{2}[ \\t]*(?:\\n|$)"))
}

# The programme version after each programme the course belongs to
# ("Inngår i studieprogram\nBachelorstudium i billedkunst (2022)"): the
# year goes, the programme stays (user decision 2026-11-14)
.anon_khio <- function(txt) {
  stringr::str_replace_all(txt, "(?m)^Inngår i studieprogram(?:\\s*\\n[^\\n]*\\((?:19|20)\\d{2}\\)[ \\t]*)+",
                           \(m) stringr::str_remove_all(m, "[ \\t]*\\((?:19|20)\\d{2}\\)(?=[ \\t]*(?:\\n|$))"))
}

.anon_ntnu <- function(txt) {
  txt |>
    # The contact block (course coordinator, teachers) up to "Ansvarlig
    # enhet" or the exam tab; the unit stays. The timetable tab is not read.
    # The English page (`english_page`): "Contact information", "Department
    # with academic responsibility", "Examination".
    stringr::str_remove(paste0("(?ms)^(?:Kontaktinformasjon|Contact information)\\n.*?(?=^(?:Ansvarlig enhet|",
                               "Department with academic responsibility|Eksamen|Examination)$|\\z)")) |>
    # Strip header boilerplate
    stringr::str_remove_all("course-details-portlet\\s*") |>
    stringr::str_remove_all("Undervisningsstart[^\n]+") |>
    stringr::str_remove_all("(?m)^Course start\\b[^\n]*") |>
    # Strip LMS links and misc
    stringr::str_remove_all("Blackboard\\s*-\\s*\\S+") |>
    # "Andre sider om emnet" and its link label ("Faglærers emneside")
    stringr::str_remove_all(paste0("(?:Andre sider om emnet|Other pages about the course)\\s*",
                                   "(?:(?:Faglærers emneside|Lecturers page)[ \\t]*(?:\\n|$))?")) |>
    # when a course given every other year is given next: the clause goes
    # whole, not only its date ("Emnet gis annethvert år, neste gang høsten 2018.")
    stringr::str_remove_all(paste0(",[ \\t]*neste gang[ \\t]+", .season_regex, "[ \\t]+\\d{4}(?=\\.)"))
}

# HTML written out as text in a plan's fields (uit, uis reading-list notes:
# "<p>Kapittel 3</p>", "Kap. 6,7, 9 &amp; 10"): the tags go, a line break
# stays one, and the entities are decoded. Not "<http://...>" links.
.literal_markup <- function(txt) {
  txt |>
    stringr::str_replace_all("(?i)<br\\s*/?>|</(?:p|div)>", "\n") |>
    stringr::str_remove_all("(?i)<(?:p|div|span|strong|em|b|i|u)\\b[^<>\n]*>|</(?:span|strong|em|b|i|u)>") |>
    stringr::str_replace_all(c("&nbsp;" = " ", "&aring;" = "å", "&oslash;" = "ø", "&aelig;" = "æ",
                               "&Aring;" = "Å", "&Oslash;" = "Ø", "&AElig;" = "Æ", "&lt;" = "<",
                               "&gt;" = ">", "&quot;" = "\"", "&amp;" = "&"))
}

.anon_uit <- function(txt) {
  txt |>
    .literal_markup() |>
    # a plan component that failed to render: post_fn cuts the fulltext there,
    # but sections read past it (1,013 sections on 2026-10-05)
    stringr::str_remove_all("Error rendering component\\s*") |>
    stringr::str_remove_all("Se timeplan\\s*") |>
    # An exam part's date with its label ("Innlevering: 15.05.2023 14:00",
    # "Dato: 02.12.2024 –06.12.2024", "Utlevering:"); some semesters have
    # none, and the table cell is then empty
    stringr::str_remove_all(paste0("(?:Innlevering|Utlevering|Dato):[ \\t]*\\d{1,2}\\.(?:\\d{1,2}\\.\\d{4}|[ \\t]*\\p{L}+)",
                                   "(?:[ \\t]*[-–][ \\t]*\\d{1,2}\\.\\d{1,2}\\.\\d{4})?(?:[ \\t]+\\d{1,2}:\\d{2})? *")) |>
    # the dates of a course's sessions ("Samling 1: Markedsstrategi - 28-30.
    # nov. 2007", "Samling 2: ... 30. jan. - 1. feb 2008"); an application
    # deadline ("Søknadsfrist\n15. mai 2019") goes in .deadline_date_regex
    stringr::str_replace_all(paste0("(Samling \\d+:[^:\\n]{0,60}?)[ \\t]*(?:-[ \\t]*)?\\d{1,2}(?:[ \\t]*[-–][ \\t]*\\d{1,2})?\\.?[ \\t]*",
                                    "\\p{L}+\\.?(?:[ \\t]*[-–][ \\t]*\\d{1,2}\\.?[ \\t]*\\p{L}+\\.?)?[ \\t]*\\d{4}"), "\\1") |>
    # Strip "Kontaktperson:" + name line
    stringr::str_remove_all("(?m)^Kontaktperson:?\\s*\\n[^\\n]*") |>
    # Strip "Foreleser:" + name line
    stringr::str_remove_all("(?m)^Foreleser:?\\s*\\n[^\\n]*") |>
    # 2009 plans close with the administrator's signature ("<name> (sign)"
    # over "kontorsjef" or "head of departmental administration"; on one line
    # in the flattened ones)
    stringr::str_remove_all(paste0("(?:\\p{Lu}[\\p{L}.'-]*[ \\t]+){0,4}\\(sign\\)\\s*",
                                   "(?:kontorsjef|head of departmental administration)?")) |>
    # 2008-2011 layout: the closing timetable block ("Undervisning Høst 2010",
    # English "Lectures Autumn 2008" + teachers glued to their roles, rooms,
    # first lectures), up to the closing unit line, which stays
    stringr::str_remove(paste0("(?s)(?:^|\\n)(?:Undervisning|Lectures|Teaching) ",
                               "(?:Høst|Vår|Haust|Autumn|Spring|Fall) \\d{4}.*?",
                               "(?=\\n+(?:Ansvarlig enhet|Responsible unit)\\b|$)"))
}

.anon_hvl <- function(txt) {
  txt |>
    # a campus label with a name: the contact for exam aids
    stringr::str_remove_all(paste0("(?m)^(?:Bergen|Stord|Haugesund|Sogndal|Førde)[ \\t]*:[ \\t]*",
                                   .name_regex, "[ \\t]*(?:\\n|$)")) |>
    # "Emnet tilbys ikke studieåret 2025/2026.", "Emnet vert ikkje tilbydd
    # 2025/2026.", "The module is not offered in the academic year
    # 2024/2025.": without the year it would read "not offered"
    stringr::str_remove_all(paste0("(?m)^(?:Emnet (?:tilbys ikke|vert ikkje tilbydd) (?:studieåret )?|",
                                   "The (?:module|course) is not offered in the academic year )",
                                   "\\d{4}/\\d{4}\\.?[ \\t]*(?:\\n|$)")) |>
    # the same in the semester field: "Undervisningssemester: Vår. Emnet har
    # ikke undervisning våren 2025."
    stringr::str_remove_all(paste0("[ \\t]*Emnet har (?:ikke|ikkje) undervisning (?i:", .season_regex,
                                   ")[ \\t]*\\d{4}\\.?"))
}

.anon_uia <- function(txt) {
  txt |>
    # Remove breadcrumb
    stringr::str_remove("Forside\\s*>\\s*Studier\\s*>\\s*Emner\\s*>\\s*\\d{4}\\s*>\\s*(?:Høst|Vår|Haust)\\s+\\d{4}\\s*>\\s*") |>
    # Remove "(Høst/Vår/Haust YYYY)" from title
    stringr::str_remove_all("\\((Høst|Vår|Haust)\\s+\\d{4}\\)") |>
    # the dates a course is offered ("offered 17 - 21 March, 2025")
    stringr::str_remove_all("[ \\t]*\\d{1,2}[ \\t]*[-–][ \\t]*\\d{1,2}\\.?[ \\t]+\\p{L}+,?[ \\t]*20\\d{2}") |>
    # "Emneansvarlig(e):" and the name lines under it, up to the next
    # "Label:" line (Undervisningssemester:) or, on a page without one after
    # it, the table of contents ("Innholdsfortegnelse", 2020-2025: the plan
    # would go with the names); several names are common
    stringr::str_remove_all(paste0("(?m)^Emneansvarlige?:[ \\t]*\\n(?:(?![\\p{Lu}][\\p{L} ()-]*:[ \\t]*$|",
                                   "Innholdsfortegnelse[ \\t]*$)[^\\n]*\\n)*"))
}

.anon_hiof <- function(txt) {
  txt |>
    stringr::str_remove_all("(?:Sist hentet fra|Last updated from) FS[^\n]*") |>
    # a semester glued to a university's name ("ved Hebei Geo Universityvåren 2019")
    stringr::str_remove_all("(?<=Universit(?:y|et))(?:våren|høsten|spring|autumn)[ \\t]*\\d{4}") |>
    # "Litteraturlista er sist oppdatert ...", "Litteraturliste sist oppdatert":
    # the stamp's sentence, with its date ("29.06.10.", "15.juni 2011.", "3.
    # Desember 2015."), up to a full stop before a capital or the line's end,
    # and a disclaimer after it ("Det tas forbehold om endringer før
    # studiestart.", "Det kan komme endringer før semesterstart.", "Vil bli
    # oppdatert før semesterstart."); not the
    # sentence after them ("Kompendium for emnet selges ...")
    stringr::str_remove_all(paste0("(?m)^[ \\t]*Litteratur\\w*(?: er)? sist oppdater",
                                   "(?:\\.(?=[ \\t]*", .month_regex, ")|[^.\n]|\\.(?![ \\t]+\\p{Lu}|[ \\t]*(?:\\n|$)))*\\.?",
                                   "(?:[ \\t]*(?:(?:Det (?:tas|kan (?:forekomme|komme))|Med|Forbehold)\\b[^\n]*?endring|Kan endres|Vil bli oppdatert)",
                                   "(?:[^.\n]|\\.(?=[ \\t]*\\p{Ll}))*\\.?)?[ \\t]*")) |>
    # Strip "Emneansvarlig(e):" ("Course Leader:" on an English page) + name
    # lines until next "Heading:" line
    stringr::str_remove("(?m)^(?:Emneansvarlige?|Course [Ll]eaders?):\\s*\\n(?:(?![A-ZÆØÅ][\\w ]+:)[^\\n]*\\n?)*") |>
    # "Foreleser studieåret 2018-2019: <name> (<e-mail>)", "Lecturer spring
    # 2016: <names>", "Foreleser høst 2017:", "Foreleser:", the names on the
    # line or on the lines under it; before the generic rule takes the
    # semester and leaves "Lecturer: <name>". Only a semester or year before
    # the colon, so a sentence ("Forelesere fra praksis underviser i: ...")
    # stays.
    stringr::str_remove_all(paste0("(?m)^(?:Forelesere?|Lecturers?)(?:[ \\t,/-]+(?:studieåret|(?i:", .season_regex,
                                   "|fall)|\\d{4}(?:[-/]\\d{2,4})?|og|and))*[ \\t]*:[ \\t]*",
                                   "(?:\\p{Lu}[^\\n]*|(?:\\n[ \\t]*", .name_regex, "[^\\n]*)+)"))
}

.anon_inn <- function(txt) {
  # Filter placeholder/error pages as NA
  if (grepl("Emnesøket gjelder kun fra", txt, fixed = TRUE)) return(NA_character_)

  txt |>
    # the notice that the page shows the latest version; whether that version
    # is later than the offering's is read from the page (`page_term`)
    stringr::str_remove(paste0("(?m)^Statusmelding\\nEmnebeskrivelsen for valgt semester er ikke publisert enda\\.",
                               "[^\\n]*\\n")) |>
    # the banner over a plan published in English only ("Kun tilgjengelig på
    # engelsk", or with the language left out); the page holds the whole plan
    stringr::str_remove("(?m)^Statusmelding\\nKun tilgjengelig på[^\\n]*\\n") |>
    # a PHP error banner over the plan ("Feilmelding\nNotice: Undefined index:
    # Norwegian Nynorsk i eac_cd_get_cd() (linje 127 av /var/www/...)")
    stringr::str_remove_all("(?m)^Feilmelding[ \\t]*\\n(?:(?:Notice|Warning|Deprecated|Error): [^\\n]*(?:\\n|$))+") |>
    stringr::str_remove_all("(?m)^\\d{4}\\s+(?:Høst|Vår|Autumn|Spring)(?:,\\s*\\d{4}\\s+(?:Høst|Vår|Autumn|Spring))*\\s*$") |>
    # a compact ddmmyy date in the credit-overlap table's "Dato" column, after
    # the credits ("...spesialpedagogikk\t15\t150925"); the tab stays
    stringr::str_remove_all(paste0("(?<=\\t\\d{1,2}(?:[.,]\\d{1,2})?\\t)(?:0[1-9]|[12]\\d|3[01])(?:0[1-9]|1[0-2])\\d{2}",
                                   "(?=[ \\t]*(?:\\t|\\n|$))"))
}

.anon_oslomet <- function(txt) {
  if (grepl("Siden du leter etter finnes ikke", txt, fixed = TRUE)) return(NA_character_)

  txt |>
    # and so is a run of them before a space ("Klasseledelse -;;;; Klasseledelse
    # og fag", "1);;; Kropp og læring")
    stringr::str_remove_all(";{2,}(?=[ \\t])") |>
    # A ";" not followed by a space is a 2021-2022 rendering artifact for a
    # space or line break ("En;viktig del;av", "frister.;Det", "1;000 ord",
    # "fordypning;;;"); a real semicolon has a space after it
    stringr::str_remove_all("(?m)^[ \\t]*;++(?![ \\t])") |>
    stringr::str_replace_all("[ \\t]*;++(?![ \\t])[ \\t]*", " ") |>
    # Remove bare semicolons (2022 website rendering artifacts); preserve real punctuation
    stringr::str_remove_all("(?m)^\\s*;\\s*$") |>
    stringr::str_remove_all("(?<=\\s);(?=\\s)") |>
    # The coordinator block: "Emneansvarlig" and every line under it, up to
    # the credit-overlap box or the end of the page, its last parts. It holds
    # only names: one or several, with a title, a part or a role ("Delemne
    # <part>: <name>", "Writing workshop coordinator: professor <name>"), or
    # a placeholder ("x").
    stringr::str_remove("(?ms)^Emneansvarlige?[ \\t]*\\n.*?(?=^Emneoverlapp[ \\t]*$|\\z)")
}

.anon_mf <- function(txt) {
  txt |>
    # Strip from Emneansvarlig to end (names + emails + marketing)
    stringr::str_remove("Emneansvarlig\\s*\\n[\\s\\S]*$") |>
    # Exam dates block up to the learning outcomes, library notice
    stringr::str_remove("(?s)\\nEksamensdatoer\\n.*?(?=\\nLæringsutbytte\\n)") |>
    # with the link labels before it; the list itself is on another page
    # (colon and closing "MERK: Sjekk at litteraturlisten ..." since 2026)
    stringr::str_remove("(?s)(?:Litteraturlisten for[^\\n]*\\s*)*Tilgang til litteratur:?\\n.*?folkebibliotek\\.(?:\\s*MERK: Sjekk at litteraturlisten[^\\n]*)?")
}

.anon_hivolda <- function(txt) {
  txt |>
    # Strip "Emneansvarleg:" + following name line
    stringr::str_remove("(?m)^Emneansvarleg:\\s*\\n[^\\n]*") |>
    # Strip "Godkjent av:" + following name line
    stringr::str_remove("(?m)^Godkjent av:\\s*\\n[^\\n]*")
}

.anon_uis <- function(txt) {
  txt |>
    .literal_markup() |>
    # HTML pages: strip from "Kontakt" heading to end (names + version line)
    stringr::str_remove("(?m)^Kontakt\\s*\\n[\\s\\S]*$") |>
    stringr::str_remove_all("Emnebeskrivelsen er hentet fra[^\n]*") |>
    # PDF pages: strip "EMNE ... Versjon ..." header line
    stringr::str_remove_all("(?m)^\\s*EMNE\\s+\\S+\\s+\\S+\\s+Versjon[^\n]*") |>
    # and the stamp "LENG145_1 Bokmål Versjon 20.Februar.2023"
    stringr::str_remove_all("(?m)^[ \\t]*\\S+_\\d+[ \\t]+(?:Bokmål|Nynorsk|Engelsk|English)[ \\t]+Versjon[^\n]*(?:\n|$)") |>
    # PDF pages: strip "Fagpersoner" section (heading + name lines with roles)
    stringr::str_remove("(?s)Fagpersoner\\s*\\n.*?(?=\\n\\n|$)") |>
    # HTML pages head the staff list "Fagperson(er)"; the "Name (Role)" lines
    # under it are removed in .anon_generic()
    stringr::str_remove_all("(?m)^Fagperson\\(er\\)[ \\t]*\\n?") |>
    stringr::str_remove_all("Powered by TCPDF[^\n]*") |>
    # PDF running header "Emne LENG116_1, BOKMÅL, 2015 HØST, versjon ..."
    stringr::str_remove_all("(?m)^[ \\t]*Emne [A-ZÆØÅ0-9_-]+, (?:BOKMÅL|NYNORSK|ENGELSK),[^\n]*(?:\n|$)") |>
    # PDF running footer "LENG116_1 - Innføring i britisk og irsk litteratur",
    # the course's own code and title
    stringr::str_remove_all("(?m)^[ \\t]*\\p{Lu}[\\p{Lu}0-9-]*\\d[\\p{Lu}0-9-]*_\\d+ - [^\n]*(?:\n|$)") |>
    stringr::str_remove_all("(?m)^\\s*side\\s+\\d+\\s*$")
}

.anon_steiner <- function(txt) {
  txt |>
    # bare PDF page numbers, also the last line
    stringr::str_remove_all("(?m)^[ \\t]*\\d{1,3}[ \\t]*(?:\\n|$)")
}

.anon_usn <- function(txt) {
  # the table of contents, navigation (.toc_lines(); the text reader still
  # takes its headings from extracted_text)
  lines <- stringr::str_split_1(txt, "\n")
  toc <- .toc_lines(lines)
  if (length(toc)) txt <- paste(lines[-toc], collapse = "\n")
  txt |>
    # the "Godkjent emneplan" ("Approved course plan") block: approval
    # stamps, one per line, up to a blank line ("24.11.21 Kari Nordmann,
    # Instituttleder, Institutt for ...", "11.11 Kari Nordmann IHSV", a name
    # alone); a heading that follows without a blank line stays
    stringr::str_remove_all(paste0(
      "(?m)^(?:Godkjent emneplan|Approved course plan)[ \\t]*$(?:\\n[ \\t]*(?=\\n))*",
      "(?:\\n(?!(?:Litteratur|Emnet inngår i følgende studier|Endringsbeskrivelse|Emnets innhold|",
      "Literature \\(reading list\\)|Course is part of these studies|Change description|Course content)[ \\t]*$)",
      "[^\\n]*\\S[^\\n]*)*")) |>
    stringr::str_remove_all("(?m)^Godkjent\\s+\\d{1,2}\\.\\d{1,2}\\.\\d{4}[^\n]*") |>
    # "Godkjent av" with the approver's name and title on the next lines
    stringr::str_remove_all("(?m)^Godkjent av[ \\t]*\\n[^\\n]*(?:\\n(?:Institutt|Fakultet|Studie|Prorektor|Dekan)[^\\n]*)?") |>
    # "Godkjent\nNotodden 06.03.20\nKari Nordmann (instituttleder)": the campus
    # and date line and the approver's name line under it
    stringr::str_replace_all(paste0("(?m)^(Godkjent)[ \\t]*\\n[^\\n]*\\d{1,2}\\.\\d{1,2}\\.\\d{2,4}[ \\t]*",
                                    "(?:\\n[ \\t]*", .name_regex, "[^\\n]*)?(?=\\n|$)"), "\\1") |>
    # approval stamps with a name: "Godkjent 11. januar 2018 av <name>",
    # "Første gang godkjent høst 2018 ved professor <name>, <unit>",
    # "Approved by <name>, Dean, <date>" (the role stays)
    stringr::str_replace_all(paste0("(?m)^(Godkjent[ \\t]+\\d{1,2}\\.[ \\t]*\\p{L}+[ \\t]+\\d{4}[ \\t]+av)[ \\t]+",
                                    .name_regex), "\\1") |>
    stringr::str_replace_all(paste0("(?m)^(Første gang godkjent[^\\n]{0,40}? ved (?:professor|dekan|instituttleder))[ \\t]+",
                                    .name_regex), "\\1") |>
    stringr::str_replace_all(paste0("(?m)^(Approved by(?:[ \\t]+the[ \\t]+Dean)?)[ \\t]+", .name_regex), "\\1") |>
    # an approval date typed with a double dot or a space ("Godkjent av Dekan
    # 06.12..2018", "Godkjent av dekan 20.10. 2017"), and a stamp line that
    # opens with its date ("27.01.2014/dekan- godkjent i ledermøte v/...")
    stringr::str_replace_all("(?m)^(Godkjent[^\\n]*?)[ \\t]+\\d{1,2}\\.\\d{1,2}\\.(?:\\.|[ \\t])\\d{4}[ \\t]*$", "\\1") |>
    stringr::str_remove_all("(?m)^\\d{1,2}\\.\\d{1,2}\\.\\d{4}/dekan[^\\n]*(?:\\n|$)") |>
    # a stamp line outside the block, with the approver's name and a date
    # ("Endring 2021 godkjent av visedekan for profesjonsutdanning, Kari
    # Nordmann, oktober 2021", "Visedekan for ..., Kari Nordmann, november
    # 2018.", "Endringer er godkjent av Kari Nordmann", "* Godkjent emneplan
    # Emneplan godkjent av Kari Nordmann 27.03.2023"): the name and the date
    # go, and "av" before a name ("Endringer er godkjent"); the role stays
    stringr::str_replace_all(paste0(
      "(?m)^([ \\t]*(?:[*•-][ \\t]*)?(?:Godkjent emneplan[ \\t]+)?",
      "(?:(?:Endring(?:er)?|Emneplan(?:en)?)(?:[ \\t]+\\d{4})?(?:[ \\t]+(?:er|ble))?[ \\t]+)?",
      "(?:(?i:godkjent av|visedekan)(?:[ \\t]+\\p{Ll}+){0,4}(?=,)|",
      "(?i:godkjent)(?=[ \\t]+av[ \\t]+(?!", .approver_roles, ")\\p{Lu})))",
      "(?:,|[ \\t]+av)[ \\t]+", .name_regex,
      "(?:,?[ \\t]+(?:\\p{Ll}+[ \\t]+\\d{4}|\\d{1,2}\\.\\d{1,2}\\.\\d{2,4}))?([ \\t]*\\.?)[ \\t]*(?=\\n|$)"),
      "\\1\\2") |>
    # a change-log entry signed with a date, a name and a role ("15.12.15
    # Kari Nordmann, studiekoordinator videreutdanninger/Endret til nytt
    # kull.", "26.02.24 Kari Nordmann, Instituttnestleder. Endringer i ..."):
    # the change stays. Also a signature that ends its line or follows the
    # change ("Endret innhold/Kari Nordmann, programkoordinator
    # videreutdanninger"), and two signers ("Ola Dahl, fagansvarlig og Kari
    # Nordmann, programkoordinator/ ..."), also after a slash and a space and
    # with a full stop ending the line ("Lagt inn i emneplanmal / Kari
    # Nordmann, programkoordinator videreutdanninger.")
    stringr::str_remove_all(paste0("(?m)(?:^[ \\t]*(?:\\d[\\d./-]*[ \\t]+)?|(?<=/)[ \\t]*)(?:", .name_regex,
                                   ",[ \\t]*\\p{Ll}+[ \\t]+og[ \\t]+)?", .name_regex, ",[ \\t]*",
                                   .approver_roles, "[^/.\\n]*(?:[/.][ \\t]*(?=\\S)|\\.?[ \\t]*$)")) |>
    # Leganto reading-list widget: link label, "View online", and the
    # item type glued to the title ("BookMøter med barnelitteratur")
    stringr::str_remove_all("Click to view interactive reading list in Leganto") |>
    stringr::str_remove_all("(?m)^[ \\t]*View online[ \\t]*(?:\\n|$)") |>
    stringr::str_remove_all(paste0(
      "(?m)^(?:Book Chapter|Book Extract|Electronic Book|E-book|Electronic Article|",
      "Newspaper Article|Audio-Visual Document|Government Document|Legal Document|Legislation|",
      "Technical Report|Working Paper|Conference Paper|Conference|Presentation|Dissertation|",
      "Streamed Video|Video|Audio Recording|Music|Text Resource|Research Dataset|Database|",
      "Reference Entry|Computer Program|Anthology|Journal|Series|Review|Poem|Map|Note|Other|",
      "Book|Article|Website|Document|Thesis|Report)",
      # a title, quote, dash, bullet or link; lowercase too ("ArticleiPed",
      # "Book Chapterkapittel 10"), but not a word going on ("Booking",
      # "Mappeinnlevering", "Videoen", "Articles:", "Documentation",
      # "Journalføring")
      "(?=[\\p{Lu}\\d\"«(“”‘’'–•-]|(?<!Book|Map|Video|Note|Music|Poem|Review|Report|Series|",
      "Thesis|Conference|Presentation|Database|Anthology|Journal)(?!s(?!\\p{L})|ation|ist|wise|ing)\\p{Ll})"))
}

.anon_uib <- function(txt) {
  txt |>
    # Strip "Studierettleiar:"/"Studieveileder:" + email/content lines
    stringr::str_remove_all("(?m)^Studierettleiar:?\\s*[^\n]*") |>
    stringr::str_remove_all("(?m)^Studieveileder:?\\s*[^\n]*") |>
    # Strip "Eksamensadministrasjon:" lines
    stringr::str_remove_all("(?m)^Eksamensadministrasjon:?\\s*[^\n]*") |>
    # Strip "Kontakt:" section lines
    stringr::str_remove_all("(?m)^Kontakt:?\\s*[^\n]*") |>
    # staff blocks and lines ("Faglig ansvar", "Undervisere:", .uib_staff_label)
    stringr::str_replace_all(.uib_staff_unit_name_regex, "\\1") |>
    stringr::str_remove_all(.uib_staff_block_regex) |>
    stringr::str_remove_all(.uib_staff_line_regex) |>
    # When the reading list is published, a date that changes between years:
    # "Litteraturlista vil vere klar innan 01.06. for haustsemesteret og
    # 01.12. for vårsemesteret.", "Litteraturlistene vil vere klare innan 1. Juni",
    # "... vil vere klar 1. august ...", "... vil normalt vere klar innan 1.
    # juni.", "... vil vere tilgjengeleg på uib.no 1. juni ...", "... vert
    # tilgjengeleg 1. juni ...", "... vil publiserast innan 1. juli / 1.
    # desember."; only where a date follows. In English: "The reading list
    # will be ready before 1 June for the autumn semester and 1 December ..."
    stringr::str_remove_all(paste0(
      "Litteraturlist\\w*(?: for [\\p{L} ]{1,30}?)? (?:vil (?:normalt )?(?:ver[ae]|være) ",
      "(?:klare?(?: inn[ae]n)?|tilgjengeleg(?: på uib\\.no)?)|vil publiserast innan|vert tilgjengeleg(?: på uib\\.no)?) ",
      "(?=[^\n]{0,3}\\d{1,2}\\.)(?:\\d\\.(?=\\d|[ \\t]+\\p{Ll}|[ \\t]+", .month_regex, ")|[^.\n])*\\.?[ \\t]*")) |>
    stringr::str_remove_all(paste0("(?:The )?[Rr]eading lists? will be (?:ready|available|published)(?: before| by| on)? ",
                                   "(?=\\d{1,2}(?:st|nd|rd|th)?\\.?[ \\t]+\\p{L})[^.\n]*\\.?[ \\t]*")) |>
    # a dated schedule of meetings ("tirsdag 18.feb 2025 - rom 8.1 og 8.2"):
    # the date and the room belong to one semester's timetable
    stringr::str_remove_all(paste0("(?m)^(?:mandag|tysdag|tirsdag|onsdag|torsdag|fredag)[ \\t]+\\d{1,2}\\.[ \\t]?\\p{L}+\\.?",
                                   "(?:[ \\t]+\\d{4})?[ \\t]*-[ \\t]*rom [^\n]*(?:\n|$)")) |>
    # A teacher the teaching is shared with: "Undervisning foregår i
    # fellesskap med <name>." -> "Undervisning foregår." (2026-11-23). Only
    # two or more capitalised words: a course ("MUSP123") or a unit in one
    # word ("Griegakademiet") stays; "Norges Handelshøyskole" would go.
    stringr::str_replace_all(paste0("((?i:undervisning(?:en)?)[ \\t]+(?:foregår|skjer|gis|blir gitt|holdes))",
                                    "[ \\t]+i fellesskap med[ \\t]+", .names_regex), "\\1")
}

.anon_nmbu <- function(txt) {
  txt |>
    # the label of a link to the AI categories, under "Om bruk av KI"
    stringr::str_remove_all("(?m)^[ \\t]*Her finner du KI-kategoriene beskrevet\\.?[ \\t]*(?:\n|$)") |>
    # Strip "Emneansvarlig:Name" (colon directly followed by name, same line)
    stringr::str_remove_all("Emneansvarlig:?\\s*\\p{Lu}[\\p{L} .,-]+(?=\\n|$)")
}

.anon_uio <- function(txt) {
  txt |>
    # Strip person name before parenthesized email: "Per Hansen (per.hansen@math.uio.no)"
    # Keeps organizational names + emails (handled by generic email removal)
    stringr::str_remove_all("\\p{Lu}\\p{Ll}+(?:\\s+\\p{Lu}\\p{Ll}+)+\\s*(?=\\([\\w.+-]+@)") |>
    # Generic exam-links tail "Mer om eksamen ved UiO ... Andre veiledninger",
    # up to the facts box
    stringr::str_remove(paste0("(?s)\\n(?:(?:Mer|Meir) om eksamen ved UiO|More about examinations at UiO)\\b",
                               ".*?(?=\\n+(?:Fakta om emnet|Facts about this course)\\n|$)"))
}


# --- Generic anonymization (all institutions) ---

# Staff roles that follow a person's name in parentheses in staff lists.
.staff_roles <- c(
  "emneansvarlig", "emneansvarleg", "faglærer", "faglærar",
  "emneleder", "emneleiar",
  "studiekoordinator", "praksiskoordinator", "emnekoordinator", "koordinator",
  "studieprogramleder", "studieprogramleiar", "programansvarlig",
  "instituttleder", "instituttleiar", "veileder", "rettleiar",
  "timelærer", "timelærar", "kontaktperson", "sensor", "coordinator",
  "programkoordinator", "fagansvarlig", "fagkoordinator", "lecturer", "course owner", "foreleser",
  "faglig ansvarlig", "kursansvarlig", "modulansvarlig", "modulansvarleg"
)
# Lower-case particles inside a name: "Kari van der Berg", "Ola de Souza",
# "Ali ibn Rashid" (a closed list; in .name_regex only between two
# capitalised parts, so "de" or "du" in ordinary text is no name; 2026-11-24).
.name_particle <- "(?:van|von|de|da|di|der|den|la|le|du|dos|das|del|bin|ibn|af|zu)"
# A name in capitals, two words or more ("KARI NORDMANN-DAHL").
.upper_name <- "\\p{Lu}{2,}(?:-\\p{Lu}{2,})*(?:[ \\t]+\\p{Lu}{2,}(?:-\\p{Lu}{2,})*)+"
# A whole line that is only a capitalised name (particles like "van" allowed)
# followed by "(Role)", optionally bulleted.
.staff_line_regex <- paste0(
  "(?m)^[ \\t]*[-•*]?[ \\t]*",
  "\\p{Lu}[\\p{L}.'’-]*(?:[ \\t]+(?:\\p{Lu}[\\p{L}.'’-]*|", .name_particle, "))+",
  "[ \\t]*\\((?i:", paste(.staff_roles, collapse = "|"), ")\\)[ \\t]*(?:\\n|$)"
)
# A role label followed by a capitalised name, on the same line or (after a
# colon) the next, and possibly an e-mail: "Emneleder Kari Nordmann
# kari@uit.no" (uit), "Emneansvarlig Ola Nordmann" (uis PDF plans),
# "Emneansvarlige:\nKari Nordmann" (uia), "Foreleser:Ola Nordmann." (uit).
# "Emneansvarlig informerer ..." is prose, and uib's "Emneansvarlig\nThe
# Programme Committee" names no person. A part after a dash may stand
# between role and colon: "Kursansvarlig - engelsk del: <name>" (hiof,
# 2026-11-23); it could also take "Emneansvarlig - se Canvas: <Two Words>".
# A name in capitals only after a colon and filling the line: "Emneansvarlig:
# KARI NORDMANN" (uib art pages, 2026-12-01); also a line of two acronyms.
.role_name_line_regex <- paste0(
  "(?m)^[ \\t]*(?i:", paste(.staff_roles, collapse = "|"), ")(?i:e|er|ar)?",
  "(?:[ \\t]+[-–][ \\t]+[\\p{L} ]{1,30}?(?=[ \\t]*:))?",
  "(?:[ \\t]*:[ \\t]*", .upper_name, "[ \\t]*(?:\\n|$)|",
  "[ \\t]*(?::[ \\t]*\\n[ \\t]*|:[ \\t]*|[ \\t]+)",   # the next line only after a colon
  "\\p{Lu}(?:['’]\\p{Lu})?\\p{Ll}+(?:[ \\t]+(?:", .name_particle, "[ \\t]+){0,2}\\p{Lu}[\\p{L}.'’-]*)+[^\\n]*(?:\\n|$))"
)
# A signature line "17.03.20 Ola Nordmann, dekan": optional date stamp, a
# capitalised name, then ", role" ending the line (usn approval stamps,
# also in English: "10.03.2021 Ola Nordmann, Dean").
# \h, not [ \t]: some stamps have a no-break space after the date.
.signature_roles <- c("dekan", "prodekan", "studiedekan", "dean", "instituttleder",
                      "instituttleiar", "rektor", "prorektor",
                      "studieprogramleder", "studieprogramleiar",
                      "instituttnestleder", "instituttnestleiar")
.signature_line_regex <- paste0(
  "(?m)^[\\h]*(?:\\d[\\d.\\h]*[\\h]+)?",
  "\\p{Lu}[\\p{L}.'’-]*(?:[\\h]+(?:\\p{Lu}[\\p{L}.'’-]*|", .name_particle, "))+",
  "[\\h]*,[\\h]*(?i:", paste(.signature_roles, collapse = "|"), ")[\\h]*(?:\\n|$)"
)
# A capitalised name, with initials and hyphens ("Ola K. Nordmann",
# "Anne-Kari Nordmann-Dahl"), not running on into a role ("Foreleser: Ola
# Nordmann Faglig ansvarlig: Kari Nordmann", uit) or into a schedule ("Course
# Leaders: <name>/<name> Week 34 (18 August)", uit). A capital may follow an
# apostrophe ("O'Brien", "N’Diaye") and up to two particles may stand
# between two parts ("Kari van der Berg"; 2026-11-24).
.name_part <- "(?!(?i:faglig)[ \\t]+ansvarlig|Week\\b)\\p{Lu}(?:['’]\\p{Lu})?[\\p{Ll}'’]+(?:-\\p{Lu}?[\\p{Ll}'’]+)*"
.name_regex <- paste0(.name_part, "(?:[ \\t]+\\p{Lu}\\.)*(?:[ \\t]+(?:", .name_particle, "[ \\t]+){0,2}", .name_part, ")+")
# A role word followed by names anywhere in a line: "... avklares med
# faglærer Ola Nordmann" (usn), "Godkjent emneplan av dekan Ola Nordmann"
# (usn), "Studiepoeng 15 Emneansvarlig Ola Nordmann" (uis PDF), "Ta kontakt
# med Ola K. Nordmann eller Kari Nordmann" (uio), "Kontaktpersoner er A, B og
# C" (uit), "Emneansvarlige er: A (sosionom) og B (pedagog)." (oslomet),
# "coordinator: assistant professor A" (oslomet), "Faglærer i emnet: A."
# (nmh), "veiledning fra faglærer, Dr. A" (ntnu; a comma after the role
# only before a title: "Dean, <first names>" is an author in a reference;
# 2026-11-25). The role stays, the names go, with a title before them and a role
# in brackets after each; an affiliation in brackets stays ("faglærer <name>
# (UiA)", usn). "Sensor" after a capitalised word is the English word in a
# title ("Multi Sensor Data Fusion", usn): in the raw text a sensor is named
# only after a lower-case role ("Ekstern sensor er ..."), while other
# capitalised roles after a capitalised word name staff ("Academic
# Coordinator <name>", "Vice Dean <name>", uit, usn; 2026-11-04). A list
# may close with ", and" ("<name>, <name>, and <name>", usn; 2026-11-25).
# Titles include "Professor II", "Førsteaman."/"Aman." (uit) and a doctor
# after the first one ("Professor, dr. <name>", uib law; 2026-12-01).
.title_regex <- paste0("(?i:(?:(?:assistant|associate)[ \\t]+)?(?:professors?|prof\\.)(?:[ \\t]+II)?|(?<!\\p{L})(?:første)?aman\\.|",
                       "førsteamanuensis|(?:universitets|høgskole)lektor|dosent|",
                       "(?:head|director)[ \\t]+of[ \\t]+\\p{Ll}+)")
.paren_role <- "(?:[ \\t]*\\(\\p{Ll}[^()\\n]{0,29}\\))?"
.names_regex <- paste0("(?:", .title_regex, "(?:,?[ \\t]+(?i:dr\\.))?[ \\t]+)?", .name_regex, .paren_role,
                       "(?:(?:[ \\t]*(?:,(?:[ \\t]+(?:og|and|&))?|og|eller|and|&)[ \\t]+|[ \\t]*/[ \\t]*)(?:", .title_regex, "[ \\t]+)?", .name_regex, .paren_role, ")*")
# A line that is only a name and its title, with a field after it: a staff
# list ("<name>, professor in textile", "<name>, førsteamanuensis -
# skulptur", "<name>, Associate Professor in Sculpture", uib art pages under
# "... an exchange project ... with:"; 2026-12-01). An author in a reference
# has a year or a title after the name, not a title of rank.
.name_title_line_regex <- paste0("(?m)^[ \\t]*", .name_regex, "[ \\t]*,[ \\t]*", .title_regex,
                                 "(?:(?:[ \\t]+(?i:in|i|of)[ \\t]+|[ \\t]*[-–][ \\t]*)[^\\n]*)?[ \\t]*(?:\\n|$)")
# English staff labels (2026-11-16: uio PhD pages, uib, usn, uit, himolde,
# nord): "Course leader: <name>", "Other lecturers: <name> (PRIO) and
# <name>", "Course Leaders: <name>/<name>/<name>", "Module responsible and
# teacher: <names>", "Lecturers are <names>", "The main lecturers will be
# <names> from <unit>" (uio, 2026-11-24), "Administrative responsible:
# Head of administration <name>, SVT.". A bare role needs a colon or
# "is/are/will be" ("lecturers will be announced" names no one; "Teacher
# Education", "Market Leader Upper Intermediate" and "Responsible Property
# Investment" are titles) and no capitalised word
# before it ("Secondary Education Teachers: <publisher>" in a reference,
# uit); after a qualifier the colon may be missing ("contact PhD program
# responsible <name>"; "Track responsible: <name>", aho 2026-11-21). Prose names no one ("The course leader will ...",
# "course teachers are responsible ..."), and an institution after the label
# stays ("Responsible: Higher Education Institutions", "Faculty responsible:
# Nord University Business School").
.en_role <- "(?:leader|teacher|lecturer|instructor|responsible|coordinator)s?(?:[ \\t]+and[ \\t]+(?:teacher|lecturer)s?)?"
.en_staff_label <- paste0(
  "(?i:(?:(?:other|guest|invited|course|module|subject|track|phd|program(?:me)?|administrative|(?:teacher|lecturer)s?[ \\t]+and)[ \\t]+)+",
  .en_role, "(?:[ \\t]*:|[ \\t]+(?:is|are|will[ \\t]+be))?|(?<!(?-i:\\p{Lu}\\p{Ll}{1,30})[ \\t])", .en_role,
  "(?:[ \\t]*:|[ \\t]+(?:is|are|will[ \\t]+be)))",
  "(?=[ \\t]+(?!(?:\\p{Lu}\\p{L}*[ \\t]+)*(?:University|College|School|Institut\\p{L}*|Department|Faculty|Cent(?:re|er))\\b))")
# On its own line the label goes with the whole line, affiliations and all
# ("Guest lecturers: <name>, University of Cyprus, <name>, <university>").
.en_role_line_regex <- paste0("(?m)^[ \\t]*", .en_staff_label, "[ \\t]+", .names_regex, "[^\\n]*(?:\\n|$)")
# A Norwegian teacher label with a colon opening the line, over a name list:
# "Lærere: <name> (kursansvarlig), <name> og <name>", "Flere undervisere:
# <name> og <name>." (aho, uit; 2026-11-21). The whole line goes. Without
# the colon the words are content ("Lærere og elever i skolen ...",
# "Undervisere i nettstudier vil ..."). Names may be in capitals: "Lærere:
# KARI NORDMANN, ..." (uib, 2026-11-23); two capitals' words would also take
# a line of acronyms ("Lærere: UIB OG HVL"). Also singular and nynorsk
# labels and guests ("Lærar: <name>", "Undervisar: <name> (emneansvarleg),
# <name>", "Gjestelærere: <name>, professor i ...", uib art pages, aho;
# 2026-12-01). In a flattened lecture schedule the next session follows the
# name ("Lærer: <name> 27/1 Det store spranget ...", uit): only the label
# and the name go there.
.no_staff_label_line_regex <- paste0("(?m)^[ \\t]*(?i:(?:flere|andre)[ \\t]+)?",
                                     "(?i:(?:gjeste)?(?:lærere?|lærar(?:ar)?)|undervis(?:ere?|ar(?:ar)?))[ \\t]*:[ \\t]*",
                                     "(?:", .names_regex, "|", .upper_name, ")(?:[ \\t]+(?=\\d{1,2}/\\d)|[^\\n]*(?:\\n|$))")
# "Led by" with up to two words between: "Seminaret blir leia av kunstnarane
# <name> og <name> frå KMD", "ledes av Dr. <name>" (uib, ntnu, uit, nla;
# 2026-11-24). The words stay, the names go. Not a group or a place: "ledes
# av lærere fra Høgskolen i ...", "ledes av Forskerskolens styre", "ledet av
# henholdsvis Sovjetunion og USA" (uio), nor a two-word institution.
.not_institution <- paste0("(?![ \\t]+(?:(?:Dr|Prof)\\.[ \\t]+)*(?:\\p{Lu}[\\p{L}.-]*[ \\t]+)*(?:Universit|Høgsk|Senter|Institut|Fakultet|Norsk|",
                           "Norges|Statens|College|School|Department|Faculty|Cent(?:re|er)))")
.led_by <- paste0("(?i:lei(?:a|dd|dde|ast|est|es)|led(?:et|es|d))[ \\t]+av",
                  "(?:[ \\t]+(?!(?i:fra|frå|ved|i|på|og|med|av|for|til)[ \\t])(?:\\p{Ll}+|\\p{Lu}\\p{Ll}*-\\p{Ll}+)){0,2}",
                  .not_institution)
# "Taught by" after a teaching word: "Lectures are held by Associate
# Professor <name>", "Lecturers will be held by Professor <name>, ...", "The
# course will be taught by Prof. Dr. <name>, Professor of ... at <university>",
# "taught by PhD student <name>" (uio, uit, ntnu, usn; 2026-11-25). Without
# the teaching word "led by" names historical figures ("a movement led by
# ..."); an institution stays ("The course is given by Sør-Trøndelag
# University College"), and a staff label after it keeps its words ("given by
# Senior Lecturer <name>", usn).
.taught_by <- paste0("(?i:(?:lecture|lecturer|course|seminar|class|teaching|workshop|module|session|tutorial)s?",
                     "[ \\t]+(?:(?:will|is|are|was|were)[ \\t]+)?(?:be[ \\t]+)?(?:held|given|taught|led|run|conducted)[ \\t]+by",
                     "(?:[ \\t]+phd[ \\t]+(?:student|candidate))?)", .not_institution,
                     "(?![ \\t]+(?:\\p{Lu}\\p{L}*[ \\t]+)*(?i:", .en_role, ")\\b)")
# "Input from" a profession and a name, twice at most: "det vil kome innspel
# frå kunstnaren <name> og arkitekten <name> frå BAS" (uib, 2026-11-25). The
# words stay, the names go. A profession word before a name elsewhere stays:
# it would take titles and references.
.input_from_regex <- paste0("((?i:innsp(?:el|ill))[ \\t]+(?i:fr[åa])[ \\t]+\\p{Ll}{3,}(?:en|a))", .not_institution, "[ \\t]+",
                            .name_regex, "(?:([ \\t]+og[ \\t]+\\p{Ll}{3,}(?:en|a))", .not_institution, "[ \\t]+", .name_regex, ")?")
.role_name_inline_regex <- paste0(
  "(?<!\\p{L})(?!(?<=\\p{Lu}\\p{Ll}{0,30} )Sensor )((?i:", paste(c(.staff_roles, .signature_roles), collapse = "|"),
  ")(?i:e|er|ar|en)?(?:[ \\t]+(?i:er|var|i emnet))?:?|(?i:kontakt(?:e|er)? med|kontaktpersone?r? er)|", .led_by, "|",
  .taught_by, "|", .en_staff_label, ")(?:,(?=[ \\t]+(?:Dr\\.|", .title_regex, ")))?[ \\t]+(?:(?i:prof\\.)[ \\t]+)?(?:Dr\\.[ \\t]+)?", .names_regex
)
# A staff clause after "og" or a comma closing a sentence goes whole, the
# full stop stays: "Kurset holdes sammen med studenter fra KHIO og foreleser
# og kursansvarlig er <name>." -> "Kurset holdes sammen med studenter fra
# KHIO." (aho, 2026-11-23), where .role_name_inline_regex left "og foreleser
# og kursansvarlig er.". The names are those the inline rule takes anyway;
# this rule adds only the clause's "og <role> er".
.role_word <- paste0("(?i:", paste(.staff_roles, collapse = "|"), ")(?i:e|er|ar|en)?")
.role_clause_regex <- paste0("[ \\t]*(?:,(?:[ \\t]+og)?|(?<!\\p{L})og)[ \\t]+", .role_word, "(?:[ \\t]+(?:og|eller)[ \\t]+", .role_word,
                             ")*[ \\t]+(?i:er|var)[ \\t]+", .names_regex, "(?=[ \\t]*(?:[.!?]|\\n|$))")
# A sentence that is only that clause goes with its full stop: 'Tema for
# hausten er "...". Emneansvarleg er <name>.' -> 'Tema for hausten er
# "...".' (uib, 23 plans with "Emneansvarlig er." left; 2026-11-23)
.role_sentence_regex <- paste0("(?m)(?:^[ \\t]*|(?<=[.!?:\"”»])[ \\t]+)", .role_word, "(?:[ \\t]+(?:og|eller)[ \\t]+", .role_word,
                               ")*[ \\t]+(?i:er|var)[ \\t]+", .names_regex, "[ \\t]*(?:[.!?](?=[ \\t]|$)|(?=\\n|$))[ \\t]*")
# A role heading over every line that names someone, also after blank lines and
# without a colon: "Emneansvarlig\n\nKari Nordmann" (oslomet), "Emneansvarlig\nOla
# Nordmann, <unit>" (uib), a repeated heading over several names
# ("Emneansvarlig\nEmneansvarlige:\n\nKari Nordmann\n\nProfessor Ola Dahl",
# uib), "Contact persons:\nKari Nordmann and Ola Dahl" (uia), "Administrative
# responsible:\n\nKari Nordmann", "Other lecturers:\n\nOla Dahl, <unit>" (uio
# PhD courses, 2026-11-16), "Andre undervisere:\n\nKari Nordmann\nOla Dahl
# (USN)" (uio), "Undervisere er bl.a.:\nKari Nordmann, UiB" (uit; 2026-11-21),
# the name after a part or role label or a title ("Delemne <part>: Kari Nordmann", "Master thesis coordinator: assistant professor Ola Dahl",
# oslomet). The name must end the line or come before a comma, a full stop,
# a bracket or a unit ("Professor Ola van der Dahl Senter for vitskapsteori
# (SVT)", uib 2026-11-24), so a committee, a unit or a sentence under the
# heading stays ("The Programme Committee for ...", "Institutt for ...", uib).
# Also a teacher heading over names with their field ("Teachers:\n\n<name>
# (kunst)\n\n<name>, Professor in Performance", "UNDERVISNINGSPERSONALE:\n
# \nProfessor <name>", "Module leader:\n<name>, Professor – Text-based Art",
# uib art pages) and a name before a dash and its institution
# ("Emneansvarlig\n<name> - UiT", uib; 2026-12-01).
.staff_unit <- "[ \\t]+(?:Senter|Institutt|Centre|Department) (?:for|of)[^\\n]*"
.role_heading_name_line <- paste0(
  "[ \\t]*(?:[^\\n:]{1,60}:[ \\t]*)?(?!(?:The|Det|Den|De|Dei)[ \\t])", .names_regex,
  "(?:[ \\t]*(?:(?:[,.(]|[-–][ \\t])[^\\n]*)?|", .staff_unit, ")(?:\\n|$)"
)
.role_heading_name_regex <- paste0(
  "(?m)^(?:[ \\t]*(?i:(?:other|guest)[ \\t]+)?(?i:", paste(c(.staff_roles, "contact person", "course leader", "administrativt ansvarlig",
                                                       "administrative responsible", "(?:andre|flere) underviser",
                                                       "undervisere er bl\\.a\\.", "teacher", "module leader", "lærer", "lærar",
                                                       "underviser", "undervisar", "undervisningspersonale"), collapse = "|"),
  ")(?i:e|er|ar|s)?[ \\t]*:?[ \\t]*\\n(?:[ \\t]*\\n)*)+",
  .role_heading_name_line, "(?:(?:[ \\t]*\\n)*", .role_heading_name_line, ")*"
)
# uib's staff labels (PhD courses, law): "Faglig ansvar" over name lines,
# with sub-labels, titles, units and blank lines between ("Faglig ansvar\n
# Hovedansvarlige:\n\nKari Nordmann\nOla Dahl, Klinisk institutt 2\n\nInnledere\n
# Frå UiB:\nDr. Kari Nordmann"), up to the next line that is not one of these
# ("Kjernelitteratur", "Seminarer:"); and a label with its unit and names on
# one line ("Undervisere: A, B, C", "Academic responsibility <unit>: A and
# B.", "Course coordinator <unit>: A"). A block needs a name line, so a unit
# under the label stays; a name after the unit goes from it ("Faglig
# ansvar\nForskarskulen i klinisk medisin. Kari Nordmann", "Leiar av
# PhD-utvalet ved Institutt for biomedisin, Ola Dahl, <url>"), and a unit
# after a name without a comma ("Ola Dahl Senter for vitskapsteori").
.uib_staff_label <- paste0("(?:Faglig ansvar|Hovedansvarlige?|Innledere?|Undervisere?|Kurskoordinator(?:er)?|",
                           "Koordinator(?:er)?|(?:Academic|Administrative) res\\p{L}*(?:sibility|sible)|Course coordinators?)")
.uib_staff_name <- paste0("(?:(?:(?i:post ?doktor|postdoc|dr\\.)|", .title_regex, ")[ \\t]+)?",
                          "\\p{Lu}[\\p{L}.'’-]*(?:[ \\t]+(?:\\p{Lu}[\\p{L}.'’-]*|", .name_particle, "))+")
.uib_staff_name_line <- paste0("\\n[ \\t]*", .uib_staff_name, "(?:[ \\t]*(?:,|og|and|&)[ \\t]+", .uib_staff_name, ")*",
                               "(?:[ \\t]*(?:[,/(–-]|https?://)[^\\n]*|", .staff_unit, ")?",
                               "[ \\t.]*(?=\\n|$)")
.uib_staff_fill_line <- paste0("\\n[ \\t]*(?:", .uib_staff_label, "[ \\t]*:?[ \\t]*-?|TBA\\.?|(?:Frå|Fra|From)[ \\t]+[^\\n:]{1,40}:)?",
                               "[ \\t]*(?=\\n|$)")
.uib_staff_block_regex <- paste0("(?m)^[ \\t]*", .uib_staff_label, "[ \\t]*:?[ \\t]*-?[ \\t]*(?=\\n)(?:", .uib_staff_fill_line, ")*",
                                 .uib_staff_name_line, "(?:", .uib_staff_name_line, "|", .uib_staff_fill_line, ")*(?:\\n|$)")
.uib_staff_line_regex <- paste0("(?m)^[ \\t]*", .uib_staff_label, "(?:[ \\t]+[^\\n:]{1,30})?[ \\t]*:[ \\t]*",
                                "(?:Dr\\.[ \\t]+)?", .names_regex, "[^\\n]*(?:\\n|$)")
.uib_staff_unit_name_regex <- paste0("(?m)(^Faglig ansvar[ \\t]*\\n[^\\n]*?[^\\s,.])[ \\t]*[,.][ \\t]+", .uib_staff_name,
                                     ",?(?:[ \\t]*https?://\\S+)?[ \\t.]*$")
# A name line followed by a line that is only a leader's role:
# "Kari Nordmann\nInstituttnestleder" (usn approval blocks). Other roles
# head the next line ("The Programme Committee\nEmneansvarlig", uib).
.name_role_lines_regex <- paste0(
  "(?m)^[ \\t]*", .name_regex, "[ \\t]*\\n[ \\t]*(?i:", paste(.signature_roles, collapse = "|"),
  ")[ \\t]*(?:\\n|$)"
)
# "Godkjent av dekan Ola Nordmann", "Akkreditert av viserektor for utdanning
# Ola K Nordmann.", a name after a role and its unit; or a name with its role
# after it, "Godkjent av Ola Nordmann, Dekan.", "Godkjent av Ola
# Nordmann/dekan" (usn). The name goes, with the comma or slash after it; a
# name with no role is an organisation's ("godkjent av Norsk
# Sykepleierforbund"). Spaces may be no-break spaces.
.approved_by_space <- "[ \\t\\x{00A0}]+"
.approved_by_role <- paste0("(?i:(?:", paste(c(.signature_roles, "visedekan", "viserektor", "nestle(?:d|i)er"),
                                             collapse = "|"), ")(?:en)?)(?!\\p{L})")
.approved_by_who <- paste0("\\p{Lu}\\p{Ll}+(?:", .approved_by_space, "(?:", .name_particle, .approved_by_space, "){0,2}",
                           "\\p{Lu}(?:\\.|[\\p{L}'’-]*))+")
.approved_by_name_regex <- paste0(
  "((?i:godkjent|akkreditert)", .approved_by_space, "av)(?:(", .approved_by_space, .approved_by_role,
  "(?:", .approved_by_space, "\\p{Ll}+){0,3})", .approved_by_space, .approved_by_who,
  "|(", .approved_by_space, ")", .approved_by_who, "[ \\t]*[,/][ \\t]*(?=", .approved_by_role, "))"
)
# PDF text wraps long links anywhere: `s` with an optional line break
# between any two characters.
.wrapped <- function(s) paste(strsplit(s, "")[[1]], collapse = "\\n?")
# The reader's IP address in library OpenURL links: "...&user_ip=10.16.56.125&"
# (uis reading lists).
.user_ip_regex <- paste0(.wrapped("user_ip="), "[\\d.\\n]*\\d")
# The library's OpenURL link itself, up to its "View online" label: hundreds
# of characters of rft.* parameters (uis). It holds no space, so it never
# runs into the next reference.
.openurl_regex <- paste0("https?://\\S*exlibrisgroup[^ \\t]*?", .wrapped("View"),
                         "\\s+", .wrapped("online"))

# Government documents: laws, regulations, white papers, propositions, NOUs,
# curricula (the word "læreplan", not "læreplanteori" or "Læreplanarbeid" in a
# course title), conventions and what ministries, directorates and the Director
# of Public Prosecutions publish. Their dates and session years are content
# and stay (user decision 2026-10-08): "Meld. St. 21 (2016–2017)", "Ny
# opplæringslov fra 01.08.24", "fastsatt av Kunnskapsdepartementet 7. juni
# 2016", "Riksadvokaten utga høsten 2023 retningslinjer" (phs).
.gov_doc_regex <- paste0(
  "(?:(?i:lov(?:en|a|er|ene|data|verk|verket)?s?(?!\\p{L})|forskrift|departement|",
  "direktorat|riksadvokat|storting|regjering|meld\\.[ \\t]?st|st\\.[ \\t]?meld|[os]t\\.[ \\t]?prp|",
  "prop\\.[ \\t]?\\d|innst\\.[ \\t]?\\d|rundskriv|rammeplan|læreplan(?:en|er|ene|ar|ane|verk(?:et)?)?s?(?!\\p{L})|kunnskapsløftet|",
  "nasjonale retningslinjer|udir|konvensjon|forente nasjoner|regler|reglement)|NOU)")
# The date stays when such a document is named up to 80 characters before it
# on the same line, or at the end of the line above (also over a blank line)
# when the date opens its line ("... Nettside: https://www.udir.no/.../rammeplan
# \n\n(26.05.2017).", nla). The guard goes after a date rule's first token:
# after the whole date it looked back from the date's end and stopped at a
# line break inside it; at the very start of a rule it ran at every character.
.not_gov <- paste0("(?<!", .gov_doc_regex, "[^\\n]{0,80}(?:(?:\\n[ \\t]{0,9}){1,2}[(\\[]?\\d{0,4})?)")
# A date rule `first` + `rest` with the guard between them, run only where
# the rest follows.
.not_gov_rule <- function(first, rest) paste0(first, "(?=", rest, ")", .not_gov, rest)

# "2023-2024" / "2023/24" (consecutive years from 1990) is an academic year
# and goes; a content range such as "1945-1970", "1349-50" or a reprint
# "(1980/2005)" stays.
.drop_academic_year <- function(m) {
  y <- stringr::str_match(m, "(\\d{4})\\s?[-–—/]\\s?(\\d{2,4})")
  from <- as.integer(y[, 2])
  nxt <- from + 1L
  m[!is.na(nxt) & from >= 1990L & (y[, 3] == nxt | y[, 3] == sprintf("%02d", nxt %% 100L))] <- ""
  m
}

# An academic year that sets a condition is plan text and stays (decided
# 2026-10-19): the year a course was taken in ("gjennomført studieåret
# 2019-2020", "ikke fullførte emnet i løpet av studieåret 2013/2014"), a year
# and the ones after it ("avlagt studieåret 2013-2014 eller senere"), and an
# exception for one year ("Exception for academic year 2020-2021: Spring."),
# and, like the semester a course starts from (.course_start), the year it is
# first taught ("Første gang emnet undervises er studieåret 2025/26.", nmbu).
# Guards after the range's first year.
.condition_year <- paste0(
  "(?<!(?i:(?:gjennomført|gjennomførte|avlagt|bestått|fullført|fullførte|tatt|første gang)[^\\n.]{0,60}",
  "studieåret|exception for academic year)[ \\t]{0,3}\\d{4})")
# A crisis's or a war's years after "i"/"in" are content, not an academic
# year: "i etterkant av finanskrisen i 2007-08." (onh), "the Gulf War in
# 1990-91" (2026-11-21). Guards before the range's first year.
.event_year <- "(?<!(?i:kris[ea]n?|crisis|krig(?:en)?|war)[ \\t]{1,3}(?i:i|in)[ \\t]{1,3})"
.or_later <- "(?![ \\t]*(?i:eller|or) (?i:senere|seinare|later|tidligere|tidlegare|earlier)\\b)"
# A range in running text stays (decided 2026-11-02): one with a small-letter
# word after it ("the 2008-2009 financial crisis", "Innføring i skatterett
# 2021-2022 studiebok", "The years until 1990/91 were") is content, a title
# or an edition, unless an academic-year word or a preposition stands before
# it ("For studieåret 2019/20 er summen", "Fra 2026/2027 blir",
# "Studiehåndbok 2023-2024 for litteratur") or "academic year" follows ("the
# 2024-2025 academic year"). So does, without such a word, a range that ends
# a reference after a comma or stands in brackets before its title or source
# ("i alderen 18-70 år, 2010-11", uis; "Kotel.org. (2016-17) The Western Wall
# ...", hiof): a survey's or a web source's years; not one closing a line
# ("Årsstudium i interkulturell kommunikasjon (2021-2022)", nla), or on a
# reading list's or plan's line ("Litteraturliste for Kropp og natur del 2,
# 2011/2012", hiof). Guards before the range's first year.
.year_cue <- paste0(
  "(?i:studieår(?:et)?|skoleår(?:et)?|academic year|study year|school year|year|i|in|for|fra|frå|from|",
  "pensum(?:liste[n]?|lista)?|litteraturlist[ea]|studiehåndbok(?:a|en)?|handbook|kull|",
  "gjennomføring(?:en)?|tilbys ikke|during)")
.year_range <- "\\d{4}\\s?[-–—/]\\s?\\d{2,4}"
.running_text_year <- paste0(
  "(?:(?<=\\b", .year_cue, "[ \\t]{1,3}\\(?)|(?!", .year_range, "[ \\t]+",
  "(?!(?i:og|and|eller|or|til|to|academic|study|school|studieår\\p{L}*)\\b)\\p{Ll})",
  "(?!(?<!(?i:litteratur|pensum|studieår|emneplan|studieplan)[^\\n]{0,80})(?<=,[ \\t]{0,3})", .year_range, "\\.?[ \\t]*(?:\\n|$)|(?<=\\()", .year_range, "\\)[.:,]?[ \\t]+[\\p{Lu}«\"“]))")

# A season word, also inflected or in a compound: "høsten", "Vårsemesteret";
# also a typo seen in a label ("Assessment Sprign 2026:", nord); English
# "Fall" capitalised ("started Fall 2016", "Syllabus - Fall 2008") or after
# "in"/"the"/"for"/"during" ("Core literature for fall 2024", nih), not the
# Norwegian word ("Murens fall 1989") nor a journal issue's season after a
# comma, full stop or bracket, an issue number or a number and a dash
# ("California Management Review, No. 1, Fall 1999", "16:3 (Fall 1999)", "no.
# 3 & 4 Fall 1986", "Grey Room 29 - Fall 2007").
.season_regex <- paste0("(?:(?:høst|vår|haust|sommer)(?:semester(?:et)?|en|a)?|autumn|spring|sprign|summer|",
                        "(?-i:(?<![,;.(][ \\t]{0,2}|\\d[ \\t]{1,2}[-–][ \\t]{1,2}|[\\s&]\\d{1,2}[ \\t])Fall|",
                        "(?<=\\b(?i:in|the|for|during)[ \\t])fall))")

# The semester a course starts from is plan text and stays ("Emnet byrjar å gå frå
# våren 2024"; decided 2026-10-28): a guard before the season word.
.course_start <- "(?<!(?i:byrjar å gå frå|begynner å gå fra|starter fra)[ \\t]{0,3})"

# A season after a semester label ("Undervisningssemester: Høst",
# "Vurderingssemester\nHaust og vår", "Oppstart høst,"): the whole word and a
# list, not the start of another word ("Våre", "Høstpraksis"); a glued next
# word ("HaustEmnet") starts with a capital. It is plan text, a fact of the
# course, and stays in course_plan (course_plan_spec.md, decided 2026-10-19);
# the plan id and the sections leave it out (.drop_semester_values()).
.semester_label <- "(?i:semester|undervisning|oppstart|startsemester|eksamen)"
.season_list <- paste0("(?i:", .season_regex, "(?:[ \\t]*(?:,|og|and|eller|or|/|&)[ \\t]*",
                       .season_regex, ")*)")
.semester_value_regex <- paste0("(?<=", .semester_label, "[:\\s]{0,3})", .season_list, "(?!\\p{Ll})[.,]?[ \\t]*")
# In a sentence ("med oppstart høst. Det åpnes", "Skoleeksamen høst, 4 timer")
# the punctuation after the season (.,;:)) is the sentence's and stays, with the
# space before the season going: "med oppstart. Det åpnes". The whole list
# (atomic), not its first season before a comma ("Vurderingssemester Høst, Vår").
.semester_value_inline_regex <- paste0("(?<=", .semester_label, ")[ \\t]{1,3}(?>", .season_list, ")(?=[.,;:)])")

#' Semester values out of a text
#'
#' The season after a semester label goes (.semester_value_regex): the
#' semester fields of a facts box or an exam tab change with the year while
#' the plan stays the same, so the plan id leaves them out
#' (normalize_plan_text()), and in a section they are timing, not the
#' section's text (partition_sections()). course_plan keeps them.
#'
#' @param text Character vector of anonymized text.
#' @param keep_punct Whether the punctuation after a season within a line
#'   stays (.semester_value_inline_regex), for the sections; the plan id
#'   drops it with the season, as before 2026-10-30, so the ids stay.
#' @return The text without semester values, NA where nothing is left.
.drop_semester_values <- function(text, keep_punct = TRUE) {
  out <- if (keep_punct) stringr::str_remove_all(text, .semester_value_inline_regex) else text
  out <- stringr::str_remove_all(out, .semester_value_regex)
  changed <- !is.na(text) & out != text
  out[changed] <- out[changed] |>
    stringr::str_replace_all("(?m)[ \\t]+$", "") |>
    stringr::str_replace_all("\\n{3,}", "\n\n") |>
    stringr::str_trim()
  out[!is.na(out) & !nzchar(out)] <- NA_character_
  out
}

# A long-form date "7. juni 2016"; in a list the earlier ones may lack the
# year ("3. juli 2017, 19. april og 7. juni 2018").
.month_regex <- paste0("(?i:januar|februar|mars|april|mai|juni|juli|august|september|",
                       "oktober|november|desember|january|february|march|may|june|july|october|december)")
.long_date_regex <- paste0("\\d{1,2}\\.?[ \\t]*", .month_regex)
.long_dates_regex <- paste0("(?:", .long_date_regex, "(?:[ \\t]*\\d{4})?[ \\t]*(?:,|og|and)[ \\t]*)*",
                            .long_date_regex, "[ \\t]*\\d{4}")
# A full stop ending the line, removed with the date before it.
.eol_stop <- "(?:\\.(?=[ \\t]*(?:\\n|$)))?"
# The space before a removed date, season or e-mail goes with it, so no
# "Faget går ." or "studieadministrasjonen , før" is left.
.gap <- "[ \\t]*"
.case_break <- "(?<=\\p{Ll})(?=\\p{Lu})"
.clock_regex <- "(?:[01]\\d|2[0-3]):[0-5]\\d(?::[0-5]\\d)?"
# Clock times in other forms (decided 2026-11-02): after "kl."/"klokka" with
# minutes ("kl. 09.00", "kl.1500", "kl 9.45-11.30"), with am/pm ("3-6pm", "2–6
# p.m.", "9.30am") and, after an English preposition, a dotted time on the
# quarter hour ("at 12.00", "by 14.00"); not a dotted date ("ready by 01.06",
# "at 01.12."), an hour without minutes after "kl." ("kl. 12", also "class";
# but "kl. 17 - 20.00", a range ending in minutes, hvl) or a course code
# ("4PM42"). The preposition goes with the time ("innen kl. 12.00",
# "Deadline: 5 December at 12.00", "fra kl. 09.00 til kl. 13.00"), so no "at."
# or "fra til" is left; "fra mandag kl 12.00 til fredag kl 12.00"
# keeps its days. After "kl." a list of times goes with the first.
.hour <- "(?:2[0-3]|[01]?\\d)"
.kl <- "(?<!\\p{L})(?:[Kk]l\\.?|[Kk]lokk(?:a|en))[ \\t]*"
.clock_prep <- paste0("(?:(?<!\\p{L})(?i:at|by|from|until|till|before|after|between|fra|frå|til|innen|innan|",
                      "før|etter|mellom)[ \\t]+)?")
.clock_kl <- paste0(.kl, .hour, "(?:[.:]?[0-5]\\d(?![.:]?\\d|\\p{L})|(?=[ \\t]*[-–][ \\t]*", .hour, "[.:][0-5]\\d(?![.:]?\\d)))")
.clock_ampm <- paste0("(?<![\\d.,])", .hour, "(?:[.:][0-5]\\d)?(?:[ \\t]?[-–][ \\t]?", .hour, "(?:[.:][0-5]\\d)?)?",
                      "[ \\t]?(?:am|pm|AM|PM|a\\.m\\.|p\\.m\\.)(?![\\p{L}\\d])")
.clock_dot <- paste0(.hour, "\\.(?:00|15|30|45)(?![.:]?\\d)")
# The end of a range: "-16.00", "–15", " til kl. 13.00", " and 14:00".
.clock_end <- paste0("(?:[ \\t]*[-–][ \\t]*(?:", .kl, ")?", .hour, "(?:[.:]?[0-5]\\d)?(?![.:]?\\d)|",
                     "[ \\t]+(?i:and|og|to|til|until)[ \\t]+(?:", .kl, ")?(?:", .hour, "[.:][0-5]\\d(?![.:]?\\d)|",
                     .clock_regex, "))")
# A time zone after a time ("3-6pm CET (Central European Time)").
.clock_zone <- "(?:[ \\t]+(?:CET|CEST|GMT|UTC)\\b(?:[ \\t]*\\((?i:central european|greenwich|coordinated)[^)\\n]{0,30}\\))?)?"
# A list of times after the first ("kl 9.45-11.30, 12.15-14, og 14.15-16").
.clock_more <- paste0("(?:[ \\t]*(?:,[ \\t]*(?:og|and|&)?|og|and|&)[ \\t]*(?:", .kl, ")?", .hour, "[.:][0-5]\\d",
                      "(?![.:]?\\d)(?:[ \\t]*[-–][ \\t]*", .hour, "(?:[.:]?[0-5]\\d)?(?![.:]?\\d))?)*")
.weekday <- paste0("(?i:mandag|måndag|tirsdag|tysdag|onsdag|torsdag|fredag|lørdag|laurdag|søndag|",
                   "monday|tuesday|wednesday|thursday|friday|saturday|sunday)(?i:er|ar|ane|ene|en|s)?")
# A dotted range after a weekday ("Veiledende undervisningstid: Tirsdager
# 9.30 – 16.30", nmh, 2026-11-14); the weekday stays.
.clock_weekday <- paste0("(?<!\\p{L})(", .weekday, ")[ \\t]+",
                         .hour, "\\.[0-5]\\d[ \\t]*[-–][ \\t]*", .hour, "(?:[.:][0-5]\\d)?(?![.:]?\\d)")
# A lecturer in brackets after a session's topic, in a lecture schedule
# (uit history plans 2009, hiof, ntnu, usn; 2026-11-15): the brackets go,
# the topic stays. A title before the name ("(Professor Torgeir Welo)") and a
# second name ("(Stephen Ackroyd og Jan Moren)") go with it.
.paren_lecturer <- paste0("[ \\t]*\\((?:", .title_regex, "[ \\t]+)?", .name_regex,
                          "(?:[ \\t]+(?:og|and)[ \\t]+", .name_regex, ")?\\)")
# In a session's line: after a weekday, a week number or a day/month date
# opening the line, or under a line of only a weekday, its date and time
# ("Tuesday 13.01.09 12.15-14.00\nWhat is Sami history? (Henry Minde)",
# "Onsdag 14.1: Nasjonalstatar og demokrati (Narve Fulsås)", "2/3
# Skiftematerialet som kjelde (Blix Hagen).", "Week 34 (18 August): Kings
# and Vikings (Ola Nordmann)"), ending the line or before the next session ("(Henry Minde) Tuesday ...", flattened). Not after a
# section number ("10.5 Tests Concerning a Single Mean (Variance Known)").
.week_no <- "(?i:week|uke|veke)[ \\t]+\\d{1,2}"
.schedule_lecturer_regex <- paste0(
  "(?m)((?:^[ \\t]*", .weekday, "[ \\t\\d.:/–-]*\\n(?:[ \\t]*\\n)*|(?<!\\p{L})(?:", .weekday, "|", .week_no, ")(?!\\p{L})|",
  "^[ \\t]*\\d{1,2}/\\d{1,2}(?![\\d/]))[^\\n]*?)", .paren_lecturer,
  "(?=[ \\t.]*$|[ \\t]+(?:", .weekday, "|", .week_no, ")(?!\\p{L}))"
)
# A list of topics, each line ending with a lecturer in brackets: two or more
# lines in a row, blank lines between allowed ("1. Etikk og verdistyring (Jan
# Moren)\n2. Bedrifters samfunnsansvar (Juliane Riese)", hiof; "- TIØ5
# Optimering av transport (Bjørn Nygreen).", ntnu). A list of works, terms
# or places looks the same ("Hamlet (Penguin Classics)", "FEM (Finite Element
# Method)", "Førde (Campus Sogndal)"), so a name counts as a lecturer only
# with a title ("(prof. Signe Kjelstrup)"), or when the list names two or
# more and one of them recurs (a lecturer gives several sessions; one name
# recurring alone is a source: "(Shorter Norton)") or its lines open with a
# course part's code ("TIØ5", "TMM16"). Two different names without these
# stay (a known gap).
# A title and a name alone in brackets, anywhere: "Anvendt bergmekanikk
# (professor <name>), Industrimineraler (professor <name>)" in one line
# (ntnu topic lists, 65 plans), "sent to the course coordinator (professor
# <name>)" (uio; 2026-11-23). The title makes it a person, as in a list.
.paren_titled_regex <- paste0("[ \\t]*\\(", .title_regex, "[ \\t]+", .name_regex,
                              "(?:[ \\t]*(?:,|og|and)[ \\t]+(?:", .title_regex, "[ \\t]+)?", .name_regex, ")*\\)")
# A name in brackets after a role, with a place: "en invitert
# gjesteforeleser (<name>, Roskilde)" (uit 2008; 2026-11-25). The role stays,
# and so does a title alone in brackets ("a Lecturer (Assistant Professor) in ...").
.paren_role_name_regex <- paste0("(?<!\\p{L})((?i:gjeste)?(?i:", paste(.staff_roles, collapse = "|"), ")(?i:e|er|ar|en)?)",
                                 "[ \\t]*\\((?!", .title_regex, "[ \\t]*\\))", .names_regex, "(?:,[ \\t]*[^()\\n,]{1,40})?\\)")
.lecturer_list_line <- paste0("^[^\\n]*?\\S", .paren_lecturer, "[ \\t]*\\.?[ \\t]*$")
.lecturer_list_regex <- paste0("(?m)(?:", .lecturer_list_line, "\\n(?:[ \\t]*\\n)*)+", .lecturer_list_line)
.drop_lecturer_list <- function(block) {
  lines <- stringr::str_split(block, "\n")[[1]]
  names <- stats::na.omit(stringr::str_extract(lines, paste0(.paren_lecturer, "(?=[ \\t]*\\.?[ \\t]*$)")))
  if (!any(grepl(paste0("\\(", .title_regex), names, perl = TRUE)) &&
      (length(unique(names)) < 2 || !(anyDuplicated(names) || any(grepl("^[ \\t]*(?:-[ \\t]*)?\\p{Lu}{2,4}\\d{1,2}\\b", lines, perl = TRUE)))))
    return(block)
  stringr::str_remove_all(block, paste0("(?m)", .paren_lecturer, "(?=[ \\t]*\\.?[ \\t]*$)"))
}
# Approval and update dates in words: "godkjent i studieutvalget 14.
# november 2016", "endringer lagt inn 3. juli 2017 og 7. mai 2024",
# "Etablert av dekanen 3. juli 2013" (oslomet)
.approval_date_regex <- paste0(
  "((?<!\\p{L})(?i:godkjent|vedtatt|etablert|revidert|revisjon|foretatt|lagt inn|oppdatert|",
  "gjort tilgjengelig|sist endret)", .not_gov, "[^\\n.]{0,100}?)", .gap, "\\b", .long_dates_regex, .eol_stop)
# A session's or deadline's dates after its label: a day or day range with
# its month ("Undervisningsperiode\n23.-26. oktober 2023.", "21. september –
# 2. oktober 2020", "1. samling: 5.-6. september 2022", "The dates for the
# course are 15-16 September", "Påmeldingsfrist 13. september 2025.",
# "tilgjengelig innen 1. juni 2020") or a month and year ("oppstartsamling i
# oktober 2015"). The date follows the
# label as its value (after a colon, "is"/"er", which go with it, or on the
# next line) or, with a year from 2000, up to 40 characters later ("Oppstart
# med digital undervisning 9. februar 2021"); a date with an earlier year is
# content ("Oppstart av krigen 9. april 1940"). The label stays. A session's
# dates go without a year too ("Dato: 4.-6. desember"): they belong to one
# offering. A deadline's only with one: a yearless deadline recurs every
# year ("Søknadsfrist\n1. juni for emner som tilbys i høstsemesteret", uit;
# "Innleveringsfrister: 1. juni og 15. desember", uio; MF's "trekkfristen 1.
# mai/1. november") and whether it stays waits on a decision (2026-11-11).
.label_day <- "(?<![\\d.])\\d{1,2}(?:\\.|st|nd|rd|th)?"
.label_day_month <- paste0(.label_day, "(?:[ \\t]*[-–][ \\t]*", .label_day, ")?[ \\t]*", .month_regex, "(?!\\p{L})",
                           "(?:[ \\t]*[-–][ \\t]*", .label_day, "[ \\t]*", .month_regex, "(?!\\p{L}))?")
.label_year <- "[ \\t]+20\\d{2}\\b"
.label_dated <- paste0("(?:", .label_day_month, ",?|(?<!\\p{L})", .month_regex, ")", .label_year)
.label_date <- paste0("(?:", .label_day_month, "(?:,?", .label_year, "|(?!,?[ \\t]*\\d{3}))|(?<!\\p{L})",
                      .month_regex, .label_year, ")")
.label_sep <- "[ \\t]*(?:,|og|and|&|/)[ \\t]*"
.label_prep <- "(?:[ \\t]+(?i:i|in|inn[ae]n|by|on|før|fra|frå|from|is|are|er|var|was))?"
.label_date_regex <- function(labels, dates) paste0(
  "((?<!\\p{L})(?i:", labels, ")(?!\\p{L})", .not_gov, "(?:[ \\t]*:?[ \\t]*\\n[ \\t]*|[ \\t]*:|[^\\n.]{0,40}?(?=",
  .label_prep, .gap, .label_dated, "))?)", .label_prep, .gap, dates, .eol_stop)
.session_date_regex <- .label_date_regex(
  "undervisningsperioden?|dato(?:er|ar)?(?=[ \\t]*(?::|for\\b))|samling(?:er|ar)?|oppstart(?:samling)?|dates? for the course|course dates?",
  paste0(.label_date, "(?:", .label_sep, .label_date, ")*"))
.deadline_date_regex <- .label_date_regex(
  "(?:påmeldings|søknads|registrerings|innleverings)?frist(?:en|er|ar|ane|ene)?|deadline|tilgjengelig(?=[ \\t]+inn[ae]n)",
  paste0("(?:", .label_date, .label_sep, ")*", .label_dated))

# A link's digits are part of its address, not a date, year or time
# ("...arkiv%20(01.12.2016).pdf", oslomet; ".../Rapport_UDA_7.6.2011.pdf",
# hiof), nor is a video's running time in brackets after it
# ("https://www.youtube.com/watch?v=... (16:00)", nla): the date and time
# rules see them as private-use characters, the letters stay, so a
# government document named in a link still guards a date (.not_gov).
.link_regex <- "(?:https?://|(?<![\\w.@/])www\\.)[^\\s<>\"]+(?:[ \\t]+\\(\\d{1,2}:\\d{2}(?::\\d{2})?\\))?"
.digits <- "0123456789"
.masked_digits <- intToUtf8(0xE000 + 0:9)
.mask_link_digits <- function(txt) stringr::str_replace_all(txt, .link_regex, \(u) chartr(.digits, .masked_digits, u))
.unmask_digits <- function(txt) chartr(.masked_digits, .digits, txt)
# A scripture reference is a book and chapter:verse, not a clock time
# ("Genesis (11:27-12:9)", "Matt 13:10-17", "1. Mos 12:1-9; 22:1-19", "Sure
# 18:65", fjellhaug, 2026-11-26): its digits are masked like a link's. A
# book is a Norwegian or English name or abbreviation with a capital, with
# a number before it ("1. Mos", "2 Kor", "II Kings"); a list of references
# after it (";", ",", "og"/"and") goes with it. The first reference after
# the book has a colon, so "Rom 101, 12:15-14:00" (a room, then a time) is
# no reference.
.scripture_books <- paste0(
  "(?:Mos(?:ebok)?|Jos(?:va)?|Dom(?:mer(?:ne)?)?|Rut|Sam(?:uel)?|Kong(?:ebok)?|Krøn(?:ikebok)?|Esra|",
  "Neh(?:emja|emiah)?|Est(?:er|her)?|Esth|Job|Sal(?:me(?:r|ne)?|menes bok)?|Ordspr?(?:åkene)?|",
  "Fork(?:ynneren)?|Høys(?:angen)?|Jes(?:aja)?|Jer(?:emia|emiah)?|Klag(?:esangene)?|Esek(?:iel)?|",
  "Dan(?:iel)?|Hos(?:ea)?|Joel|Amos|Obad(?:ja|iah)?|Jona[h]?|Mi(?:ka|cah)|Nah(?:um)?|Hab(?:akkuk)?|",
  "Sef(?:anja)?|Hag(?:gai)?|Sak(?:arja)?|Mal(?:aki|achi)?|Matt(?:eus|hew)?|Mt|Mark(?:us)?|Mk|",
  "Luk(?:as|e)?|Lk|Joh(?:annes|n)?|Jn|Apg|Acts|Rom(?:erbrevet|ans)?|Kor(?:inter(?:brev(?:et)?)?)?|",
  "Corinthians|Cor|Gal(?:ater(?:brevet)?|atians)?|Ef(?:es(?:er(?:brevet)?)?)?|Eph(?:esians)?|",
  "Fil(?:ipper(?:brevet)?)?|Phil(?:ippians)?|Kol(?:osser(?:brevet)?)?|Col(?:ossians)?|",
  "Tess(?:alonikerbrev(?:et)?)?|Thess(?:alonians)?|Tim(?:oteus(?:brev(?:et)?)?|othy)?|Tit(?:us)?|",
  "Filem(?:on)?|Philem(?:on)?|Hebr?(?:eerbrevet|ews)?|Jak(?:obs brev)?|Jas|James|Pet(?:er)?|",
  "Jud(?:as|e)?|Åp(?:enbaringen|b)?|Rev(?:elation)?|Gen(?:esis)?|Ex(?:od(?:us)?)?|Lev(?:iticus)?|",
  "Num(?:bers)?|Deut(?:eronomy)?|Josh(?:ua)?|Judg(?:es)?|Ruth|Kings|Kgs|Chr(?:on(?:icles)?)?|",
  "Ezra|Ps(?:a|s|alms?)?|Prov(?:erbs)?|Eccl?(?:esiastes)?|Isa(?:iah)?|Lam(?:entations)?|",
  "Ezek(?:iel)?|Zeph(?:aniah)?|Zech(?:ariah)?|Sir(?:ak|ach)?|Makk|Macc|Sur(?:e|a|ah))(?!\\p{L})")
.scripture_unit <- paste0("\\d{1,3}(?::\\d{1,3}[a-f]?)?(?:[ \\t]*[-–][ \\t]*\\d{1,3}(?::\\d{1,3}[a-f]?)?)?",
                          "(?![\\d\\p{L}]|[.:]\\d)")
.scripture_regex <- paste0("(?<![\\p{L}\\d])(?:[1-5]\\.?[ \\t]?|I{1,3}[ \\t]+)?", .scripture_books,
                           "\\.?[ \\t\\u00a0]*\\(?[ \\t]*(?=\\d{1,3}:\\d)", .scripture_unit,
                           "(?:(?:[ \\t]*[;,][ \\t]*|[ \\t]+(?:og|and|&)[ \\t]+)", .scripture_unit, ")*")
.mask_scripture_digits <- function(txt) stringr::str_replace_all(txt, .scripture_regex, \(u) chartr(.digits, .masked_digits, u))

.anon_generic <- function(txt) {
  txt |>
    # Remove "Sist hentet/henta fra/frå FS..." timestamp
    stringr::str_remove_all("Sist hent(?:et|a) fr(?:a|å) FS \\(Felles studentsystem\\)[^\n]*") |>
    # Remove email addresses, with their brackets: "Ta kontakt med (x@uio.no)",
    # and two glued by a link label ("x@uib.noX@uib.no", uib): an address ends
    # at a word boundary or where a capital follows a small letter
    stringr::str_remove_all("\\s*\\(\\s*[\\w.+-]+@[\\w.-]+\\.[a-zA-Z]{2,}\\s*\\)") |>
    # or by a full stop ("x@ift.uib.no.x@gfi.uib.no"): not before an "@"
    stringr::str_remove_all(paste0(.gap, "(?:\\b|", .case_break, ")[\\w.+-]+@[\\w.-]+\\.[a-zA-Z]{2,}?(?:\\b(?!@)|",
                                   .case_break, ")")) |>
    stringr::str_remove_all(.openurl_regex) |>
    stringr::str_remove_all(.user_ip_regex) |>
    # Remove staff list lines "- Ola Nordmann (Emneansvarlig)"
    stringr::str_remove_all(.staff_line_regex) |>
    # Remove role + name lines "Emneleder Ola Nordmann"
    stringr::str_remove_all(.role_name_line_regex) |>
    # and "Emneansvarlig\n\nOla Nordmann", a role heading over a name line
    stringr::str_remove_all(.role_heading_name_regex) |>
    # and "Course leader: Ola Nordmann (PRIO)", an English label over the line
    stringr::str_remove_all(.en_role_line_regex) |>
    # and "Lærere: Ola Nordmann (kursansvarlig), Kari Nordmann"
    stringr::str_remove_all(.no_staff_label_line_regex) |>
    # Remove signature lines "17.03.20 Ola Nordmann, dekan"
    stringr::str_remove_all(.signature_line_regex) |>
    # and "Kari Nordmann, professor in textile"
    stringr::str_remove_all(.name_title_line_regex) |>
    # and "Ola Nordmann\nInstituttnestleder"
    stringr::str_remove_all(.name_role_lines_regex) |>
    # Keep the role, drop the name: "Godkjent av dekan Ola Nordmann"
    stringr::str_replace_all(.approved_by_name_regex, "\\1\\2\\3") |>
    # "... og foreleser og kursansvarlig er Ola Nordmann." whole, then
    # "faglærer Ola Nordmann" anywhere in a line
    stringr::str_remove_all(.role_sentence_regex) |>
    stringr::str_remove_all(.role_clause_regex) |>
    stringr::str_replace_all(.input_from_regex, "\\1\\2") |>
    stringr::str_replace_all(.role_name_inline_regex, "\\1") |>
    # lecturers in brackets in a lecture schedule or a list of topics
    stringr::str_replace_all(.schedule_lecturer_regex, "\\1") |>
    stringr::str_replace_all(.lecturer_list_regex, \(m) vapply(m, .drop_lecturer_list, "", USE.NAMES = FALSE)) |>
    stringr::str_remove_all(.paren_titled_regex) |>
    stringr::str_replace_all(.paren_role_name_regex, "\\1") |>
    # Remove phone numbers: +47 XX XX XX XX, Tlf: XXXXXXXX, telefon: XX XX XX XX
    stringr::str_remove_all("(?i)(?:tlf|telefon)\\.?\\s*:?\\s*(?:\\+47\\s*)?\\d[\\d ]{6,}") |>
    stringr::str_remove_all("\\+47\\s*\\d[\\d ]{6,}") |>
    # the digits of links and scripture references are hidden from the date
    # and time rules below
    .mask_link_digits() |>
    .mask_scripture_digits() |>
    # Remove Norwegian date-time format: "12. feb. 2026 02:50:04"
    stringr::str_remove_all("\\d{1,2}\\.\\s*(?:jan|feb|mar|apr|mai|jun|jul|aug|sep|okt|nov|des)\\.?\\s*\\d{4}\\s*\\d{2}:\\d{2}(?::\\d{2})?") |>
    # Date and year rules keep a government document's dates (.not_gov).
    # Remove 2-digit season+year patterns (e.g. "Høst23", "Vår 22"), not
    # credits ("Høst 10 stp")
    stringr::str_remove_all(.not_gov_rule(paste0(.gap, "(?i:høst|vår|haust|autumn|spring)"),
      "(?:\\s*|-)\\d{2}\\b(?![ \\t]*(?i:stp|sp|studiepoeng|ects|credits)\\b)")) |>
    # Remove season words in semester context (next to year or semester keywords)
    # e.g. "Høst 2024", "2024 Vår", "Undervisningssemester: Vår", "Semester: Autumn"
    # Must run BEFORE year removal so "Høst 2024" matches as a unit
    # Preserves "vår" meaning "our" in normal prose
    # also inflected / run together: "høsten 2025", "våren2026",
    # "høstsemesteret 2019"; with a dash, comma or colon before it and
    # a list after it ("15 stp, høst 2019 og vår 2020", "Naturfag 5-10 -
    # høst 2020", "MERK: Våren 2021: Skriftlig") and a colon closing the line
    # ("Høst 2024:"). A season after "tidlig"/"early" or in "høst- og
    # vårsemester 2016" keeps its word, the year goes ("foregår i høst- og
    # tidlig vårsemester"); a preposition before a semester heading a label
    # goes with it ("Tema for høst 2024: Diamonds" -> "Tema: Diamonds").
    stringr::str_replace_all(paste0("((?<!\\p{L})(?i:tidlig|tidleg|sein|sent|early|late)[ \\t]+(?i:", .season_regex,
                                    ")|\\p{L}[-–][ \\t]+(?i:og|and)[ \\t]+(?i:", .season_regex, "))[ \\t]*\\d{4}\\b"), "\\1") |>
    stringr::str_remove_all(.not_gov_rule("[ \\t]+", paste0("(?i:for|i|in)(?=[ \\t]+(?i:", .season_regex,
                                                            ")[ \\t]*\\d{4}[ \\t]*:)"))) |>
    stringr::str_remove_all(.not_gov_rule(
      paste0("(?:[ \\t]*[-–,:])?", .gap, "\\b", .course_start, "(?i:", .season_regex, "(?:[ \\t]+semester)?)"),
      paste0("\\s*\\d{4}\\b(?:[ \\t]*(?:,|og|and|[-–/])[ \\t]*(?i:", .season_regex, ")\\s*\\d{4}\\b)*",
             "(?::(?=[ \\t]*(?:\\n|$)))?"))) |>
    stringr::str_remove_all(.not_gov_rule(paste0(.gap, "\\d{4}"), "\\s+(?i:høst|vår|haust|autumn|spring|sommer|summer)")) |>
    # Semester codes: "Pensumliste for H2025-V2026", "Engelskdidaktikk - H23",
    # "(MG1NA1) H2018 Notodden", "H23: Undervisningen ..."
    stringr::str_remove_all(.not_gov_rule(
      "[ \\t]*[-–]?[ \\t]*\\b[HV]", "(?:19|20)?\\d{2}(?:[-/][HV](?:19|20)?\\d{2})?\\b:?")) |>
    # a line left bare by the removal of its semester ("Pensumlista for høsten 2025.",
    # "Core literature for fall 2024.", "Kjernelitteratur for våren 2025.",
    # "Anbefalt litteratur for høsten2025.", nih)
    stringr::str_remove_all(paste0("(?m)^[ \\t]*(?:Pensumlist\\w*|(?:\\p{Lu}\\p{Ll}+[ \\t]+)?\\p{L}*(?i:litteratur|literature))",
                                   " for\\.?[ \\t]*(?:\\n|$)")) |>
    # Approval and update dates in words, twice for a second date on a
    # stamp line ("godkjent av utdanningsutvalget 3. mai 2018 og på fullmakt
    # av leder i utdanningsutvalget 4. mars 2019")
    stringr::str_replace_all(.approval_date_regex, "\\1") |>
    stringr::str_replace_all(.approval_date_regex, "\\1") |>
    stringr::str_replace_all(.session_date_regex, "\\1") |>
    stringr::str_replace_all(.deadline_date_regex, "\\1") |>
    # A deadline after "by" with its year, month or day first: "Minimum 50
    # titles by January 14, 2026", "framing by 30 April 2026" (aho PhD
    # courses, 2026-11-23); "by" goes with it. A yearless one ("submitted by
    # May 15th", "Submit by 15 October.") recurs every year and stays, as
    # after a deadline label. Lower-case "by" only, so a sentence opened by
    # "By May 1, 2026, ..." stays; Norwegian "by" (town) before a date with
    # a year would also go.
    stringr::str_remove_all(.not_gov_rule(paste0(.gap, "(?<!\\p{L})by"), paste0(
      "[ \\t]+(?:", .month_regex, "[ \\t]+\\d{1,2}(?:st|nd|rd|th)?,?|\\d{1,2}(?:st|nd|rd|th)?\\.?[ \\t]+", .month_regex,
      ",?)[ \\t]+20\\d{2}\\b"))) |>
    # a revision stamp alone on its line ("Revised May 2019", nla)
    stringr::str_remove_all(paste0("(?m)^[ \\t]*(?i:revised|updated|last updated)[ \\t]+", .month_regex,
                                   "[ \\t]+20\\d{2}\\.?[ \\t]*(?:\\n|$)")) |>
    # dd.mm.yy or month and year after an approval: "Godkjent 9.3.21.",
    # "Emneplan godkjent 25.03.25", "Godkjent av instituttleder 18.10.22",
    # "Godkjent desember 2017." (usn), and any zero-padded one ("Oppsatt
    # skoleeksamen 16.12.20"), not in a file name ("rapport-24.06.16.pdf")
    stringr::str_replace_all(paste0(
      "((?<!\\p{L})(?i:godkjent)", .not_gov, "(?:[ \\t]+(?i:emneplan|av [^\\n]{0,30}?))?:?)[ \\t]+",
      "(?:\\d{1,2}\\.\\d{1,2}\\.\\d{2}(?![\\d/]|\\.\\w)|", .month_regex, "[ \\t]+\\d{4}\\b)", .eol_stop), "\\1") |>
    # A change-log entry's date with its colon or dash: "November 2020:
    # Endring i forkunnskapskrav", "November 2021 - Endret på ...",
    # "27.08.2020: Endring ..." (usn, hiof); not "April 1940:" in a timeline
    stringr::str_remove_all(paste0(
      "(?m)^[ \\t]*(?:", .month_regex, "[ \\t]+20\\d{2}|\\d{1,2}\\.\\d{1,2}\\.(?:\\d{4}|\\d{2}))",
      "[ \\t]*(?::|[-–](?=[ \\t]))[ \\t]*")) |>
    stringr::str_remove_all(.not_gov_rule(
      paste0(.gap, "(?<![\\d./])(?:0[1-9]|[12]\\d|3[01])"), paste0("\\.(?:0[1-9]|1[0-2])\\.\\d{2}(?![\\d/]|\\.\\w)", .eol_stop))) |>
    # and an unpadded one alone in a table cell ("1.8.25", inn's credit-overlap
    # table); not in prose ("Fra 1.1.16 ble rekvireringsrett ... utvidet")
    stringr::str_remove_all("(?<=\\t)\\d{1,2}\\.\\d{1,2}\\.\\d{2}(?=[ \\t]*(?:\\t|\\n|$))") |>
    # Remove dates: dd.mm.yyyy; not inside a path or number, not a
    # regulation's date ("forskrift 28.10.2020 nr. 2474"), and not a
    # reference's publication date after a comma ("Razsviet, 4.11.1923";
    # "SSB, 07.06.2023,") or in brackets before its title or source ("Dann,
    # Moshe (18.11.2014) Should Jews ...", "SSB (25.11.2016): SSB: ...");
    # a range is one date ("27.05.2024 –31.05.2024")
    stringr::str_remove_all(.not_gov_rule(paste0(.gap, "(?<![\\d./]|,[ \\t])(?!(?<=\\()\\d{1,2}\\.\\d{1,2}\\.\\d{4}\\)[.:,]?",
                                                 "[ \\t]+[\\p{Lu}«\"“])\\d{1,2}"), paste0(
      "\\.\\d{1,2}\\.\\d{4}(?:[ \\t]*[-–][ \\t]*\\d{1,2}\\.\\d{1,2}\\.\\d{4})?",
      "(?![\\d/]|[ \\t]*nr\\.?[ \\t]*\\d)"))) |>
    # Remove years in administrative contexts only (content years like "etter 1945" preserved)
    # Blanket year removal for dedup lives in normalize_plan_text()
    # Admin keywords + year: "Opprettet 2020" → "Opprettet", "Gyldig fra 2023" → "Gyldig fra"
    stringr::str_replace_all(.not_gov_rule(paste0(
      "((?i:opprettet|oppdatert|revidert|vedtatt|godkjent|gjeldende(?: fra)?|gyldig(?: fra)?|",
      "sist (?:endret|revidert|oppdatert)))"), "\\s+\\d{4}\\b"), "\\1") |>
    # The years of a quality system's period: "Kvalitetssikringssystem for
    # Høyskolen Barratt Due 2023-2027" (barrattdue, 2026-11-21); not
    # consecutive, so the academic-year rule below keeps them
    stringr::str_replace_all("((?i:kvalitets(?:sikrings)?system)[^\\n.]{0,60}?)[ \\t]+20\\d{2}[ \\t]*[-–][ \\t]*20\\d{2}\\b", "\\1") |>
    # A change's month and year: "Emnets tittel ble endret i juni 2019." (onh,
    # 2026-11-21), "Litteraturlisten er sist revidert i mars 2019." (hiof,
    # 2026-11-23); a law's revision keeps it (.not_gov)
    stringr::str_replace_all(paste0("((?<!\\p{L})(?:(?i:ble|blei|vart|was) (?i:endret|endra|changed)|",
                                    "(?i:sist (?:revidert|endret|oppdatert)))", .not_gov, ")[ \\t]+(?i:i|in)[ \\t]+",
                                    .month_regex, "[ \\t]+20\\d{2}\\b"), "\\1") |>
    # The year after week numbers in a schedule: "Samling 4: veke 3 (2023)",
    # "Uke 44 og uke 4 (2017)" (hivolda); the weeks stay
    stringr::str_replace_all(paste0(
      "((?<!\\p{L})(?i:veke|veka|veker|uke|uka|uker|weeks?)[ \\t]+\\d{1,2}(?:[ \\t]*(?:,|og|and|[-–])[ \\t]*",
      "(?:(?i:veke|uke|week)[ \\t]+)?\\d{1,2})*)[ \\t]*\\((?:19|20)\\d{2}\\)"), "\\1") |>
    # Remove academic year ranges: "2023/2024", "2023/24", "2019 — 2020" (nla);
    # not year paths in links ("files/2019/06/27/", "dokumentserien/2020-2021/",
    # "m5glu-fagplan-engelsk-2018-2019") or DOIs, or ISO dates ("2001-02-01"),
    # or a condition (.condition_year), or a range in running text
    # (.running_text_year); "i"/"in" before it goes with it ("vurdering også i
    # 2026/27." -> "vurdering også.", "vil i 2007/2008 koste" -> "vil koste")
    stringr::str_replace_all(.not_gov_rule(paste0(.gap, "(?:(?<!\\p{L})in?[ \\t]+)?(?<![/\\w.]|\\w-)", .running_text_year, .event_year, "\\d{4}", .condition_year),
                                           paste0("[ \\t]?/[ \\t]?\\d{2,4}\\b(?!/|[-–]\\d)", .or_later)),
                             .drop_academic_year) |>
    stringr::str_replace_all(.not_gov_rule(paste0(.gap, "(?:(?<!\\p{L})in?[ \\t]+)?(?<![/\\w.]|\\w-)", .running_text_year, .event_year, "\\d{4}", .condition_year),
                                           paste0("\\s?[-–—]\\s?\\d{2,4}\\b(?!/|[-–]\\d)", .or_later)),
                             .drop_academic_year) |>
    # A time between "between"/"and" and "at"/"on" goes with the "at"/"on":
    # "held between 09:00 at the first day of examination and 14:00 on the
    # third day" -> "held between the first day of examination and the third day"
    stringr::str_remove_all(paste0("(?<=\\b(?i:between|and))[ \\t]+(?:", .clock_regex, "|", .clock_kl, "|",
                                   .clock_ampm, "|", .clock_dot, ")[ \\t]+(?i:at|on)(?=[ \\t])")) |>
    # A programme line opened by its time ("Kl 09.00-09.45: Kliniske ...")
    stringr::str_remove_all(paste0("(?m)^[ \\t]*", .clock_kl, .clock_end, "?[ \\t]*:[ \\t]*")) |>
    # Clock times after "kl.", with am/pm, and dotted after an English
    # preposition (.clock_kl, .clock_ampm, .clock_dot), with the preposition;
    # each leaves a mark (\001) for the comma cleanup below
    stringr::str_replace_all(paste0(.gap, .clock_prep, .clock_kl, .clock_end, "?", .clock_more, .clock_zone), "\001") |>
    stringr::str_replace_all(paste0(.gap, .clock_prep, .clock_ampm, .clock_zone), "\001") |>
    stringr::str_replace_all(.clock_weekday, "\\1\001") |>
    # A range of bare hours before "hver"/"every" and a weekday, with the
    # preposition: "Forelesning fra 9-12 hver mandag formiddag" ->
    # "Forelesning hver mandag formiddag" (aho, 2026-11-23); a count of the
    # same shape ("grupper fra 3-5 hver mandag") would go too.
    stringr::str_replace_all(paste0(.gap, "(?<!\\p{L})(?i:fra|frå|from)[ \\t]+", .hour, "[ \\t]*[-–][ \\t]*", .hour,
                                    "(?![\\d.:])(?=[ \\t]+(?i:hver|kvar|every)[ \\t]+", .weekday, "(?!\\p{L}))"), "\001") |>
    stringr::str_replace_all(paste0(.gap, "(?<!\\p{L})(?i:at|by|from|until|till|before|after|between)[ \\t]+",
                                   .clock_dot, .clock_end, "?", .clock_zone), "\001") |>
    # Remove clock times "09:00", "23:59:59", with a preposition before; not
    # running times ("Lengde: 2:19", "[20:28]", "Mer Film, 2:30, 2022,",
    # "1:00:09"), verses ("Sure 3:30"), volume:pages, ISBN-10 or ratios
    # ("60:40") or a malformed date ("Lesedato: 12:05.20"); a range is one
    # time ("14:30-15:30", "09:00 til 15:00")
    stringr::str_replace_all(paste0(.gap, .clock_prep, "(?<!\\[|Total Pages |[\\d:])", .clock_regex,
                                   .clock_end, "?\\b",
                                   "(?!\\]|\\.\\d|,[ \\t]*(?:19|20)\\d{2}\\b)", .clock_zone), "\001") |>
    # a comma left before a full stop, comma or bracket by a removed time
    # goes ("over to dager, fra kl. 09.00 til 15.00." -> "over to dager.")
    stringr::str_remove_all("(?m),[ \\t]*\001(?=[ \\t]*(?:[.,;:)]|$))") |>
    stringr::str_remove_all("\001") |>
    .unmask_digits() |>
    # Brackets emptied by the removals above: "Meld. St. 16 ()", "by (3:00 p.m.)",
    # "(10 ECTS)(spring 2014)"; code such as "print()" has no space or bracket
    # before and stays
    stringr::str_remove_all("(?:[ \\t]+|(?<=\\)))\\([ \\t]*\\)") |>
    # Remove JS artifacts
    stringr::str_remove_all("function\\s*\\([^)]*\\)\\s*\\{[^}]*\\}") |>
    stringr::str_remove_all("\\$\\([^)]+\\)\\.[^;]+;") |>
    # Light whitespace cleanup: collapse 3+ newlines to 2, trim trailing spaces per line
    stringr::str_replace_all("(?m)[ \\t]+$", "") |>
    stringr::str_replace_all("\\n{3,}", "\n\n") |>
    stringr::str_trim()
}


# --- Check of the shareable files ---

# Approvers' names in layouts the anonymizer has no rule for, found by the
# check only (usn health and social science pages, harvest of 2026-10-28,
# before the whole approval block went): a name with a role after it ("24.11.21
# Kari Nordmann, Instituttleder, Institutt for ...", "Kari Nordmann
# instituttnestleder IHSV", "Kari Nordmann, Programme Coordinator") or a unit
# on the next line; a name after "godkjent av" or "visedekan", directly, after a
# date or after a role phrase ending in a comma ("Emneplan godkjent 3.nov. 2023
# Kari Nordmann", "godkjent av visedekan for profesjonsutdanning, Kari
# Nordmann"); a name alone on a line under an approval heading. Names are
# joined by spaces, not tabs, so table rows are no names. Not "revidert av",
# which credits a book's revisers in reading lists, and not a role word that
# begins a name in an author list ("Ola Dahl, Dean Nordmann, Kari Berg").
# Also a name and role signing a change after a slash ("Lagt inn i
# emneplanmal / Kari Nordmann, programkoordinator", usn); not a font ("godkjent
# paper på 10 sider (12 punkts skrift, Times New Roman", uit) a test ("godkjent Norsk Fonemtest") or a college
# ("approved by Harstad University College").
.check_space <- "[ \\x{00A0}]"
.check_name <- paste0(.name_part, "(?:", .check_space, "+\\p{Lu}\\p{Ll}{0,2}\\.)*(?:",
                      .check_space, "+(?:", .name_particle, .check_space, "+){0,2}", .name_part, ")+")
.approver_roles <- paste0("(?i:", paste(c(
  .signature_roles, "(?:institutt)?nestle(?:d|i)[ea]r", "studiele(?:d|i)[ea]r", "le(?:d|i)[ea]r for",
  "studiekoordinator", "programkoordinator", "program(?:me)? coordinator", "emneansvarle(?:g|ig)",
  "visedekan", "viserektor", "vice[- ]dean", "vice[- ]rector", "head of department"),
  collapse = "|"), ")(?!\\p{L})")
.approver_patterns <- c(
  name_approver_role = paste0("(?m)(?:^[^\\n]{0,30}?|/\\h*)", .check_name, "(?:[\\h,/]+", .approver_roles,
                              "(?!\\h+\\p{Lu}\\p{Ll}+,)|\\h*\\n\\h*(?:", .approver_roles, "|(?:Institutt|Fakultet) for))"),
  approved_by_name = paste0(
    "(?i:(?:(?:godkjent|akkreditert)", .check_space, "+(?:av|ved)|revidert", .check_space, "+ved)(?:",
    .check_space, "+\\p{Ll}+){0,3}|godkjent|akkreditert|visedekan|viserektor)(?!\\p{L})",
    "(?:[^\\n\\p{Lu}]{0,60}?,|", .check_space, "[\\h\\d./-]*(?:\\p{Ll}{3,5}\\.[\\h\\d.]*)?)",
    .check_space, "*(?!Ikke\\b|Times New Roman\\b|Norsk\\b|Eksamenssystem\\b)", .check_name,
    "|(?i:approved", .check_space, "+by)(?:", .check_space, "+the", .check_space,
    "+(?i:dean|vice-dean|rector))?[\\h,]+(?!", .name_part, "\\h+(?:University|College)\\b)", .check_name),
  approval_heading_name = paste0(
    "(?m)^\\h*(?i:godkjent|approved)(?:", .check_space,
    "+(?i:emneplan|studieplan|course plan|programme plan|av|by))?[\\h:]*$",
    "(?:\\n\\h*(?=\\n))*(?:\\n\\h*\\S[^\\n]*){0,5}?\\n[^\\n\\p{L}]{0,25}", .check_name,
    "\\h*(?:\\p{Lu}{2,6})?[\\h.]*$")
)

# What the anonymizer removes, as patterns to look for in its output, and the
# approver layouts above. A hit in data/processed/ means a text there did not
# pass through anonymize_text(), or holds a name no rule removes.
.personal_data_patterns <- c(
  email     = "[\\w.+-]+@[\\w-]+(?:\\.[\\w-]+)*\\.[a-zA-Z]{2,}",
  phone     = "(?i)(?:\\+47[ \\t]*\\d[\\d \\t]{6,}|(?:tlf|telefon)\\.?[ \\t]*:?[ \\t]*\\d[\\d \\t]{6,})",
  ip        = .user_ip_regex,
  staff     = .staff_line_regex,
  role_name = .role_name_line_regex,
  role_heading_name = .role_heading_name_regex,
  no_staff_label = .no_staff_label_line_regex,
  uib_staff_block = .uib_staff_block_regex,
  uib_staff_line = .uib_staff_line_regex,
  role_name_inline = .role_name_inline_regex,
  name_role_lines = .name_role_lines_regex,
  signature = .signature_line_regex,
  name_title = .name_title_line_regex,
  .approver_patterns
)

#' Personal data left in data files
#'
#' @param files RDS files holding a data frame; every character column is
#'   scanned but DBH's names (`*_name`: "Sensor Innovation Project" is a
#'   course, not a sensor, 2026-11-16).
#' @return Tibble `file`, `column`, `pattern`, `n` (rows with a match) and
#'   `example` (the first match); no rows when nothing is found.
personal_data_in <- function(files) {
  dplyr::bind_rows(personal_data_in_frame(data.frame(), NA_character_),
                   lapply(files, function(f) personal_data_in_frame(readRDS(f), f)))
}

# personal_data_in() of one data frame `df`, reported under the name `file`.
personal_data_in_frame <- function(df, file) {
  found <- list()
  for (col in setdiff(names(df)[vapply(df, is.character, logical(1))], grep("_name$", names(df), value = TRUE))) {
    for (p in names(.personal_data_patterns)) {
      hit <- which(grepl(.personal_data_patterns[[p]], df[[col]], perl = TRUE))
      if (length(hit) == 0) next
      found[[length(found) + 1]] <- tibble::tibble(
        file = file, column = col, pattern = p, n = length(hit),
        example = stringr::str_extract(df[[col]][hit[1]], .personal_data_patterns[[p]]))
    }
  }
  dplyr::bind_rows(tibble::tibble(file = character(), column = character(),
                                  pattern = character(), n = integer(),
                                  example = character()), found)
}
