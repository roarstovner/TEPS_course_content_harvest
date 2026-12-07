# R/institution_config.R
# Single source of truth for all institution configuration.
# Each institution declares its harvesting strategy, the page part that holds
# the plan (`selector`, minus `exclude`), how a plan's year is known
# (`plan_years`), pre/post processing functions, fetch overrides, and how the
# plan is read into sections (`section_*`; see R/blocks.R).
#
# facts: the elements that hold the title, course code and facts box (CSS, or
#        XPath when it starts with "/"; in nla's JSON the parts "title" and
#        "table"), and parts in no section that change from year to year
#        while the plan stays the same (programme and subject lists,
#        admission flags, stock evaluation text). Their text is in
#        course_plan but in no section, not in the plan id (a campus or
#        programme list that changes from year to year does not make a new
#        plan) and not counted by the shell rule (course_plan_spec.md). In pages read as text (usn, steiner, uis
#        PDFs) they are the lines before the plan (.text_header() in
#        R/blocks.R).
#
# plan_years: "url"     the URL holds the year (and semester), so every DBH
#                       year is harvested (nla: the academic year, and the
#                       page's JSON holds that year's plan only);
#             "current" the site shows only the plan in force when the page is
#                       fetched, so a harvest gives the plan of that academic
#                       year only.
#
# page_term: function(html) giving the start semester of the plan version a
#            page shows, where the page says so, as semester_term() (inn: the
#            selected start semester; nord, uis: only an academic year, which
#            counts as its autumn); an offering whose page shows a version
#            that starts after the offering's semester gets no plan (a later
#            version, course_plan_spec.md). inn, nord, uis, hiof, hvl (the
#            semester a course is first taught).
# page_end_term: function(html) giving the last semester the version a page
#            shows is for; an offering after it gets no plan (an earlier
#            version). hiof: a page for one semester or for two
#            ("Høst 2013–Vår 2014", which serves the spring offering too).
#
# url_year: "academic"  the URL's year is the academic year the page is for
#                       (ntnu, hvl, oslomet: "/2025" is 2025/26; uis: the
#                       semester menu's "2025 - 2026"), so a spring or
#                       summer offering reads the year before, and
#                       read_harvest() gives an offering the page fetched for
#                       its course and academic year, whichever offering it
#                       was fetched for.
#
# request_delay: seconds between requests to the site (default 3-5,
#                DEFAULT_REQUEST_DELAY), at least the Crawl-delay its
#                robots.txt asks of all user agents. The robots.txt of every
#                host is in data/robots_txt.csv (date read, crawl delay,
#                disallowed paths); tests/testthat/test-robots.R checks the
#                two against each other.
#
# english_page: list(notice, from, to) for a course whose plan is only on the
#                English page, while the Norwegian page says so instead
#                (`notice`, a regular expression on the page's HTML). The
#                harvest then fetches the English URL, the Norwegian one with
#                its part `from` replaced by `to` (fetch_html_cols_single());
#                the row keeps the Norwegian URL. A page with the notice in
#                the raw store (fetched before the notice was known) gives
#                no plan (plan_offerings()). hvl, nmbu, nord, ntnu.
#
# html_fn: function(html, course_id) giving the HTML the block reader reads
#          in place of the stored page, NA for none: the offering's plan
#          where the page holds the plans of several years as data (vid's
#          JSON, vid_plan_html()). Its `selector` and `facts` name elements
#          of that HTML.
#
# plan_index: function(config) giving the plans of the strategy "cohort_plans"
#          (harvest_cohort_plans()): a row per course and cohort, with the
#          plan's text where it came from a PDF. ldh_plan_index(),
#          hfy_plan_index().
#
# robots_permission: the institution's permission to harvest paths its
#                robots.txt disallows for all user agents, recorded as
#                "granted YYYY-MM-DD by <who> (<what>)". Without one, the
#                harvest does not request a URL that a disallow rule in
#                data/robots_txt.csv matches (robots_allows(),
#                docs/harvesting.md "robots.txt"). A decision of the project's
#                own, taken without asking the institution, is recorded as such
#                ("decided YYYY-MM-DD by ..., not granted by ..."): steiner.

institution_configs <- list(

  oslomet = list(
    code = "1175",
    strategy = "standard",
    selector = "#main-content",
    # the portlet's name ("EPN-V2"), and in the facts row the year picker
    # ("Emnehistorikk") and the links to the reading list and timetable
    # ("Pensum", "Timeplan", each with its semesters)
    exclude = c("#main-content h2.portlet-title-text",
                paste0("//section[contains(@class, 'section-top')]//div[dl/dt[normalize-space() = 'Emnehistorikk' or ",
                       "normalize-space() = 'Pensum' or normalize-space() = 'Timeplan']]")),
    # the title and the facts row (English name, credits, year, reading list,
    # timetable, programmes)
    facts = c("#main-content div.header", "#main-content section.section-top"),
    plan_years = "url",
    url_year = "academic",
    section_strategy = "html",
    # Paragraph sub-headings ("Arbeidskrav", "Faget i praksis") split sections.
    section_subheading_selector = "p",
    # Teaching methods that only say "Se fagplanen." take the text of the
    # subject's Fagplan block on the same page. The block's coursework and
    # attendance rules join the course's own coursework requirements, up to a
    # label of another part (exam forms, suitability, grading). Its parts on
    # practice make the practice section, or join the course's own.
    section_pointer = list(
      heading = "Fagplan", lead = "Fagplanen sier:",
      add = list(practice = c("Praksistilknytning", "Praksisopplæring")),
      sections = c(teaching_methods = "Fagets arbeids- og undervisningsformer"),
      append = list(coursework_requirements = c(
        "Arbeidskrav", "Arbeidskrav og faglig aktivitet med krav om deltakelse",
        "Faglig aktivitet med krav om deltakelse", "Obligatorisk deltakelse",
        "Deltaking i undervisning", "Krav om tilstedeværelse")),
      stop = paste0("^(Rettigheter og plikter ved eksamen|Vurderings-/eksamensformer|",
                    "Vurderingskriterier|Vurdering - vurderingskriterier|Skikkethetsvurdering|",
                    "Vurderingsuttrykk|Samlet vurdering|Kvalitativ beskrivelse)"),
      # the other part labels of the Fagplan, which only end a part where
      # the page writes its labels as plain paragraphs (2026-11-29): the
      # programme's cross-subject themes, in Bokmål and Nynorsk, and the
      # master's ("Utvikling av endringskompetanse"); not the items a part
      # lists as paragraphs ("Metodikk", "Studietur")
      ends = paste0("^(Innledning|Innleiing|Målgruppe|Opptakskrav|Læringsutbytte|Fagets innhold og oppbygging|",
                    "Innhald og oppbygging av faget|Fagleg innhald og oppbygging|",
                    "Klasseledelse og lærerrollen(?: sett fra faget)?|Klasseleiing og lærarrolla sett frå faget|",
                    "Tilpass(?:et|a) opplæring|Vurdering [-–] kartleggingsverktøy og oppfølging|",
                    "Grunnleggende ferdigheter|Grunnleggande ferdigheiter|Digital kompetanse|",
                    "Lær[ea]rarbeid i det mangf[oa]ldige klasserommet|Overgangen mellom trinn.*|",
                    "Estetiske arbeidsmåt[ea]r|Internasjonale perspektiv(?:er)?|Internasjonalisering|",
                    "Forsk(?:n)?ingsforankring|Psykososialt læringsmiljø|Begynn[ea]ropplæring|",
                    "Samiske forhold og rett(?:igheter|ar)|B[æe]rekraftig utvikling|Yrkesretting|Skikkavurdering|",
                    "Rettar og plikter ved eksamen|Vurdering|Progresjonskrav|Det mangfoldige klasserommet|",
                    "Forsknings- og utviklingsarbeid relatert til skolen|Utvikling av endringskompetanse|",
                    "Læringsledelse og dypere forståelse av elevmangfold)$")
    )
  ),

  uia = list(
    code = "1171",
    # the Norwegian page, or the English tree's where the Norwegian page
    # answered 404 (resolve_urls_english_tree_batch())
    strategy = "url_discovery",
    selector = "#right-main",
    # the breadcrumbs (they end with the title) and the facts' links
    # ("Timeplan", "Pensumliste (Leganto)"); the FS fetch stamp and the
    # course leaders (names), which the anonymizer removed only from the
    # Norwegian pages ("Sist hentet fra FS", "Emneansvarlig") and not always
    # from the English tree's ("Last updated from FS", "Course Leader" with a
    # name with an apostrophe or a lower-case particle; 2026-11-23)
    exclude = c("nav#breadcrumbs, #vrtx-fs-emne-content div.connected-links, #right-main .vrtx-date-info",
                paste0("//div[@id='vrtx-fs-emne-facts']//div[contains(@class, 'dg')]",
                       "[starts-with(normalize-space(), 'Emneansvarlig') or ",
                       "starts-with(normalize-space(), 'Course Leader')]")),
    # and the stock student evaluation text and the admission flags (single
    # course, external candidates), each an h2 and the div after it; on the
    # English tree's pages "Student evaluation", "Offered as a free-standing
    # course", "Admission for external candidates" (2026-11-23)
    facts = c("#vrtx-fs-emne-content div.page-intro", "#vrtx-fs-emne-facts",
              local({
                h2 <- paste0("//h2[contains(@class, 'vrtx-fs-infotype-title')][",
                             paste0("normalize-space() = '", c("Studentevaluering", "Tilbys som enkeltemne",
                                    "Vert tilbydd som enkeltemne", "Tilgang for privatister",
                                    "Tilgang for privatistar", "Student evaluation",
                                    "Offered as a free-standing course",
                                    "Admission for external candidates"), "'", collapse = " or "), "]")
                paste0(h2, " | ", h2, "/following-sibling::div[1]")
              })),
    plan_years = "url",
    section_strategy = "html",
    # Paragraph sub-headings ("Arbeidskrav", "Faget i praksis") split sections.
    section_subheading_selector = "p",
    # The admission field for single-course students names the courses or
    # credits the course requires ("BE-110 ... or equivalent in addition to
    # Higher Education entrance qualifications."); its prerequisites join
    # them, its admission text goes (2026-11-25; the map drops the heading)
    section_headings = c("opptakskrav hvis tilbudt som enkeltemne" = ".admission",
                         "opptakskrav om tilbydd som enkeltemne" = ".admission",
                         "admission requirement if given as a free-standing course" = ".admission")
  ),

  ntnu = list(
    code = "1150",
    strategy = "standard",
    selector = "#content",
    # Not read: the timetable tab, the tab titles, and in the exam tab
    # (#omEksamen) the link, the rooms, the comments ("Individuelt tidspunkt
    # kommer senere") and each exam part's date and time with their labels
    # (on the English page "Date", "Time"): when and where, not the
    # assessment (course_plan_spec.md)
    exclude = c(
      paste("#timeplan, h1.tabTitle, #omEksamen .exam-link, #omEksamen .exam-rooms, #omEksamen ul.portlet-msg-info,",
            # banners: "Nytt fra studieåret 2025/2026", "Undervises ikke
            # studieåret ...", "Det tilbys ikke lenger undervisning i emnet."
            "p.portlet-msg-alert"),
      local({
        label <- paste0("//div[@id='omEksamen']//span[contains(@class, 'exam-fact-label')]",
                        "[normalize-space() = 'Dato' or normalize-space() = 'Tid' or ",
                        "normalize-space() = 'Sted og rom' or normalize-space() = 'Date' or ",
                        "normalize-space() = 'Time']")
        paste0(label, " | ", label, "/following-sibling::span[1]")
      })),
    # the page title, course code, name and facts (credits, level, start,
    # language, place, assessment form); the admission programme list
    # ("Spesielle vilkår"), the credit-reduction box and the subject areas
    facts = c("#content > h1", "#course-details > span.course-code",
              "#course-details > h1.course-name", "#course-details > div.course-facts",
              "#requirements-toggler", "#credit-reductions-toggler",
              "//div[contains(@class, 'course-card')][.//ul[contains(@class, 'subject-area-list')]]"),
    plan_years = "url",
    url_year = "academic",
    request_delay = 10,  # robots.txt (data/robots_txt.csv): Crawl-delay: 10 for all user agents
    fetch_fn = fetch_html_cols_single_ntnu,
    # A course whose plan is only in English: the Norwegian page's course
    # content, and mostly every other part, is only a pointer to the English
    # page, some 60 wordings (2019-2025): "Se engelsk versjon", "Emnet
    # undervises på engelsk. Se engelsk versjon for emnebeskrivelse.", "Se
    # emnets engelske nettside - International MSc", "Se beskrivelse på
    # engelsk.", "Cf. English description", "Emnebeskrivelsen finnes kun på
    # engelsk.", "Undervises kun på engelsk" (2026-11-05). A paragraph that
    # goes on with more than a short tail ("Se den engelske beskrivelsen
    # dersom du finner ...") or starts with plan text has a plan of its own.
    # www.ntnu.edu has the plan, the same layout with English headings
    english_page = list(
      notice = paste0(
        '<p class="content-course-content">\\s*(?:<p>\\s*)?(?i:(?:(?:dette )?(?:emnet|faget) undervises ',
        '(?:kun )?på engelsk[.,]\\s*|the subject is taught in english\\.\\s*|vennligst\\s+|',
        'for fullstendig emnebeskrivelse,\\s*|\\.\\s*)?(?:(?:se|see|cf\\.)(?: derfor)?\\s+',
        "(?:the |den |emnets |the course's )?(?:engels|english)|se (?:emne|kurs)?beskrivelsen? på engelsk|",
        'see (?:the description )?in english|emnebeskrivelsen? (?:finnes|er) kun (?:tilgjengelig )?på engelsk|',
        'faglig innhold er beskrevet på engelsk|undervises kun på engelsk|',
        'you will find the course description in the english version))(?:[^<]|<br\\s*/?>){0,60}</p>'),
      from = "https://www.ntnu.no/studier/emner/", to = "https://www.ntnu.edu/studies/courses/"),
    # The exam tab lists the exam parts once per exam session; the
    # assessment section and the plan id keep one session
    exam_sessions = TRUE,
    section_strategy = "html",
    # h3 sections plus the exam tab's h2 "Eksamen" (assessment); h4 marks
    # the contact block's sub-headings and the exam sessions. An old-layout
    # "Vurderingsordning: ..." h3 is the tab's text, not a heading.
    section_heading_selector = "h2, h3:not(.exam-assessment-form)",
    section_subheading_selector = "h4",
    # "Mer om vurdering" lists the arbeidskrav under "Obligatoriske
    # arbeidskrav" or "OBLIGATORISKE AKTIVITETER", not a heading of their own
    section_inline_coursework = TRUE
  ),

  inn = list(
    # 1177 since INN became Universitetet i Innlandet (DBH from 2025)
    code = c("0264", "1177"),
    strategy = "standard",
    selector = ".content-inner",
    # the title, the semester picker ("Startsemestre") and the facts list
    # (code, credits, semesters, language, place) but not its prerequisites
    facts = c("section#main-content > header", "fieldset.semesters-top",
              paste0("//ul[@id='facts']//li[div[contains(@class, 'facts-label')]]",
                     "[not(div[contains(@class, 'facts-label')][normalize-space() = 'Forkunnskapskrav' or ",
                     "normalize-space() = 'Required prerequisite knowledge'])]")),
    plan_years = "url",
    # The start semester of the version the page shows (the selected
    # "Startsemestre"), in Norwegian also on the English page: the latest
    # version where the requested semester has none, with or without the
    # notice "Emnebeskrivelsen for valgt semester er ikke publisert enda"
    page_term = function(html) {
      m <- stringr::str_match(html, 'data-readinglist-start-semester="(\\d{4}) (Vår|Spring)?')
      semester_term(m[, 2], ifelse(is.na(m[, 3]), "Høst", "Vår"))
    },
    section_strategy = "html",
    # inn marks most section headings with <div class="label"> (and the facts
    # box with <div class="facts-label">); only Læringsutbytte and Pensum are
    # real <h2>. Only 3 h2s existed, which under-segmented the page.
    # Walk h2 plus the class-marked divs so all heading levels are caught.
    section_heading_selector = "h2, div.label, div.facts-label"
  ),

  hivolda = list(
    code = "0236",
    strategy = "url_discovery",
    selector = "article.content-emweb",
    # course coordinator and approver (names)
    exclude = "div.field-person-in-charge, div.field-approval-sign",
    # the title and the one-line fields (code, duration, credits, level,
    # semesters, language, student numbers), not the reading-list pointer
    facts = c("div.node-cd > h2", "div.node-cd div.label-inline:not(.field-curriculum)",
              # the stock evaluation and examiner-arrangement sentences and
              # the programme list
              "div.node-cd div.field-evaluation", "div.node-cd div.field-sensor-system",
              "div.node-cd div.used-in-programs"),
    plan_years = "url",
    # Drupal fields (div.field-<name> + div.label) name each part of the plan;
    # the exam table is the unlabelled field-assessments-row.
    section_strategy = "html",
    section_fields = c(
      "field-course-content"             = "course_content",
      "field-learning-outcome"           = "learning_outcomes",
      "field-learning-outcome-knowledge" = "learning_outcomes",
      "field-learning-outcome-skills"    = "learning_outcomes",
      "field-learning-outcome-qualif"    = "learning_outcomes",
      "field-work-learn-activities"      = "teaching_methods",
      "field-assessment-requirements"    = "coursework_requirements",
      "field-assessments-row"            = "assessment",
      "field-req-preq-knowledge"         = "prerequisites",
      "field-course-codes-refs"          = "prerequisites",
      "field-curriculum"                 = "reading_list"
    )
  ),

  hiof = list(
    code = "0256",
    # faculty folders, Norwegian and English, from the site's listings
    # (resolve_urls_hiof_batch())
    strategy = "url_discovery",
    selector = "#vrtx-fs-emne-content, main .entry-content, .entry-content",
    # not the table of contents' heading (NIH's layout)
    exclude = "#vrtx-fs-emne-content h2.vrtx-toc-header",
    facts = c("#vrtx-fs-emne-content > h1", "#vrtx-fs-emne-facts"),
    plan_years = "url",
    user_agent = "browser",
    # The semesters in the title, "LSKNO22215 ... (Vår 2020)", "(Autumn 2024)"
    # on an English page, "(Høst 2013–Vår 2014)" for a course over two
    # semesters (title_terms()): the folder videre/ has pages whose title
    # names a later semester than the URL's, and a spring offering can take
    # the autumn page of a course over two semesters (vortex_match_urls())
    page_term = function(html) title_terms(html)$first,
    page_end_term = function(html) title_terms(html)$last,
    section_strategy = "html",
    # Paragraph sub-headings ("Arbeidskrav", "Faget i praksis") split sections.
    section_subheading_selector = "p",
    # The semester the course is taught in is plan text in no section, but
    # the plans of 2006-2015 (IT and engineering) add the teaching hours
    # under it ("4 timer forelesning + øvinger pr. uke."), which go to
    # teaching (.sentence_moves)
    section_headings = c("undervisningssemester" = ".drop")
  ),

  himolde = list(
    code = "0232",
    # department folders, Norwegian and English, from the site's listings
    # (resolve_urls_himolde_batch()); the layout is NIH's and HiOF's (FS
    # pages in Vortex)
    strategy = "url_discovery",
    # The title, the facts list and the plan; not the course coordinator
    # (names), the links to the timetable and the reading list, the table of
    # contents' heading and the FS fetch stamp
    selector = "#vrtx-fs-emne-content",
    exclude = c(paste("#vrtx-fs-emne-content div.connected-links, #vrtx-fs-emne-content h2.vrtx-toc-header,",
                      "#vrtx-fs-emne-content .vrtx-date-info"),
                paste0("//div[@id='vrtx-fs-emne-facts']//div[contains(@class, 'dg')]",
                       "[starts-with(normalize-space(), 'Emneansvarlig') or ",
                       "starts-with(normalize-space(), 'Course Leader')]"),
                # nor a guest lecturer in the plan's text: a paragraph opening
                # with a bold "Lecturer", "<strong>Lecturer</strong>:<name>,
                # <university> (<e-mail>)", and, after a bare "Lecturer:", the
                # paragraph of the lecturer's biography under it (seminar
                # courses LOG904-130, IDR804-019; 2026-11-06)
                local({
                  p <- paste0("//div[@id='vrtx-fs-emne-content']//p[starts-with(normalize-space(), 'Lecturer')]",
                              "[*[1][self::strong or self::b][starts-with(normalize-space(), 'Lecturer')]]")
                  paste0(p, " | ", p, "[normalize-space() = 'Lecturer' or normalize-space() = 'Lecturer:']",
                         "/following-sibling::p[1]")
                }),
                # nor the reading-list widget: its label "Pensumoversikt" and
                # the titles of the course's Leganto lists under it (2026-11-06)
                local({
                  w <- paste0("//div[contains(@class, 'vrtx-fs-infotype-content')]/*[self::strong or self::p[strong]]",
                              "[normalize-space() = 'Pensumoversikt']")
                  paste0(w, " | ", w, "/following-sibling::ul[1][li//a[contains(@href, '/leganto/')]]")
                })),
    # and the programmes the course belongs to, which change from year to year
    facts = c("#vrtx-fs-emne-content > h1", "#vrtx-fs-emne-facts",
              local({
                h2 <- paste0("//h2[normalize-space() = 'Emnet er tilknyttet følgende studieprogram' or ",
                             "normalize-space() = 'The course is connected to the following study programs']")
                paste0(h2, " | ", h2, "/following-sibling::ul[1][contains(@class, 'vrtx-fs-programmes')]")
              })),
    plan_years = "url",
    # The semesters in the title, "(Vår 2024)", "(Autumn 2024)", or a course
    # over two semesters, "(Høst 2022–Vår 2023)" (title_terms()), filed under
    # its autumn (vortex_match_urls())
    page_term = function(html) title_terms(html)$first,
    page_end_term = function(html) title_terms(html)$last,
    section_strategy = "html",
    # Paragraph sub-headings ("Arbeidskrav") split sections, as at HiOF.
    section_subheading_selector = "p"
  ),

  hvl = list(
    code = "0238",
    strategy = "standard",
    # The title, the facts aside (credits, campus, semesters, language,
    # programmes) and the plan; not the year stamp and year links, the
    # aside's course coordinators (names), exam schedule and reading-list
    # button
    selector = "div.l-body",
    exclude = c("div.l-body > h2, div.l-body > .link-container, .l-2-col__aside .button",
                paste0("//aside[contains(@class, 'l-2-col__aside')]//li[.//h3 or ",
                       ".//div[contains(@class, 'teaser-icon--person')]]")),
    facts = c("div.l-body > h1", ".l-2-col__aside"),
    plan_years = "url",
    url_year = "academic",
    fetch_fn = fetch_html_cols_single_hvl,
    # A course whose plan is only in English: the first paragraph of the
    # Norwegian page's content is only a pointer to the English page, some 30
    # wordings (2017-2025): "Emnebeskrivelsen finnes kun på engelsk, gå til
    # ...", "Emneomtalen finnest berre på engelsk", "Dette emnet er kun skildra
    # på engelsk. Klikk på "English" ...", "Dette emnet vert undervist på
    # engelsk. For å sjå emneskildringa ...", "Dette emnet kan du lese om på
    # dei engelske nettsidene våre.", "Se engelske nettsider for mer
    # informasjon", "Kursinformasjon finnes kun på engelsk. Se informasjon på
    # https://...", "You can read about this course on our English website.",
    # "This course will be taught in English, please see the English version
    # ..." (2026-11-08). A paragraph with more than a short tail, or followed
    # by more paragraphs (a Norwegian plan after "For English course
    # description, choose ..."), has a plan of its own. The English page has
    # the same layout
    english_page = list(
      notice = paste0(
        '<div class="l-2-col__main-content"[^>]*>\\s*(?:<h3[^>]*>[^<]*</h3>\\s*)?<p[^>]*>(?:<p>|</?a\\b[^>]*>|\\s)*(?i:',
        "(?:(?:emne|studieprogram)?(?:beskrivelsen|planen|omtalen?|skildringa)|kursinformasjon) ",
        "(?:finnes|finnast|finnest|finst|er) (?:kun|kunn|bare|berre) (?:tilgjengelig )?på engelsk|",
        "(?:dette )?emne[tr]? (?:er (?:kun |bare |berre )?(?:beskrevet|skildra) på engelsk|",
        "(?:er|undervises|vert undervist) på engelsk[.,!]? (?:klikk|for å sjå))|",
        "(?:dette emnet kan du lese om|du finn(?:er)? (?:mer )?(?:informasjon om dette emnet|emneplanen)|",
        "informasjon om emnet finn du) på dei? engelske nettsidene|",
        "(?:se|sjå) (?:<a[^>]*>\\s*)?(?:den )?engelske (?:nettsider|sida)|gå til våre enge?lske nettsider|",
        "you can read about this (?:course|topic) on our english website|",
        "this course will be taught in english, please see the english|",
        "to find information about the course you have to change language|",
        "for english course descript\\w*, choose|the course description is available in english only)",
        "(?:[^<]|<br\\s*/?>|</?a\\b[^>]*>|<p><a[^>]*></a>){0,150}</p>(?:\\s*</p>)*\\s*(?:<h3|</div>)"),
      from = "/studier/studieprogram/emne/", to = "/en/studies-at-hvl/study-programmes/courses/"),
    # The facts' teaching semester may say when the course is first taught
    # ("Undervisningssemester: Høst. Undervises første gang høsten 2023.",
    # "Vår. Første gang våren 2021", "Semester of instruction: Autumn
    # Semester - first time autumn 2023"): a page for a year before it shows
    # a later version
    page_term = function(html) {
      m <- stringr::str_match(html, paste0(
        "(?i)(?:Undervisningssemester|Semester of instruction):[^<]*?(?:f(?:ø|y)rste (?:gang|gong|undervisning)|",
        "first time) (?:i )?(høst|haust|vår|autumn|fall|spring)\\w* (\\d{4})"))
      semester_term(m[, 3], ifelse(tolower(m[, 2]) %in% c("høst", "haust", "autumn", "fall"), "Høst", "Vår"))
    },
    section_strategy = "html",
    section_heading_selector = "h3",
    # Paragraph sub-headings ("Arbeidskrav", "Faget i praksis") split sections.
    section_subheading_selector = "p"
  ),

  khio = list(
    code = "6220",
    # a page per course version, /emner/{code}-{version} (DBH's code with
    # its version number); a version no longer taught keeps a page with the
    # headings and no text (fetch_html_cols_single_khio())
    strategy = "standard",
    fetch_fn = fetch_html_cols_single_khio,
    # The title, the facts list and the plan
    selector = "main section.content",
    # the title and the facts list (credits, code, the programmes the course
    # belongs to, which change from year to year)
    facts = c("main section.content h1", "main section.content .programme-meta"),
    # the page shows the version's plan as it is now, without a year
    plan_years = "current",
    # h2s ("Kort beskrivelse av emnet", "Læringsutbytte for emnet",
    # "Undervisning og læringsformer", "Vurdering"); coursework under a
    # paragraph sub-heading ("Arbeidskrav:")
    section_strategy = "html",
    section_subheading_selector = "p"
  ),

  mf = list(
    code = "8221",
    strategy = "standard",
    selector = "article .content-body",
    # contact card (staff names), banner, the facts box's buttons ("Vis
    # flere", "Timeplan", "Kontakt studieveileder"), the stock
    # library-access block ("Tilgang til litteratur") and the button to the
    # reading list ("Litteraturlisten for dette emnet"; the list itself is in
    # Leganto); the 2026-04 pages name the classes template-study-program__*,
    # later ones template-study-subject__*
    exclude = c(paste("#block-emnelegantoinfo,",
                    ".template-study-subject__contact, .template-study-program__contact,",
                    ".wp-block-mf-banner, .template-study-subject__details button,",
                    ".template-study-program__details button,",
                    ".template-study-subject__details .wp-block-button,",
                    ".template-study-program__details .wp-block-button"),
                "//div[contains(@class, 'wp-block-button')][.//a[contains(@href, 'leganto')]]"),
    plan_years = "current",
    # WordPress page: details/summary accordions plus an untitled intro block
    # (only three h2s, none of them plan sections). The intro is
    # course content, with paragraph sub-headings ("Arbeidsform og
    # organisering:"); the accordion group's h2 "Om studiet" ends it. An
    # accordion item can hold that sub-heading too, as a paragraph of its own
    # ("Arbeidsform og organisering" in "Obligatoriske aktiviteter", RL1014
    # 2025); its other paragraphs are read whole, as the item is
    section_strategy = "html",
    section_heading_selector = "h2, summary",
    section_subheading_selector = paste0(
      "//div[contains(concat(' ', normalize-space(@class), ' '), ' wp-block-group ')]//p | ",
      "//div[contains(@class, 'wp-block-mf-accordion-item__body')]/p",
      "[starts-with(normalize-space(), 'Arbeidsform og organisering')][string-length(normalize-space()) < 30]"),
    section_scope = "details",
    section_initial = "course_content",
    facts = c("hgroup", ".template-study-subject__details", ".template-study-program__details")
  ),

  nla = list(
    code = "8223",
    strategy = "json_extract",
    plan_years = "url",
    section_strategy = "json",
    # the title and the table (code, name, semester, place, year, language,
    # credits)
    facts = c("title", "table")
  ),

  nhh = list(
    code = "1240",
    # one page per course, named from its title (/emner/{slug}/), found with
    # the site search (resolve_urls_nhh_batch())
    strategy = "url_discovery",
    # The title, the plan's accordion and the facts aside; not the course
    # responsible box (names) and the link to the next semester's version
    # ("Vår 2027", ?displayNextTerm=true)
    selector = "main#mainContent",
    exclude = "#mainContent .extraContent, #mainContent .expandableList__heading a",
    # the code and title, the semester the plan is for ("Høst 2026") and the
    # facts box (credits, language, teaching semester, the programmes the
    # course belongs to)
    facts = c("#mainContent h1", "#mainContent .expandableList__heading", "#mainContent .aboutStudyBlock"),
    plan_years = "current",
    # Accordion items, each an h2 ("Innhold", "Læringsutbytte", "Topics")
    section_strategy = "html"
  ),

  nmh = list(
    code = "1210",
    # a study handbook per cohort, a page per course named from its title,
    # found in the handbooks' course lists (resolve_urls_nmh_batch())
    strategy = "url_discovery",
    # The title, the facts box and the plan; not the breadcrumb ("Emner") and
    # the publication stamp ("Publisert: 3. apr. 2020 — Oppdatert: ...")
    selector = "main#main",
    exclude = "main#main nav.breadcrumbs__main, main#main > p.typo-13pt",
    # the title and the facts box (code, level, category, credits, cohort)
    facts = c("main#main header", "main#main .metadata__main"),
    # the handbook's cohort, the academic year it starts (resolve_urls_nmh_batch())
    plan_years = "url",
    # h2s ("Kort om emnet", "Læringsmål", "Arbeidskrav", "Avsluttende vurdering")
    section_strategy = "html",
    # English pages: "Overview" is the course's content, "Structure" its
    # "Organisering" (CONCOM70). The summary list before "Kort om emnet"
    # (section_label_selector): the prior knowledge it names ("Forhåndskrav:
    # Bestått 1. avdeling ...", not "Opptak til ...") joins prerequisites
    # (".admission"), the reading-list size ("Pensum: 5-600 sider") the
    # reading list, the exam form ("Avsluttende vurdering: Eksamenskonsert.",
    # on some pages the only assessment text) and the permitted thesis
    # languages assessment; its other fields (when, teaching language, level,
    # credits, programmes, teaching times, coordinator) map nowhere: a facts
    # box (2026-11-16)
    section_headings = c("overview" = "course_content", "structure" = "teaching_methods",
                         "forhåndskrav" = ".admission", "anbefalte forkunnskaper" = ".admission",
                         "forkunnskaper" = ".admission", "prerequisites" = ".admission",
                         "pensum" = "reading_list", "avsluttende vurdering" = "assessment",
                         "final assessment" = "assessment", "tillatte avhandlingsspråk" = "assessment",
                         "anbefalt litteratur" = "reading_list"),
    # h3s in the body are sub-headings, mapped only by their whole text: the
    # exam's "Avsluttende vurdering" after the numbered requirements under
    # "Arbeidskrav" (KUNSTHO71B), "Pensum", "Pensumlitteratur" and
    # "Anbefalt litteratur" under "Avsluttende vurdering" (ALEX20); the rest
    # (exam parts, course topics, "1. Offentlige fremføringer") stay lines of
    # their section (2026-11-26). Only h3s after an h2 heading: a page with
    # h3s for headings and no h2 (PERFPRAK20, DANS22, PRAKSADM20) is read
    # from its text as before
    section_subheading_selector = "//main//h3[preceding::*[@data-block='heading']]",
    section_subheading_exact = TRUE,
    # the summary list: first in the plan's text, before its first h2 (in an
    # element the reader walks anyway, so the fulltext stays as it was)
    section_label_selector = paste0("//main[@id='main']//div[contains(@class, 'text-content') and ",
                                    "not(preceding::div[contains(@class, 'text-content')])]/*[1][self::ul][following-sibling::h2]")
  ),

  nord = list(
    code = "1174",
    strategy = "standard",
    # Title, course code, the short description and the accordions; each
    # section is an accordion item (div.ac) with a trigger button, minus its
    # "Kopier lenke" label, and a panel. Then the sidebar's facts (language,
    # credits, faculty, campus). Not the "sist oppdatert" line,
    # the title's mobile copy, the sidebar's semester picker, staff (names)
    # and Leganto link.
    selector = "div.node__content",
    exclude = paste(".copy-accordion-anchor, .pre-title, div.node__content > div.for-mobile,",
                    "section.sidebar .semester-chooser, section.sidebar .field--name-field-p-employees,",
                    "section.sidebar .field--name-field-subject-leganto-link"),
    plan_years = "url",
    # A course taught in English: "Emnet foregår på engelsk. Se engelske
    # nettsider ved å velge engelsk språk." (2025), and the plan is on the
    # English page of the same year and semester
    english_page = list(notice = "Emnet foregår på engelsk\\. Se engelske nettsider",
                        from = "/studier/emner/", to = "/en/studies/courses/"),
    section_strategy = "html",
    section_heading_selector = "button.ac-trigger",
    section_scope = "div.ac",
    # the short description between the course code and the accordions
    # (2019-), not the title and code before it
    section_untitled = c("div.placeholder-text" = "course_content"),
    facts = c("div.main-content > h1", "div.main-content > .field--name-field-subject-code",
              "section.sidebar", "div.ac.type_of_subject"),   # "Type emne": Valgbart, Obligatorisk
    # For a year it has no plan for, Nord shows "Gjeldende emnebeskrivelse
    # (sist oppdatert 2026/27)": the current plan, a later version (the
    # English page: "Current active course description (last updated
    # 2026/27)", "Course description for 2025/26")
    page_term = function(html) semester_term(stringr::str_match(
      html, paste0("(?:Gjeldende emnebeskrivelse \\(sist oppdatert|Emnebeskrivelse for|",
                   "Current active course description \\(last updated|Course description for) (\\d{4})/"))[, 2], "Høst"),
    # "Adgangsregulering" mixes admission ("Emnet er kun åpent for studenter
    # på ...") with the courses the course requires ("Bestått 90 stp. i
    # masterfaget og bestått FoU-oppgave."), which go to prerequisites; so
    # does the English pages' "Access regulation" (2026-12-01)
    section_headings = c("adgangsregulering" = ".admission", "access regulation" = ".admission"),
    # Arbeidskrav/obligatorisk deltakelse are lines inside the vurdering
    # accordion, not a heading of their own.
    section_inline_coursework = TRUE
  ),

  nih = list(
    code = "1260",
    # as uia's: the Norwegian page, or the English tree's
    strategy = "url_discovery",
    # The title, the facts list and the plan; not the course coordinator
    # (names; "Course Leader" on the English tree's pages), the table of
    # contents' heading and the FS fetch stamp
    selector = "#vrtx-fs-emne-content",
    exclude = c("#vrtx-fs-emne-content > h2.vrtx-toc-header, #vrtx-fs-emne-content > .vrtx-date-info",
                paste0("//div[@id='vrtx-fs-emne-facts']//div[contains(@class, 'dg')]",
                       "[starts-with(normalize-space(), 'Emneansvarlig') or ",
                       "starts-with(normalize-space(), 'Course Leader')]")),
    facts = c("#vrtx-fs-emne-content > h1", "#vrtx-fs-emne-facts"),
    plan_years = "url",
    section_strategy = "html",
    # who may take the course, and for single-course students the credits
    # or courses it requires ("Enkeltemnesøkere må ha fullført 60
    # studiepoeng friluftslivsfag ...", "Emnet bygger på LKI105 og LKI106."):
    # its prerequisites join them, its admission text goes (2026-11-25; the
    # map drops the heading)
    section_headings = c("hvem kan ta dette emnet?" = ".admission", "hvem kan ta dette emnet" = ".admission",
                         "admission to the course" = ".admission")
  ),

  uib = list(
    code = "1120",
    strategy = "standard",
    # The title, level and facts list above the main column, and the main
    # column: h2 sections and the details accordions; not the facts' link to
    # the reading list, and not the sidebar (contact e-mail, the semester's
    # exam schedule, a link to the department)
    selector = "div.region-inner.grid",
    exclude = c("div.region-inner.grid div.sidebar",
                "//dl[contains(@class, 'course-summary')]/div[starts-with(normalize-space(), 'Ressurs')]"),
    facts = "div.region-inner.grid > div.theme-context__area",
    plan_years = "url",
    # 10 s since 2026-09-30; robots.txt (data/robots_txt.csv) asks it only of
    # Scrapy on 2026-10-16, and the pace is kept
    request_delay = 10,
    # h2 sections (Mål og innhald, Læringsutbytte) and details/summary
    # accordions (Krav til forkunnskapar, Vurderingsformer, Litteraturliste).
    section_strategy = "html",
    section_heading_selector = "h2, summary",
    section_scope = "details"
  ),

  uio = list(
    code = "1110",
    strategy = "url_discovery",
    # The title, the plan and the facts box after it ("Fakta om emnet": level,
    # credits, semesters, language, department); not the table of contents,
    # the links to the semester pages and the FS fetch stamp, nor the shared
    # exam-help block ("Mer om eksamen ved UiO", its link list and the
    # closing line), nor "BinaryValueReference{ref = ...}", a rendering
    # defect in the facts box's teaching field (with its label). A page with
    # no #vrtx-content (the Weblogin page saved in place of a closed course
    # page) has no text, so no plan. The banner above the content ("Dette
    # emnet er nedlagt / erstattet av ...") is outside the selector and stays
    # out (course_plan_spec.md: banners).
    selector = "#vrtx-content",
    exclude = c(paste("#vrtx-course-title-toc > :not(h1), #vrtx-course-semesters,",
                      "#vrtx-main-content > .vrtx-date-info"),
                local({
                  h <- paste0("//h3[", paste0("normalize-space() = '", c("Mer om eksamen ved UiO",
                                "Meir om eksamen ved UiO", "More about examinations at UiO"), "'",
                                collapse = " or "), "]")
                  paste0(h, " | ", h, "/following-sibling::ul[1] | ", h, "/following-sibling::p[1]")
                }),
                "//dt[following-sibling::dd[1][starts-with(normalize-space(), 'BinaryValueReference')]]",
                "//dd[starts-with(normalize-space(), 'BinaryValueReference')]"),
    facts = c("#vrtx-course-title-toc", "#vrtx-additional-content"),
    plan_years = "current",
    section_strategy = "html",
    # h3 carries Obligatoriske/Anbefalte forkunnskaper inside "Opptak til
    # emnet"; <p>Obligatoriske aktiviteter:</p> sits inside "Undervisning".
    section_subheading_selector = "h3, h4, p"
  ),

  uis = list(
    code = "1160",
    strategy = "html_pdf_discovery",
    # The plan, without the page navigation, the contact footer (staff names)
    # and the facts box's links (timetable, Leganto search). Pages of
    # withdrawn course versions have no div.article, only a notice ("This
    # course version is no longer available ...").
    selector = "#block-page-content div.article",
    exclude = c(".content-navigation, .course-footer",
                paste0("//div[contains(@class, 'factbox--course') and not(contains(@class, 'factbox--exam'))]",
                       "//p[contains(@class, 'factbox__content-item')][.//a]")),
    facts = c("div.article__top", "div.factbox--course:not(.factbox--exam)"),
    plan_years = "url",
    url_year = "academic",
    # For a year its menu lacks, the course page is fetched: it shows the
    # latest version, the one selected in the menu ("2026 - 2027")
    page_term = function(html) semester_term(stringr::str_match(
      html, '<option value="[^"]*"\\s+selected>\\s*(\\d{4})\\s*-')[, 2], "Høst"),
    section_strategy = "html",
    # PDF plans (text_split fallback) open with a title and a metadata block;
    # the untitled paragraph after it is the course introduction.
    section_text_header = "^(?:Emnekode|Vekting|Semester|Antall semestre|Undervisningsspråk|Tilbys av)\\b[^:]*:"
  ),

  usn = list(
    code = "1176",
    strategy = "shadow_dom",
    plan_years = "url",
    # robots.txt (data/robots_txt.csv): Crawl-delay: 5 for all user agents;
    # the wait after each page shown in Chrome (resolve_urls_usn_batch())
    request_delay = 5,
    section_strategy = "text",
    # assessment holds "Arbeidskrav 2: ..." descriptions and gate lines
    section_inline_coursework = TRUE
  ),

  uit = list(
    code = "1130",
    strategy = "url_discovery",
    # The course code and title, the facts (campus, semester, credits, level)
    # and div.col-md-7.mainContent, which holds the plan's h2 sections (Om
    # emnet, Hva lærer du, Undervisning og pensum, Eksamen) plus the year
    # picker and the contact block with staff names, which .pre_uit() cuts;
    # not the breadcrumbs and the apply button with the application period,
    # nor the link labels to the university's exam page ("Alt du trenger å
    # vite om ... : UiTs samleside om eksamen", "Her finner du mer informasjon
    # om eksamen i nedlagte emner"; on English pages "Everything you need to
    # know about ... the exam ...: UiT Exams homepage")
    selector = "#maincontents",
    exclude = c("#maincontents .hero-container1 .offset-md-1, #maincontents .breadcrumb",
                paste0("//p[a[contains(@href, 'uit.no/eksamen') or contains(@href, 'uit.no/exams')]]",
                       "[normalize-space() = normalize-space(a) or starts-with(normalize-space(), 'Alt du trenger å vite om')",
                       " or starts-with(normalize-space(), 'Everything you need to know about')]")),
    facts = "#maincontents > section",
    plan_years = "url",
    # The semester a document is for ("Semester / år": "Høst 2025", "Spring
    # 2025"), so a document from the course list (uit_listed_documents())
    # serves only its own semester; every stored document named its
    # offering's semester, or none (40 of 51,122, 2026-11-25)
    page_term = function(html) {
      m <- stringr::str_match(html, paste0('id="semester"[^>]*>\\s*<span[^>]*>[^<]*</span>\\s*',
                                           '<span class="sub_hero_text_innhold">\\s*(Høst|Vår|Autumn|Spring)\\s+(\\d{4})'))
      semester_term(m[, 3], m[, 2])
    },
    page_end_term = function(html) institution_configs$uit$page_term(html),
    post_fn = .pre_uit,
    section_strategy = "html",
    # 2008-2011 plans (old FS layout) head each field with a
    # div/span.fsemneoverskrift instead of an h2
    section_heading_selector = "h2, .fsemneoverskrift",
    # h3 "Pensum" under "Undervisning og pensum", "Mer info om arbeidskrav";
    # the 2020s exam box labels its gate table <strong class="d-block">
    # Obligatoriske arbeidskrav</strong>
    section_subheading_selector = "h3, strong.d-block",
    # "Opptakskrav" (English pages "Admission requirements") mixes admission
    # with the prior knowledge a course requires ("For studenter som tar
    # emnet som videreutdanning er forkunnskapskravet fullført lærerutdanning
    # med minimum 60 studiepoeng i norsk.", "Recommended prerequisites:
    # MBI-2005 ..."): .admission_prerequisites() keeps the latter
    # "Undervisnings- og eksamensspråk" ("Language of instruction and
    # examination") mixes the teaching language with the exam language: its
    # exam-language sentences and bare values join assessment, the rest goes
    # (.exam_language_text())
    section_headings = c("opptakskrav" = ".admission", "admission requirements" = ".admission",
                         "undervisnings- og eksamensspråk" = ".exam_language",
                         "language of instruction and examination" = ".exam_language"),
    # 2012-2019 plans list arbeidskrav inside the Eksamen text
    section_inline_coursework = TRUE
  ),

  nmbu = list(
    code = "1173",
    strategy = "standard",
    selector = ".layout",
    # the title and the facts (credits, faculty, campus, language, frequency,
    # workload, teaching period)
    facts = c(".layout article header", ".layout section.grid-container"),
    plan_years = "current",
    # the link label to the AI categories ("Her finner du KI-kategoriene
    # beskrevet."), a paragraph of nothing else, in every plan
    exclude = "//p[a[contains(@href, '#kikategori')]][normalize-space() = normalize-space(a)]",
    # A course whose plan is only in English: the Norwegian page's "Om dette
    # emnet" (and every accordion) says "Se engelsk emnebeskrivelse" or "See
    # English text" (2025); /en/course/{code} has the plan, the same layout
    # with English headings
    english_page = list(
      notice = paste0('<h3>Om dette emnet</h3><div class="cke">\\s*(?:<em>\\s*)?',
                      '(?i:se engelsk (?:emnebeskrivelse|tekst|beskrivelse)|see english (?:text|version|description))',
                      '\\.?\\s*(?:</em>\\s*)?</div>'),
      from = "/emne/", to = "/en/course/"),
    section_strategy = "html",
    # sections are details accordions; the 2026-04 pages head them with
    # <summary> only, later pages put an <h3> inside it
    section_heading_selector = "h3, summary",
    # Paragraph sub-headings ("Arbeidskrav", "Faget i praksis") split sections.
    section_subheading_selector = "p"
  ),

  vid = list(
    code = "8208",
    # one page per course, named from its title (/studier/emner/{slug}-{code},
    # a few with a numeric id after it), found in the sitemap
    # (resolve_urls_vid_batch()); a page without any plan counts as not found
    # (fetch_html_cols_single_vid())
    strategy = "url_discovery",
    fetch_fn = fetch_html_cols_single_vid,
    # the page holds, as JSON, the plan of every year and semester the course
    # is taught in from spring 2024, so every DBH year from then is harvested;
    # the offering's plan is read from it as HTML
    plan_years = "url",
    html_fn = vid_plan_html,
    selector = "main",
    # the title and the facts list (code, credits, language, campus, duration,
    # the programmes the course belongs to)
    facts = c("main h1", "main dl.facts"),
    # an h2 per paragraph and accordion of the plan ("Emnets innhold",
    # "Læringsutbytte", "Vurderingsordning")
    section_strategy = "html"
  ),

  phs = list(
    code = "1301",
    # /studier/emner/{year}/{var|host}/{code}.html from 2022, or the English
    # tree's /english/studies/courses/{year}/{spring|autumn}/; the listings
    # (resolve_urls_phs_batch()) hold every page, a quarter of DBH's
    # offerings. The layout is HiMolde's (FS pages in Vortex)
    strategy = "url_discovery",
    # the English pages have no plan: not found (fetch_html_cols_single_phs())
    fetch_fn = fetch_html_cols_single_phs,
    # The title, the facts list (credits, department, semester, duration) and
    # the plan, which here sit side by side; not the reading-list link, the
    # table of contents' heading and the FS fetch stamp
    selector = "#vrtx-content",
    exclude = "#vrtx-content div.connected-links, #vrtx-content h2.vrtx-toc-header, #vrtx-content .vrtx-date-info",
    # and the programmes the course belongs to (an empty list on most pages)
    facts = c("#vrtx-content > h1", "#vrtx-fs-emne-facts",
              local({
                h2 <- paste0("//h2[normalize-space() = 'Emnet er tilknyttet følgende studieprogram' or ",
                             "normalize-space() = 'The course is connected to the following study programs']")
                paste0(h2, " | ", h2, "/following-sibling::ul[1][contains(@class, 'vrtx-fs-programmes')]")
              })),
    plan_years = "url",
    # "(Høst 2025–Vår 2026)": a course over two semesters is filed under its
    # autumn, as at HiMolde
    page_term = function(html) title_terms(html)$first,
    page_end_term = function(html) title_terms(html)$last,
    # h2s: Innledning, Læringsutbytte, Kunnskap, Ferdigheter, Generell
    # kompetanse, Organisering og læringsaktiviteter, Obligatorisk aktivitet,
    # Vurdering
    section_strategy = "html"
  ),

  fhs = list(
    code = "1303",
    # On Forsvaret's site: /utdanning/emner/{CODE}/{year}-{HØST|VÅR}, a page
    # per version of the plan from autumn 2018, listed on the code's page
    # (resolve_urls_fhs_batch(): the version in force in the offering's
    # semester)
    strategy = "url_discovery",
    # The title, the facts box (credits, academic year, programmes, English
    # title) and the plan; not the "Oppdatert" stamp and the versions menu
    selector = "#main-container article",
    exclude = "#main-container article .article__meta, #main-container article .education-banner__dropdown",
    facts = c("#main-container article h1", "#main-container article .education-banner"),
    plan_years = "url",
    # "Hva lærer du" (bold paragraphs: "Emnets temaer") before the accordions
    # (h3s: Læringsutbytte, Læringsaktiviteter, Pensum, Arbeidskrav og
    # vurdering)
    section_strategy = "html",
    section_heading_selector = "h3.accordion__panel-title",
    section_scope = "li.accordion__panel",
    section_initial = "course_content",
    # Paragraphs switch sections, except those naming a gate ("Arbeidskrav",
    # "Obligatorisk arbeidskrav:") in "Arbeidskrav og vurdering": they and
    # the exam lines after them stay in assessment, where
    # section_inline_coursework moves the gate's lines (up to
    # "Vurderingsform:") to coursework_requirements; and "Emnets oppbygning:"
    # with a colon, which lists the course's modules (MILM4106, 2018-2022),
    # not how it is run, so they stay in course_content
    section_subheading_selector = paste0(
      "//p[not(ancestor::li[contains(@class, 'accordion__panel')]",
      "[.//h3[normalize-space() = 'Arbeidskrav og vurdering']]",
      " and (contains(., 'rbeidskrav') or contains(., 'bligatorisk')))",
      " and normalize-space() != 'Emnets oppbygning:']"),
    # Sub-headings of "Hva lærer du" mapped here, before the heading map:
    # "Opptakskrav" holds the courses the course requires ("Emnet forutsetter
    # bestått eksamen i ... SPR1720 og SPR1721"), "Målgruppe" who may take it;
    # the others (Etterretningsskolen) say how the course is run
    section_headings = c("opptakskrav" = "prerequisites", "målgruppe" = ".drop",
                         "emnets oppbygning" = "teaching_methods", "emnets oppbygging" = "teaching_methods",
                         "arbeidsformer og læringsaktiviteter" = "teaching_methods"),
    section_inline_coursework = TRUE
  ),

  fjellhaug = list(
    code = "8234",
    # a page per course code, /emne/{slug} or /en/subjects/{slug}, the slug
    # sometimes with the title, found in the sitemaps
    # (resolve_urls_fjellhaug_batch())
    strategy = "url_discovery",
    # The title, the facts box and the plan; not the breadcrumb, the menu of
    # the plan's parts, the mobile copy of the plan (accordions after it) and
    # the label "Les mer" of the button that opens a long part
    selector = "main#main",
    exclude = paste("main#main nav[aria-label='breadcrumb'], main#main nav.sticky-nav,",
                    "main#main section.content-stick-nav-mobile, main#main a.read-more"),
    # the title and the facts box (code, credits, campus, language, start,
    # duration)
    facts = "main#main section.hero",
    # the page shows the plan in force, without a year
    plan_years = "current",
    # h4s ("Emnets innhold", "Læringsmål", "Vurdering og eksamen",
    # "Pensumlitteratur"); bold paragraph sub-headings ("Arbeidskrav")
    section_strategy = "html",
    section_heading_selector = "h4",
    section_subheading_selector = "p",
    # the attendance requirement and the absence limit ("For å kunne få
    # sluttvurdering i emnet må studenten ha fullført følgende krav til
    # oppmøte: ... Fraværet skal ikke overstige 30 %") are coursework
    # requirements, and the rarer wordings of "Organisering og arbeidsmåter"
    # teaching methods (2026-11-26)
    section_headings = c("oppmøte og fravær" = "coursework_requirements",
                         "oppmøte og fravær (gjelder samlingsbasert btm)" = "coursework_requirements",
                         "attendance and absence" = "coursework_requirements",
                         "organisering og arbeidmåter" = "teaching_methods",
                         "organisering og arbeidsmåte" = "teaching_methods",
                         "organisering og undervisning" = "teaching_methods")
  ),

  dmmh = list(
    code = "8224",
    # /nb/emne/{CODE}/{year}-{host|var}, the catalogue software of inn's
    # (Edutorium); a code without any plan redirects to the course search
    # (fetch_html_cols_single_dmmh())
    strategy = "standard",
    fetch_fn = fetch_html_cols_single_dmmh,
    # The title, the facts list and the plan; not the table of contents, the
    # approval (the approver's initials and the date), the course leaders
    # in the facts list and the wide copy of each table (the narrow copy
    # holds the same rows under a label: "Obligatoriske arbeidskrav:",
    # "Vurderinger:")
    selector = "section#main-content",
    exclude = c("#toc-container, div.wide-table",
                local({
                  h2 <- "//h2[contains(@class, 'field-approval-sign') or contains(@class, 'field-approval-date')]"
                  paste0(h2, " | ", h2, "/following-sibling::div[1][contains(@class, 'item')]")
                }),
                paste0("//ul[@id='facts']//li[div[contains(@class, 'facts-label')]",
                       "[normalize-space() = 'Emneansvarlig' or normalize-space() = 'Person in charge']]")),
    # the title and the facts list (credits, semesters, level, programme,
    # language), as inn's, but not the prerequisites
    facts = c("section#main-content > header",
              paste0("//ul[@id='facts']//li[div[contains(@class, 'facts-label')]]",
                     "[not(div[contains(@class, 'facts-label')][normalize-space() = 'Forkunnskapskrav' or ",
                     "normalize-space() = 'Required prerequisite knowledge'])]")),
    plan_years = "url",
    request_delay = 10,  # robots.txt (data/robots_txt.csv): Crawl-delay: 10 for all user agents
    # The first teaching semester of the version the page shows ("2025 høst,
    # 2026 vår"; "2026 autumn" on an English page): for a semester without a
    # version of its own the page shows the latest, with or without the
    # notice "The course description for the semester you wanted is not
    # published yet"
    page_term = function(html) {
      m <- stringr::str_match(html, paste0("(?:Undervisningssemester|Teaching semester)</div>\\s*",
                                           "<div class=\"facts-item\">\\s*(\\d{4}) (høst|vår|autumn|spring)"))
      semester_term(m[, 2], ifelse(m[, 3] %in% c("vår", "spring"), "Vår", "Høst"))
    },
    # h2s and the labels of the facts list (prerequisites) and of the tables
    section_strategy = "html",
    section_heading_selector = "h2, div.label, div.facts-label",
    # the English pages' headings (courses taught in English): "Evaluation"
    # is their "Informasjon om eksamen/vurdering i emnet"
    section_headings = c("readinglist" = "reading_list", "working and learning activities" = "teaching_methods",
                         "mandatory coursework" = "coursework_requirements", "assessments" = "assessment",
                         "evaluation" = "assessment"),
    # The assessment's text after the table names the coursework each exam
    # part requires ("Arbeidskrav som må være bestått for å få gå opp til
    # eksamen:" over "PEK1: K1-DR1 og K1-DR2"), before placement
    # ("Arbeidskrav som må godkjennes for å starte i praksis:" over "- PL1")
    # and its equivalents in earlier versions (2026-11-21)
    section_inline_coursework = TRUE
  ),

  aho = list(
    code = "1220",
    # /studier/emner/{year}/{var|host}/{code}.html from 2025 (three pages in
    # 2024), or the English tree's /english/studies/courses/{year}/{spring|autumn}/;
    # the sitemap lists every page (resolve_urls_aho_batch()). The layout is
    # PHS's (FS pages in Vortex)
    strategy = "url_discovery",
    # The title, the facts list and the plan; not the course leaders (names),
    # the reading-list link, the table of contents' heading and the FS fetch
    # stamp
    selector = "#vrtx-content",
    exclude = c("#vrtx-content div.connected-links, #vrtx-content h2.vrtx-toc-header, #vrtx-content .vrtx-date-info",
                paste0("//div[@id='vrtx-fs-emne-facts']//div[contains(@class, 'dg')]",
                       "[starts-with(normalize-space(), 'Emneansvarlig') or ",
                       "starts-with(normalize-space(), 'Course Leader')]")),
    # and the programmes the course belongs to
    facts = c("#vrtx-content > h1", "#vrtx-fs-emne-facts",
              local({
                h2 <- paste0("//h2[normalize-space() = 'Emnet er tilknyttet følgende studieprogram' or ",
                             "normalize-space() = 'The course is connected to the following study programs']")
                paste0(h2, " | ", h2, "/following-sibling::ul[1][contains(@class, 'vrtx-fs-programmes')]")
              })),
    plan_years = "url",
    # the semesters in the title, "(Vår 2025)", "(Autumn 2025)", as at PHS
    page_term = function(html) title_terms(html)$first,
    page_end_term = function(html) title_terms(html)$last,
    # h2s: Emnets innhold, Læringsutbytte for emnet, Undervisningsmetode for
    # emnet, Beskrivelse av eksamen for kurset
    section_strategy = "html",
    # The access field ("Generell adgangsinformasjon for emnet", English
    # "Admission requirements") gives the courses the course requires
    # ("Bestått alle emner i GK1 og GK2. Bestått studiodelen av GK3 og
    # GK4.", "Passed foundation level ... 180 ECTS.", "61 110") next to
    # admission and study right ("Åpent for studenter på tredje år
    # design", "Admission to AHO"): its prerequisites join prerequisites
    # (.admission_prerequisites(); 2026-11-22, in no section before)
    section_headings = c("undervisningsmetode for emnet" = "teaching_methods",
                         "generell adgangsinformasjon for emnet" = ".admission",
                         "admission requirements" = ".admission"),
    # The exam description opens with the coursework, as a label line over
    # its list ("Obligatorisk arbeidskrav" over "Øvinger: Innlevering av
    # mappe ...", "Compulsory work requirements: ...", "Obligatorisk
    # deltagelse eller innleveringer: ...") before "Vurderingsform"
    # (2026-11-22)
    section_inline_coursework = TRUE
  ),

  onh = list(
    code = "1407",
    # a page per course code, /Emner/{title}-{CODE}-{credits}-sp in most
    # spellings, found in the sitemap (resolve_urls_onh_batch())
    strategy = "url_discovery",
    # The title, the summary, the facts (study form, credits, place, start,
    # exam form) and the plan; not the breadcrumb, the price and its notice,
    # the application form and the sidebar
    selector = "main > article",
    exclude = c(paste("main > article nav[aria-label='breadcrumb'], main > article .application-box,",
                      "main > article .sidebar, main > article li.cost"),
                paste0("//div[@id='block-onh-content']//p[starts-with(normalize-space(), 'Registreringsavgift og utgifter')]",
                       " | //div[@id='block-onh-content']//p[a[contains(@href, '/studentinfo/eksamen')]]")),
    facts = c("main > article h1", "main > article p.lead", "main > article ul.nav",
              "//div[@id='block-onh-content']//table[.//td[starts-with(normalize-space(), 'Studiested')]]"),
    # the page shows the plan in force, without a year
    plan_years = "current",
    # "Om emnet:" and accordions with h2 headings ("Innhold i emnet",
    # "Læringsutbytte", "Arbeidskrav og eksamen"); in the last, the
    # sub-headings "Arbeidskrav" and "Eksamen" (h2 or h3; on English pages
    # "Requirement", "Exam"). Not the link "Finn dato for eksamen og mer
    # eksamensinfo" (excluded above)
    section_strategy = "html",
    section_subheading_selector = "h3",
    section_headings = c("om emnet" = "course_content", "about the course" = "course_content",
                         "arbeidskrav og eksamen" = "assessment", "requirement" = "coursework_requirements")
  ),

  barrattdue = list(
    code = "8227",
    # a page per course under its programme, /studier/hoyere-utdanning/{programme}/{code}/
    # (some with the title after the code), found in the studies sitemap
    # (resolve_urls_barrattdue_batch())
    strategy = "url_discovery",
    # The title (code and name), the facts column ("Kort om emnet": credits,
    # level, semesters, admission, place, final assessment), the plan's
    # columns ("Læringsutbytte", "Undervisning og læringsformer") and its
    # accordions; not the breadcrumb
    selector = "main#main",
    exclude = "main#main nav[aria-label='Breadcrumb'], main#main .scroll-to-top",
    facts = c("main#main .hero-text",
              "//div[contains(@class, 'info-column')][h4[starts-with(normalize-space(), 'Kort om emnet') or starts-with(normalize-space(), 'Course overview')]]"),
    # the page shows the plan in force, without a year
    plan_years = "current",
    # h4 columns, the h2 "Mer om emnet" over h3 accordions ("Læremiddelomtale/pensum",
    # "Organisering og arbeidsformer", "Arbeidskrav", "Vurderingsformer",
    # "Ny vurdering", "Karakterskala", "Emneevaluering"); an h4 in an
    # accordion is a sub-heading: DID1's sub-course titles under "Delemner",
    # the exam parts under "Vurderingsformer" ("1: Eksamensmappe")
    section_strategy = "html",
    section_heading_selector = "h2, h3, div.info-column > h4",
    section_subheading_selector = "div.accordion-content h4",
    # The facts column's list is read as labelled fields
    # (section_label_selector): its prerequisites ("Krav til forkunnskaper:
    # Bestått HIST11 ...", the only ones the page names; 2026-11-21) join
    # prerequisites, without an admission ("Bestått opptaksprøve ...",
    # "Bachelorgrad i musikk og Opptak til ...", .admission_prerequisites());
    # so does a field without a label that names a passed course ("Bestått
    # KAM3300 Ensemblesang og kammermusikk 2" under "Krav til studierett",
    # labelled by its first word, page_blocks(); 2026-11-22). The final
    # assessment ("Avsluttende vurdering: Mappevurdering") joins assessment,
    # as at nmh (2026-11-22); its other fields map nowhere and stay facts
    section_label_selector = paste0("//div[contains(@class, 'info-column')][h4[starts-with(normalize-space(), 'Kort om emnet') ",
                                    "or starts-with(normalize-space(), 'Course overview')]]/ul"),
    # "Læremiddelomtale" (without "/pensum") is the reading list. The column
    # "Undervisning og læringsformer" describes the course ("Emnet omfatter
    # arbeid med ..."; teaching methods are in "Organisering og
    # arbeidsformer"), and so do the accordion "Delemner" and its sub-course
    # descriptions (2026-11-21)
    section_headings = c("læremiddelomtale" = "reading_list", "undervisning og læringsformer" = "course_content",
                         "delemner" = "course_content", "krav til forkunnskaper" = ".admission",
                         "bestått" = ".admission", "avsluttende vurdering" = "assessment")
  ),

  ldh = list(
    code = "8202",
    # a plan per programme cohort: the bachelor in nursing's course pages of
    # the cohorts BIS24-BIS26 (/emnerBIS/emnerBIS25/bsy-321), and the courses
    # of the programme study plans (PDFs) of the other cohorts and programmes,
    # split by course heading; an offering takes the cohort that has the
    # course in its semester (harvest_cohort_plans(), ldh_plan_index())
    strategy = "cohort_plans",
    plan_index = function(config) ldh_plan_index(),
    # A course page: the title, the cohort ("Gjelder BIS25"; the anonymizer
    # drops it, .anon_ldh(), 2026-11-21), the facts box and the plan; not the
    # breadcrumb, the facts box's copy in the sidebar and the publication dates
    selector = "main",
    exclude = "main .breadcrumbs__wrapper, main .ContentBlocks__sidebar, main .ContentBlocks__publication",
    facts = c("main .Hero", "main .ContentBlocks__card"),
    plan_years = "url",
    # the term the page's course is taught in ("3. semester: høst 2026")
    page_term = function(html) {
      m <- stringr::str_match(html, "\\d\\. semester:\\s*</strong>\\s*(høst|vår) (\\d{4})")
      semester_term(m[, 3], ifelse(m[, 2] %in% "vår", "Vår", "Høst"))
    },
    page_end_term = function(html) institution_configs$ldh$page_term(html),
    # h2s on a page ("Hensikt", "Innhold", "Læringsutbytte", "Obligatorisk
    # aktivitet", "Vurderings-/eksamensform og vurderingsuttrykk"); a PDF's
    # course is read as text, after its metadata lines
    section_strategy = "html",
    # The courses the course requires ("Krav til forkunnskaper: BSY-100,
    # ..."), a field of the facts box on a page (section_label_selector) and
    # of a PDF's metadata lines (2026-11-21: in no section before), join
    # prerequisites; "Ingen" goes (.admission_prerequisites())
    section_label_selector = "//div[contains(@class, 'ContentBlocks__card')]//div[contains(@class, 'CardAside__content')]",
    # the purpose ("Hensikt" on a page, "Hensikten med emnet" in a PDF) is
    # the course's content; the PDFs' learning outcomes and assessment
    # headings for the text reader
    section_headings = c("hensikt" = "course_content", "hensikten med emnet" = "course_content",
                         "emnets læringsutbytte" = "learning_outcomes",
                         "vurderings-/eksamensform og vurderingsuttrykk" = "assessment",
                         "krav til forkunnskaper" = ".admission"),
    section_text_header = paste0("^\\s*(?:Engelsk (?:emne)?navn|Studiepoeng|Semester|Undervisningsspråk|",
                                 "Krav til forkunnskaper|Emnekode og emnenavn|Studieprogrammet emnet|inngår i)\\b")
  ),

  hfy = list(
    code = "1413",
    # the courses of the study plans in force (PDFs on s3-gustav.imgix.net)
    # linked from the programme pages, split by course heading
    # (hfy_plan_index(), hfy_pdf_courses()); the offerings of the latest DBH
    # year take their code's plan
    strategy = "cohort_plans",
    plan_index = function(config) hfy_plan_index(config$request_delay),
    plan_years = "current",
    request_delay = 10,   # hfy.no's robots.txt: Crawl-delay 10
    section_strategy = "text",
    # the plans' headings the heading map has only as parts of a longer one
    section_headings = c("eksamen og vurdering" = "assessment", "hjelpemidler til vurdering/eksamen" = "assessment",
                         "arbeidskrav for emnet" = "coursework_requirements", "litteraturliste" = "reading_list"),
    # after the heading, the metadata lines: "Studieprogram: ...",
    # "Undervisningsspråk: ..." (byggeplassledelse) or a table of code, name,
    # programme, credits and language (bygningsinstallasjoner)
    section_text_header = paste0("^(?:Studieprogram(?:met emnet inngår i)?|Undervisningsspråk|Emnekode|",
                                 "Emnenavn|Studiepoeng)(?:\\s*:|\\s{2,})")
  ),

  samas = list(
    code = "0217",
    strategy = "noop",
    plan_years = "current",
    section_strategy = "noop"
  ),

  steiner = list(
    code = "8225",
    strategy = "pdf_split",
    plan_years = "current",
    section_strategy = "text",
    robots_permission = paste(
      "decided 2026-10-19 by the project lead, not granted by Steiner (not asked):",
      "the five subject PDFs under /dokumenter/ are open data, and fetching them",
      "makes negligible traffic"),
    # the PDF opens with the title and a metadata table (code and name,
    # English name, programme, credits, semester, language)
    section_text_header = paste0("^(?:Emnekode og (?:emne)?navn|Emnenavn|Engelsk emnenavn|",
                                 "Studieprogrammet emnet inngår i|Studiepoeng|Semester|",
                                 "Undervisningsspråk)\\s{2,}")
  )
)

#' Get configuration for a single institution
#'
#' @param inst Character, institution short name (e.g. "oslomet")
#' @return Named list with institution configuration
get_institution_config <- function(inst) {
  config <- institution_configs[[inst]]
  if (is.null(config)) stop("Unknown institution: ", inst)
  config$name <- inst
  config
}

#' Institution short name for DBH institution codes
#'
#' A config's `code` can hold several DBH codes, e.g. when an institution got
#' a new code after a change of status (inn: 0264, 1177).
#'
#' @param institution_code Character vector of DBH institution codes
#' @return Character vector of short names, NA for codes no config has
institution_from_code <- function(institution_code) {
  codes <- lapply(institution_configs, `[[`, "code")
  lookup <- setNames(rep(names(codes), lengths(codes)), unlist(codes))
  unname(lookup[institution_code])
}

#' Get all institution configurations
#'
#' @return Named list of all institution configs
load_all_configs <- function() institution_configs
