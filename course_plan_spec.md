# Course plan text: what goes in and what stays out

This spec says which parts of a course plan's web page (or PDF) go into the
published text: `course_plan`, the whole plan (`data/processed/course_plans.RDS`),
and the eight sections cut from it (`data/processed/plan_sections.RDS`). Every
rule in the pipeline that keeps or removes text must fit it. The reasons and
the effect of each decision, with numbers, are in `methods.md` ("What the text
holds" and the entries it points to). Which code mechanism does what is in
`docs/sections.md` ("What Each Mechanism May Remove"). A change to this spec gets a
`methods.qmd` entry in the same commit. Where the current data do not yet
follow the spec, it says so under "Known deviations".

The harvest says what the page says and where; the coding project
(`TEPS_course_content_coding`) says what it means. The harvest delivers the
page's text, its sections, and the headings and labels that say what a
passage is ("Anbefalte forkunnskaper", "Karakterskala", "Hjelpemidler til
eksamen") as the page words them, together with DBH's fields. It uses none of
the coding project's categories (no codes for grading scales, exam forms or
required and recommended prior knowledge) and does not interpret wording. The
coding project maps the source's words to its categories, reading only the
published data, never the harvest's internal files or the pages. So a heading
or label that qualifies the text under it stays as a line of its section
(2026-11-26).

## Four kinds of text

Getting the personal data out and getting the plan text into the right
section are equally important for the quality of the data: the plans are
public pages, so anonymization is an improvement of the data, not a legal
requirement (2026-11-05; `methods.md` "Anonymization").

Every part of a plan's page is one of these:

1. **Personal data** are out of everything published, `course_plan` and
   sections alike: names of staff, e-mail addresses, phone numbers, contact
   and role lines with a name, signatures. A sentence that holds a name keeps
   the rest ("Ta kontakt med faglærer").
2. **Boilerplate** is out of `course_plan` and the sections. Text is
   boilerplate if
   - it is not written for this course's plan but belongs to the website
     around it, usually the same on every page: navigation, breadcrumbs,
     banners, year and semester pickers, buttons and link labels, script
     text, widgets (timetables, library and reading-list tools), site-wide
     link lists; or
   - it is about the page or the record, not the course: fetch, version and
     "last updated" stamps, PDF headers, footers and page numbers, approval
     stamps, and administrative dates and years (approval and publication
     dates, semester labels such as "Høst 2024" or "H23", exam dates, clock
     times; not years in the content or dates of cited documents). A season
     or year that is a fact of the course is plan text: the semester it is
     taught or assessed in ("Undervisningssemester: Høst", "Semester of
     instruction: Autumn", "Oppstart høst") and a year that sets a condition
     ("avlagt studieåret 2013-2014 eller senere", "Exception for academic
     year 2020-2021: Spring.").

   The test: would someone studying teacher education lose anything if it
   went? If in doubt, it is plan text.
3. **Plan text** is everything else on the page, and `course_plan` keeps it.
   That holds when the text is repeated in every plan of an institution (stock
   notices, admission rules) and when it belongs to none of the eight
   sections (title, facts box, admission, workload, course evaluation).
4. **Not a plan:** a page with no plan text about the course gives its
   offering no plan. Such pages are error pages, search pages, a later
   version of the plan shown in place of the requested one, a page that says
   the plan is on the English page (which is read instead, also when the page
   has an exam tab), and page shells:
   pages with no text about any of the eight sections below, only a title, a
   facts box, headings, placeholders, or plan text about no section (a
   credit-overlap box, a programme list). A page is a shell when no section
   can be cut from it and its plan text without the title and facts box is
   shorter than 1,500 characters; a longer page
   without sections stays a plan, since its text may be plan text that no
   heading marks (OsloMet's practicum courses).

## The sections

The eight sections are defined in `section_codebook.yml`: `course_content`,
`learning_outcomes`, `teaching_methods`, `assessment`,
`coursework_requirements`, `prerequisites`, `reading_list` and `practice`. A
section holds the plan text about its part, whatever heading the page puts it
under. Plan text about no part stays only in `course_plan`. The first seven do
not overlap; `practice` does (below). Where the line runs:

- **Assessment** holds the assessment design: what is assessed and how. That
  is the form, parts and weights, duration, individual or group work, the
  grading scale, the exam language and the permitted aids, with their heading
  ("Hjelpemidler til eksamen" over "Ingen" says that no aids are permitted;
  over only "-" or "Ikke relevant" it says nothing and goes). It also holds rules for the use of
  AI and for plagiarism, and temporary changes to any of these (COVID).
  Guidance on AI as study support under a heading of its own (UiS's "Bruk av
  KI som studiestøtte i studiearbeidet") is teaching methods, whole, also
  when its last sentence is on assessed work. An exam tab or exam table on
  the page counts too, with its header row.
  Logistics stay out: when, where and how to register (dates, rooms, exam
  systems, exam sessions, registration, resit and appeal rules, the examiner
  arrangement, the assessment semester).
- **Coursework requirements** hold what must be approved before the exam
  (arbeidskrav, compulsory attendance and activities, rules for absence from
  them), also when the page lists them under the assessment heading. When the
  page also holds the programme's or subject's plan (OsloMet's Fagplan), its
  rules for coursework and attendance join the course's own coursework
  requirements, after a lead that names the source.
- **Prerequisites** hold required and recommended prior knowledge and
  courses for this course, with the heading that says which it is
  ("Anbefalte forkunnskaper" over "Engelsk 1, 2, 3 og 4"; over only "Ingen"
  or "-" it says nothing and goes), not admission (to the programme, study right, who
  may apply), pointers to the admission rules or what passing this course
  permits later ("Emnet må være bestått for å kunne fortsette på Norsk 2.",
  in no section). A sentence that names both stays whole
  ("Opptak til femårig lektorutdanning og beståtte eksamener i henhold til
  forskrift.").
- **Practice** holds the text under a practice heading of its own
  ("Praksis", "Faget i praksis", "Gjennomføring av praksis", "Practice",
  "Supervised professional training"; UiT's "Praksis" line inside the
  teaching methods), and OsloMet's "Praksistilknytning" and
  "Praksisopplæring" in the subject's Fagplan, after the lead "Fagplanen
  sier:". It overlaps: the same text stays in the section it was in
  (mostly teaching methods, where by the codebook practicum belongs), so
  section lengths summed per plan count it twice. Not practice: a label with
  a bare value ("Praksisstudier: Ja"), a heading that only mentions practice
  ("Praksisrapport", NTNU's exam rows), a pointer alone ("For nærmere
  informasjon om praksis, se egen praksisplan.", "Praksisopplæring er nærmere
  beskrevet i programplanen."), a line that says there is none ("Det er
  ingen veiledet praksis i emnet.", which stays in teaching methods), and
  passed practice as a condition for the
  exam, which stays in coursework requirements. Running text about practice
  under another heading is in that section only.
- A part whose only text says that it is empty or elsewhere is not a section
  ("Ingen", "Ingen utover opptakskravet.", "-", "Se fagplanen.", a pointer to
  Leganto). A pointer to another
  part of the same page takes that part's text (OsloMet "Se fagplanen."),
  whether the page marks that part's label as a heading or writes it as a
  plain paragraph; the part runs to the next part label, and the short
  paragraphs it lists ("Metodikk", "Studietur") stay in it. A pointer to
  another course's page ("Fagplanen tilhørende dette emnet er lagt på emne
  MGMU4100 ...") is in no section.

## The plan id

Two offerings share a plan when their `course_plan` texts are the same after
normalization (`methods.md`, "Unit of analysis"). Plan text that changes with
the year or semester while the plan itself stays the same is kept in
`course_plan` but left out of that comparison, so it does not split plans.
Examples are the responsible unit when a department is renamed, the
semester fields of a facts box or an exam tab, the title and facts box as
a whole (a campus, a programme list or a course-code variant that changes
from year to year), and plan text in no section that changes the same way:
admission programme lists, subject areas and admission flags, and stock text
an institution rewords (evaluation, examiner arrangement, credit overlap). For the same reason the shell rule counts the plan text
without the title and facts box.

## Page parts

| Page part | `course_plan` | Sections |
|---|---|---|
| Staff names, e-mail addresses, phone numbers; contact and role lines; signatures | out | out |
| Site navigation, breadcrumbs, banners (UiO's status banner "Dette emnet er nedlagt / erstattet av ..."), year pickers, buttons, link labels ("Kopier lenke", "Vis timeplan", "Alt om eksamen ved NTNU", "Her finner du KI-kategoriene beskrevet" at NMBU), script text | out | out |
| Site-wide link lists and notices that are not part of the plan ("Mer om eksamen ved UiO …", UiB's exam footer, MF's library-access notice) | out | out |
| Timetable and exam schedule: weeks, rooms, lecture times, teaching start, exam dates and deadlines (MF's "Eksamensdatoer", whose exam forms the plan's assessment text gives) | out | out |
| Reading-list widget text (Leganto labels, "View online", item-type labels, tab bar); the list itself is plan text | out | out |
| Fetch, version and "last updated" stamps; PDF headers, footers, page numbers | out | out |
| Approval stamps ("Godkjent emneplan", "Godkjent av …" with date and approver) | out | out |
| Administrative dates and years, semester labels ("Høst 2024"), clock times; "Emnet tilbys ikke 2025/2026"; cohort and programme-version years ("Startkull 2022", "Bachelorstudium i billedkunst (2022)") | out | out |
| A season or year that is a fact of the course: the facts box's semester, "Oppstart høst", a year that sets a condition | in | out (a semester), in (a condition) |
| Title, course code | in | out |
| Facts box: credits, level, language, semester, campus, programmes | in | out |
| Responsible unit (department) | in, not in the plan id | out |
| Admission, study right, who may take the course, programme lists | in | out |
| Workload, costs, course evaluation, credit overlap, change log | in | out |
| Assessment design, also from an exam tab or exam table (NTNU, INN, Volda, UiT) | in | assessment |
| Notices that say something about the assessment, stock text or not: AI use, plagiarism, COVID changes of the exam form | in | assessment or coursework requirements |
| Exam logistics: sessions, rooms, exam system, registration, resit and appeal rules, examiner arrangement | in (minus dates) | out |
| Placeholders and pointers with nothing more ("Ingen", "Se fagplanen.", "Informasjon om ChatGPT … finner du her") | in | out |
| Error page, search page, later version, pointer to the English page, page shell | no plan | no plan |

## Known deviations

The data do not yet follow the spec here (a release ships the spec in the
version its data follow). Each item opens with what it concerns, in
parentheses: the sections by name, `course_plan` for the plan text, and "no
plan" for offerings left without one.

- (`course_plan`) UiB's responsible unit, an unlabelled link in the page's
  sidebar, is not in `course_plan`. Every UiB offering has its unit from DBH
  (`department_name`).
- (`course_plan`, all sections) A condition written with a season and a year
  loses both, with the semester labels: "studenter tatt opp på studieplanen
  som gjelder fra og med høsten 2013" (UiT), "fikk opptak fra og med høsten
  2021" (UiO), "tatt opp til femårig lektorutdanning høsten 2012 eller
  tidligere" (NTNU); 24 plans, all in the teacher-education frame (UiT 22). A
  guard for each wording would be needed to tell them from administrative
  dates of the same form ("Gjeldende fra høstsemesteret 2013", "Fra høst 2019:
  Endring i hjelpemidler"). Conditions written with an academic year stay.
- (`prerequisites`) Prerequisites keep some admission rules written as
  requirements, with no "Opptakskrav" or "Søkere" opening their line: the
  grade and school-point requirements for teacher education ("Minimum 35
  skolepoeng", Nord and NTNU), UiA's "Bachelorgrad eller tilsvarende utdanning
  av minst 180 studiepoengs omfang og minst to års relevant yrkespraksis." and
  OsloMet's "Eksterne søkere må ha bestått lærerutdanning som kvalifiserer for
  arbeid i skolen."
- (`assessment`) At the institutions with rules for their stock wordings (HVL,
  INN, MF, NMBU, OsloMet, Steiner, UiB, UiO, UiS, VID, HiOF; 2026-11-09; NMH
  and KHiO, 2026-11-16; DMMH and Barratt Due, 2026-11-21), assessment still
  keeps resit, appeal and examiner rules worded once or in a sentence that
  also says something about the design ("Oppgaven vurderes av intern og
  ekstern sensor på grunnlag av læringsutbyttebeskrivelser for emnet.", HVL;
  UiS's appeal rules on PDF lines wrapped mid-sentence, "Ved klage på
  karakterfastsetting ... skal studenten opp til ny muntlig eksamen."; NMH's
  resit rules under "Ny vurdering" other than the stock one, and the committee
  procedures of its doctoral thesis). The sections audit of 2026-11-08 found
  such wordings at each of them. They stay as extraneous text in assessment
  (user 2026-11-11): they do not hide the design, and a rule per wording costs
  code for little gain.
- (`course_content`, `learning_outcomes`, `teaching_methods`, `assessment`,
  `coursework_requirements`, `practice`) A paragraph that mixes meanings
  under a correctly mapped heading stays
  with its heading when its wording occurs in one course: teaching sentences
  under "Kort om emnet" ("Forelesninger vil ha en generell tilnærming til
  temaene, mens studentene fordyper seg i ...", NIH; the practice days of
  UiO's NOR4515), thesis design in course content or coursework
  ("Masteroppgaven kan leveres skriftlig eller i multimodal form og utføres
  individuelt eller i samarbeid ...", NMBU; "Masteroppgåva har to deler: ei
  innleiing (kappe) og eit artikkelmanus.", UiB), aims written as outcomes
  under the content heading (INN), practice assessment under "Gjennomføring
  av praksis" (UiO). The sections audit of 2026-11-08 found 9 such wordings
  in 280 sampled plans (INN, MF, NIH, NMBU, OsloMet, Steiner, UiB, UiO); a
  sentence is moved by meaning only where its wording recurs over many plans
  (user 2026-11-11), as UiT's "FoU-oppgaven skal normalt skrives i gruppe på
  inntil tre personer. Det kan søkes om å få skrive individuell oppgave.",
  which moves from course content to assessment (29 plans, 2026-11-29). A recurring wording stays too when it shares its sentence
  with the course's subject: LDH's placement courses open "Innhold" with
  "Emnet omfatter praksisforberedende studier ..., hvorav normalt 8 uker
  (240 timer) er tilstedeværelse i klinisk kontekst, der sykepleie tilpasses
  ..." (2026-11-21), and Barratt Due's column "Undervisning og
  læringsformer", course content on most pages, lists the activities of the
  main-instrument and chamber-music courses ("Individuell undervisning med
  hovedinstrumentlærer", "Prosjektuke med fordypning i repertoar og
  samspill"). So does a whole field of mixed text: UiB's ph.d. field
  "Utfyllende kursomtale", teaching methods, at times describes the content
  ("GCP er ein internasjonal etikk og vitskapleg kvalitetsstandard ..."),
  and KMD's "Utfyllende semesteromtale", course content, at times says how
  the module is taught (2026-12-01).
- (no plan) UiB's English page is not read: 10 of 17,441 UiB plans say only
  "Informasjonen fins ikkje på norsk." (courses described only in English),
  and their offerings have no plan (2026-11-11; a harvest of the English
  pages is not worth it for 10 plans).
- (`assessment`) Assessment at UiT, NTNU, Nord and FHS keeps resit,
  postponement and examiner rules worded from course to course ("Det er
  adgang til å kontinuere for studenter med studierett, jf. ...", "Students
  who failed the exam must re-sit both the written and the oral
  examination.", "Eksamen sensureres av to sensorer."). They often share a
  sentence with what the resit consists of ("Ved utsatt eksamen kan muntlig
  eksamen erstattes av skriftlig"), which is assessment design, so a rule for
  each wording would be needed to take them out without taking design
  (sections audit of 2026-11-05). The stock wordings are out since
  2026-11-29: UiT's resit, postponement and registration sentences ("Ved
  karakter F/ikke bestått tilbys kontinuasjonseksamen i begynnelsen av
  påfølgende semester.", "Ved gyldig forfall tilbys utsatt eksamen ...",
  "Frist for oppmelding til kontinuasjonseksamen er 15. januar ...") and
  thesis deadline, NTNU's resit pointer ("Ny/utsatt eksamen blir gjennomført
  i samsvar med gjeldende studieforskrift ved NTNU.") and appeal rules, and
  USN's examiners stated alone ("Intern og ekstern sensur.").
- (`assessment`) Nord states the assessment semester on the line of the
  design ("Muntlig (MU): Tidspunkt: vårsemester. Individuell muntlig eksamen
  inntil 30 minutter ...", "Teller 70/100 av karakteren vårsemester."; 19
  wordings in 68 lines). It stays: in courses over two semesters it tells
  the parts apart, and it shares its sentence or line with the design.
