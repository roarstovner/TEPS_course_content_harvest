# Section Extraction


## Post-Harvest: Section Extraction

The pipeline splits each course plan into its parts and writes
`data/processed/plan_sections.RDS` with one row per plan and section
(`plan_id`, `plan_content_id`, `institution`, `course_code`,
`source_course_id`, `section`, `text`), keyed like `course_plans.RDS`. A
plan’s sections are cut from the page of `source_course_id`, the
offering whose text the plan keeps, so they match its `course_plan`. The
eight sections are `course_content`, `learning_outcomes`,
`teaching_methods`, `assessment`, `coursework_requirements`,
`prerequisites`, `reading_list` and `practice`. `practice` is an
overlay: its text is also in another section (mostly
`teaching_methods`), so section lengths summed per plan count it twice
(Practice Overlay below). Section text is anonymized with the same
`anonymize_text()` as `course_plan`: sections are cut from the raw
`html`/`extracted_text`, so this step must keep anonymizing. Admission
text, exam logistics and placeholder rows such as “Se fagplanen.” are
left out. What a section holds and what it leaves out is set by
`course_plan_spec.md`.

`tar_read(metrics)` has the number of plans with each section per
institution and `pct_text_in_sections`, the median share of a plan’s
text that its sections hold (what is left is metadata, admission text,
exam logistics and headings the map does not know). `tar_read(unmapped)`
lists the headings the extractor could not map, with the number of pages
each is on, and `tar_read(heading_use)` every pattern of the heading map
with the pages it opens a section on: a pattern on no page is a
candidate for removal (the html reader’s text fallback, used for uis PDF
plans, is not counted). To map a new heading, add a pattern to
`R/section_heading_map.R`; how each institution is split is set by the
`section_*` fields in `R/institution_config.R`.

### Blocks and Sections

Each page is read once into a **block table** (`R/blocks.R`): one row
per heading, sub-heading or piece of text, in document order, with the
section a heading maps to. `sectionize()` (`R/extract_sections.R`) then
walks the blocks with the same rules for every institution: a heading
opens its section (an unmapped one closes it, unless it names a lettered
or numbered component of the course, “D: Støtteemner” (nmh), which stays
a line of the open section), a sub-heading switches section only inside
a mapped one, and text goes to the open section. What differs between
institutions is how their pages are read, set by `section_strategy` and
the other `section_*` fields in `R/institution_config.R`:

<table>
<colgroup>
<col style="width: 33%" />
<col style="width: 33%" />
<col style="width: 33%" />
</colgroup>
<thead>
<tr>
<th><code>section_strategy</code></th>
<th>Institutions</th>
<th>Reads</th>
</tr>
</thead>
<tbody>
<tr>
<td><code>html</code></td>
<td>oslomet, uia, ntnu, inn, hiof, hivolda, hvl, mf, nord, nih, uib,
uio, uis, uit, nmbu, fhs</td>
<td>The DOM under <code>selector</code>. Falls back to <code>text</code>
when it finds &lt; 3 sections, if the text gives more sections and one
that no heading on the page names</td>
</tr>
<tr>
<td><code>json</code></td>
<td>nla</td>
<td>Titles and contents in the embedded EmneplanPage JSON</td>
</tr>
<tr>
<td><code>text</code></td>
<td>usn, steiner, hfy (+ the fallback, e.g. uis PDF plans)</td>
<td>Heading-shaped lines in <code>extracted_text</code>; skips the title
and facts box and a table of contents (“Innholdsfortegnelse”, usn), and
a line repeating one of its entries is a heading, so an unmapped one
(“Annet”) ends the section; any other line switches only as a whole
heading, a heading-map pattern with or without a closing colon (“Ny og
utsatt eksamen”, “Eksamen/vurdering”; not a bullet, topic or book title
that contains one, such as “Vurdering av pasientens kartlagte smerte” or
“Vurdering for læring”) after a blank line; an exact <code>.drop</code>
heading needs none (“Arbeidsmengd”, uis PDFs); inside a numbered
requirement (“Arbeidskrav 2: …”, usn) its labels “INNHOLD” and
“VURDERING” are text up to the next heading</td>
</tr>
<tr>
<td><code>noop</code></td>
<td>samas</td>
<td>—</td>
</tr>
</tbody>
</table>

The `html` reader writes a table as one line per row, its cells
separated by tabs, so an exam table has one line per exam.

Fields for the `html` reader:

- `selector` and `exclude` (shared with the fulltext): the container,
  and elements in it that are not read (mf’s contact card, banner and
  the facts box’s buttons; uis’s facts-box links; nord’s “Kopier lenke”
  label; ntnu’s timetable tab and the exam tab’s link, rooms and
  comments). `exclude` holds CSS selectors; an entry that starts with
  “/” is XPath, for an element picked by its text (ntnu’s “Dato”, “Tid”
  and “Sted og rom” labels with the value after them).
- `facts` (shared with the fulltext): the elements that hold the title,
  the course code and the facts box (every `html` institution; for nla’s
  JSON the parts `"title"` and `"table"`), and plan text in no section
  that changes from year to year while the plan stays the same (ntnu’s
  admission programme list, credit-reduction box and subject areas;
  uia’s student evaluation and admission flags; hivolda’s evaluation and
  examiner sentences and programme list; nord’s “Type emne”). Their
  blocks are flagged `facts`: in `course_plan`, but in no section (a
  heading inside them opens none), and not in the plan text (`plan_text`
  in the fulltext table) that the plan id, the shell rule and the
  sections’ text fallback read, so a campus or programme list that
  changes from year to year does not split a plan. In pages read as text
  (usn, steiner, uis PDF plans) the title and facts box are the lines
  before the plan: a metadata block matching `section_text_header`, or
  the lines before a table of contents (usn).
- `section_heading_selector`: section headings (default `h2`; ntnu
  `"h2, h3:not(.exam-assessment-form)"`, inn’s `div.label`, uib’s and
  mf’s `summary`, nord’s `button.ac-trigger`).
- `section_scope`: elements that hold a section of their own (`details`,
  nord’s `div.ac`); the section open around them continues after them.
- `section_initial`: section for text before the first heading (mf’s
  untitled intro is course_content).
- `section_untitled`: elements that hold a section without a heading, as
  `c(selector = section)` (nord’s short description
  `div.placeholder-text` is course_content; the title and course code
  before it stay out).
- `section_label_selector`: a list of labelled fields (“Forhåndskrav:
  …”, nmh’s summary list before “Kort om emnet”; barrattdue’s facts
  column “Kort om emnet”; ldh’s facts card, whose fields are `<p>`s).
  Each item (an `<li>`, or a child element of a list without them), by
  its label, the text before its colon or line break, opens the section
  `section_headings` maps it to (only those; an unmapped label opens
  none, so its item is in no section), and the item is its text; the
  fulltext reads the list as before. Inside a facts box, an item whose
  label maps is plan text, not facts (barrattdue’s and ldh’s “Krav til
  forkunnskaper”, `.admission`, since 2026-11-21; barrattdue’s
  “Avsluttende vurdering”, assessment, since 2026-11-22); the other
  items stay facts. An item without a label that names a passed course
  (“Bestått KAM3300 Ensemblesang og kammermusikk 2”, barrattdue) is
  labelled by its first word, “Bestått”, which maps only where
  `section_headings` names it (barrattdue, `.admission`; 2026-11-22).
- `section_fields`: hivolda’s Drupal fields (`div.field-<name>`) are the
  headings, each mapped to a section by its class name; text outside the
  fields (title, programmes) is in the fulltext but in no section.
- `section_subheading_selector`: elements inside a section that switch
  to another section (uio `"h3, h4, p"`; `"p"` for uia, oslomet, hiof,
  hvl, nmbu; mf’s intro paragraphs). A `<p>` counts if its whole text
  (minus a trailing colon) equals a heading pattern, or if its leading
  `<em>`/`<strong>` run or its first or last `<br>`-separated line does
  (uia `<p><em>Faget i praksis</em>I løpet …</p>`). A whole-bold `<p>`
  that names no section is a group label: it ends a sub-section and
  returns to the parent. Sub-headings act only under a mapped heading
  (oslomet’s programme “Fagplan” block stays out); one naming the
  section already open (“Kunnskap”) stays as content. A `<p>` in a list
  item is skipped unless that `<li>` holds a section heading (oslomet’s
  accordion). An unmapped `h3` hands its text back to the parent
  section, keeping the heading as its first line. With
  `section_subheading_exact` (nmh, whose `h3`s after an `h2` name
  topics, exam parts and numbered requirements), a heading tag maps only
  by its whole text (“Avsluttende vurdering”, “Pensumlitteratur”,
  “Anbefalt litteratur”), not by a substring pattern (“Orgelkunnskap” is
  no learning outcome), and an unmapped one is a line of the section it
  is in. A practice heading (“Praksis”) there is a part of the `h2` it
  is under: a line of that section whose text is also practice
  (DISTUD78’s “Praksis” under “Arbeidskrav”, coursework; since
  2026-11-26). A colon-ended lead-in naming a coursework gate (“…
  følgende obligatoriske aktiviteter:”) starts coursework_requirements.
  So does a numbered requirement, whole `<p>` or its leading
  `<em>`/`<strong>` run (“Arbeidskrav II: Helseundervisning”,
  “Obligatorisk arbeidskrav 1”, “Arbeidskrav 2 - Notat”; a title after a
  bare space only in an all-bold `<p>`, and not a sentence), keeping its
  text; under such a sub-heading or lead-in a bold label
  (“Vurderingskriterier:”) stays in coursework_requirements up to the
  next mapped sub-heading or heading, and so it does under a numbered
  requirement that is a list item of its own in coursework (himolde’s
  `<li>Arbeidskrav I</li>` over a bold title; since 2026-11-26). A
  selector that starts with “/” is XPath: fhs’s paragraphs, except those
  naming a gate in the accordion “Arbeidskrav og vurdering”, which stay
  in assessment for `section_inline_coursework`, and “Emnets
  oppbygning:” with a colon, a module list in course content (MILM4106).
- `section_headings`: headings and sub-headings (whole text, minus a
  trailing colon, lower case) this institution maps on its own, looked
  up before the heading map, by both readers: the html reader’s headings
  and sub-headings, and the text reader’s heading lines (PDF plans, the
  html reader’s text fallback; since 2026-11-20: ldh’s study-plan PDFs,
  “Emnets læringsutbytte”, “Vurderings-/eksamensform og
  vurderingsuttrykk”). nord’s “Adgangsregulering” (on the English pages
  “Access regulation”, since 2026-12-01) mixes admission with the
  courses the course requires; it maps to `.admission`, of which only
  the sentences naming a prior course, credits or a passed part that are
  not admission join prerequisites (`.admission_prerequisites()`), after
  the page’s own and without those it already says, and so does a
  sentence that joins a degree in a named subject to the admission
  (“Bachelorgrad i musikk og Opptak til Praktisk-pedagogisk utdanning”,
  barrattdue; since 2026-11-23), whole; so do aho’s access field,
  “Generell adgangsinformasjon for emnet” (“Admission requirements”;
  since 2026-11-22), whose course codes (“61 110”, “70 111 GK1
  Introduksjon til design”) under “Gjennomført:” count as prior courses,
  and whose label “Recommended previous knowledge” keeps the lines after
  it whole (but a link), with the label (since 2026-11-26). A
  prerequisite label line (“Krav til forkunnskaper”) or a field’s label
  (“Krav til forkunnskaper: BSY-100”, ldh, barrattdue) stays before what
  is kept (since 2026-11-26). So do uia’s admission field for
  single-course students, “Opptakskrav hvis tilbudt som enkeltemne” (“om
  tilbydd”, “Admission Requirement if given as a free-standing course”),
  and nih’s “Hvem kan ta dette emnet?” (“Admission to the course”),
  which the map drops (“BE-110 … or equivalent in addition to Higher
  Education entrance qualifications.”, “Enkeltemnesøkere må ha fullført
  60 studiepoeng friluftslivsfag …”; since 2026-11-25); there a degree
  or a completed teacher education the applicants hold, with no course
  code or credits in a subject (“Opptakskrav er bachelorgrad …”, “For
  enkeltemnestudenter: fullført lærerutdanning …, samt ordinære
  forkunnskapskrav.”), is admission, and a bare lead-in of up to six
  words left last (“I tillegg:”, “Recommended prerequisites:”) goes.
  uit’s “Undervisnings- og eksamensspråk” (“Language of instruction and
  examination”) maps to `.exam_language`, of which the label with the
  exam-language sentences and bare values (“Norsk”) joins assessment
  after the page’s own (`.exam_language_text()`); the teaching language
  alone goes. fhs’s “Opptakskrav” holds required courses (prerequisites,
  where the map drops it as admission), “Målgruppe” who may take the
  course (`.drop`), and the Etterretningsskolen’s “Emnets oppbygning”
  (or “oppbygging”) and “Arbeidsformer og læringsaktiviteter”
  (teaching_methods; the map has the latter only as a substring pattern,
  which a `<p>` does not match). nmh’s English pages: “Overview”
  (course_content) and “Structure” (its “Organisering”,
  teaching_methods), too generic for the map. fjellhaug’s attendance
  headings, “Oppmøte og fravær” and “Attendance and absence” (the
  attendance requirement and the absence limit), are coursework
  requirements (2026-11-26).

Other fields:

- `section_text_header`: regex for a title + metadata block at the top
  of `extracted_text` (uis PDFs: “Emnekode:”, “Tilbys av:”; steiner’s
  PDFs: “Studiepoeng”, “Undervisningsspråk”); the `text` reader skips it
  and files the untitled paragraph after it as course_content, and the
  plan id leaves it out. A field of the block whose label
  `section_headings` maps (“Label: value”, or a table’s “Label value”
  with its wrapped lines) is a section of its own: ldh’s “Krav til
  forkunnskaper: BSY-100, …” (`.admission`, 2026-11-21).
- `section_inline_coursework`: move “Arbeidskrav (AK): …” /
  “Obligatorisk deltakelse …” lines from assessment to
  coursework_requirements (nord, uit, ntnu, usn, fhs, dmmh, aho); a gate
  heading (“OBLIGATORISKE ARBEIDSKRAV”, ntnu; fhs’s “Obligatorisk
  arbeidskrav:”; aho’s “Compulsory work requirements:”, also misspelt
  “Compulasory”) takes the lines under it up to the next heading, gate
  heading or the first line about the exam (not a list item that opens
  with participation, uit’s “Deltakelse på medstudenters
  eksamensframlegg”, 2026-12-01). A colon-ended gate line takes the
  paragraph under it up to a label (“Midtveisvurdering:” after
  “Arbeidskrav som må godkjennes for å starte i praksis:” over “- PL1”,
  dmmh), and lines of coursework codes after a gate, across blank lines,
  follow it (dmmh: “PEK1: K1-DR1 og K1-DR2”, “F-TF1 er ekvivalent med AK
  1”; `.coursework_code_row_regex`), as does dmmh’s “(P) betyr at
  arbeidskravet bygger på oppgaver …”. At every institution, with or
  without this field, a sentence in assessment that makes approval,
  attendance or a passed test a condition for the exam (“Arbeidskrav må
  være godkjent før studenten kan framstille seg til eksamen”), or that
  takes the right to the exam for want of it (“Student som ikke
  oppfyller arbeidskrav mister retten til å framstille seg til
  eksamen.”, nih’s “… forfeit the right to take the final examination
  (see below) if the group assignments are unsatisfactory.”; since
  2026-11-25), moves alone (`.gate_sentence_regex`); one about the
  exam’s own parts, a row of an exam table or one that counts towards
  the grade stays. So does compulsory attendance stated alone, from
  assessment, teaching methods and course content (“70 % obligatorisk
  deltakelse på seminarundervisning”, “Det er obligatorisk deltakelse på
  samlingene.”, “All undervisning er obligatorisk.”, “Det er derfor
  obligatorisk oppmøte i undervisningen.”, “Attendance to lectures and
  seminars is mandatory.”, “Fravær over 20 % … medfører …”;
  `.attendance_sentence_regex`), but not a negation, attendance in
  praksis or clinical studies, a sentence about the exam, “krever aktiv
  deltakelse”, or a list of teaching forms with attendance in it
  (“Forelesninger, teoriøvinger og laboratoriearbeid med obligatorisk
  tilstedeværelse.”, “… undervisningstimer i form av forelesninger og
  seminarer med obligatorisk oppmøte, …”, fjellhaug, since 2026-11-26).
  One about attendance “på disse” takes the sentence before it, which
  names what it points to.
- `exam_sessions`: the page lists the exam parts once per exam session
  (ntnu’s exam tab: “Ordinær eksamen - Høst 2022”, “Utsatt eksamen -
  …”). The assessment section and the plan id keep the parts of one
  session, the first ordinary one, without the session headings and the
  exam system (`.exam_tab_design()`); `course_plan` keeps them all.
- `section_pointer`: a section whose text is only a pointer to another
  block of the page (“Se fagplanen.”) takes the text under a sub-heading
  of that block, after a lead naming the source. oslomet: teaching
  methods from the subject’s “Fagplan” block (“Fagets arbeids- og
  undervisningsformer”), as “Se fagplanen. Fagplanen sier: …”. The parts
  under the `append` sub-headings join their section when the page has
  it with text of its own (oslomet: the Fagplan’s “Arbeidskrav” and
  attendance parts join the coursework requirements), and a line
  starting with a `stop` label ends a part (labels the page did not mark
  as sub-headings: “Skikkethetsvurdering”, “Vurderingsuttrykk”). The
  parts under the `add` sub-headings that say more than a pointer join
  their section, or make it, on a page with a section of its own text
  (oslomet: the Fagplan’s “Praksistilknytning” and “Praksisopplæring”
  make `practice`, not “Praksisopplæring er nærmere beskrevet i
  programplanen.”). A block that writes a configured label as a plain
  paragraph has its labels read from paragraphs: those configured, those
  starting with a `stop` label and those matching `ends` (the block’s
  other part labels, which only end a part) become sub-headings; other
  short paragraphs, the items a part lists, stay text (oslomet’s 2020
  Fagplans; 2026-11-29).

### Practice Overlay

`sectionize()` copies the text under a practice heading to `practice`
while it also goes to the section that heading maps to. Practice
headings are the heading-map rows with `practice = TRUE`
(`R/section_heading_map.R`), matched on the whole heading minus a
closing colon: “Praksis”, “Faget i praksis”, “Gjennomføring av praksis”,
“Practice”, “Supervised professional training”. The copy runs to the
next heading, start or end of a scoped element, or sub-heading; under a
practice heading an unmapped sub-heading stays as a line. A practice
sub-heading counts only inside a mapped section (not in oslomet’s
Fagplan block, whose practice parts come through `section_pointer`
`add`), and a text line that is a practice heading opens the copy inside
teaching methods (uit’s “Praksis” paragraph), not elsewhere (an exam row
“Praksis”) unless it is a lettered component (“D. Praksis”, nmh, in
course content; the practice tests read the heading after such a
letter), and only when the text after it opens with a sentence or a line
with a count (“15 dager”) or three words (uis’s “15 dager veiledet
praksis”; `.opens_sentence()`), not with a label or list item: ntnu’s
learning-forms list (“Praksis”, “Veiledning”, “Utfyllende informasjon:”,
“Obligatoriske arbeidskrav:”) is not practice text. Labels
(“Praksisstudier”, “Omfang av praksisstudier”) and headings that only
mention practice are not practice headings. A practice heading over a
bare value (one line of at most three words, not about practice and with
no length of time: usn’s “Praksis” over “Videregående skole” or “1.-7.
trinn”; `.bare_value()`, 2026-12-01) is a label: no practice, and the
value stays in its section as one line “Praksis: Videregående skole”.
Practice is not touched by the sentence moves; `.clean_sections()`
removes the praksis pointers (`.praksis_pointer_regex`) from it as from
teaching methods, so a practice part that only points to a practice plan
is no section; from practice alone go lines that say the course has none
or only point to the practice plan (“Det er ingen veiledet praksis i
emnet.”, “Se praksisplan for MGLU5.”, “Studenter som tar emnet som en
del av … følger egen praksisplan.”, `.no_practice_regex`), which stay in
teaching methods.

### Heading Map and Cleanup

`match_heading_to_section()` (`R/section_heading_map.R`) checks exact
equality against every pattern first, then substring patterns in table
order (first hit wins; rows with `exact = TRUE` only match whole
headings). The `text` reader only accepts heading-shaped lines
(capitalised, ≤ 8 words, no digits, no “Label: value”, no closing full
stop) that are a whole pattern, so a content line such as “Vurdering for
læring” is text; its heading counts (`page_headings`) pass
`word_start = TRUE` so “elevkunnskap” does not match “kunnskap”.
Patterns mapped to `".drop"` end the current section and their text is
discarded: admission headings (“Opptak til emnet”, “Opptakskrav”, “Hvem
kan ta dette emnet?”) and exam logistics (“Mer om eksamen ved UiO”,
“Sensorordning”, resit headings such as “Ny/utsatt eksamen”). Exam aids,
exam language, grading scale and AI rules stay in assessment. A `label`
heading (“Hjelpemidler til eksamen”, “Eksamensspråk”, “Karakterskala”,
“Om bruk av KI”, “Fravær fra obligatorisk aktivitet”; since 2026-11-26
also “Grading scale”, “Vurderingsuttrykk”, nhh’s “Permitted Support
Material” and fjellhaug’s “Hjelpemiddel(l)iste ved eksamen”; since
2026-12-15 uis’s “Om KI:”, “Kjeldehenvising og KI” and
“Kjeldetilvising(ar) og KI”, and “Bruk av KI som studiestøtte i
studiearbeidet” and “Using AI to support learning and study activities”,
in teaching methods; since 2026-11-26 also the prerequisite headings
that say whether prior knowledge is required or recommended: “Krav til
forkunnskaper/-ar”, “Forkunnskapskrav”, “Anbefalte forkunnskaper”,
“Tilrådde forkunnskapar”, “Absolutte forkunnskaper”, “Obligatoriske
forkunnskaper”, “Forutsatte forkunnskaper”, “Required/Recommended
prerequisites”, “Recommended previous knowledge”, “Formal prerequisite
knowledge”, hvl’s “Entry requirements”; not “Forkunnskaper”, “Forkrav”
or “Prerequisites”, which only name the section) stays as a line of its
section, since the text under it (“Ingen”, “Norsk.”, “A-F”, “Liste A”,
“Engelsk 1, 2, 3 og 4”) says nothing alone; with nothing but a dash or
pointer under it (“N/A”), it goes, and so does a prerequisite label over
“Ingen”, the placeholder it is in prerequisites. A label line whose text
the cleanup took (an admission sentence) or the anonymizer took (uis’s
PDF page break, “side 1” and the running header, under “Forkunnskapskrav
Ingen”; 2026-11-27) goes too (`.drop_empty_labels()`, again after
anonymization in `partition_sections()`). An English heading maps as its
Norwegian counterpart on the same site: on UiA’s and NIH’s English-tree
pages (since 2026-11-23) “Examination requirements” (“Vilkår for å gå
opp til eksamen”) to coursework requirements, ahead of the substring
“examination”; “Assessment/exam”, “Prerequisite” and “Core literature”
(“Vurdering/eksamen”, “Forkrav”, “Kjernelitteratur”) to assessment,
prerequisites and reading list (all exact rows). “Admission Requirement
if given as a free-standing course” (“Opptakskrav hvis tilbudt som
enkeltemne”), which the map drops, is UiA’s `.admission` (below).

HTML is parsed by `.read_doc()`, which drops `script`, `style`, `select`
and `label` (ntnu script text, uib semester picker); the `json` reader
parses the page itself because its data is in a `<script>`.

A prerequisites label inside course_content (“Forkunnskapskrav”, uit’s
“Om emnet”) moves the paragraph it names to prerequisites
(`.split_inline_prerequisites()`), and a paragraph of 40 or more
characters that its section repeats is kept once. A moved line of 20 or
more characters that its new section already has, also without a label
(“Oppmøte: …”), is not added again (aho states attendance under the
teaching and in the exam description; 2026-11-22). Sentences an
institution writes under the wrong section move to the right one
(`.sentence_moves`): phs’s feedback on the arbeidskrav, written under
“Vurdering” (“Studentene blir vurdert underveis gjennom arbeidskrav, og
får tilbakemeldinger …”), to coursework requirements, and “Deler av
mappen vil være gjenstand for en avsluttende vurdering.” from teaching
methods to assessment; uit’s law progression rules (“Før studentene kan
begynne på 4. avdeling, må de ha bestått 3. avdeling.”, “Ex. fac.
(JUR-0500) må være bestått …”) from assessment and course content to
prerequisites, and its admission sentences in course content (“Emnet kan
ikke tas som enkeltemne.”, “Emnet er forbeholdt studenter med studierett
ved …”) out of the sections when every clause says who may take the
course and none names a prerequisite (`.uit_admission_sentence()`:
“Emnet utgjør praksisdelen i utdanningen og kan ikke tas som
enkeltemne.” stays); hivolda’s “Bestått didaktikkemne 1.” from
coursework to prerequisites; barrattdue’s “Gjennomført undervisning og
arbeidskrav er gyldig(e) inntil to semestre etter ordinær eksamen.” from
teaching methods to coursework, DID’s “Obligatorisk kurs:
instrumentalteknikk og kroppsbevissthet” from course content to
coursework, and the elective chamber-music courses’ admission rule
(“Opptak i emnet forutsetter at kriterier som besetning og repertoar
oppfylles …”, 2026-11-23) out of the sections; aho’s gates written in
the teaching text or the exam comment (`.aho_gate_sentence()`,
2026-11-23), from assessment and teaching methods to coursework: a
sentence about attendance or submission that states a requirement
(“Students are required to attend weekly seminars.”, “Final reviews are
mandatory”, “Oppmøte påkrevd: Ja”), a consequence (“Alle oppgaver må
være levert for å bli sensurert i kurset.”, “… in order to be assessed”,
“Kurset er praksisbasert der høyt oppmøte … er en forutsetning for
gjennomføring av kurset.”) or an attendance threshold (“det forventes 80
% oppmøte på forelesninger”); a bare expectation (“Fysisk oppmøte … er
forventet og nødvendig for å oppfylle læringsutbytte.”), the assessment
design, the final work, the portfolio’s parts (“Alle prosjektoppgavene
må leveres.”), deadlines and a lead-in (“… the following activities and
assignments:”) stay, and an “Attendance:”/“Oppmøte” label goes with the
paragraph under it only when all of it moves (a move’s `label`); dmmh’s
practice courses’ attendance rule (“All undervisning i kunnskapsområdene
bidrar til studentens forberedelse til praksis, så tilstedeværelse … er
en forutsetning …”) from prerequisites to coursework, and their transfer
rule (“Ved overflytting fra annet studieprogram …”) out of the sections;
nhh’s stock rule for how long approved coursework counts (“Compulsory
activities (work requirements) is valid for one semester after the
semester it was obtained.”, 2026-11-26) from assessment to coursework,
once when the page says it under both; and fhs’s and nmh’s
course-content sentence that names only the courses it builds on (“Emnet
bygger på ING1502 Matematiske metoder 1.”, “Emnet bygger på
Hovedinstrument I (UTHO13).”) to prerequisites. At phs the paragraphs
under “Læringsutbytte” before “Kunnskap” that describe the subject, not
the outcomes (“Pedagogikk i instruktørutdanningen vektlegger …”), go to
course content (`.split_lo_intro()`); a lead-in (“Etter gjennomført emne
har studenten følgende læringsutbytte:”) stays.

A paragraph can open a section as a sub-heading would, keeping its text
(`.text_subheading_rules`, per institution): fjellhaug writes the final
assessment after the arbeidskrav in one paragraph group, so
“Sluttvurdering” (bold alone, before a line break, or opening a
sentence, “Sluttvurdering i emnet er mappevurdering …”) and the exam
table’s header row (first cells “Vurderingsform”, “Varighet” or “Form of
assessment”, “Duration”) switch back to assessment, with the grading
sentence after them (2026-11-26). uis’s line “Kildehenvisning og KI”
inside the coursework block opens assessment with the source-use and AI
rules under it; a rule that can match inside a block (`(?m)^`) splits
the block at its line (2026-11-29). Since 2026-12-15 “Om KI:”,
“Kjeldehenvising og KI” and “Kjeldetilvising(ar) og KI” do so too, also
in PDF plans (the text fallback), and the practice requirement that
follows the AI text in one plan goes back to coursework.

`.clean_sections()` removes `.drop` rows, strips page widgets, pointers
and stock logistics sentences from assessment/coursework
(`.section_noise`: uib banner and footer, hvl’s “Mer om hjelpemidler”
link, oslomet’s resit sentence, himolde’s exam system “- Inspera” after
the form, nhh’s pointer to the exam regulations after the permitted aids
(“All in accordance with Supplementary provisions to the Regulations …”,
“Alt i henhold til Utfyllende bestemmelser …”, with the aids heading
when it is all there is under it), a deadline weekday as the duration
and a start time, uis’s quoted rule for the number of attempts,
steiner’s wrapped examiner and resubmission lines, …; notices about the
assessment such as AI, plagiarism and COVID rules stay, and so do exam
tables with their header row), removes logistics and cost sentences from
every section (`.logistics_sentences`: hvl’s “Tid og sted for eksamen
blir opplyst på Studentweb.”, exam dates, material fees and excursion
prices; phs’s workload, “Omfanget på videreutdanningen er anslått til
ca. 420 timer.”; uia’s, ntnu’s and uit’s workload stated alone, “Emnet
har et forventet arbeidsomfang på rundt 200 timer.”, “Forventet
arbeidsinnsats i emnet er 135 timer.”, but not a split into teaching
forms, supervision hours or a sentence with a compulsory part; the
examiner arrangement stated alone, “Intern og ekstern sensor benyttes.”,
“Intern sensur med minst to sensorar.”, at hvl, inn, uib, uio, vid, dmmh
and barrattdue, and at dmmh and barrattdue who the examiners normally
are (“Sensur med to interne sensorer, normalt seksjonsleder og
hovedinstrumentlærer.”, “Intern sensor er normalt samme person som var
opponent …”, `.examiner_role_regex`), but not “… av intern og ekstern
sensor med karakterskala A – F.”; dmmh’s resubmission rules (“Ved ikke
godkjent praksisrapport gis det mulighet til å levere en gang til.”);
aho’s exam system (“Besvarelsen leveres i Wiseflow.”, “Du må gjøre deg
kjent med innlogging og innleveringsmåte …”), source-use notice, Moodle
pointers and the diploma’s withdrawal deadline, but not “Fem timers
skriftlig hjemmeeksamen i Wiseflow.”; uia’s pointers to Canvas alone on
both trees (“Nærmere informasjon gis i Canvas ved semesterstart.”, “More
information will be given in Canvas at the start of the semester.”,
“Please refer to Canvas for more information.”, not “Approved mandatory
assignment, further information will be given in Canvas …”) and its exam
held both semesters for the auditors (“Due to grade requirements for
state authorised auditors, a regular examination will be held both
autumn and spring.”), and nih’s submission period (“Prosjektoppgaven
leveres i Wiseflow i en oppgitt innleveringsperiode på slutten av
semestret.”, also in English; 2026-11-25); nhh’s hand-out and deadline
stated alone (“The assignment will be distributed in January.”, “The
submission deadline will be in April.”, “Submission deadline is 7 weeks
after the last lecture.”, not “… and must be submitted within three
weeks.”) and its stock resit rule (“Re-take is offered the semester
after the course was offered for students with valid compulsory
activities …”; 2026-11-26); and barrattdue’s dated deadlines (“Frist for
innlevering av årsrapport 15.mai”), who decides or assesses the resit
(“Dette avgjøres individuelt av faglærer.”, “Individuell vurdering av
faglærer/seksjonsleder”) and (2026-11-23) its stock resit rules (“Den
delen som ikke er bestått må gjennomføres på nytt. Deretter gis det ny
samlet vurdering.”, “Studenten må gjennomføre hele eller deler av emnet
på nytt.”), but not “Ny innlevering av refleksjonsnotat,
repertoarrapport og ny praktisk eksamen.”; uit’s stock resit,
postponement and registration sentences and thesis deadline (“Ved
karakter F/ikke bestått tilbys kontinuasjonseksamen i begynnelsen av
påfølgende semester.”, “Ved gyldig forfall tilbys utsatt eksamen …”,
“Innleveringsfrist er 15. mai i vårsemesteret og 1. november i
høstsemesteret.”), with the label “Kontinuasjonseksamen” when nothing is
left under it (`.logistics_labels`), ntnu’s appeal rules (“Studenten kan
framsette klage på sensur når sluttkarakteren for emnet er kunngjort.”;
not “Delvurderinger kan tas opp eller forbedres enkeltvis.”), usn’s
examiners stated alone (“Intern og ekstern sensur.”) and nord’s
programme placement in prerequisites (“Emnet er en integrert del av
Sørsamisk grunnskolelærerutdanning 1-7.”; not when the sentence names a
prior course; 2026-11-29); resit and appeal rules that say only who may
resit or resubmit, when or how often (“For ikke å bruke et
eksamensforsøk, må studenten aktivt trekke sin vurderingsmelding …”, mf;
“Studenter som … får vurderingen F, kan melde seg opp til ny/utsatt
eksamen.”, oslomet; “The mark can be appealed.”, hiof), but not what the
resit consists of (“Ved kontinuasjonseksamen bearbeides samme oppgave.”,
“Utsatt eksamen er en individuell skriftlig hjemmeeksamen.”); pointers
to the exam pages and the exam system, hvl’s “Studieprogram: …” line,
inn’s course-evaluation sentence, uio’s “Adgang til undervisning: …”;
and uis’s workload budget, a header such as “Forventet timeinnsats (413
timer):” with the lines of hours under it, and dmmh’s examiner row of
the exam table, “Sensorordning:og ekstern”, ntnu’s “Ny/utsatt eksamen
blir gjennomført i samsvar med gjeldende studieforskrift ved NTNU.”,
uis’s “Eksamenssystem WISEflow” line, usn’s “Endringer i emneplanen kan
forekomme.” and “Emnet skal gjennomføres i samsvar med emneplan i
praksis.” lines (2026-11-29), `.logistics_blocks`), removes admission
and study-right sentences, pointers to the admission rules and “Ingen
utover opptakskravet.” from prerequisites, keeping a sentence that also
names a prerequisite (`.strip_admission_lines()`), removes outgoing
progression rules from every section, what passing this course permits
later (“Emnet må være bestått for å kunne fortsette på Norsk 2.”, vid’s
“Studenter kan, ved å gjennomføre dette emnet … gå videre til …”,
barrattdue’s “Eksamen må være bestått for at studenten skal kunne
fortsette PPU-studiet 2. år.”; “En må ha fulgt Kunst og håndverk 1 for å
kunne fortsette på …” only when the course named is this one by its
title, `.is_progression_sentence()`), drops placeholder-only rows
(`.placeholder_phrases`: “Ingen”, “Se fagplanen.”, “-”, Leganto
pointers, “Oppgis senere.”, “… ikke publisert ennå”, uit’s “Contact the
department/faculty.”, “Se fagbeskrivelse med pensum” and its reading
lists only on the learning platform or at the bookshop,
“Pensumlitteratur oppgis i Fronter ved semesterstart eller fås ved
henvendelse til …”, OsloMet’s “Se omtale av praksis i programplanen” and
“Praksisopplæring er nærmere beskrevet i programplanen.”, UiB’s
“Informasjonen fins ikkje på norsk.”, DMMH’s “Se avsnittet «Arbeids-,
lærings- og vurderingsformer» i studieplanens generelle del.” and its
link label “Her finner du pensumliste for studieåret”, LDH’s “I emnet
inngår ingen obligatorisk aktivitet.” and its Leganto notice
“Pensumlister finnes i Leganto og er lenket til under.” with its links’
labels; since 2026-11-25 a bare “No”, NIH’s “No subjects (in the program
/ at program level).”, its English archive notice “As we are in a
transition phase between two systems, we refer to the Study Handbook …”
and “Core reading for.” / “Reading list for” without their year; since
2026-11-26 the reading list’s label alone, “Pensum.”, “Pensumliste”,
“Litteraturliste”, “Reading list”, nhh’s “Se de engelske sidene for
emnebeskrivelse” and its unfilled page template “Læringsutbytte på
bokmål” / “Tekst om hva du lærer” of the test course “Testemne”, whose
page is then a shell; since 2026-11-28 a reading list that comes later,
is on the learning platform or does not exist, “Pensumliste vil
foreligge innen 15. juni”, “Pensum publiseres i Blackboard ved oppstart
av emnet”, “Det er ikke noe pensum knyttet til mastergradsoppgaven.”,
“Reading list will be published in Leganto.”, where a sentence or a
reference after it keeps the text), and drops a first line that only
repeats the section heading (but keeps learning-outcome group labels
such as “Kunnskap”). Last, a section whose whole text, whitespace aside
and 100 or more characters long, equals an earlier section’s on the page
goes: the page copied it (khio’s teaching methods under “Vurdering” or
its outcomes under “Undervisning og læringsformer”, inn’s course content
under the teaching methods), and the copy says nothing about its own
part. A short value two sections each state (“Individuelt.”, “Må
bestås”) stays, so does a section that only begins with another’s text,
and practice, which copies its heading’s section by design, neither goes
nor counts.

## What Each Mechanism May Remove

`course_plan_spec.md` says what the published text holds: personal data
and boilerplate are out of `course_plan` and the sections, other plan
text stays in `course_plan`, and a section holds only the plan text
about its part. The mechanisms that remove text run on different texts,
so each may remove only some of these:

<table>
<colgroup>
<col style="width: 25%" />
<col style="width: 25%" />
<col style="width: 25%" />
<col style="width: 25%" />
</colgroup>
<thead>
<tr>
<th>Mechanism</th>
<th>Code</th>
<th>Runs on</th>
<th>May remove</th>
</tr>
</thead>
<tbody>
<tr>
<td><code>selector</code> minus <code>exclude</code>;
<code>.read_doc()</code> drops <code>script</code>, <code>style</code>,
<code>noscript</code>, <code>select</code>, <code>label</code></td>
<td><code>R/institution_config.R</code>, <code>R/blocks.R</code>,
<code>R/extract_fulltext.R</code></td>
<td><code>course_plan</code> and sections</td>
<td>personal data, boilerplate</td>
</tr>
<tr>
<td><code>post_fn</code> (uit banner, year picker and contact block,
which keeps the unit); <code>.cleanup_usn_text()</code></td>
<td><code>R/extract_fulltext.R</code></td>
<td><code>course_plan</code> (and usn’s sections, cut from the
text)</td>
<td>personal data, boilerplate</td>
</tr>
<tr>
<td><code>anonymize_text()</code>: <code>.anon_*</code> handlers, then
<code>.anon_generic()</code></td>
<td><code>R/anonymize.R</code></td>
<td><code>course_plan</code> and sections</td>
<td>personal data, boilerplate; a page that is not a plan (NA)</td>
</tr>
<tr>
<td><code>facts</code> (title and facts box, and lists and stock text in
no section, out of the id text); <code>normalize_plan_text()</code> with
<code>.drop_semester_values()</code></td>
<td><code>R/institution_config.R</code>, <code>R/blocks.R</code>,
<code>R/normalize_plan_text.R</code>, <code>R/anonymize.R</code></td>
<td>the plan id only</td>
<td>plan text that changes with the year, not with the plan</td>
</tr>
<tr>
<td><code>.drop</code> headings, unmapped headings, text before the
first heading</td>
<td><code>R/section_heading_map.R</code>,
<code>R/extract_sections.R</code></td>
<td>sections only</td>
<td>plan text about no section</td>
</tr>
<tr>
<td><code>.clean_sections()</code>: <code>.section_noise</code>,
<code>.logistics_sentences</code> (with <code>.logistics_labels</code>),
<code>.logistics_blocks</code>, placeholders, admission lines, outgoing
progression rules, a section repeating an earlier one;
<code>.drop_semester_values()</code></td>
<td><code>R/extract_sections.R</code>, <code>R/anonymize.R</code></td>
<td>sections only</td>
<td>plan text about no section, placeholders</td>
</tr>
<tr>
<td>shell rule (<code>SHELL_MAX_NCHAR</code>)</td>
<td><code>R/pipeline.R</code></td>
<td>whether a page has a plan</td>
<td>pages that are not a plan</td>
</tr>
</tbody>
</table>

So a rule that keeps plan text out of the sections belongs on the
section side, not in `exclude`, `post_fn` or `anonymize_text()`, which
would take it out of `course_plan` too. The spec’s “Known deviations”
lists the rules that do not fit yet.
