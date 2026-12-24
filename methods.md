# Methods notes: collecting and preparing the course plans


The choices behind the published data that a methods section has to
report, by topic. Each entry gives the choice, the reason, alternatives
that were rejected, the consequence in numbers (computed from the
current data when this file is rendered) and since when it applies
(date). What the published text holds and what stays out, as rules, is
in `course_plan_spec.md`; how to run the pipeline is in `README.md` and
`docs/`; per-institution data quality in `data/data_notes.md`. When a
decision changes what the data mean, add or update its entry here; each
release tag freezes this file with the data.

Current data, the teacher-ed frame (below): 46 882 offerings (DBH course
× year × semester) at 19 institutions, 31 005 of them with a plan, and
17 173 unique plans from 18 institutions (none from Samas, below).

## Population and sampling frame

**The frame is every course in DBH; teacher education is a filter of
it.** The input is a dated snapshot of DBH’s bulk files, written by
`data-raw/courses.R`: `data/input/dbh_courses_{date}.parquet` is table
208 (every course of every institution, year and semester, all levels
and statuses) and `dbh_programmes_{date}.parquet` table 347
(programmes). `dbh_courses()` reads the latest;
`dbh_courses("teacher_ed")` is the teacher-ed frame below. *Why:* the
plans of all higher education are to be collected, and teacher education
(or the AI question) is one use of them, not the frame (decided
2026-10-16). One snapshot for both frames gives a teacher-ed offering
the same `course_id` in both. *Rejected:* a separate teacher-ed query
(the earlier `data/input/courses.RDS`, table 208 queried by programme
code): two queries on different days can disagree on an offering’s
status, which is part of its id; querying each institution through the
API, where the bulk files give the whole table at once. *Consequence:*
the snapshot of 2026-10-16 has 2 164 079 rows (168 institution codes,
1986-2025), 1 257 158 of them at the 19 institutions with a config. Its
teacher-ed filter is the list of 2026-10-06 unchanged: the same 45 280
offerings, ids and values (DBH’s bulk file ends two course names with a
newline, which is trimmed). Nothing harvested or published changes: a
raw file holds the DBH columns of its harvest. *Since:* 2026-10-16.

**Teacher education: courses in the five-year teacher education
programmes, as registered in DBH.** Programmes are DBH table 347 rows
with study type INTMASTER, IMALU1-7, IMALU5-10 or LUPE (in any year);
courses are the table 208 rows of those programmes, matched on
institution and programme code (a programme code is unique only within
an institution). Table 208 has one row per course and semester, under
one programme (two exceptions among the 2 164 079 rows of 2026-10-16,
both in 2007; `dbh_courses()` keeps the first), so the frame holds the
courses DBH registers under a teacher-ed programme, not courses of other
programmes that its students also take. *Why:* DBH is the official
register and gives course metadata (credits, level, language, subject)
that need not be coded from the plans. *Rejected:* the four-year GLU
programmes (not in TEPS). *Since:* 2026-09-30 (institution + code match,
c04fbc3); a filter of the all-course snapshot since 2026-10-16.

**One build of every harvested course; teacher education is a filter of
its outputs.** The pipeline builds every offering in the raw store and
writes the data files of two frames: all courses (`data/processed/`) and
teacher education (`data/processed/teacher_ed/`), the offerings whose
institution, code, year and semester are in the teacher-ed frame of the
latest DBH snapshot. A page’s text, plan id and sections are the same in
both. Plans are deduplicated within each frame, so a teacher-ed plan has
the years (`year_from`, `year_to`), text and sections of its own
earliest teacher-ed offering. *Why:* a course can be registered under a
teacher-ed programme in some years and under another in others, and a
teacher-ed release must stay as it is when courses of other programmes
are harvested; one build keeps every fix in one place. *Rejected:* a
second build for all courses on the same raw store (every step and fix
twice); keeping the plans of all courses that have a teacher-ed offering
(their text, years and sections would come from offerings outside the
frame and change with every harvest of other courses). *Consequence:* on
2026-10-16 the raw store held only teacher-ed offerings (41 025), so
both frames held the same data, and the teacher-ed files were byte for
byte those of release data-2026-10-16 (retired on 2026-11-04, see “No
release until coding starts”). These notes use the teacher-ed frame, the
data notes all courses, and so does the browser since 2026-12-17 (the
teacher-ed frame is a choice of study types there); a release holds both
(since 2026-11-20, see “Study type of an offering”). *Since:*
2026-10-16.

**An offering keeps its first `course_id`.** The id is
`{institution}_{code}_{year}_{semester}_{status}`, and a later DBH
snapshot can change the status. A harvest matches offerings on the rest
of the id (institution, code, year, semester: one row in table 208), and
an offering already in a raw file keeps the id it was first harvested
under (`first_course_id()`); a frame filter of the raw store matches the
same way. *Why:* with the whole id, a changed status would make the same
course and semester a second offering, fetched again. *Rejected:*
dropping the status from the id, which would change every published id.
*Consequence:* none so far: the 2026-10-16 snapshot gives all 45 280
teacher-ed offerings of 2026-10-06 their old id, and holds every one of
the 41 025 ids in the raw store. *Since:* 2026-10-16.

**An institution can have several DBH codes.** INN reports 2025 under
its university code 1177 (Universitetet i Innlandet) instead of 0264;
both map to INN, which adds 493 INN offerings for 2025. Codes of
institutions that merged before 2018 (Høgskolen i Hedmark, HiOA, UiN,
HBV/HSN, UMB, HiA) are not mapped: their sites do not serve plans for
those years. *Since:* 2026-10-06.

**DBH registers most courses in both semesters**, also when a course is
taught and has a plan in one only. Coverage is therefore counted in
course-years (course × year with a plan in at least one semester), not
offerings (`data/data_notes.md`, “Semester registration in DBH”).

**Coverage is also reported over the course-years that had students, as
a range; every course-year in DBH stays the frame.** DBH lists courses
that did not run in a year, so “share of DBH’s course-years with a plan”
mixes missing plans with courses that were never taught. The input
therefore also holds DBH’s student counts per course and semester: exam
registrations (table 905) and credits earned (table 900). A course-year
(institution, code with its version, year) is in the set *with students*
if it had exam registrations or credits in some semester of the year,
and in the set *with exam registrations and credits* if it had both; the
second lies within the first, and the first within all. The offerings of
both frames carry the counts as published columns, the same on every
offering of the course-year: `exam_registrations`, `credits_earned`,
`had_students` (either above 0) and `counts_provisional`
(`dbh_offered()`); a reader needs no other definition. Coverage over a
set is the course-years in the set with a plan, divided by the
course-years in the set: the numerator is restricted to the set, so a
plan of a course that did not run counts only over all. No plan is
dropped. *Example:* an institution has ten course-years in DBH in a
year. Six (A-F) had exam registrations and credits, and A-E have a plan.
G had credits but no exam registrations (two students, whom DBH’s
small-count rule hides), H had three re-sit candidates but no credits
(not taught that year), and neither has a plan. I and J had no students
at all; I has a plan (an old page still online). Over all, 6 of 10
course-years have a plan (60 %); over those with students (A-H) 5 of 8
(63 %); over those with both (A-F) 5 of 6 (83 %). Of the courses that
surely ran, 83 % have a plan; counting every course DBH lists, 60 %. If
G ran and H did not, the true share for courses that ran is 5 of 7 (71
%): the range from all to both shows how much depends on what “offered”
means. *Why:* the share over all DBH course-years is coverage of DBH’s
register; it is a lower bound for the courses that ran only if courses
that did not run have plans less often, and some have many (NTNU has 1
300-1 500 plans a year for course-years without students, 2022-2025, two
in five of them of discontinued courses whose pages stay online). The
counts estimate which courses ran, with errors both ways: DBH hides
counts of one or two at the finest grain before summing, so a small
course can show no exam registrations (credits are not hidden); PhD
courses often have no exam record; an exam can fall in the year after
the teaching; re-sit candidates register for courses no longer taught.
No set is best, and the spread between them is the uncertainty.
*Rejected:* “offered” per semester (DBH counts sit in the exam semester,
not the teaching semester: a year-long course has its exam in spring, so
a course could not be placed in the semester its plan is for); exam
registrations alone (905 hides small counts, and 9 830 of 13 206
course-semesters with no registrations at five institutions, 2021-2026,
had credits); replacing the frame with the courses that had students (it
would drop real plans, and turn an estimate into the frame).
*Consequence:* DBH publishes a semester’s counts about a semester later,
so the latest year lacks its autumn until about March: its counts are
provisional (`counts_provisional`) and its sets with students and with
both can still grow, and the set with both holds only complete years.
*The counts have their own snapshot date:* the first is of 2026-11-04,
while the course list stays the snapshot of 2026-10-16
(`docs/data-files.md`, “Input Data”). A new course list could add or
drop offerings and change the teacher-ed frame under the harvests
running then, and once a release is finalized every change to its frame
has to be explained; the counts only mark course-years of the existing
frame, so they can be refreshed alone, and which years are provisional
follows from the counts’ date, not the course list’s. A course-year of
the course list that the counts lack had no students (in a provisional
year: none yet). *Rejected:* one date for both (the counts would wait
for the next course list, or force one). In the teacher-ed frame: 24 775
course-years, 19 876 with a plan (80 %); with students 18 368, of them
15 965 with a plan (87 %); with both 13 832, of them 12 187 with a plan
(88 %). Per institution and year: `data/data_notes.md`, “Coverage over
course-years that had students”. *Since:* 2026-11-04.

**Years:** DBH had no 2026 rows on 2026-10-06 or in the snapshot of
2026-10-16, so the frame ended with 2025. On 2026-11-08 DBH had 2026
(spring and autumn), and a new snapshot of the course list and the
counts was taken (`dbh_*_2026-11-08.parquet`, 2 249 406 course rows).
*Why:* the sites that show only the plan in force publish the 2026/27
plans, which join only DBH’s autumn 2026 and spring 2027 offerings, and
the frame should hold the year being taught. *Consequence:* the frame
ends with 2026; the offerings of earlier years can also change (DBH
revises rows: status, names, credits), which the next build’s
`metrics_check` lists; harvests started before 2026-11-08 used the old
list. *Rejected:* waiting for the first release (the current-plan sites’
2026/27 plans would join nothing until then). *Since:* 2026-11-08.

**Høgskolen i Molde (DBH code 0232) joins the frame, from autumn 2018.**
One of the ten institutions surveyed for the all-courses frame,
configured on 2026-10-31 as `himolde`. *Why:* its plans are public HTML
pages, one per course and semester, laid out as HiOF’s. *Consequence:*
its offerings of 1994-2017 in DBH have no plan, since the site’s year
folders begin with autumn 2018 (the 2017 folders hold two pages); its
full harvest waits for the pilot audits (below). *Rejected:* none; the
older years are on no public page. *Since:* 2026-10-31.

**Norges Handelshøyskole (DBH code 1240) joins the frame, with the plan
in force only.** One of the ten institutions surveyed for the
all-courses frame, configured on 2026-10-31 as `nhh`. *Why:* its plans
are public HTML pages, one per course in its teaching language, found by
course code with the site’s search. *Consequence:* the site shows only
the plan in force (a page per course, no year in the URL, no earlier
versions), so NHH is harvested once in every academic year as UiO, MF
and NMBU, and its offerings before 2026/27 have no plan; the
continuing-education courses of NHH Executive (department “Avdeling for
eksternt rettet virksomhet”, 261 of the 837 course codes of 2025) have
no course page the search finds and so no plan; its full harvest waits
for the pilot audits (below). *Rejected:* none so far; the Executive
programmes’ pages (“Faglig innhold”) describe some of those courses
without their code, which would need matching by name. *Since:*
2026-10-31.

**Norges musikkhøgskole (DBH code 1210) joins the frame, from autumn
2021, with the plan of the cohort that starts in the offering’s academic
year.** One of the ten institutions surveyed for the all-courses frame,
configured on 2026-10-31 as `nmh`. *Why:* its plans are public HTML
pages in a study handbook per cohort (`startkull-2021` to
`startkull-2026`), found by course code in the handbooks’ course lists.
*Consequence:* its offerings before autumn 2021 have no plan (no earlier
handbook is on the site); an offering takes the plan in the handbook of
the cohort that starts in its academic year, else in the latest earlier
handbook that lists the code. A handbook holds the plans for one cohort
over all its years of study, so a course of the second or third year is
taken that academic year by students of earlier cohorts, whose handbook
may hold another version; where the versions differ, the plan is the one
published for the new cohort. About half of NMH’s DBH codes have no page
in any handbook (ensembles and orchestra projects registered per number
of projects, such as BLENS21-BLENS27, exchange students’ courses) and so
no plan; its full harvest waits for the pilot audits (below).
*Rejected:* the handbook of the cohort that takes the course in that
year, which needs the course’s year of study (given in the page’s text
only, “Gjennomføres: 2. studieår”, and differing by programme). Matching
project variants to the ensemble’s one page by code stem, rejected here
at first, was adopted for four named series on 2026-11-14 (next entry).
*Since:* 2026-10-31.

**NMH: the project series take their series’ page, and of two pages of a
code in one handbook the one listed for the code alone.** DBH registers
some NMH ensembles and orchestra projects as a code per number of
projects (BLENS21-BLENS27, KAKOR20-KAKOR27, OSINF60-OSINF72,
BFO20-BFO24, and since 2026-11-22 CBE20-CBE32 and JAENS20-JAENS29), and
the handbook has one page for the series (BLENS20, KAKOR, BFO, CBE,
JAENS) or none (OSINF). An offering of one of these six series without a
page of its own now takes its series’ page by code stem, with the same
cohort rule as other codes; no other series is matched by stem. The
pages of CBE (Christiania Blåseensemble, every handbook) and JAENS
(Jazzensemble, the handbooks of 2021 and 2022 only, so later offerings
take the 2022 page) are the series’ plan, “2 studiepoeng per prosjekt”,
three to four projects a year (read in the raw store on 2026-11-22);
they add 256 offerings of 2021-2026 (131 course-years, 22 of 2026). Of
the 56 cases of a code with two pages in one handbook (29 in 2021, 22 in
2022), the page listed for the code alone (“OPERA21 - Operaseminar II”)
goes before one listed for several codes (“OPERA20/21 - Operaseminar”);
where both are listed alike, the first listed, as before. *Why:* user
decision 2026-11-14 (CBE and JAENS: 2026-11-20, after a coverage check
found their projects without a page): a series’ projects share the
ensemble’s plan; the page listed for the code alone has DBH’s title
(“Operaseminar II”, “Bruksklaver IIa”) and credits, the shared page is
the two-semester course. The pairs listed alike were compared on
2026-11-16: 9 are the same text (KPIMP10 in every handbook, MUSTEK21,
BARIMP20); in 2021 the second page is the 2022 cohort’s copy (its cohort
“2022”, without the facts list); TRIO20/21 of 2022 differ in one
admission sentence and UTSTØ10 of 2021 in its category, the same title
and credits; INSTENS20 of 2022 has a second page with another title
(“Didaktikk for instrumental- og ensembleundervisning”) than DBH’s,
which the first has. *Consequence:* of NMH’s 10,026 DBH offerings of
2021-2026, 188 more have a page (4,988 to 5,176: BFO 40, BLENS 68, KAKOR
80; OSINF has none), and 81 offerings of eight codes (BRUKLA22/23,
FOLKINST21, IMPSAMT21, INSTVAR21, JZSLAGEN21, OPERA21, PRØVESP21) take
the page for their code instead of the shared one. A project of a series
gets the ensemble’s general plan, not one for the project. *Rejected:*
matching every code by stem, which would give a course the plan of
another that shares its letters; always the first listed, which gives
the “21” codes the shared two-semester page; choosing by the page’s
cohort year, which needs every page fetched before resolving. *Since:*
2026-11-14; CBE and JAENS since 2026-11-22.

**Kunsthøgskolen i Oslo (DBH code 6220) joins the frame, with the plan
in force only.** One of the ten institutions surveyed for the
all-courses frame, configured on 2026-11-01 as `khio`. *Why:* its plans
are public HTML pages, one per course version at a URL built from DBH’s
code with its version number (`/emner/kk202-4`). *Consequence:* the page
has no year and shows the version’s plan as it is now, so KHiO is
harvested once in every academic year as UiO, MF, NMBU and NHH, and its
offerings before 2026/27 (DBH has KHiO from 2002) have no plan. A
harvest gives plans only for the academic year it is made in, so the
pilot’s gate numbers, read on the offerings of that year, wait for a DBH
snapshot that has it. A version no longer taught keeps a page with the
headings and no text and counts as not found. Courses taught in English
get the Norwegian page, which holds the full plan. Its full harvest
waits for the pilot audits (below). *Rejected:* serving a version’s page
to every year DBH lists that version, which assumes the text did not
change within a version (the site gives no date or history to check it).
*Since:* 2026-11-01.

**Fjellhaug Internasjonale Høgskole (DBH code 8234) joins the frame,
with the plan in force only.** One of the ten institutions surveyed for
the all-courses frame, configured on 2026-11-05 as `fjellhaug`. A
private college: its plans are harvested, as all institutions’, and what
is published is a separate decision (2026-10-16). *Why:* its plans are
public HTML pages, one per course code, found in the site’s subject
sitemaps. *Consequence:* the page has no year and shows the plan in
force, so Fjellhaug is harvested once in every academic year as UiO, MF,
NMBU, NHH and KHiO, and its offerings before 2026/27 (DBH has Fjellhaug
from 2004) have no plan; the pilot’s gate numbers and audits wait for a
DBH snapshot with 2026. The courses of the Danish campuses, which DBH
codes with the suffix `-DK1` (København) or `-DK2` (Aarhus), take the
page of the code without it, one plan for all campuses that names them
in its facts box. *Rejected:* the programmes’ study-plan PDFs per
semester from 2007 on the site’s archive page, which may hold the
earlier course plans but are not read until a strategy for them exists
(as for Steiner’s PDFs); giving a campus-coded offering no plan, which
would leave out two fifths of the offerings of 2025 although the site
names those campuses on the course’s page. *Since:* 2026-11-05.

**VID vitenskapelige høgskole (DBH code 8208) joins the frame, from
spring 2024.** One of the ten institutions surveyed for the all-courses
frame, configured on 2026-11-01 as `vid`. *Why:* its plans are public,
one page per course (found in the site’s sitemap by the code at the end
of its URL), whose JSON holds the plan of every year and semester the
course is taught in. *Consequence:* an offering gets the plan of its own
year and semester from that JSON, or none; the site holds plans from
spring 2024 (many spring 2024 entries are empty), so offerings before
2024 (DBH has VID from 2016) have no plan. A page is stored once per
offering, and the plan is cut from it when the data are built. An
offering in a semester for which the page has no plan gets none, also
when the page has the course’s plan for the other semester of the year.
Its full harvest waits for the pilot audits (below). *Rejected:* giving
such an offering the plan of the nearest semester, which would take a
plan the site does not publish for that semester. *Since:* 2026-11-01.

**VID: a code without a page of its own takes the page of its code with
the variant suffix stripped.** DBH and the site do not always write a
course’s variant suffix alike: DBH’s BASOS3030-H and BASOS3030-D have no
page, the site’s page is `...-basos3030`; DBH’s BAVER2040 has none, the
site’s is `...-baver2040-d`; DBH’s MACOMM5360-O has none, the site’s is
`...-macomm5360-s`. An offering whose code ends no page’s URL now takes
a page whose URL ends in its code once a suffix of one or two letters is
stripped from both (a number after a hyphen, MAVERD-543, is part of the
code); of several, the one with a plan for the offering’s year and
semester, as for a code’s own pages. *Why:* a coverage check of
2026-11-20 found these courses without a URL though the site has their
plan under the other spelling. *Consequence:* 13 codes, 70 offerings
from spring 2024 (35 course-years, 10 of 2026), get a page; an offering
still gets a plan only if the page has one for its year and semester.
The suffix names a campus or a form of delivery (D, H, O, S), so the
page may be another campus’s (`basos3030` is Oslo’s) and the offering
then gets that campus’s plan for the same course, year and semester.
*Rejected:* leaving them without a plan, which loses courses the site
publishes; stripping only DBH’s suffix, which misses BAVER2040 and the
MACOMM codes; matching by title, which DBH and the site do not write
alike either. *Since:* 2026-11-22.

**Politihøgskolen (DBH code 1301) joins the frame, from autumn 2022.**
One of the ten institutions surveyed for the all-courses frame,
configured on 2026-11-02 as `phs`. *Why:* its course plans are public
HTML pages, one per course and semester, laid out as HiMolde’s and found
in the year folders’ listings. *Consequence:* its offerings of 2012-2021
in DBH have no plan, since the year folders begin with 2022, and most
later offerings have none either: the listings hold pages for about a
quarter of DBH’s offerings of 2024 and 2025 (7 of 463 in 2022), mostly
bachelor courses; most continuing-education courses and the master’s
courses of 2024-2025 have no course page. Its full harvest waits for the
pilot audits (below). *Rejected:* reading the continuing-education
programmes’ study plans (PDFs or programme pages) as the plans of their
courses, which would need matching programmes to DBH codes by name and
reading PDFs. *Since:* 2026-11-02.

**Forsvarets høgskole (DBH code 1303) joins the frame, from autumn
2018.** One of the ten institutions surveyed for the all-courses frame,
configured on 2026-11-04 as `fhs`. *Why:* its course plans are public
HTML pages on Forsvaret’s site, one per version of the plan, listed on
the course code’s page. *Consequence:* a version is published for the
semester it starts in, and a course taught every year may have versions
for some years only, so an offering gets the latest version that starts
in or before its semester (the one in force), as Nord’s and INN’s
offerings do. DBH’s offerings before FHS’s reorganised codes (2016-2019)
mostly have no page: in the pilot, 0 of 47 course-years of 2018 and 3 of
47 of 2019 had one, against 36 of 39 in 2022 and 40 of 45 in 2025. Its
full harvest waits for the pilot audits (below). *Rejected:* giving an
offering only a version for its own semester, which leaves most
offerings of courses whose plan did not change without the plan in
force; reading the programme study plans as course plans. *Since:*
2026-11-04.

**Dronning Mauds Minne Høgskole (DBH code 8224) joins the frame, from
autumn 2014.** Configured on 2026-11-20 as `dmmh`, after a probe of the
public plans of six institutions outside the configured ones. *Why:* it
completes a profession in the all-courses frame: DMMH educates
kindergarten teachers, and its plans are public HTML pages, one per
course and semester, at a URL built from DBH’s code. *Consequence:* the
catalogue starts in autumn 2014 (the oldest version seen is of autumn
2015; DMMH sends plans before autumn 2017 only by e-mail), so its
offerings of 2001-2014 in DBH have no plan; a semester without a version
of its own gets the latest version that starts in or before it, as at
INN, and none if the latest starts later. Its pilot and full harvest
wait for the pilot audits (below). *Rejected:* giving DBH’s programme
variants (`-TD`, `-OV1`, 2017-2018) the page of their base code, which
may be another programme’s plan. *Since:* 2026-11-20.

**Arkitektur- og designhøgskolen i Oslo (DBH code 1220) joins the frame,
from 2025.** Configured on 2026-11-20 as `aho`, after the same probe.
*Why:* it completes a profession in the all-courses frame (architecture,
landscape architecture and industrial design), and its plans are public
HTML pages, one per course and semester, laid out as PHS’s and listed in
the site’s sitemap. *Consequence:* the pages start with 2025 (three in
2024), so its offerings of 2000-2024 in DBH have no plan; of the
course-years of 2025, 114 of 167 have a page in the sitemap of
2026-11-20 (none for the PhD courses and the landscape-architecture
master’s 61-series). Its pilot and full harvest wait for the pilot
audits (below). *Rejected:* none; no older plans are on the site.
*Since:* 2026-11-20.

**Oslo Nye Høyskole (DBH code 1407) joins the frame, with the plan in
force only.** Configured on 2026-11-20 as `onh`, after the same probe.
*Why:* it adds current plans of a private college’s psychology,
nutrition, international-studies and economics programmes; its plans are
public HTML pages, one per course code, found in the site’s sitemap.
*Consequence:* the page has no year and shows the plan in force, so ONH
is harvested once in every academic year as the other current-plan
sites, and its offerings before 2026/27 (DBH has ONH from 2021) have no
plan; 196 of DBH’s 234 codes of 2026 have a page (none for most master’s
courses in international studies and psychology, the statistics courses
and the medical preparatory courses). Its pilot and full harvest wait
for the pilot audits (below). *Rejected:* none; the site has no earlier
versions. *Since:* 2026-11-20.

**Barratt Due musikkinstitutt (DBH code 8227) joins the frame, with the
plan in force only.** Configured on 2026-11-20 as `barrattdue`, after
the same probe. *Why:* it adds current plans of a private music college
(bachelor in music performance, the practical-pedagogical education);
its plans are public HTML pages, one per course, found in the site’s
studies sitemap. *Consequence:* the page has no year and shows the plan
in force, so Barratt Due is harvested once in every academic year as the
other current-plan sites, and its offerings before 2026/27 have no plan;
46 of DBH’s 71 codes of 2026 have a page (none for the master’s courses,
whose programme has only a study-plan page). Of a code’s two pages the
one named by the code alone is taken. Its pilot and full harvest wait
for the pilot audits (below). *Rejected:* reading the master’s
study-plan page as its courses’ plans, which would need splitting it by
course. Of the six institutions probed, NSKI Høyskole (DBH code 1404) is
not added: its plans are only PDFs on Google Drive, whose download
host’s robots.txt disallows them. *Since:* 2026-11-20.

**Lovisenberg diakonale høgskole (DBH code 8202) joins the frame, with
the plan of the cohort that has the course in the offering’s term.**
Configured on 2026-11-20 as `ldh`, after the same probe, with its
study-plan PDFs split into courses (user decision 2026-11-20). *Why:* it
adds a nursing college’s bachelor and its master’s and further-education
programmes; the bachelor’s newest cohorts (BIS24-BIS26) have a public
page per course, and every other plan, the current master’s plans too,
is a programme study plan (PDF, one per programme and cohort) that
writes each course out under its DBH code, as Steiner’s subject PDFs do.
*The rule:* a cohort that starts in a term has a course in the plan’s
semesters k1 to k2, which are consecutive terms from the cohort’s start,
so in terms start + k1 - 1 to start + k2 - 1 (BIS25 starts in autumn
2025 and has BSY-321, its third semester, in autumn 2026; MAPRA “Kull
V2025” has the master’s thesis, semesters 5 and 6, in spring and autumn
2027). An offering takes the cohort whose terms hold its term, a course
page before a PDF; else the cohort that had the course last before it
(re-sits and delayed students: DBH registers codes of the bachelor plan
of 2019-2023 up to 2025). *Consequence:* plans from the oldest linked
cohort, autumn 2019 (bachelor; master’s from 2021), so DBH’s offerings
before have none; the exchange-practice codes (MOBP), the code variants
(BSYP-501B) and the further education in palliative care (whose plan
names its modules without DBH’s codes) have no plan; of two plans of one
cohort (MAKS full-time and part-time, H2022) the first linked is taken.
Its pilot and full harvest wait for the pilot audits (below).
*Rejected:* NMH’s rule (the cohort that starts in the offering’s
academic year, which gives a second-year course the plan of the cohort
that takes it a year later); leaving the PDFs out, which would leave
every master’s course without a plan. *Since:* 2026-11-20.

**Høyskolen for yrkesfag (DBH code 1413) joins the frame, with the plans
in force only.** Configured on 2026-12-07 as `hfy`, after a probe of the
DBH institutions not yet harvested (user decision 2026-12-07). *Why:* it
adds a vocational college’s two bachelor programmes (construction-site
management; technical building installations), whose course plans are
public, written out under their DBH codes in the programmes’ study plans
(PDFs), as LDH’s. *Consequence:* the site shows only the study plans in
force, so HfY is harvested once in every academic year as the other
current-plan sites, and its offerings before 2026/27 (DBH has HfY from
2020) have no plan; every offering of a code takes the plan its code has
in the PDFs (LDH’s strategy with an index of its own, without cohorts).
In the PDFs of 2026-12-07, 23 of DBH’s 30 codes of 2026 have a plan
(none for BPL2003-BPL2008 and ITB4001, which no PDF names). Harvested on
2026-12-08 (the pilot sample was all 30 offerings). DBH’s offerings of
HfY in 2026 are all of spring 2026 (2025/26), so none takes a 2026/27
plan until DBH registers the autumn of 2026. *Rejected:* none; the site
has no earlier versions. *Since:* 2026-12-07.

**Samas is excluded:** its website’s course codes do not match DBH, and
the teacher education courses are described only in programme PDFs
(decided 2026-02).

**Variable names: DBH’s columns have English snake_case names, and every
variable is documented in `data/variables.csv`.** `Årstall` is `year`,
`Emnekode` `course_code`, `Underv.språk` and `Navn` `language_code` and
`language_name`, `Oppgave (ny fra h2012)` `thesis`, and so on; the
values stay DBH’s (Norwegian names, DBH’s codes). `data/variables.csv`
gives each variable of the published files its type, source (the column
of DBH table 208, or how the pipeline gives it), meaning and codes, and
its name until 2026-10-16; it is released with the data. *Why:* DBH’s
names mix Norwegian words, abbreviations and punctuation (`NUS-kode`,
`Underv.språk`), and two do not say what they hold (`Navn` is the
language of instruction, `Oppgave (ny fra h2012)` whether the course is
a thesis); the release of all higher education is to be documented once,
before users outside the project read it. *Rejected:* keeping DBH’s
names with a codebook (the names would still need backticks in code and
explaining in every analysis); translating the values too (they are
DBH’s codes and names, which users look up in DBH). *Consequence:* the
release schema changes once: the same files, rows and values under the
new names, with `year_from` and `year_to` integer (double before). DBH’s
snapshots and the raw files of the harvests until 2026-10-16 keep DBH’s
names, which the pipeline renames when it reads them; data built until
2026-10-16 (such as the coding project’s copy of data-2026-10-15) are
renamed by the pairs in `data/variables.csv` (`docs/data-files.md`
“Variables”). *Since:* 2026-10-16.

**Study type of an offering: the type of the programme DBH registers it
under, that semester, and a project grouping of the types.** Every
offering gets `study_type_code` and `study_type_name` (DBH table 347
`Studiumkode` and `Studnavn`) of its programme (table 208’s
`programme_code`), from table 347 of the same snapshot as the course
list, joined on institution, programme code, year and semester; and
`study_type_group`, the project’s group of the type (column `group` of
`data/study_types.csv`, not a DBH value). Table 347 registers a
programme per semester: in the snapshot of 2026-11-08 a programme
changes type within a year in 956 programme-years (1 407 offerings of
all courses, none in the teacher-ed frame), and never has two types in a
semester, so the semester’s type is unique and no offering is
duplicated. The eight groups were drawn for the browser’s study-type
tree on 2026-11-19: six fields of professional programmes (teacher
education; health and welfare; law, police and military; technology and
engineering; arts, design and architecture; agriculture, fisheries and
environment), other professional programmes (journalism, library
science, sign language, sports, the former siviløkonom), and broad
fields, the study types that name a discipline rather than a profession
(humanities, social sciences, mathematics and natural sciences,
education, economics and administration, examen philosophicum, “other”
and others). A type of a later snapshot that the file lacks has no group
until a row is added. *Why:* users of the all-courses data select
programmes by kind (teacher education, nursing, engineering), which DBH
records as the study type, and the release then needs no cut by study
type. *Rejected:* cutting releases into frames by study type (a release
keeps both frames and cuts nothing; users filter on these columns);
grouping by NUS field instead of the project’s groups: checked
2026-11-20, 41 of the 66 study types have programmes in two or more NUS
fields (NUS classifies a programme’s subject field, the study type the
kind of programme), and the course’s own `nus_code` is already
published; joining on the year alone, which needs a rule for the 956
programme-years with two types. *Consequence:* the study type is that of
the one programme DBH registers the offering under (table 208 has one
programme per course and semester): a course other programmes also use
shows only that programme’s type, so a filter on study type finds the
courses registered under the type, not every course its students take.
One offering of all courses (2026-11-08) has no table 347 row that
semester and has NA; every teacher-ed offering is in the group teacher
education. `data/study_types.csv` goes with every release as the
definition of the groups. *Since:* 2026-11-20.

## Harvest

**Sources:** each institution’s public course pages, except UiS before
its current web plans (PDF archive), Steiner (five subject PDFs) and NLA
(the JSON embedded in the course page). Harvests: 2026-09-30 to
2026-10-02 (all institutions), 2026-10-06 (INN 2025, NLA’s earlier
years), and 2026-04-04 (an earlier harvest of all institutions, used for
the sites below).

**Each site’s robots.txt sets the pace of the harvest:** the harvest
names itself and the project (“TEPS research project”, with the
project’s web page and e-mail; HiØ answers that user agent with HTTP
403, so its pages are fetched with a browser’s) and waits 3-5 seconds
between requests to a site, or longer where its robots.txt asks all user
agents for a `Crawl-delay`: NTNU 10 seconds, USN 5 (since 2026-10-16; 2
seconds before). UiB is harvested at 10 seconds since 2026-09-30,
although its robots.txt asks this only of one crawler (Scrapy) on
2026-10-16. A URL whose path robots.txt disallows for all user agents is
not requested, unless the institution has given the project permission
(`robots_permission` in the config). Since 2026-10-17 the harvest
enforces this before every request (`robots_allows()`,
`docs/harvesting.md` “robots.txt”): such a URL gets the outcome `robots`
in the fetch ledger and is not retried, and a host whose robots.txt has
not been read stops the harvest. *Why:* the harvest asks a site for no
more than it allows crawlers. *Rejected:* one pace for every site, which
is faster than NTNU and USN ask; fetching the disallowed document URLs
anyway, since robots.txt is aimed at crawlers and the harvest asks for
known URLs one at a time (2026-10-17: the project asks for permission
instead). *Consequence:* the robots.txt of every host, read on
2026-10-16 (`data/robots_txt.csv`), disallows two sources that the
harvests up to 2026-10 used: UiS’s PDF archive (`www6.uis.no` allows
only `/ansatt/`; 2,201 of UiS’s 2,719 offerings with a plan text,
2009-2025) and Steiner’s five subject PDFs (`/dokumenter/`; all 15
Steiner offerings with a plan). Later harvests do not request UiS’s
archive: a UiS harvest reads only its course pages. The project asks UiS
for permission (decided 2026-10-17); until it answers, the plans
harvested from the archive up to 2026-10 stay in the data. Steiner’s
PDFs are fetched by the project lead’s decision of 2026-10-19, not by a
permission from Steiner, which was not asked: they are open data, and
five files make negligible traffic. Its config records this as such
(`robots_permission`). *Rejected:* waiting for Steiner’s answer, which
would leave Steiner without plans from 2026/27 on. *Since:* 2026-10-16;
enforced since 2026-10-17; Steiner’s exception since 2026-10-19.

**A harvest goes back year by year until a year finds no page.** Of the
years DBH lists for an institution, `harvest_all()` harvests the newest
first and stops after the first year in which every offering’s URL
answered “not found” or none could be built (`no_page_found()`); a year
of server errors, refusals or page shells does not stop it. *Why:* a
site holds no older plans than its oldest year, and the years before it
cost thousands of requests that all answer 404: UiA’s site begins in
2016, while DBH lists UiA courses from 2008, and the harvest of
2026-10-31 had asked for 2015 to 2011 (3,490 to 3,949 URLs a year, all
“not found”) before it was stopped. *Consequence:* no data are lost: the
years skipped had no page; a year an explicit `years` or a `retry` asks
for is still harvested. *Rejected:* a first year per institution in the
config, which must be found and kept by hand for every site. *Since:*
2026-10-31.

**How a plan’s year is known** (`plan_years` in
`R/institution_config.R`): from the URL (most institutions; at NLA the
URL holds the academic year and the page’s JSON the plan of that year
only), or only from when the page was fetched (UiO, MF, NMBU, NHH,
Steiner publish only the plan in force). Until 2026-10-17 NLA’s page was
taken to hold the plans of several academic years (`plan_year_basis`
“page” in release data-2026-10-16; see below). *Since:* 2026-10-06.

**An offering reads the plan of its own academic year at NTNU, HVL and
OsloMet too.** Their URL’s year is the academic year the page is for:
NTNU’s `/2025` is “Studieår 2025/2026”, HVL’s “Emneplan for studieåret
2025/2026”, OsloMet’s `/2025/HØST` study year 2025/2026. The URLs had
DBH’s year for every semester, so a spring or summer offering read the
next academic year’s plan: no NTNU spring page showed its own term as
“Undervisningsstart” (534 showed “Vår” of the next year), and all HVL
and OsloMet spring pages named the next study year (fulltext audit,
2026-10-13). Now autumn Y reads `/Y` and spring and summer Y read
`/Y-1`, as NLA, Nord and the current-only sites already did; an offering
takes the page at that URL whichever offering it was fetched for, its
own first. NTNU’s “-A” codes (MGLU1101-A) are the site’s code without
the suffix. *Rejected:* keeping the calendar year, which codes a spring
offering with the plan of the year after. *Consequence:* autumn
offerings keep their plan. Of the spring and summer offerings, 2,851 get
another plan (HVL 1,284, NTNU 1,173, OsloMet 394), 225 get one where
they had none and 484 lose theirs until their page is fetched (HVL 167,
NTNU 233, OsloMet 84: no offering had fetched `/Y-1`). The number of
plans does not change (13,021). A retry harvest on 2026-10-14 fetched
those pages and NTNU’s “-A” pages: HVL 117, OsloMet 79 and NTNU 77
spring offerings get a plan, and so do 1,649 of NTNU’s 1,681 “-A”
offerings (the MGLU primary teacher courses, 2017-2025, which had none).
995 of the 999 NTNU pages fetched carry DBH’s course name, two a shorter
form of it. More plans: HVL 110, OsloMet 68, NTNU 864. The rest have no
page for that year (“Course not found”, OsloMet’s error page, NTNU’s “no
information”). *Since:* 2026-10-14.

**So does an offering at UiS.** UiS’s course page has a menu of plans by
academic year (“2024 - 2025”: the course page for recent years, a PDF
saying “studietilbudet for studieår 2024-2025” for older ones). The
harvest matched the menu on DBH’s year for every semester, so a spring
or summer offering read the next academic year’s plan: 831 spring
offerings’ PDFs named the next study year (fulltext audit pre-pass,
2026-10-14). Now spring and summer Y read the entry for Y-1 - Y, and an
offering takes the page of its course and academic year whichever
offering it was fetched for, its own first. *Rejected:* keeping the
calendar year, as for NTNU, HVL and OsloMet. *Consequence:* autumn
offerings keep their plan. Of the spring offerings, 978 get another
plan, 1 gets one where it had none and 96 lose theirs until their page
is fetched (no offering had fetched it). Plans 13,973 → 13,946 (UiS
1,276 → 1,249: a spring offering now shares the plan of the autumn
before it). A retry harvest on 2026-10-14 fetched those pages: 86 spring
offerings get a plan (63 from the PDF of their academic year, 23 from
the course page, where the menu has no entry for that year; it shows a
later version, and they lose it again under “Page shells are not
plans”), and UiS has 1,313 plans (14,010 in all). Compared with before
the change, 1,063 spring offerings have another plan, 2 have one where
they had none and 11 have none, their PDF being missing from UiS’s
archive. *Since:* 2026-10-14.

**And at NLA, each offering reads the page of its own academic year.**
NLA has a page per course and academic year
(`/emneplan/{CODE}/2024-2025`), and the JSON in it holds the plan of
that year only: so did every one of the 250 NLA pages in the raw store
on 2026-10-17. The harvest took a page to hold all years: it fetched one
page per course code, at the URL of the course’s first offering, gave it
to every offering of the course, and recorded that URL’s answer (a page
or a 404) for all of them. An offering of another year got no plan,
since the json reader takes only the offering’s own year. Now each URL
is fetched once and read by the offerings of its academic year (autumn Y
and spring Y+1), and NLA’s `plan_year_basis` is “url”. Where the site
has no plan for the year asked for, it answers with another year’s plan
(the JSON names that year), which gives no plan. *Rejected:* one page
per course code, which leaves most offerings without a plan.
*Consequence:* no plan changes. In release data-2026-10-16 (teacher-ed),
249 of NLA’s 2,074 offerings have a plan, all from their own year’s
page; 1,554 had another year’s page and 271 a 404 recorded at a URL that
was mostly never requested, hence a plan for only 2-8 % of the
course-years 2018-2023. The pilot sample’s 125 offerings without a plan
were fetched again on 2026-10-17
(`retry = c(RETRY_OUTCOMES, "not_found")`): 61 get a plan, 22 got
another year’s plan from the site and 42 a 404. Offerings with a plan 67
→ 128 of the sample’s 192, course-years 67 → 76 of 100; 14 of them are
teacher-ed offerings (NLA 249 → 263). A full harvest skips offerings in
the raw store, so the other 1,811 teacher-ed offerings without a plan
(998 URLs) get their own page only from such a retry. That retry, on
2026-10-17, gave 1,459 of them a plan; 81 got another year’s plan from
the site and 271 a 404. Teacher-ed NLA offerings with a plan 263 →
1,722, plans 190 → 824, course-years with a plan 254 → 939. *Since:*
2026-10-17.

**Sites that publish only the current plan:** a harvest counts only for
the academic year (August-July) it was made in, and an offering gets the
plan of a harvest from its own academic year, or none. *Why:* these
sites overwrite the plan every year, so a page fetched in 2026 says
nothing about 2025. Example: UiO SPA4192 in April 2026: “Muntlig eksamen
er obligatorisk for deg som fikk opptak fra og med høsten 2021. Muntlig
eksamen er valgfritt for deg som fikk opptak … høsten 2020 eller
tidligere”; in September 2026: “Før endelig karakter settes, skal du ha
muntlig eksamen.” *Rejected:* the latest page for the latest DBH year
(used until 2026-10), which put 2026/27 text on 2025 offerings. Also
rejected (2026-10-17): earlier plans from the Internet Archive’s Wayback
Machine, which would be used only if its captures covered nearly as many
courses as the live harvest. They do not: the share of DBH courses with
any capture of their page is 50-75% at UiO in 2015-17 and 2019-21 but
10% in 2018 and 21% in 2022, 59-76% at NMBU in 2014-22, under 10% at MF
before 2021, and none at INN, Samas and Steiner; NLA’s old site has
362-504 course pages a year in 2017-22 for 576-695 DBH courses. A
capture is also not always the plan of the right year (UiO and MF pages
carry no year). The live harvest finds a plan for 80-90% of these sites’
teacher-ed course-years. *Consequence:* at these sites 185 autumn 2025
offerings have the April 2026 plan and 94 spring 2025 offerings have a
plan (no harvest from 2024/25); the September 2026 plans wait for DBH
2026 offerings. These sites must be harvested once in every academic
year. *Since:* 2026-10-06.

**The raw harvest is append-only and a finalized release is frozen:** a
later harvest (a new DBH year) only adds offerings no earlier harvest
holds, as new files; the raw files of a finalized release are read-only,
and every build checks that each of its plans keeps its id, text and
sections. *Why:* coded plans must not change under the coders when the
data are extended. *Rejected:* merging new rows into the finalized
files, which rewrites frozen data. *Since:* 2026-10-06. The store is
Parquet since 2026-10-16 (one file per institution, DBH year and harvest
run), converted one to one from the RDS files: a format change only,
which leaves every offering, plan and section of release data-2026-10-16
as it was. From 2026-11-04 to 2026-12-18 no release was finalized (see
the next entry): the raw files of the retired releases stayed read-only
and listed in `tests/snapshots/raw_manifest.csv`, and the build checked
only them. The first finalized release is data-2026-12-18 (see “The
first finalized release”).

**No release until coding starts; the releases of 2026-10-15 and
2026-10-16 are retired.** No finalized release exists until the coding
of plans begins; the first is then finalized with `finalize_release()`
and handed over with `release_data()`. The releases data-2026-10-15 and
data-2026-10-16 were retired on 2026-11-04: their kept offerings, plans
and sections (`data/releases/`) were deleted (a restic snapshot tagged
`pre-unrelease` holds them); their git tags stay, and so do the
read-only mode of their raw files and the raw manifest, now the guard of
the append-only raw store. *Why:* coding had not started and no research
assistants were hired, so no coded plan depended on them, while every
fix since (sections, anonymization) showed up as changes to a frozen
release that each commit had to explain. *Rejected:* keeping the
releases and explaining every `frozen_check` row until the next release
(work that protects no coding); a full undo that also deletes the git
tags and unlocks the raw files (the tags are pushed, and the read-only
raw files and their manifest still guard the raw store). *Consequence:*
`frozen_check` lists only raw files changed or missing until the first
real release. The coding project’s sample still names data-2026-10-15
and its `plan_content_id`s; when coding starts, `release_data()` writes
the crosswalk from that copy to the new release
(`plan_id_crosswalk.csv`, `sections_changed.csv`). *Since:* 2026-11-04.

**Before the first release, the coding project gets development
hand-overs: Parquet, not frozen, with the page’s URL.** The teacher-ed
frame goes to the coding project as `dev-YYYY-MM-DD` with
`release_data()` alone: the three tables as Parquet with their
`datapackage.json` (types, codes, keys), methods, codebook and a
manifest that says `finalized: false` and names the harvest commit. The
offerings now carry `url`, the course page the plan was read from (also
in the published all-courses file). *Why:* the coding project builds and
checks its code (segmenting plans into units, drawing samples) on
current data before coding starts, and a frozen release would have to
explain every later fix (see the entry above); a coder or a reader
checks a plan against its page, and the coding project read the URLs
from the harvest’s internal file, which holds raw text and changes with
every build. URLs are public and hold no personal data. *Rejected:*
finalizing a release now (the reason the earlier ones were retired);
keeping the RDS copies beside the Parquet files (two copies of each
table, readable only in R; Parquet with its descriptor is typed and read
by any language); handing over the internal offerings file.
*Consequence:* nothing coded for analysis rests on a development
hand-over; each one writes `plan_id_crosswalk.csv` and
`sections_changed.csv` from the one before (the first from the retired
data-2026-10-15 still in the coding project’s folder), so the coding
project sees what a rebuild changed. The first finalized release follows
when coding starts. *Since:* 2026-11-26.

**The first finalized release, data-2026-12-18, for the coding project’s
consensus (gold-standard) set.** Finalized on 2026-12-18 with
`finalize_release()` after the build of 17-18 December, and handed over
with `release_data()` to `data/handovers/data-2026-12-18/` (user
decision 2026-12-17). *Why:* the coding project codes its consensus set
on it, and its coding rests on a frozen release, while a development
hand-over may change under the coders. *Rejected:* a development
hand-over for the consensus set (nothing coded for analysis rests on
one); waiting for more retries: the UiB teacher-ed offerings whose last
answer was a server error were fetched again on 2026-12-17, before the
build (4 gave a page, 8 a 404), and NTNU’s teacher-ed course-years with
a fetch error are the site’s “no course information” page, with nothing
to fetch again. *Consequence:* every raw file and fetch ledger is
read-only and listed in `tests/snapshots/raw_manifest.csv`; the
release’s offerings, plans and sections of both frames are kept in
`data/releases/data-2026-12-18/`, and every build’s `frozen_check` lists
a change to the teacher-ed frame’s files (a plan gone or reworded, a
section changed). Such a change is headed for the next release, and the
commit that brings it explains it. *Since:* 2026-12-18.

**The second finalized release, data-2026-12-24, with two section fixes
the coding project reported.** Finalized on 2026-12-24 after the build
of 2026-12-20 (user decision 2026-12-24). It differs from
data-2026-12-18 only in sections of 13 teacher-ed plans, which keep
their ids: UiA PED426-PED429 (8 plans) and Nord ENG2002 (4 versions) in
teaching methods and coursework requirements, NTNU MGLU4106-A in
assessment and coursework requirements (“A sentence that opens with a
share ends the sentence before it”, “Attendance in the course up to the
placement is no placement attendance”, below). `release_data()` lists
them in the hand-over’s `sections_changed.csv`. *Why:* the coding
project’s consensus set holds UiA PED426 and PED428, whose coursework
requirements lacked the attendance share or held a teaching sentence; it
codes the changed texts again. *Rejected:* leaving data-2026-12-18 as it
was and patching the codes by hand. *Consequence:* `frozen_check` now
compares with data-2026-12-24; data-2026-12-18 stays in `data/releases/`
and `data/handovers/`. *Since:* 2026-12-24.

**Pages that gave no plan can be fetched again before a release, except
pages not found:** `harvest_all(retry = TRUE)` fetches the offerings
without a plan again and adds them as a new raw file; a retried offering
takes its latest page. Since 2026-10-16 it goes by how the URL the
offering reads answered last (the fetch ledger, below): a page not found
(HTTP 404, 410 or 400, or the site’s own not-found page) is final and
not fetched again, and so is a page that answered HTTP 403 (forbidden)
among other answers; any other outcome is (a server error, no answer, a
block, a page without the plan, NTNU’s “no information for this academic
year”, no URL), and so is a URL nobody has requested. Within a harvest,
a request without an answer or with HTTP 500, 502, 503 or 504 is tried 3
times in all, after 30 and 60 seconds, and a site that refuses the
harvest stops it: an answer 429 (too many requests), or 403 to 5
requests in a row and then to a page known to be public. *Why:* a page
can fail for a while; UiA’s 95 autumn-2023 pages were shells (title and
facts box) when harvested but full plans once on 2026-10-07. A 404 is
the site saying it has no such page, and asking again costs requests (10
seconds each at NTNU and UiB) for nothing. *Rejected:* overwriting the
raw file (the store is append-only); fetching every offering without a
plan again (the rule until 2026-10-16), which asks again for the pages
not found. *Consequence:* retries are done before a release is
finalized. UiA’s shells did not come back: the full pages were copies
last fetched from FS in July 2024, and every copy rebuilt since
2026-09-30 lacks the plan, so these offerings have no plan (2026-10-08).
Of the 15,997 offerings without a plan in release data-2026-10-16, 4,401
read a URL that was not found (UiA 1,758, UiB 1,134, HiØ 866, NLA 271,
HVL 232, NIH 103, other 37) and are no longer fetched again;
`harvest_all(retry = "not_found")` fetches them on request (a plan
published late). A single 403 is the page’s answer, not the site’s
(2026-10-17): MF answered the first page of its pilot, an
access-restricted course node, with 403, while another of its course
pages answered 404 to the same user agent, and the rule until then (any
403 stops the site) ended MF’s harvest after one page. A site that
blocks the harvest answers every request with 403, so after 5 in a row
the harvest asks for a page known to be public (one of the same host
that answered 200 earlier in the harvest, else the latest in the raw
store; the request is in the fetch ledger): a 200 means the 403s were
the pages’ own, and the harvest goes on; any other answer, or no such
page, stops it, and the 5 pages are asked for again at the next harvest.
MF’s PHI course pages answer 403 to every user agent, a browser’s too,
and lie next to each other in a sample ordered by course code, so 5 in a
row alone stopped MF’s pilot again (2026-10-17). *Rejected:* stopping at
the first 403 (one closed page ends a site’s harvest); stopping at 5 in
a row without the check (a run of closed pages ends it); retrying a 403
with `retry = TRUE` (a closed page stays closed; `retry = "forbidden"`
asks again on request). No harvest before 2026-10-17 stored a 403, so no
outcome changed. *Since:* 2026-10-07; by outcome since 2026-10-16; a
single 403 a page outcome since 2026-10-17.

**Each harvest records how every page was fetched (fetch ledger):** one
row per offering and harvest run with the URL, the time of the request,
the HTTP status, the outcome class (ok, not found, forbidden, shell,
server error, timeout, blocked, robots, error, no URL), the size and
SHA-256 hash of the page as stored, the raw file and the DBH snapshot
the offerings came from, and a row for each request of a page known to
be public that tells a site’s refusal from closed pages (outcome probe,
since 2026-10-17). *Why:* the coverage of a release (for each offering
of the frame: plan, not found, retry pending, never harvested) and the
retry rule need the outcome of each fetch, and the hash shows when a
site changed a page between harvests. *Rejected:* deriving the outcome
from the raw rows at each build only (as before), which has no time or
status of a fetch that succeeded and no record of the DBH snapshot used.
*Consequence:* the harvests before 2026-10-16 have no ledger; theirs is
reconstructed from the raw rows (no time and no DBH snapshot, the status
only from an error message). Of their 47,449 rows: 29,388 ok, 5,219 not
found, 2,036 NTNU “no information” shells, 12 server errors (UiB, HTTP
502) and 10,794 without a URL. Of the 44,492 offerings of the teacher-ed
frame (DBH snapshot 2026-10-16) at institutions with a config, 25,028
have a plan, 3,467 were never harvested (the years before the latest at
UiO, Samas, MF, NMBU and Steiner, which show only the current plan) and
a retry would fetch 11,361 again (6,996 of them without a URL). 235
pages read another plan text in a later harvest of the same URL: 95 UiA
shells that were full plans a week later, 51 HVL pages fetched again
from the English site, and 89 plans of a new academic year at UiO, MF
and NMBU. The page body alone does not show a change: at NTNU and
OsloMet it carries a new token on every fetch, and at UiB and UiS 70
pages had another body with the same text, so the plan text of two
bodies that differ is compared. *Since:* 2026-10-16.

**A harvest requests each URL once, and writes an institution’s DBH
years one at a time, newest first:** offerings that read the same URL
(an academic-year page, read by an autumn offering and the next
spring’s; two DBH codes of one course) get the page of one request, also
across the year runs of one harvest (the spring offerings of year Y
fetch the page the autumn offerings of Y-1 read). Each offering keeps
its own row in the raw run and in the fetch ledger, and the ledger rows
of a shared page carry that request’s time and status. *Why:* NTNU’s
255,055 offerings in the DBH snapshot of 2026-10-16 have 137,474 URLs:
at its Crawl-delay of 10 seconds, a request per offering takes about 29
days, a request per URL about 16; a run per year keeps one year’s pages
in memory, not all of an institution’s (some 13 GB at NTNU). *Rejected:*
a request per offering (the rule until 2026-10-28, but NLA’s since
2026-10-17), which asks for the same page twice; one run for all the
years of an institution. *Consequence:* an offering’s page can come from
a request made for another offering, in the run of the year after; it is
the page the offering’s own request would have given, unless the site
changed it in between. *Since:* 2026-10-28.

**Pilot protocol and gate: an institution’s full harvest waits for a
pilot whose audits find it ready.** Before the full harvest of an
institution (a new one, or a configured one going from teacher education
to all its courses), a sample of its DBH courses is harvested, built and
audited; the audits decide, and the sample’s gate numbers flag what they
review (`docs/new-institution.md` “Piloting an Institution”). *The
sample:* 100 course-years (a course in a year, with every semester DBH
lists it in; about 180-200 offerings) in 2019, 2022, 2025 and the oldest
year the site has plans for, leaving out the pilot years before it (at a
site that shows only the current plan, the latest DBH year), with at
least one course-year of each DBH department, five of each level group
(lower degree, higher degree, PhD, continuing education: a programme so
named or DBH’s experience-based master, other) and ten English-taught
ones, the rest at random in equal numbers per year. It is drawn with a
fixed seed from the dated DBH snapshot and kept in `data/pilot/`. The
course-year is the unit because DBH lists most courses in both
semesters, and a course taught in one has no page in the other. *The
gate numbers*, flagged for review below these values, as shares of the
sample’s course-years: a page in some semester 80 %, a plan 80 %, and of
those with a plan an assessment section 90 % and a
coursework-requirements section 70 %; flagged above: 65 % of the
headings on the sample’s pages unmapped, and any personal data left.
Plans that an unusual layout leaves without sections are accepted
(decided 2026-10-16) but counted. *The verdict* (decided 2026-10-17):
each of the three pilot audits (text, sections, anonymization) reads the
gate numbers and ends with a verdict on the institution: ready for full
harvest; ready with known limits, each flagged number named with its
cause on the site (such as course-years DBH lists that have no page); or
not ready, when the sample shows a confirmed serious error in the text,
the sections or the anonymization, personal data left, or a flagged
number with no cause found. The full harvest starts when all three find
the institution ready. *Why:* a full harvest takes days at the slowest
sites (10 seconds a page at NTNU and UiB), while a config, URL builder
or heading map that fails on part of a site (a faculty, an old layout,
the English pages) shows on a sample that crosses them, at a hundredth
of the requests. The audits decide rather than the numbers because some
institutions are below a value for causes on the site that no fix
removes, while a sample above every value can still hold text cut
wrongly, which only reading it shows. *Values:* from what the configured
institutions reach in the teacher-ed frame (build of 2026-10-16; years
2019, 2022, 2025 and the oldest year in which at least half the
course-years have a plan; 18 institutions, Samas having no plans by
design). A page and a plan: 15 of 18 reach 80 % (median plan 90 %);
below are UiT (64 %), UiB (72 %) and USN (72 %), where URL discovery or
the site has no page for a quarter to a third of the course-years DBH
lists. Assessment: all reach 92 % (OsloMet, practicum plans without
sections). Coursework: 17 reach 74 % (Nord); UiO has 32 %. Unmapped
headings: from 0 % (UiS, USN, read as text) to 64 % (Volda, whose facts
box has field labels for headings, “Emnekode:”); the unmapped headings
today are facts boxes, contact and course-overlap headings, so this flag
only catches a page read wrongly or a site whose headings the map does
not know, and the most frequent unmapped headings are checked by hand as
well. Personal data: none anywhere. A pilot sample drawn the same way
among the teacher-ed offerings gives the same numbers within its error
(about ±0.07 at 100 course-years), except where an old layout weighs
more in a sample with equal numbers per year: at UiT, 8 of the frame’s
10 course-years without an assessment section and 18 of 42 without
coursework are 2008 pages, so the sample has assessment 86 % and
coursework 60 % (98 % and 93 % in the frame); at UiS, 7 of the sample’s
17 without coursework are 2009 plans (81 %, 90 % in the frame).
*Rejected:* a simple random sample of offerings (it misses small
departments, PhD and continuing education); every department crossed
with every level and year (over a thousand cells at NTNU for 100
course-years); thresholds per institution (they would accept today’s
gaps as the standard); thresholds that block the full harvest on their
own (rejected 2026-10-17: an institution below a value for a cause on
the site, such as course-years with no page, would be held back for
good, or the value lowered for all); a full harvest without a pilot (a
fault found afterwards costs another harvest of the pages it affects).
*Consequence:* an institution can be harvested in full with a gate
number below its value; the cause is recorded with its verdict, and
where it limits the data (course-years without a page, layouts without
sections) in `data/data_notes.qmd`. *Since:* 2026-10-16 (the protocol;
the values proposed then are kept as review flags); the audits’ verdict
decides since 2026-10-17.

**UiO semester pages are not used:** URLs such as `/h24/` hold logistics
(teachers, timetable, exam dates), not the plan (decided 2026-02).

**UiO course URLs come from its sitemap:** the URL of a UiO course page
holds a faculty and department folder that DBH does not give. The
folders are read from UiO’s sitemap at each harvest; it lists the
courses taught now. A course not listed gets the folder of the listed
courses with its code prefix, else of its DBH department. *Why:* the
hand-kept map of 18 departments covered teacher education only, and
pages of courses not taught now remain (ENG4429, last taught spring
2023, has its plan). Tested on the listed courses, the prefix gives the
right folder for 97.8%, the department for 95.7%. *Rejected:* the
hand-kept map for all departments (a course that moves breaks it:
NAT5000 is now in `matnat/natfag`); only listed courses (they miss pages
that exist); the listing `/studier/emner/alle/` (the same courses as the
sitemap). *Consequence:* the teacher-education URLs are unchanged except
NAT5000 (its old URL redirects). Of the 5,163 course codes active in DBH
2025, 3,689 are listed; of 40 guessed URLs sampled, 11 gave a page, and
the rest are courses without a UiO page (UNIS courses, PhD reading
lists, odontology specialist codes). *Since:* 2026-10-16.

**UiT: the Norwegian document of a semester listed twice:** UiT’s
semester picker can list a semester twice, an English document beside
the Norwegian one; the Norwegian one is used. A course with only an
English document keeps it (ENG-1040, ENG-3193, ENG-3194, ENG-3993).
*Why:* the English twin was an empty page in all 5 cases, while the
Norwegian one has the plan. *Rejected:* the first option (the rule
before, which took the English twin). *Consequence:* 5 offerings get a
plan (ENG-2980 spring 2017, ENG-3980 and ENG-3981 spring 2016, LRU-1300
autumn 2010, LER-1150 autumn 2018), 2 of them a plan not in the data
before. *Since:* 2026-10-08.

**UiT: a semester the course page no longer lists takes its document
from the semester’s course list:** where a course page’s semester picker
lacks an offering’s semester, the document comes from UiT’s course list
of that semester (`/utdanning/emner?ar={year}&semester={H|V}`, every
course of the semester with its document), fetched live from uit.no like
the others; a document serves only the semester it names under “Semester
/ år”, so a list that put a document under the wrong semester gives no
plan. *Why:* the picker dropped recent semesters whose documents uit.no
still serves: in November 2026 FIL-0700 (Examen philosophicum, about
1,200 exam registrations a year in DBH 2024-2025) listed documents up to
spring 2023 and showed spring 2027, while the course lists have every
semester from spring 2023 to autumn 2026, with the ids the page’s picker
had in the Internet Archive’s capture of 2026-05-15 (autumn 2025 874490,
spring 2026 905709). Every document already stored names its offering’s
semester (51,082 of 51,122; 40 name none), so the semester check removes
no plan. *Rejected:* carrying the latest earlier document forward to the
semesters without one (rejected 2026-11-20: it assumes an unchanged
plan, and the documents exist); the document ids of the picker in the
Internet Archive’s latest capture of each course page, with the
documents fetched live (two requests per course at 6-8 seconds, many
courses have no capture, and no capture lists a semester published after
it, such as autumn 2026); the course lists for every offering (the
picker gives the same documents with no extra request for most of them).
*Consequence:* in the build of 2026-11-24, 5,664 UiT course-years of
2023-2026 had no URL (964 with students in DBH); the course lists of
these eight semesters (about 30 pages each) have a document of the
offering’s own semester for 206 of them (167 with students; 2026: 71 and
56), which gain a URL with a retry harvest of these course-years. Most
of the other course-years with students are UNIS courses (AG-, AGF-, AS-
codes: 153), which UiT does not publish. *Since:* 2026-11-25.

**HVL, Nord and NTNU: a plan published only in English is read from the
English page:** an HVL page that says “Emnebeskrivelsen finnes kun på
engelsk” (or, since 2026-10-17, “Dette emnet er kun beskrevet på
engelsk”, “Dette emnet er berre skildra på engelsk”, “Se engelske
nettsider for mer informasjon”), a Nord page that says “Emnet foregår på
engelsk. Se engelske nettsider ved å velge engelsk språk.” (since
2026-10-17), and an NTNU page whose course content says only “See
English version.”, “Se engelsk beskrivelse.” or “Se engelsk tekst.”
(since 2026-10-19), holds no plan, only a pointer to the English site,
so the plan is fetched from the English page of the same course and year
(`english_page` in the configuration; NTNU’s is on www.ntnu.edu). UiB’s
English page is not read: 10 of 17,441 UiB plans say only “Informasjonen
fins ikkje på norsk.”, and their offerings have no plan (2026-11-11; a
harvest of the English pages is not worth it for 10 plans; a known
deviation in `course_plan_spec.md`). Its headings map like the Norwegian
ones (“Entry requirements” is prerequisites, “Compulsory learning
activities” coursework requirements; Nord’s “Course description”,
“Learning activities”, “Exam description”; NTNU’s “Learning methods and
activities”, “Compulsory assignments”, “Further on evaluation”,
“Required previous knowledge”, “Course materials”), Nord’s English year
stamp (“Current active course description (last updated 2026/27)”) is
read like the Norwegian one, NTNU’s exam tab and contact block are read
like the Norwegian ones, and a page with only the pointer is a shell.
Since 2026-10-19 a page with the pointer gives no plan also when it is
not a shell (`plan_offerings()`): NTNU’s pointer pages keep the exam
tab, which is an assessment section, so the shell rule would keep them
as plans with the pointer in place of the content. *Why:* these are
mostly the English subject modules of the teacher education programmes
(MGBEN, MGUEN); without the English page, HVL’s English subject would
have no plans. The pilot samples of 2026-10-17 found the other wordings
in English-taught master’s courses (HVL ADA512, BI4-301, MAS538,
MMO5010; Nord BIO5023, BIO5031, BIO5036, all 2025), whose pointer had
counted as a plan. *Rejected:* leaving these offerings without a plan;
at Nord, the page’s `hreflang="en"` link (the page has two, one of them
to the current plan without year and semester); at NTNU, keeping the
pointer page as a plan of its exam tab, and taking every page with the
template’s “English version” link (all pages have it). *Consequence:* 86
offerings (10 course codes, 2020-2025) get a plan, 46 plans more, in
English. 5 MGBPE201E offerings whose pointer had counted as a plan (one
plan of 140 characters) were not retried with them; a second retry
harvest the same day gave them their English plan (3 plans). On
2026-10-17 the pointers of the pilot samples’ 10 such offerings (HVL 7,
Nord 3) stopped counting as plans, and their English pages, fetched
again, gave them 10 English plans (HVL 7, Nord 3) in place of 8 pointer
plans. No teacher-education offering has one of the new wordings. At
NTNU the pilot sample’s 7 such offerings (IMT4127 2022, IMT4312 2025,
MACS490 2025, SMF1081 spring 2022) were fetched again on 2026-10-19 and
got 7 English plans in place of 5 pointer plans (NTNU plans 2,098 →
2,100). Three teacher-education offerings (GEOG2500 spring 2022, autumn
2022, spring 2023) say “Se engelsk tekst.” in the course content only,
with Norwegian compulsory activities; fetched again the same day, they
got one English plan (4,201 characters, 7 sections) in place of one
pointer plan (434 characters, 3 sections, its course content only the
pointer). The full NTNU harvest showed some 60 more wordings of the
pointer (“Se engelsk versjon”, “Emnet undervises på engelsk. Se engelsk
versjon for emnebeskrivelse.”, “Se emnets engelske nettside –
International MSc”, “Cf. English description”, “Undervises kun på
engelsk”), which the notice missed: 1,897 offerings of 2019-2025 (1,099
pages; 2019 200, 2020 214, 2021 254, 2022 277, 2023 285, 2024 324, 2025
343) had a pointer plan, the pointer in place of the course content and
mostly of every other section. Since 2026-11-05 the notice takes them, a
course content that starts with plan text or goes on for more than a
short tail (“Se den engelske beskrivelsen dersom du finner …”) excepted,
and the pointer wordings are placeholders in the sections at every
institution (a section row of nothing else is dropped). The fulltext
audit of 2026-11-08 found the same at HVL: its notice knew 4 of some 30
wordings (“Emneomtalen finnest berre på engelsk, gå til …”, “Dette emnet
vert undervist på engelsk. For å sjå emneskildringa, klikk på”English”
…“,”Dette emnet kan du lese om på dei engelske nettsidene våre.”,
“Kursinformasjon finnes kun på engelsk. Se informasjon på https://…”,
“You can read about this course on our English website.”) and missed “Se
engelske nettsider” with a link in it: 252 offerings of 2017-2025 (252
pages, 57 course codes, none in teacher education; 2017 1, 2018 18, 2019
21, 2020 15, 2021 36, 2022 42, 2023 39, 2024 40, 2025 40) had a pointer
plan. Since 2026-11-08 HVL’s notice is the first paragraph of the
content when it holds one of these wordings with a short tail and no
paragraph follows it under its heading; the HVL wordings are
placeholders in the sections too. *Rejected:* matching the wordings
anywhere in the page, as before: a page whose plan has the pointer after
its first paragraph, or after the pointer, is not a pointer page (SDG234
2020-2025, a Norwegian plan after “For English course description,
choose …”; GE4-306 2020-2021, an English plan after “Dette emnet vert
undervist på engelsk …”; EISENIO3 2021, “Du finner mer informasjon om
dette emnet på de engelske nettsidene våre.” after its content).
*Consequence:* those offerings have no plan until their English pages
are fetched (`harvest_all(retry = "ok")`). *Since:* 2026-10-15; the
other wordings and Nord from 2026-10-17; NTNU, and no plan for a pointer
page that is not a shell, from 2026-10-19; NTNU’s other wordings from
2026-11-05; HVL’s from 2026-11-08.

**HiØF: an offering whose page is only in the English tree takes that
page.** HiØF’s URL discovery reads the folder listings of
/english/studies/courses/ (spring/ and autumn/ for vår and høst,
historical-courses/ for historiske-emner/) as well as /studier/emner/;
an offering with a page in both takes the teacher-education URL, then
the Norwegian page. The English pages have the Norwegian layout; their
semester title (“(Autumn 2024)”) is read like “(Høst 2024)”, and the
anonymizer removes “Course Leader(s):” with the names under it and “Last
updated from FS …”, as on the Norwegian pages. *Why:* the full harvest
of 2026-10-28 gave 1,833 of HiØF’s 2,787 offerings of 2024-2025 no URL;
128 of them have a page only in the English tree (Applied Computer
Science, Green Energy Technology, the PhD in iio/, the Akademi for
scenekunst’s nta/). The rest have no page in either tree: 853 are the
semester DBH registers a course in besides the one HiØF publishes, 259
Akademi and PhD offerings, 593 codes not taught or kept by DBH as status
“Avviklet”. *Rejected:* giving a renamed code another code’s page (not
this offering’s plan). *Consequence:* about 128 offerings of 2024-2025
get an English plan after a retry harvest (`retry = "no_url"`), and more
in earlier years; their English headings not in the heading map (“Course
evaluation”, “Examiners”, “Conditions for resit”) go to an audit of
their sections. *Since:* 2026-10-28.

**HiØF: a spring offering of a course over two semesters reads the page
filed under the autumn before.** HiØF files a course taught over an
academic year once, under its autumn folder, with both semesters in the
title (“(Høst 2013–Vår 2014)”). A spring offering without a page of its
own takes its course’s page of the autumn before; the title’s semesters
(`page_term`, `page_end_term`) decide whether it is the spring
offering’s plan: a page for the autumn alone gives it no plan, as a page
for a later version gives none. This is the page’s own academic year, as
at NTNU, HVL and OsloMet, not a plan carried forward. *Why:* 1,879 HiØF
pages span an academic year, and 1,823 spring offerings of their courses
had no plan (found 2026-10-21, counted 2026-10-29); most of the 853
offerings of 2024-2025 “in the semester HiØF does not publish” above are
these. *Rejected:* giving a spring offering any autumn page of its
course, which would carry an autumn-only plan forward. *Consequence:* up
to 1,823 spring offerings get a plan after a retry harvest
(`retry = "no_url"`); no offering with a page of its own loses its plan
(every HiØF page’s title names its semesters, and none ends before its
offering). *Since:* 2026-10-29.

**UiA and NIH: an offering whose Norwegian page answered 404 takes its
page in the English tree.** A course taught in English may have its page
only at /english/studies/courses/{year}/{spring\|autumn}/{code}.html,
not at the Norwegian /studier/emner/{year}/{var\|host}/{code}.html
(UiA’s MF-102, some 800 exam registrations a year, ME-112 and ORG208;
NIH’s THP111 and LKI152). Since 2026-11-23 the URL discovery reads the
English tree’s year listing and gives such an offering that page when
its Norwegian URL answered 404 when last requested and the listing has a
page of its code in its year and semester
(`resolve_urls_english_tree_batch()`, `docs/institutions.md` “UiA”);
every other offering keeps the Norwegian URL. The English pages have the
Norwegian layout, and the anonymizer removes “Course Leader:” with the
name as on the Norwegian pages. *Why:* these offerings had no plan
though their institution publishes one. *Rejected:* the English page
wherever the English tree lists one: the English tree holds a
translation of most courses (of UiA’s 11,694 English pages of 2020-2027,
7,779 have a Norwegian page that answered 200), so the plans of those
offerings would change language between harvests; deciding from the
Norwegian listings, since UiA’s stop at 500 pages and cannot show a page
missing; trying the English URL after each 404 inside the fetch, which
would store the English page under the Norwegian URL in the raw store
and the fetch ledger. *Consequence:* by the English listings of
2026-11-23 and the raw store and gaps of the 2026-11-23 build, 1,743 UiA
offerings (1,704 course-years without a plan, 487 codes; 324
course-years of 2026, 104-323 a year in 2020-2025) and 148 NIH offerings
(125 course-years, 53 codes; 38 of 2026, 2023-2026) get an English URL
and, after a retry harvest, an English plan; about half the UiA
offerings are of courses DBH registers as taught in Norwegian (901 of
1,743). A course-year new to a harvest gets the English page only with
the next retry of pages not found (`retry = "not_found"`). English
headings not in the heading map go to an audit of their sections.
*Since:* 2026-11-23.

**Steiner: a PDF emne joins the DBH courses of its name, and
PEL1.4/PEL1.5 also M-PEL2.1/M-PEL2.2.** Steiner’s five subject PDFs are
those of the bachelor (Steinerpedagogisk lærerutdanning); their emne
headings (“Norsk 1, emne 3”) are matched to DBH course names, so a PDF
emne gives its plan to the bachelor’s course and to the 1-7 programme’s
(M- codes) course of the same name. The 1-7 programme’s M-PEL2 emne 1
and 2 have no name of their own in the PDFs and take the plans of PEL1
emne 4 and 5 (`.steiner_remap_pel_emne()`). *Why:* the all-courses frame
has the bachelor’s PEL1 emne 4 and 5 as well as M-PEL2; until 2026-10-19
the PEL1.4/PEL1.5 key was replaced by the M-PEL2 key, so the bachelor’s
two emner had no plan. *Rejected:* replacing the key (the rule before).
*Consequence:* in the all-courses harvest of 2026-10-19 (2026/27), 60
offerings have a plan, 4 more (PEL1 emne 4 and 5, two offerings each)
than in the run before the fix; the teacher-ed frame has M-PEL2 only and
does not change. That M-PEL2.1/2.2 are PEL1.4/1.5 is still to be
confirmed against the programme description. *Since:* 2026-10-19.

## Unit of analysis: the unique plan

**A plan is a unique anonymized text per institution and course code**
(`plan_content_id`, a hash of the normalized text). Offerings with the
same text share a plan: 31 005 offerings have 17 173 plans. *Why:*
consecutive years and both semesters mostly repeat the same text.
*Consequence:* the id changes whenever cleaning changes the text, so
coding is tied to a frozen release and carried to later releases with a
crosswalk.

**Plans are joined on `plan_id`, not on `plan_content_id`.** `plan_id`
is
`{institution}_{course_code}_{the first 10 characters of plan_content_id}`,
in `course_offerings` (NA without a plan), `course_plans` and
`plan_sections`; the build stops if two plans of a course share one.
`plan_content_id` stays as it was: the fingerprint of the text, which
finds identical texts across courses. *Why:* parallel course codes of an
institution that publish the same text (UiT LRU-3672 and LRU-3672F, NTNU
PPU4621/4623/4625/4627, NLA 4MGL1DIP and MGL1DIP, OsloMet M5GMT2100 and
M5GMT3100) share a `plan_content_id`: 285 ids are shared by 747 plans
(never across institutions), and joining offerings to plans on
`plan_content_id` alone duplicates 1 553 of the 31 005 offerings with a
plan (2026-11-19: 256 ids, 687 plans, 1,449 of 30,727 offerings). The
key `plan_content_id` + `institution` + `course_code` was documented,
but easy to miss. *Rejected:* documenting the three-column key only (the
silent duplicates stay one join away); making `plan_content_id` itself
unique by hashing institution and course code into it, which changes
every id and breaks the joins of the data handed to the coding project
on 2026-10-15. *Consequence:* one more column in the three files; no
plan, offering or text changes, and joins on the three columns give the
same result. *Since:* 2026-11-19.

**Page shells are not plans:** a page with no plan section to read and
under 1,500 characters of plan text (without the title and facts box,
since 2026-10-13; only the facts box, a credit-overlap box,
“Emnebeskrivelse”, a pointer to the English page, every section “Se
fagplanen.”, a list of headings with no text under them) gives its
offering no plan. So does an INN page that shows a later version: where
the requested semester has no version, INN shows the latest one, mostly
with the notice “Emnebeskrivelsen for valgt semester er ikke publisert
enda. Her er den siste versjonen vi har tilgjengelig”, sometimes without
it (under “Kun tilgjengelig på engelsk”, or none). Where the version’s
start semester, selected under “Startsemestre” (`page_term`), is after
the offering’s semester, the offering gets no plan. The banner
“Statusmelding / Kun tilgjengelig på engelsk” (sometimes with the
language left out) stands over pages that hold the whole plan in
English; it is site boilerplate and is cut (since 2026-10-20). Nord does
the same without a notice: for a year it has no plan for, its page shows
the current plan, headed “Gjeldende emnebeskrivelse (sist oppdatert
2026/27)” instead of “Emnebeskrivelse for 2023/24”. Where the year it
names is after the offering’s academic year, the offering gets no plan;
where it is not, the page is the version in force that year and stays
(`page_term` in the configuration; a page that names only an academic
year counts as a version starting in its autumn, so the comparison is
the academic year’s). UiS does the same: for an academic year its menu
of plans lacks, the harvest fetches the course page, which shows the
latest version, the one selected in the menu (“2026 - 2027”); a course
page without a menu names no year and stays. HVL’s facts may say when a
new course is first taught (“Undervises første gang høsten 2023”, “first
time autumn 2023”), also on its pages for the academic years before:
that is the start of the version the page shows, so an offering before
it gets no plan (since 2026-11-09, fulltext audit of 2026-11-08: 21
offerings, 2021 1, 2022 3, 2023 6, 2024 4, 2025 7; each page is the
catalogue page of its own academic year, for a course not yet taught).
UiS’s archive PDFs name a study year too (“Dette er studietilbudet for
studieår 2020-2021”), but it is not read: the three that disagree with
their offering’s academic year (MGL2071 autumn 2019, LENG116 and LNOR176
autumn 2015) carry a line left from an earlier year, beside the right
year or in a PDF headed with the right semester and changed since the
year before, so reading it would remove plans in force (checked
2026-11-09). Longer pages without sections stay (OsloMet practicum
courses, below). *Consequence:* 174 plans left the data on 2026-10-06
(UiA 95, UiB 27, OsloMet 26, Nord 11, HVL 10, UiT 4, NTNU 1). With pages
that are not the plan at all (INN’s course search page, OsloMet’s error
page) and later versions (HiOF, INN, Nord, UiS), 2 643 offerings have
page text but no plan (hiof 62, inn 1366, nord 819, oslomet 89, uia 95,
uib 79, uis 97, uit 36). *Since:* 2026-10-06; heading lists (UiB NOLI216
and NOSP216, autumn 2018) from 2026-10-07; NTNU pages whose only section
was the exam tab from 2026-10-12 to 2026-10-13, when the tab came back
(20 plans, 70 offerings). INN later versions from 2026-10-07: 1,077 INN
offerings (384 of 407 pages from 2022, about half of 2023-2025) lose
their plan; the April 2026 harvest has the same notice on the same
pages. From 2026-10-20 (anonymization audit, 2026-10-17) INN decides by
the version’s start semester, not by the notice: the notice alone also
removed versions in force, and pages without it kept later ones. 15
offerings lose a plan (2022 4, 2023 6, 2024 2, 2025 3), among them
2MNK172-2 and 2MNK172S-2 from spring 2022 to spring 2025, which showed
the version taught from autumn 2025 (those two plans leave the data),
and INN3024-1 in 2023, which showed “Teaching semester 2027 Spring”. 40
offerings with the notice get a plan back: 27 show a version that
started before their semester, 13 one that starts the spring after their
autumn semester. INN offerings with a plan go from 729 to 754, plans
from 609 to 613; 1,136 offerings show a later version (388 of 407 from
2022). The same day the rule moved from academic years to semesters: an
autumn offering whose page shows the version from the following spring
had kept it, since both are in one academic year. 15 autumn offerings
lose their plan (2023 2, 2024 10, 2025 3; among them the 2024 master’s
modules 2MEN5101, 2MKRLE5101, 2MKRO5101 and 2MNF5101, which showed the
version from spring 2025), and 1,151 offerings now show a later version.
Cutting the English-only banner changes the plan id of 9 offerings (6
plans) and joins 23DPRO101’s spring and autumn 2025 into one plan. INN
offerings with a plan go from 754 to 739, plans from 613 to 608.
*Rejected:* keeping the notice as a second rule (it removes the 27
versions in force); comparing academic years for INN too (it keeps a
version that starts after the offering’s semester). Nord’s later
versions from 2026-10-14 (fulltext audit, 2026-10-13): 761 offerings
lose their plan (all of 2016-2018 and 205 later ones), 90 plans leave
the data, and Nord’s course-years with a plan go from 1,843 to 1,478.
UiS’s later versions from 2026-10-14 (found while matching its menu on
the academic year, above): 97 offerings lose their plan (56 spring, 41
autumn, most of 2007-2018; the version shown is 1 to 10 years later,
median 4), among them the 23 that the retry harvest of that day gave a
course page. HiOF’s later versions from 2026-10-22 (pilot fulltext
audit, 2026-10-21): the title of a page names its semester, and two
`videre/` pages name a later one than their URL (spring 2020, autumn
2023); 2 offerings lose their plan, none in the teacher-education frame.
6 plans leave the data (UiS 1,313 → 1,307, 14,004 in all), and UiS’s
course-years with a plan go from 1,495 to 1,457. 306 course pages show
an earlier version and stay, as do 96 without a menu. *Rejected:*
keeping the later plan with a flag (decided 2026-10-07: an offering is
coded with its own year’s plan or none). For UiS, the menu’s latest
entry before the offering’s year (32 of the 97 have one, e.g. “2014 -
2015” for 2016): the site shows no plan for that year, and a year
missing from the menu does not tell whether the earlier plan was still
in force, and the data do not guess a plan (confirmed 2026-10-15). A
rule on `course_plan` alone (2026-10-13): the characters in lines that
read as text (four or more words; not a heading, a placeholder or a
short “Label: value” fact) do not separate shells from plans at any
threshold. A credit-overlap box reads as text, and so the 391 shell
offerings have a median of 88 such characters and up to 738 (UiA, Nord);
some plans have little but the assessment design (NTNU master’s thesis
pages, “Vurderingsordning: Avhandling”, UiS MGLINT’s exam box). Below
150 characters, 128 plan offerings would become shells and 127 shell
offerings stay plans; below 500, 326 and 4. Whether a section can be cut
is what tells a page with text about the course from one without.

**Tables are read one row per line:** each row of a table on the page is
one line, its cells separated by tabs and each cell on one line, so an
exam table (INN, Volda, UiT from 2022) has one line per exam. *Why:*
splitting the assessment text by exam needs the rows. The reader had run
a table with `<thead>`/`<tbody>` into one line (INN, Volda) and joined
the lines of a cell without a space (Volda “Fagartikkel2. Utvikling …”,
UiT “Karakterregel:A–E”, “Spring 2009Veiledning”). *Rejected:* keeping a
cell’s own line breaks, which split one exam over several lines.
*Consequence:* the text changes only in whitespace; 725 of 2,314 UiT
plans and 77 of 547 Volda plans get new ids, because words a cell had
joined are now apart; no plans merge or split. *Since:* 2026-10-08. A
line break inside a `<span>` or link elsewhere on the page is now a
space as well, not glue (HiOF “minutter.Det tas”, UiB
“KunnskaparStudenten”): 64 UiT, 37 HiOF, 8 UiB and 3 UiA plans get new
ids, and two pairs of UiT plans that differed only by such glue merge
(SOA-3905 spring and autumn 2011; LER-1201 spring 2018). *Since:*
2026-10-08.

**Letters are in one Unicode form, and invisible characters go.** A page
is read after its HTML or text is put in Unicode NFC (a letter and a
combining accent become one character) and stripped of soft hyphens
(U+00AD), zero-width spaces (U+200B), byte order marks (U+FEFF) and
direction marks (U+200E/F), literal or as HTML entities
(`clean_chars()`). *Why:* 458 of 17,005 teacher-ed plans held such
characters (2026-11-19): 447 “å” written as “a” and a combining ring in
181 plans (most USN, INN, HiOF), which a search for “å”, a heading or an
anonymizer pattern does not match; 306 soft hyphens in 57 plans (NLA,
NTNU, HiOF, HVL), which split words (“obli-ga-to-risk”, a soft hyphen at
each dash); 366 zero-width spaces in 205 plans (HVL, UiT, Nord) and 15
byte order marks (NLA). *Rejected:* cleaning only the published text,
after the sections and the anonymizer had read the old one; also turning
non-breaking spaces (1,609 USN and NLA plans) into spaces, a separate
decision: they split no word. *Consequence:* the text of these plans
changes only in these characters and the whitespace next to them; they
get new plan ids, and two UiB plans of HIDID112 (2024; 2025–2026) that
differed only by them merge. Seven HiOF plans’ angle bracket U+2329
becomes U+3008, its canonical form. A second combining ring after an “å”
in the source (9 times) stays. *Since:* 2026-11-19.

**Control characters U+0080–U+009F are read as Windows-1252.** Before
NFC, `clean_chars()` turns each C1 control character, literal or as an
HTML entity (`&#150;`), into the Windows-1252 character at that byte
(U+0096 becomes “–”, U+0095 “•”, U+0092 “’”), as HTML5 does with such
entities; the five bytes Windows-1252 leaves undefined go. Two other
uses are read first: a pair U+0098 … U+009C, which marks the non-sorting
words of a library record in USN reading lists (“The” in “The dragon &
the knight”), goes; and “Ì” before a C1 character, a UTF-8 combining
accent read as Latin-1 (USN “JuÌ088rgen”), becomes that accent, so
“Jürgen”. *Why:* the source pages hold Windows-1252 characters stored or
decoded as Latin-1, mostly literal in the HTML, a few as entities, which
libxml2 decodes literally; they are invisible, so “Innlevering av 2–3
fagtekster” read “23 fagtekster” (NTNU MGLU1501-A, 2017). 370 of 17,177
teacher-ed plans held them (2026-11-29: NTNU 207, UiT 151, USN 12):
U+0095 2,993 times, U+0096 491, U+0092 24, U+0094 20, others rarer.
*Rejected:* removing them, which loses the dashes, bullets and quotation
marks; reading U+0098 and U+009C as “˜” and “œ”, which put marks in
titles. *Consequence:* the text of these plans changes only in these
characters; they get new plan ids, and plans that differed only by them
merge: in the teacher-ed frame five pairs of versions of one course
(NTNU IDRSA1010, MGLU1505-A; UiT ENG-3980, ENG-3981, SAM-3981; NTNU
2,198 → 2,196 plans, UiT 2,685 → 2,682), so the crosswalk from the
earlier plan ids maps two ids to one there. The merged plan has the
text, `source_course_id` and year of its earliest offering, as every
plan does. A Leganto type label before such a title (“Book”) is now
removed like the others. *Since:* 2026-11-29.

## What the text holds

**The published text follows a written spec, `course_plan_spec.md`.**
Personal data are out of everything published. Boilerplate is out of
`course_plan` and the sections: text that belongs to the website, not
the plan (navigation, widgets, timetables, site-wide notices), or that
describes the page, not the course (fetch and version stamps, approval
stamps, administrative dates). All other plan text stays in
`course_plan`, also stock text repeated in every plan and text that
belongs to no section. A section holds the plan text about its part and
nothing else. Assessment holds the assessment design with exam aids and
exam language, but not logistics (dates, rooms, registration, resits).
Notices that say something about the assessment (AI use, plagiarism,
COVID changes of the exam form) are assessment text, stock or not.
*Why:* `course_plan` is the source text for readers and coders and
should lose only what is of no use to someone studying teacher
education; the sections are a convenience for coding. Before the spec
the rules were decided one at a time in seven places
(`docs/sections.md`, “What Each Mechanism May Remove”), and some went
against each other: the MF and UiS facts boxes were left out and NTNU’s
kept, and the NTNU exam tab left `course_plan` (2026-10-12). *Rejected:*
removing every AI, plagiarism and COVID line from assessment (the rule
since 2026-10-01), which also removed rules for the use of AI and the
exam forms that replaced written exams during COVID; keeping the NTNU
exam tab out of the sections, which leaves 743 NTNU plans without an
assessment section. *Consequence:* the sections hold a median 82 % of a
plan’s text, and 45 plans have no section. The data do not yet follow
the spec where its “Known deviations” says; each fix gets its own entry
here, with numbers. *Since:* 2026-10-13.

**The harvest delivers the page’s words; the coding says what they
mean.** The harvest delivers the page’s text, its sections, and the
headings and labels that say what a passage is (“Anbefalte
forkunnskaper”, “Karakterskala”, “Hjelpemidler til eksamen”) as the page
words them, with DBH’s fields. It uses none of the coding project’s
categories and does not interpret wording; the coding project
(TEPS_course_content_coding) maps the source’s words to its categories
and reads only the published data, not the harvest’s internal files or
the pages (`course_plan_spec.md`, agreed with the coding project). A
heading or label that qualifies the text under it therefore stays as a
line of its section. *Why:* the data serve uses beyond one coding
project, so they should hold what the pages say, not one codebook’s
reading of it; a coding decision is documented and tested for
reliability where it is made, and a change to a codebook needs no
rebuild of the harvest. *Rejected:* coding categories in the harvest,
such as a grading scale or exam form normalized to a code, or prior
knowledge marked as required or recommended (the coding project codes
these from the labels); coding from the pages or the harvest’s internal
files (they change with every build, while coding is tied to a release).
*Consequence:* the headings that say whether prior knowledge is required
or recommended are missing from `prerequisites` at most institutions
(teacher-ed frame, build of 2026-11-25: none of 1,108 HVL, 864 NTNU, 620
HiØ and 557 UiB plans that have one), a known deviation of the spec
until it is fixed; the grading labels are kept (“Karakterskala” at UiB
and UiO, NTNU’s “Karakter:”, HiØ’s “Karakterregel” in the exam row;
OsloMet’s “Vurderingsuttrykk” since 2026-11-26). For the same reason the
hand-over to the coding project is to carry the page URL (planned).
*Since:* 2026-11-26.

**Status banners stay out of the plan.** UiO shows “Dette emnet er
nedlagt” (discontinued) or “Dette emnet er erstattet av UV9040 –
Research seminar.” in a banner above the page content. The banner is
site chrome about the course’s status, not text of its plan, so it is
not in `course_plan` (spec: banners are boilerplate); the offering’s
status is in the DBH columns. *Rejected:* adding the banner to
`course_plan`, which would give a discontinued course’s plan a sentence
that none of the seven sections can hold. *Consequence:* none for the
data; the rule is written down. The same day the shared exam-help block
(“Mer om eksamen ved UiO …”), MF’s library-access block and NMBU’s link
label to the AI categories left `course_plan` and the sections as
site-wide link lists and notices (spec: page parts); MF’s
`<list><listitem>` lists are read as lists, so their items no longer run
together. *Since:* 2026-10-28.

## Anonymization

**All published text is anonymized** (`anonymize_text()`): staff names
(role labels with names, “Name (Role)” lists, signature and approval
lines), e-mail addresses, phone numbers, IP addresses in library links,
and administrative dates and years (“Opprettet 2020”, “2023/2024”);
content years (“etter 1945”) are kept. A check on every build
(`privacy_check`) looks for e-mails, phone numbers, IP addresses and
staff-name layouts in the published files. *Why:* the plans are public,
but the published data should not carry personal data. Removing the
names is an improvement of the data, not a legal requirement (the plans
are public pages): it weighs as much as, not more than, correct
sections, and an error in either is a data-quality error of the same
rank (decided 2026-11-05). *Since:* 2026-09 to 2026-10; UiA lists of
several course coordinators and USN approval lines from 2026-10-06;
names after a staff role anywhere in a line (“… avklares med faglærer
<name>”, “Ta kontakt med <name> eller <name>”), HVL campus contact lines
and UiT’s 2008-2011 timetable block (teachers, rooms, first lectures)
from 2026-10-07, after the anonymization audit of all institutions found
them in 16 plans; English staff labels with the names on the same line
(“Course leader: <name>”, “Other lecturers: <name> (PRIO) and <name>”,
“Module responsible and teacher: <names>”, “Lecturers are <names>”,
“Administrative responsible: Head of administration <name>, SVT.”), the
whole line when the label opens it, and a title before every name of a
list, not only the first (“Professor <name> og førsteamanuensis <name>”,
UiB law), from 2026-11-16, found in the 2026 UiO PhD pages: run on the
published plans of the build of 2026-11-16 it changes 108 plans (UiB 63,
USN 16, UiT 11, UiO 8, UiA 5, HiMolde 2, NTNU 2, Nord 1) and 38
sections.

**Coordinator blocks and role headings go with their names.** OsloMet’s
“Emneansvarlig” block, the last part of the page before the
credit-overlap box (“Emneoverlapp”), goes whole: the heading and every
line under it, which hold only names, with a title (“Professor <name>”),
a part (“Delemne <part>: <name>”) or a role (“Writing workshop
coordinator: professor <name>”), or a placeholder (“x”). At every
institution a role heading over a line that names someone goes with that
line, also across blank lines and without a colon (UiB’s “Emneansvarlig”
over “<name>, <research school>”, UiA’s “Contact persons:” over “<name>
and <name>”); a role in a sentence loses the names also after “er:” and
with a lowercase role in brackets after each name (“Emneansvarlige er:
<name> (sosionom) og <name> (pedagog).” → “Emneansvarlige er:.”); and
“coordinator” counts as a role. `privacy_check` looks for the same
layouts, so it now finds a role label followed by a name in these forms.
*Why:* the pilot anonymization audit of 2026-10-17 found staff names in
4 OsloMet offerings of the all-courses data, in forms both the
anonymizer and `privacy_check` missed: the old rule took only one plain
name line under “Emneansvarlig”. The widened check found 3 more
offerings (UiB 2, UiA 1). *Rejected:* one rule per line form in the
block, which missed each new form; taking any bracket after a name,
which also took an affiliation (“faglærer <name> (UiA)” in a USN
teacher-education plan, which stays). *Consequence:* 8 offerings of the
all-courses data change text and plan id, each its own plan (OsloMet 5,
NATA6110 2018 only losing the placeholder; UiB 2; UiA 1); 2 OsloMet
`course_content` sections lose the names; 14,908 plans before and after.
The teacher-education frame does not change. *Since:* 2026-10-17.

*Bounded, 2026-11-06:* UiA’s “Emneansvarlig:” block runs over the name
lines to the next “Label:” line; on pages with no such line after it
(HEL611 2020-2021, ST-301 2025) it took the whole plan, which kept only
the title and facts box, and on IS-113 2021-2022 it took the table of
contents up to the first outcome lead-in (“Etter fullført emne vil
studentene kunne:”). The table of contents (“Innholdsfortegnelse”) now
ends the block too. *Why:* the sections audit of 2026-11-05.
*Consequence:* of UiA’s 10,386 pages, 5 change `course_plan` (3 regain
the plan, 2 the programme lines), and their plan ids change; no name is
left (checked on all UiA pages). The sections, cut from the raw text, do
not change.

**Dates of government documents are kept.** A date or year rule does not
fire when a government document is named up to 80 characters before it
on the same line: laws and regulations, white papers and propositions
(“Meld. St. 21 (2016–2017)”, “Prop. 57 L (2022–2023)”), NOUs, curricula
and framework plans, national guidelines, conventions, and what the
Storting, ministries and directorates publish (“Ny opplæringslov fra
01.08.24”, “fastsatt av Kunnskapsdepartementet 7. juni 2016”), and from
2026-11-05 the Director of Public Prosecutions (“Riksadvokaten utga
høsten 2023 retningslinjer …”, PHS; 1 plan). *Why:* these dates say
which document is cited; they are content, not administration (decided
2026-10-08). *Rejected:* removing session years with the other
academic-year ranges, which turned “Meld. St. 21 (2016–2017)” into
“Meld. St. 21” (2026-09). *Consequence:* 185 plans keep such dates; an
access date next to a government link also stays (“\[Lesedato: …\]”
after a udir.no address). At the same time administrative dates in more
forms go: em-dash year ranges (“Studieår: 2019 — 2020”, NLA), UiS
version stamps, approval and update dates in words (“godkjent i
studieutvalget 14. november 2016”) or with a two-digit year (“Godkjent
22.03.23”), and semester codes (“H23”, “H2025-V2026”): 1,683 plans lose
one; 21 plans that differed only by such a date merge with another.
*Since:* 2026-10-08. The 80 characters are counted from the start of the
date, not its end, so “nasjonale retningslinjer … av 1. september 2016,
revidert 17. oktober 2018” keeps its revision date and “høsten” over a
line break stays; faculty regulations count as such documents
(“utfyllende regler … av 01.08.2015”). Dates in references stay too: a
dd.mm.yyyy date after a comma, which in these pages is always a
reading-list entry (“Razsviet, 4.11.1923”, “SSB, 07.06.2023,”), and ISO
dates (“2001-02-01”, read as the academic year “2001-02” before). *Why:*
a reference’s date identifies the work cited (audit rubric, 2026-10-11).
*Consequence:* 138 plans change text (usn 54, oslomet 39, uis 31, uit 9,
ntnu 5); none merge or split. *Since:* 2026-10-12.

**OsloMet’s “;” glue is a space.** In 2021–2022 OsloMet’s pages put a
“;” where a space or line break belongs (“En;viktig del;av”, “1;000
ord”); a “;” not followed by a space becomes a space (7,254 on 231
pages, none in other years), and a real semicolon, followed by a space,
stays. *Why:* the glue is page rendering, not text; it made the 2022
pages separate plans. *Consequence:* 57 OsloMet plans merge with the
same plan of a neighbouring year (625 → 568). At the same time HVL’s
Nynorsk “Emnet vert ikkje tilbydd 2025/2026.” goes like the Bokmål
notice (4 plans merge), USN’s Leganto type labels go before quoted and
lowercase titles too, and a second approval date on a stamp line goes
(“… og på fullmakt av leder i utdanningsutvalget 4. mars 2019”). 13,979
plans. *Since:* 2026-10-12.

**A removal takes the space and separators that joined it.** A removed
date, season or e-mail takes the space before it, a season with year
also the dash, comma or colon before it and a list after it (“15 stp,
høst 2019 og vår 2020” → “15 stp”), and a date or clock-time range goes
as one unit (“Dato: 27.05.2024 –31.05.2024”). *Why:* “Faget går .”,
“(Kull )” and “Dato: –” are artifacts of the removal, not text.
*Consequence:* no content changes, but the dedup hash keeps punctuation
and spacing, so 2,480 plans get a new id and 12 that differed only by
such leftovers merge (13,967 plans). *Since:* 2026-10-12.

**Approval and change-log dates with only month and year go; cohort
years stay.** USN’s approval stamps with a month and year lose the date
like those with a full date (“Godkjent desember 2017.” → “Godkjent”,
“Emneplan godkjent mars 2022.”), and a change-log entry at the start of
a line loses its date with the colon or dash after it (“November 2020:
Endret karakterskala.” → “Endret karakterskala.”; “27.08.2020: Endring i
…” lost its date before but kept the “:”). Cohort and plan-version years
stay: “(kull 2010-2012)”, “fra og med kull 2013”, “studieplan som
gjelder fra og med 2013” (210 plans, 339 offerings; UiT 140 plans, USN
28, HVL 20, HiØF 14, UiS 6, Nord 2). *Why:* the stamp and change-log
dates say when the record was edited, not what the course is; a cohort
year says which version of the programme the course belongs to, which is
plan text, and the offering’s own year is in the metadata (decided
2026-10-14 on the anonymization audit of 2026-10-11). *Rejected:*
removing cohort years with the administrative years, which would lose
which cohorts a course is for; removing every month and year, which
would cut publication months from references (“June 2011”, “utkommer
januar 2022”). A line-initial month and year goes only for years from
2000, so a timeline entry (“April 1940: …”) stays. *Consequence:* 45
plans change text (USN 37, HiØF 7, UiT 1), all in these lines; none
merge or split (13,973 plans). In the sections a dated change-log entry
goes as a whole line, since by the spec the change log is plan text but
not section text: 7 HiØF assessment and coursework sections lose a line
such as “Eksamensform er endret etter vurdering av programansvarlig og
studiedirektøren.”; an undated notice of a changed exam form stays
(“MERK: Skriftlig skoleeksamen endres til hjemmeeksamen.”). *Since:*
2026-10-14.

**NTNU: the exam tab is plan text; the assessment section holds one exam
session of it.** The page’s exam tab is FS’s exam registration:
“Vurderingsordning: …”, “Karakter: …”, then per exam session (“Ordinær
eksamen - Høst 2022”, “Utsatt eksamen - Vår 2023”) the exam parts with
weight, grading, duration, permitted aids, exam system, dates, times and
rooms. `course_plan` keeps the tab without the dates, times, rooms,
comments (“Individuelt tidspunkt kommer senere”) and the link. The
assessment section and the plan id keep the parts of one session, the
first ordinary one, without the session headings, the exam system and an
exam part’s “(1)” that points to a comment: the sessions repeat the
parts, and which sessions a semester lists (a resit or not) does not
change the plan. `course_plan` keeps “Ansvarlig enhet” with the
department; the contact names go, the timetable tab (from 2025) is not
read, and the plan id leaves the unit out. *Why:* by the spec the tab is
plan text, and its form, parts, weights, duration and aids are the
assessment design; for 1,068 NTNU plans it is the only assessment text.
A change in the design (a five-day home exam that became three days) is
a new plan. *Rejected:* leaving the tab out of `course_plan` and the
sections (2026-10-12: it looked like coded exam data, but it is page
text); keeping only “Vurderingsordning” and “Karakter” (2026-10-01,
2026-10-08: the parts and weights are in the sessions); leaving the
whole tab out of the plan id (an exam form changed only in the tab, as
in the COVID years, would not make a new plan); hashing the unit, which
split plans only because a department was renamed. *Consequence:* 2,009
of 2,015 NTNU plans have an assessment section (941 of 1,988 before):
941 add the tab to their own “Mer om vurdering” (median 449 → 597
characters) and 1,068 have only the tab (median 100). The 20 pages that
were shells for want of a section (master’s thesis courses `*3950`,
discontinued courses) are plans again (70 offerings). 7 plans split
where the design changed between years (duration, aids, an exam part):
13,967 → 13,994 plans. 1,908 of 2,015 NTNU plans name their unit. Other
institutions’ plans and sections do not change. *Since:* 2026-10-08
(unit); exam tab 2026-10-13, after it was left out from 2026-10-12.

**The rules that cut `course_plan` remove only personal data and
boilerplate.** On 2026-10-13 each such rule was checked against the spec
on the text it removes: `exclude`, `post_fn`, the `.anon_*` cuts to the
end of the page or of a block, and what `.read_doc()` drops (`<label>`,
`<select>`, scripts). They remove contact blocks, cards and staff lists
(names, titles, e-mails), approval signatures, year and semester
pickers, version stamps (“Gjeldende emnebeskrivelse (sist oppdatert
…)”), link labels (“Kopier lenke”), UiO’s site-wide list of exam links,
MF’s library notice, the semester timetable at the end of UiT’s
2008-2011 plans (first lectures, rooms, weeks, teachers, now and then a
line on the semester’s teaching such as “Det gis kun individuell
veiledning”) and MF’s exam schedule (“Eksamensdatoer”: dates, deadlines
and the exam forms the plan’s assessment text already gives). One rule
took plan text: UiT’s cut from the contact block to the end of the page
also took the responsible unit, which now stays (“Ansvarlig enhet” and
the unit, at the end of the text and in no section); the plan id leaves
it out, as for NTNU. Rules that no longer fire (UiS’s “Kontakt” cut,
UiB’s “Kontakt” and “Studierettleiar” lines) stay as a guard.
*Consequence:* 2,281 UiT plans gain their unit; no plan id or section
changes. Text outside each page’s `selector` is a known deviation of the
spec (title and facts sidebars at several institutions). *Since:*
2026-10-13.

**The title and facts box are in `course_plan`, but not in the plan
id.** At HVL, NIH, UiB, UiO and UiT the page’s title, course code and
facts box (credits, campus, semesters, language, level, programmes, the
responsible unit) sat outside the part of the page that was read; at
Nord its facts sidebar did. They are read now, without the names, exam
schedules, links and pickers next to them (HVL’s course coordinators and
exam dates, NIH’s course coordinator, UiB’s sidebar with contact e-mail
and exam schedule, UiO’s links to the semester pages, UiT’s apply button
with the application period, Nord’s staff and semester picker). Where
the configuration names the title and facts box (`facts`: HVL, MF, NIH,
Nord, UiB, UiO, UiS, UiT) they are in no section, and the plan id, the
shell rule and the sections’ text fallback read the plan text without
them. “Ansvarlig avdeling” (NIH, UiA, HiOF) and “Ansvarlig fakultet”
(Nord) with the unit are left out of the plan id too. *Why:* by the spec
the title and facts box are plan text. Hashed, they split plans whose
text is the same from year to year: with them in the id, 158 plans split
(HVL 41, Nord 29, UiT 87, UiB 1; 126 more plans in all), on a campus
that is added or dropped, a programme list, a course-code variant in the
title (MGBKR101 and MGUKR101, LER-1234 and LER-1234F) or a “Nivå” line
shown in some years. In the text fallback a title read as a heading
(“Tysk språk og litteraturvitskap …” as a reading list). *Rejected:*
hashing the facts box; rules for each field that varies (campus,
programmes, code), which would have to be found institution by
institution. *Consequence:* 4,742 plans at HVL, NIH, UiB, UiO and UiT
gain their title and facts with the same id; Nord’s 1,365 plans gain the
sidebar’s facts and, with the title out of the id, a new id; MF’s 26 and
180 UiS plans get a new id as their facts box leaves it, and HiOF’s 820
and UiA’s 681 as the unit does. No plans merge or split (13,994), and no
section changes. UiB’s unit, an unlabelled link in the sidebar, is not
read; every UiB offering has its unit from DBH (`department_name`). The
other institutions followed the same day (next entry). *Since:*
2026-10-13.

**The title and facts box leave the plan id at every institution.** The
configuration names them at HiOF, INN, NMBU, NTNU, OsloMet, UiA and
Volda (Volda’s one-line fields, its student numbers at the foot of the
page included) and in NLA’s JSON (the title and the table of code,
semester, place, year, language and credits). In pages read as text they
are the lines before the plan: USN’s lines before the table of contents,
the metadata block of UiS’s PDF plans (which the section reader already
skipped) and that of Steiner’s PDF plans. As before they stay in
`course_plan` and are in no section. UiA’s breadcrumbs, which repeated
the title, and its facts box’s links (“Timeplan”, “Pensumliste
(Leganto)”) and OsloMet’s portlet name (“EPN-V2”) leave `course_plan`,
as page chrome; so do, since 2026-10-29, the year picker
(“Emnehistorikk”) and the links to the reading list and timetable
(“Pensum”, “Timeplan”, each followed by its semesters) in OsloMet’s
facts row, which the date rules had left as bare labels on almost every
OsloMet page. The sections’ text fallback, tried when the html reader
finds fewer than three sections, now stands only if it finds a section
that no heading on the page names. Without the title in front, it read
the “Om emnet” tab of five terse NTNU plans as course content (their
admission, subject areas and unit), and it had read a credit-overlap
note as course content at three UiT pages. *Why:* the user’s aim
(2026-10-13) is that plans with the same text group together across
years, whatever their ids; a title, level, campus or credits line that
changes alone should not make a new plan. *Rejected:* keeping the facts
box in the id where a field such as credits or language changes; of the
158 plans the facts box split at the first eight institutions, none
changed credits. *Consequence:* 130 plans merge into others and none
split (13,994 to 13,861 with the three UiT shells): UiA 62 (a “Varighet:
½ år” line shown from 2024), NTNU 41 (level, language, place), UiS 11
(PDF headers), Volda 7 (level, student numbers), OsloMet 7 (programme
names, link labels), INN 1 (a renamed title) and USN 1. None changed
credits; two changed the language of instruction (NTNU POL3006 from
“Engelsk og norsk” to “Norsk”, TEGN1001 adds English). 12,128 offerings
get a new plan id. 25 more plan ids are now shared by two course codes
with the same text (OsloMet 20, NLA 4, NTNU 1; HVL 20 and UiT 83
before); plans are keyed by id, institution and course code. Sections
change only at USN, where the header (code, credits, language) had
opened 10 learning outcomes sections, and at the three UiT pages, which
become shells (4 offerings). *Since:* 2026-10-13.

**Stock text, lists and leftover labels no longer split plans.**
Comparing consecutive plans of one course (10,369 changes, 923 of them
by three distinct words or fewer) showed text that changes with the year
or the fetch while the plan stays the same. Some of it is boilerplate
and leaves `course_plan` and the sections: NTNU’s banners (“Nytt fra
studieåret 2025/2026”, “Undervises ikke studieåret …”, “Det tilbys ikke
lenger undervisning i emnet.”), UiT’s exam-table labels “Innlevering:”,
“Utlevering:” and “Dato:” (their dates were already cut, and a semester
without a date had no label), UiB’s notice of when the reading list is
published (“Litteraturlista vil vere klar innan 01.06. for
haustsemesteret …”, a publication date), and OsloMet’s runs of
semicolons before a space (the 2021-2022 rendering artifact, as single
ones before). The rest is plan text in no section; it stays in
`course_plan` and joins the facts box, out of the plan id and the shell
rule: NTNU’s admission programme list (“Spesielle vilkår”),
credit-reduction box and subject areas (“Fagområder”); UiA’s student
evaluation text and its admission flags (“Tilbys som enkeltemne”,
“Tilgang for privatister”); Volda’s evaluation and examiner-arrangement
sentences and its programme list; Nord’s “Type emne” (Valgbart,
Obligatorisk), shown in some years. *Why:* the user’s aim (2026-10-13)
is that plans with the same text group together. NTNU’s spring and
autumn offerings of a year read the same page (`/{CODE}/{YEAR}`),
fetched at different times, and between the fetches NTNU reworded the
stock credit-overlap note (“Dette emne har faglig overlapp …” to “Dette
emnet har …”), changed programme lists and added banners: 555 of its
1,801 pages gave two plans, now none. UiA’s evaluation text has four
wordings of one stock paragraph, and Volda’s examiner sentence cites a
renumbered regulation (§ 5-11, then § 9-4, then chapter 9). *Rejected:*
grouping near-identical plans by a threshold, or hashing only the
sections (the user chose exact plan ids with noise removed, 2026-10-13);
removing only the credit-overlap sentence and keeping the table (it
lists other courses, not this one’s plan). *Consequence:* 840 plans
merge into others and none split (13,861 to 13,021): NTNU 643, UiA 61,
Nord 55, UiT 33, Volda 28, OsloMet 10, UiB 10. No offering gains or
loses a plan. 48 UiB plans lose a reading list section that held only
the publication notice; UiT’s assessment sections lose the labels.
*Since:* 2026-10-13.

**UiT’s link to the university’s exam page leaves `course_plan`:** the
paragraph “Alt du trenger å vite om før, under og etter eksamen,
oppmelding, fravær klage og vitnemål: UiTs samleside om eksamen” and, on
courses being discontinued, “Her finner du mer informasjon om eksamen i
nedlagte emner”, both a link to uit.no/eksamen. A paragraph with plan
text and such a link keeps both. *Why:* by the spec link labels are
boilerplate. The first stood in no section but put “fravær” into the
`course_plan` of 683 plans; the second was in 16 assessment sections.
*Rejected:* removing the line only from the sections, as before (it
stayed in `course_plan`). *Consequence:* 693 UiT plans get a new id (880
offerings), one for one: none merge or split. Their sections keep their
text, except the label in the 16 assessment sections and a blank line
where the label stood in 652 others. *Since:* 2026-10-15. The English
pages’ label, “Everything you need to know about before, during, and
after the exam; registration, absence, appeals, and diplomas: UiT Exams
homepage” (a link to en.uit.no/exams), goes the same way, and their
“Language of instruction and examination” and “Re-sit examination”
blocks leave the sections like the Norwegian “Undervisnings- og
eksamensspråk” and “Kontinuasjonseksamen” (exam logistics and facts, not
plan text; from 2026-11-16 the field’s exam language is in assessment,
see “UiT: the language field” below). *Why:* found by the pilot sections
re-audit of 2026-10-22: the language field ended teaching methods and
the re-sit rules stood in assessment on English pages (2,419, 2,192 and
2,228 UiT pages with the field, the block and the label). *Consequence:*
in a sample of 2 named and 176 sampled UiT pages (`preview_change()`),
15 plans lose the label and get a new id; teaching methods loses the
language field on 23, assessment the re-sit block on 15; INN’s pages
with the same field and NTNU are unchanged. *Since:* 2026-10-29.

**MF and UiS: the title and the facts box are plan text.** `course_plan`
keeps MF’s title and course code and its facts box (“Emneinfo”: code,
credits, language, programmes) and UiS’s facts box (“Fakta”: code,
credits, semesters, language), without their buttons and links (“Vis
flere”, “Timeplan”, “Kontakt studieveileder”, “Søk etter
pensumlitteratur i Leganto”); they are in no section. *Why:* by the spec
the facts box is plan text; INN’s, NTNU’s and UiA’s facts were already
in `course_plan`. MF’s pages of April 2026 name their parts differently
(`template-study-program__*`, later `template-study-subject__*`), so the
facts box and its buttons of those pages were already in `course_plan`
and opened the course content section of every MF plan, while the later
pages had no facts box. *Consequence:* all 26 MF plans and the 180 UiS
plans read from a web page get a new id (644 UiS offerings); none merge
or split, since the semester fields hold only season words, which the
plan id leaves out. MF’s course content sections lose the facts box
(median 967 → 819 characters). *Since:* 2026-10-13.

**A season that is a fact of the course stays in `course_plan`.** The
semester a course is taught or assessed in is plan text: the facts box’s
“Undervisningssemester: Høst”, “Vurderingssemester: Vår”, “Semester:
Høst og vår” (MF), UiO’s “Undervisning” and “Eksamen” fields, NLA’s
“Oppstart høst, undervisning over to semestere”, UiB’s “Haustsemesteret,
7. semester i lektorutdanningsprogrammet”, and the season of an exam
part (Volda’s “Nasjonal deleksamen haustsemesteret”, NTNU’s exam tab).
Until now a season right after a semester label left `course_plan` and
the sections as if it were a semester label (“Høst 2024”); a season with
its year, a semester code (“H23”) and an administrative academic year
still go. The plan id and the sections still leave the season out
(`.drop_semester_values()`): by the spec the semester fields of a facts
box or an exam tab change with the year while the plan stays the same,
and in a section the season says when, which is logistics. HVL’s notice
that a course is not offered goes whole also in English (“The module is
not offered in the academic year 2024/2025.”) and in the semester field
(“Emnet har ikke undervisning våren 2025.”), as the Norwegian notice
did: with only its year removed it said that the course is never taught.
*Why:* the anonymization audit of 2026-10-17 found that HVL’s semester
field was emptied in Norwegian (“Undervisningssemester: Høst” →
“Undervisningssemester:”, 1,658 plans) but kept in English (“Semester of
instruction: Autumn”, 55), and the same at NLA (“Oppstart høst,” against
“Start in the autumn,”), since the rule knew only Norwegian labels; the
user decided (2026-10-19) that a season or year that is a fact of the
course is plan text, as the spec says, and that only administrative
labels go. *Rejected:* adding the English labels to the rule, which
would have emptied the field in every language and hidden the teaching
semester from the text; keeping the season in the sections too (the
assessment semester is logistics by the spec). *Consequence:* 4,248 of
15,647 plans keep their seasons (HVL 1,688, NLA 956, UiA 712, UiB 609,
NIH 95, UiS 67, NTNU 45, UiO 45, MF 25, Volda 2, Nord 2, OsloMet 1, UiT
1); in the teacher-education frame 3,963 of 14,744. No plan id changes,
none merge or split, and no section changes. The two HVL notices are in
one plan each (PHD911 and BØA3100, 2025, outside the teacher-education
frame); PHD911 gets a new id and its course content loses the notice.
*Since:* 2026-10-19.

**An academic year that sets a condition stays.** An academic year goes
as an administrative date (“Studieår: 2019 — 2020”, “Emneplan for
studieåret 2024/2025”), but not when it is a condition of the course:
the year a course was taken in (“IKF132 …, gjennomført studieåret
2019-2020”, NLA’s credit overlap; “ikke fullførte emnet i løpet av
studieåret 2013/2014”, NTNU), a year and the ones after it (“når eksamen
i P301 er avlagt studieåret 2013-2014 eller senere”) and an exception
for one year (“Exception for academic year 2020-2021: Spring.”). *Why:*
without the year the sentence said something else (“gjennomført
studieåret.”, “Exception for academic year: Spring.”, a permanent
exception); found by the anonymization audit of 2026-10-17, and the user
decided (2026-10-19) that a year that sets a condition is plan text.
*Rejected:* removing the clause or sentence whole, which would lose the
credit-overlap rule; guarding conditions written with a season and a
year too (“studenter tatt opp på studieplanen som gjelder fra og med
høsten 2013”, UiT): they have the form of administrative dates
(“Gjeldende fra høstsemesteret 2013”, “Fra høst 2019: Endring i
hjelpemidler”) and would need a guard per wording, so they are a known
deviation of the spec (24 plans, UiT 22). *Consequence:* 5 plans keep a
year (NLA TAM301 twice, IKS104 and P320; NTNU PPU4000), and their 6
offerings get a new plan id, one for one: none merge or split. In the
teacher-education frame only PPU4000 (2014 and 2015), whose teaching
methods section keeps the year too. *Since:* 2026-10-19.

**A year range in running text stays; clock times go in more forms.** A
range of two consecutive years went as an academic year wherever it
stood; now one with a small-letter word after it stays (“the 2008-2009
financial crisis”, NHH; “Innføring i skatterett 2021-2022 studiebok”,
“The years until 1990/91 were”), unless an academic-year word or a
preposition stands before it (“For studieåret 2019/20 er summen”, “Fra
2026/2027 blir”) or “academic year” follows. Clock times went only as
HH:MM; now also after “kl.”/“klokka” with minutes (“kl. 09.00”,
“kl.1500”, “kl 9.45-11.30”), with am/pm (“3-6pm”, “2–6 p.m.”) and dotted
on the quarter hour after an English preposition (“at 12.00”), each with
the preposition before it, a time zone after it and a comma left
dangling (“fra mandag kl 12.00 til fredag kl 12.00” → “fra mandag til
fredag”; “held between 09:00 at the first day … and 14:00 on the third
day” → “held between the first day … and the third day”). *Why:* the
spec has years in the content and titles in, clock times out; found by
the NHH anonymization audit of 2026-11-02. *Rejected:* requiring an
administrative word before every range (would keep “Pensum 2023-2024”
style stamps written without one); dotted times without “kl.” or an
English preposition (“09.00-15.00” is also a date range “01.06-15.06”);
removing day-month dates without a year (“Aug 23rd”, “due date: Feb
1st”): Norwegian ones (“torsdag 9. mai”, “21.september”) are kept too,
and both read as content as often as admin, so they stay, a known gap.
*Consequence:* 593 published plans lose a clock time (UiT 214, USN 106,
HiØ 97, NTNU 59, Nord 40); 39 pages keep a year range (HiØ 22, UiB 6,
USN 6, UiT 3, NHH 2). *Since:* 2026-11-02.

**A dotted time range after a weekday goes; “fagkoordinator” is a staff
role.** “Veiledende undervisningstid: Tirsdager 9.30 – 16.30” →
“Veiledende undervisningstid: Tirsdager” (also “Mandag 10.15-12.00”,
“Tuesday 12.15-14.00”); the weekday stays. “Fagkoordinator i emnet:
<name>” loses the name like the other staff roles. *Why:* the NMH
anonymization pilot audit of 2026-11-14 found both; the weekday makes a
dotted range a clock time, which the rule of 2026-11-02 left alone
without “kl.” or an English preposition. *Rejected:* every dotted range
(a date range “01.06-15.06” reads the same). *Consequence:* 29 plans of
the build of 2026-11-12 lose a time range (all checked as clock times; a
second range after “og” stays, a known gap). *Since:* 2026-11-14.

**Cohort and programme-version years go.** A facts-box label with only a
year on the next line loses both: NMH’s cohort (“Startkull”) and FHS’s
study year (“Studieår”). At KHiO the year of the programme version after
each programme in “Inngår i studieprogram” goes (“Bachelorstudium i
billedkunst (2022)” → “Bachelorstudium i billedkunst”); the programme
stays. *Why:* they are administrative years, about the record and not
the course; the user decided on 2026-11-14 after the KHiO anonymization
pilot audit of 2026-11-02 and the NMH audit of 2026-11-14 found them.
*Rejected:* a rule for every year on its own line or in brackets after a
name (would take content years: “Verket (1913)”); keeping the label
without its year (an empty facts-box field). Each rule is tied to its
label and its institution. *Consequence:* in the build of 2026-11-15
every published plan of the three loses the year: FHS 839, KHiO 347, NMH
71; the sections are unchanged, and plans neither merge nor split (the
plan id already ignored years). *Since:* 2026-11-15.

**Lecturers in a lecture schedule go.** A name in brackets after a
session’s topic loses its brackets and the name: in a session’s line
after a weekday, a week number or a day/month date (“Onsdag 14.1:
Nasjonalstatar og demokrati (<name>)”, “2/3 Skiftematerialet som kjelde
(<name>).”, “Tuesday 13.01.09 12.15-14.00is Sami history? (<name>)”,
also flattened before the next “Tuesday”), and in a list of topics whose
lines end with a name (“1. Etikk og verdistyring (<name>)”) when a name
carries a title (“(prof. <name>)”), one of two or more names recurs, or
the lines open with a course part’s code (“- TIØ5 Optimering av
transport (<name>).”). “Foreleser” and “faglig ansvarlig” are staff
roles, so “Foreleser: <name>” loses the name like “Emneansvarlig” (also
with no space after the colon). *Why:* UiT history plans of 2009 kept
their lecturers (found by a scan of the build of 2026-11-12 for weekday
times); a scan of all published plans found the same layouts at HiØ,
NTNU and USN. *Rejected:* every name in brackets at a line’s end (works,
terms and places look the same: “Hamlet (Penguin Classics)”, “FEM
(Finite Element Method)”, “Førde (Campus Sogndal)”); a list of two
different names without title or code is left alone, a known gap (2 NTNU
and 2 UiT plans, e.g. two invited lecturers). *Consequence:* applied to
the published plans of the build of 2026-11-15, 65 plans change (NTNU
36, UiT 21, HiØ 5, USN 3), all checked: the names go, the topics stay;
`preview_change()` on their raw pages changes the same 65 plans and 65
of their sections (reading list 25, course content 38, teaching methods
2). *Since:* 2026-11-15.

**The semester a course starts from stays.** “Emnet byrjar å gå frå
våren 2024” (UiB; also “begynner å gå fra”, “starter fra”) keeps its
season and year: it says when the course was first offered, a fact of
the course, where the date rules left “Emnet byrjar å gå frå.” *Why:*
found by the pilot anonymization re-audit of 2026-10-22; the user
decided on 2026-10-28 that the start semester is plan text. *Rejected:*
removing the sentence, which loses when the course began. *Consequence:*
2 UiB texts keep the semester. The same change (2026-10-29) removes more
administrative dates the audit found, and the fragments earlier removals
left: NIH’s “Pensumliste for.” (205 texts), UiB’s reading-list
publication dates and dated room schedules, UiT’s session dates
(“Samling 1: Markedsstrategi - 28-30. nov. 2007”), USN’s approval dates
typed with a double dot or a space; USN’s Leganto rule no longer cuts
“Journalføring” to “føring”. 271 of 32,865 distinct texts change. NTNU’s
link label “Faglærers emneside” goes with the heading “Andre sider om
emnet” above it (160 pages), and “Emnet gis annethvert år, neste gang
høsten 2018.” loses the clause whole, not only its date (26 pages).
Later that day: Volda’s session schedules lose the year after the week
numbers and keep the weeks (“Samling 4: veke 3 (2023)”, “Uke 44 og uke 4
(2017)”), OsloMet’s establishment dates go like its approval dates while
the line stays, as its other change-log lines do (“Etablert av dekanen
3. juli 2013”), and a date with a two-digit year that is not zero-padded
goes when it stands alone in a table cell (“1.8.25” in INN’s
credit-overlap table), not in prose (“Fra 1.1.16 ble rekvireringsrett …
utvidet”): 58 distinct texts change (Volda 38, OsloMet 14, INN 6), each
only by those dates and years. A year range after a word and a hyphen is
part of a link or a code and stays (“m5glu-fagplan-engelsk-2018-2019”,
“Coloplast-Dressings-Testing-2003-2004.pdf”, “PSY-2553/2554”), where the
academic-year rule had cut it; and the label “Assessment Sprign 2026:”
(a typo, Nord) loses its semester as “Spring 2026:” does: 84 distinct
texts change (OsloMet 69, HiØ 8, UiS 4, UiT 2, Nord 1), each only in
that link, code or label. *Since:* 2026-10-29.

**USN’s approval block goes whole.** The heading “Godkjent emneplan”
(“Approved course plan”) and the stamp lines under it, up to a blank
line or the next heading, leave `course_plan`: dates, approvers’ names
and roles, initials (“LHA”), and notes on the approval. Until then a
rule per stamp layout removed the name and kept the rest (“Approved by,
Dean, 30.01.2017”), and layouts no rule knew kept the name (“24.11.21
<name>, Instituttleder, Institutt for …”, a name alone on a line).
*Why:* the all-courses harvest of 2026-10-28 brought USN pages of the
health and social sciences whose blocks named their approvers in new
layouts; the survey of all 3,132 USN blocks found only approval content
in them, and the spec has approval stamps out. *Rejected:* one more rule
per layout, which the next layout escapes. *Consequence:* 1,345 of 4,272
USN texts change; about 20 staff names no longer appear in the
all-courses data; plans that differed only in their stamps are one plan
now (teacher-ed frame: USN 1,181 → 1,177 unique plans). The releases of
2026-10-15 and 2026-10-16 (retired on 2026-11-04) held none of these
names. *Since:* 2026-10-29.

**The privacy check looks for approvers, and USN’s stamps outside the
block lose their names.** `privacy_check` also looks for approvers’
names in layouts the anonymizer has no rule for: a name followed by a
leader’s or coordinator’s role (“<name>, Instituttleder, …”, “<name>,
Programme Coordinator”) or by a unit on the next line; a name after
“godkjent av” or “visedekan”, directly, after a date or after a role
phrase ending in a comma; a name alone under an approval heading. Run on
USN text as anonymized before 2026-10-29, it flags 153 texts and over 35
approvers, where the old patterns flagged 2 texts; on the published data
it flagged 6 USN texts and no reading-list author. These six held stamps
outside the approval block (“Endring 2021 godkjent av visedekan for …,
<name>, oktober 2021”, “Endringer er godkjent av <name>”, “Emneplan
godkjent av <name> 27.03.2023”) and change-log entries signed with a
date, a name and a role (“15.12.15 <name>, studiekoordinator …/Endret
til nytt kull.”). Such a USN stamp line now loses the name and its date,
and “av” before a bare name (“Endringer er godkjent”); the role stays,
as in the other stamp rules. A signed change-log entry loses its date,
name and role, and the change stays (the spec has the change log in).
*Why:* the check missed about 20 names in the approval blocks of
2026-10-28; names are personal data. *Rejected:* a pattern for a bare
name before the reading list, which flags headings such as “Further
Reading” or “Se Leganto”. “Revidert av <name>” stays: reading lists
credit a book’s revisers so. *Consequence:* 10 of about 8,400 distinct
USN texts (pages and plan texts) change, in these lines only; none of
the six courses is in the teacher-ed frame or the releases of 2026-10-15
and 2026-10-16. *Since:* 2026-10-30.

**“Sensor” in a title is not a role.** A role word in a sentence takes
the names after it (“faglærer <name>”), and “sensor” is one of the
roles. A capitalised “Sensor” after a capitalised word, followed by a
space, is now the English word in a title and takes nothing: “Multi
Sensor Data Fusion - Using fuzzy logic and neural networks” (a USN
course in the DBH data) had lost “Data Fusion” as a name, and
`privacy_check`, which uses the same pattern, flagged the course name.
*Why:* the title is plan text and metadata, not a name. *Rejected:* the
same exception for every capitalised role after a capitalised word (“…
Koordinator Programme …”): in the raw text of the built partitions on
2026-11-04 this layout occurs 40 times on 40 pages (UiT 32, USN 8), and
every one names a person (“Academic Coordinator <name>”, “Vice Dean
<name>”, “Programme Coordinator <name>”, and UiT timetable cells
“Forelesning: <name>”); all 40 would have kept the name. Of 184,167 DBH
course and programme names, only this one title matched the pattern. A
sensor named in the raw text follows a lower-case role (“Ekstern sensor
er <name>”), which still loses the name. *Consequence:* no page text of
the built partitions changes; the one DBH course name keeps its title
and is no longer flagged. *Since:* 2026-11-04.

**Reference dates and links keep their numbers.** A link’s digits are
part of its address, not a date or a time: the date and clock rules skip
them (“…/Rapport_UDA_7.6.2011.pdf”, “…arkiv%20(01.12.2016).pdf”), and so
does a video’s running time in brackets after its link
(“https://www.youtube.com/… (16:00)”). A reference’s publication date in
brackets before its title or source stays, as one after a comma already
did (“Dann, Moshe (18.11.2014) Should Jews …”, “SSB (25.11.2016): …”),
and so does a consecutive-year range that ends a reference after a comma
or stands in brackets before a title (“i alderen 18-70 år, 2010-11”,
“Kotel.org. (2016-17) The Western Wall”), unless an academic-year word
stands before it or the line is a reading list’s or plan’s heading line.
A government document’s date on the line under its link stays
(“…/rammeplan(26.05.2017).”). The year a course is first taught stays,
like its start semester (“Første gang emnet undervises er studieåret
2025/26.”). HiØ’s reading-list update stamp loses only its sentence and
a change disclaimer right after it, not the plan text after them on the
same line. *Why:* the anonymization audit of 2026-11-08 found these
rules cut reading-list references, leaving “()” or broken file names,
and took plan text (“Primærlitteratur:”, “Totalt ca. 2100 sider”) that
shared HiØ’s stamp line. *Rejected:* keeping every bracketed date or
range (an offering year closing a line, “Årsstudium … (2021-2022)”, is
administrative); masking whole links (a government word in a link must
still guard a date). *Consequence:* in samples of raw pages (HEAD
against the change, 2026-11-10) every change keeps text and none removes
more: HiØ 32 of 100 plans (reference dates, plan text and some
reading-list notices from the stamp line), UiS 2 of 100, NLA 2 of 100,
NMBU 1 of 100, OsloMet 0 of 150; no name or administrative date returns.
*Since:* 2026-11-10.

**Session dates go after their label; deadlines with a year.** A
long-form date or day range after a session or deadline label goes, the
label stays: “Undervisningsperiode 23.-26. oktober 2023”, “1. samling:
5.-6. september 2022”, “Dato: 4.-6. desember”, “The dates for the course
are 15-16 September”, “oppstartsamling i oktober 2015”, “Påmeldingsfrist
13. september 2025.” → “Påmeldingsfrist”, “Litteratur vil være
tilgjengelig innen 1. juni 2020”. The date must be the label’s value
(after the label, a colon, “er”/“is” or on the next line) or, with a
year from 2000, stand up to 40 characters after it (“Oppstart med
digital undervisning 9. februar 2021”). A session’s dates go without a
year too; a deadline’s only with one. In the same change: English “Fall
2024” is a semester label like “Autumn 2024” (capitalised or after
“in/the/for/during”, not after a comma, full stop, bracket or issue
number, where it is a journal issue: “Review, No. 1, Fall 1999”); a
course title with “læreplanteori” or “Læreplanarbeid” loses its “(Vår
2024)”, since only the word “læreplan” and its inflections name a
curriculum whose dates stay; a revision stamp alone on its line
(“Revised May 2019”), an hour-only start of a clock range (“kl. 17 -
20.00”), a season glued to a university’s name (“Universityvåren 2019”,
HiØ) and INN’s compact “150925” in the credit-overlap table’s date
column go. *Why:* the spec puts deadlines, teaching start and session
dates out; the anonymization audit of 2026-11-08 found them where no
approval word stood before the date or the year was missing. *Rejected:*
removing yearless deadlines: they recur every year and do not date the
offering (“Søknadsfrist 1. juni for emner som tilbys i høstsemesteret”
in about 6,000 UiT plan texts, “Innleveringsfrist for masteroppgåva
er 1. februar og 15. mai”, “Innleveringsfrister: 1. juni og 15.
desember”, MF’s “innen trekkfristen 1. mai/1. november”), many sit in a
sentence that would be left broken, and they stay (user 2026-11-11: no
gain for the data either way, and a list of session dates per wording
costs code); a date with a year before 2000 after a label is content
(“Oppstart av krigen 9. april 1940”). *Consequence:* in the published
texts of the build of 2026-11-10 (186,891 course-plan texts) the session
rule matches in 133 texts and the deadline rule in 317 (of its 359
matches UiT 233, UiB and NTNU 36 each, Nord 24), “Fall” with a year in
95, the others in 5 to 11 each; in samples of raw pages (HEAD against
the change, 2026-11-11, `preview_change()` n = 50 per raw file) NIH 8
plans change, UiB 5, HiØ 5, UiO 1, NLA 1, INN 1, HVL and MF 0, and every
removal is a session or deadline date, a semester or a stamp. *Since:*
2026-11-11.

**English deadlines after “by”, weekly hours and staff clauses go.** A
deadline after “by” with a year, month or day first, goes with the “by”:
“Minimum 50 titles by January 14, 2026” → “Minimum 50 titles”; at AHO
the date closing an entry of a PhD course’s activity list goes after its
comma (“Presentation of Research Design (final presentation), May 7
2026”, and a session’s date without a year, “… one session of the AHO
Colloquium, 6 November.”). A range of bare hours before “hver”/“every”
and a weekday goes with its preposition (“Forelesning fra 9-12 hver
mandag” → “Forelesning hver mandag”). A staff clause closing a sentence
after “og” or a comma goes whole, not only its names (“… studenter fra
KHIO og foreleser og kursansvarlig er <name>.” → “… studenter fra
KHIO.”), and so does a sentence that is only such a clause
(“Emneansvarleg er <name>.”, UiB, where “Emneansvarlig er.” was left in
23 plans). Also: names in capitals after “Lærere:” (“Lærere: <NAME>, …”,
UiB), a part between the role and its colon (“Kursansvarlig - engelsk
del: <name>”, HiØ), UiB’s “Undervisning foregår i fellesskap med <name>”
(the names with “i fellesskap med”), a revision’s month and year (“sist
revidert i mars 2019”, HiØ), and a title and a name alone in brackets
anywhere in a line (“Anvendt bergmekanikk (professor <name>),
Industrimineraler (professor <name>)”, NTNU’s topic lists; “the course
coordinator (professor <name>)”, UiO), where before only a list of such
lines lost them. *Why:* the AHO anonymization re-audit of 2026-11-22
found the English dates and the clock range, and the stranded “…
kursansvarlig er.”; the rest were found in a corpus check on 2026-11-21,
the bracketed names (65 NTNU and 2 UiO plans) while checking the “by”
rule’s hits on 2026-11-23. These follow the rules of 2026-11-11 (session
dates go, deadlines with a year) in English forms those rules did not
read. *Rejected:* every English month-day date with a year (reference
and newspaper dates have the same form); a yearless “by” deadline
(“Submit by 15 October.”, “submitted by May 15th”), which recurs every
year and stays as after a deadline label; any line at AHO ending in a
date after a comma (a reference does too). *Consequence:* in the plans
of the 2026-11-23 build the “by” rule finds 26 plans at 7 institutions,
every hit a registration, submission or notification deadline (“Other
applicants apply by 1 December 2021 in Søknadsweb.” → “Other applicants
apply in Søknadsweb.”); the bracketed names 67 plans, the stranded role
sentence 23, UiB’s capitals 2 and “i fellesskap med” 3, HiØ’s 3, AHO’s
3. On 20 pages per raw partition of every institution
(`preview_change()`) 2 pages change, both intended (an AHO session date,
an OsloMet deadline). *Since:* 2026-11-23.

**Names with an apostrophe or a particle go like other names.** Every
rule that removes a name after a staff label, a role or a title (the
shared name pattern) takes a capital after an apostrophe inside a name
part (“O’<Name>”, “N’<Name>” with a typographic apostrophe) and up to
two lower-case particles between two capitalised parts, from a closed
list (van, von, de, da, di, der, den, la, le, du, dos, das, del, bin,
ibn, af, zu: “<Name> van der <Name>”, “<Name> de <Name>”); the lines
that list a name with its role or sign with one, UiB’s staff blocks, the
approver after “Godkjent av” and `privacy_check`‘s approver patterns use
the same list. *Why:* the English UiA pages, read like the Norwegian
ones from 2026-11-24, left such names after “Course Leader:” in 8 of 670
plans and NIH’s in 1; those lines now go by the institutions’ config,
but the anonymizer stopped at the apostrophe or the particle everywhere.
*Rejected:* any lower-case word between capitalised words (it would take
“Lærere og elever i skolen …” and titles); a particle at the start or
end of a name (only between two parts, so “de” and “du” in Norwegian
text stay); a rule per layout. *Consequence:* re-anonymizing the
published texts of the build of 2026-11-23 that hold such a name form
(3,017 plan texts, 2,983 sections) changes 21 plan texts and 5 sections,
each losing only a name and, where the whole line or heading goes, its
label: UiB 15 (one course leader with an apostrophe on 13 MOL200/MOL213
texts, a “Programansvarlig” and “Emneansvarlig” with a particle on 2),
NTNU 5 plans and 5 sections (a professor with a particle in brackets
after a topic), NMBU 1. Reading-list authors, titles and places with
particles or apostrophes (“Van de Walle”, “O’Reilly”, “Cerro de la
Máscara”) do not change. *Since:* 2026-11-24.

**Names before a unit, after “lecturers will be” and after “led by”
go.** Under a role heading a name line may end in a unit without a comma
(“Professor <name> van der <name> Senter for vitskapsteori (SVT)”), as
in UiB’s staff blocks; an English staff label may be followed by “will
be” like “is/are” (“The main lecturers will be <name>, <name> and <name>
from <unit>”); and “leia/leidd/ledet/ledes/ledd av” followed by up to
two words and names drops the names (“leia av kunstnarane <name> og
<name> frå KMD” → “leia av kunstnarane frå KMD”, “ledes av Dr. <name>”);
a title “Dr.” may now stand before the names after any staff label or
role. *Why:* three plans reported 2026-11-24 still published these names
(UiB, UiO). *Rejected:* any words between “av” and the names (a
preposition stops it: “ledes av lærere fra Høgskolen i …”); names after
an institution word (“ledet av Norsk Sykepleierforbund”, “Universitet”,
“Høgskole”, “Senter”, “Statens” stay); a profession word before a name
anywhere (“kunstnaren <name>”), which would take titles and references.
*Consequence:* re-anonymizing every page of the build of 2026-11-24 that
holds one of these wordings changes 40 pages (NTNU 21, UiB 9, UiT 7, UiO
2, NLA 1), each losing only names, or a staff line under its heading: no
plan text goes. A dangling “ledes av.” or “will be, <university>” stays
where the name stood, as after other roles. *Since:* 2026-11-24.

**Names after “taught by”, “innspel frå <profession>”, “<role>, Dr.” and
in “<role> (<name>, <place>)” go.** After a teaching word, “held/given/
taught/led/run/conducted by” drops the names that follow, with their
titles (“Lectures are held by Associate Professor <name>”, “Lecturers
will be held by Professor <name>, …”, “The course will be taught by
Prof. Dr. <name>, Professor of … at <university>”, “taught by PhD
student <name>”); “innspel/innspill frå/fra” with a profession word
drops one or two names (“innspel frå kunstnaren <name> og arkitekten
<name> frå BAS” → “innspel frå kunstnaren og arkitekten frå BAS”); a
role may be followed by a comma before a title (“veiledning fra
faglærer, Dr. <name>”); a role followed by a name in brackets drops the
brackets (“gjesteforeleser (<name>, Roskilde)”); and a name list may
close with “, and” (“<name>, <name>, and <name>”). The words stay, the
names go. *Why:* four wordings reported 2026-11-24 still published names
(UiB, NTNU, UiT). *Rejected:* “led/given by” without a teaching word
before it (“a movement led by …” names historical figures); a comma
after a role before any name (“Dean, <first names>” is an author in a
reference); a profession word before a name anywhere (“kunstnaren
<name>”), which would take titles and references; names after an
institution word (“given by Sør-Trøndelag University College”) or a
staff label (“given by Senior Lecturer <name>”, left to that label); a
title alone in brackets (“a Lecturer (Assistant Professor) in …”) stays;
and the whole line after “taught by”, which would take a talk’s title
(“given by <name> with the title: …”). *Consequence:* re-anonymizing
every published text of the build of 2026-11-24 that holds one of these
wordings (17,348 plan texts, 17,152 sections) changes 42 plan texts
(NTNU 19, UiT 9, UiO 7, USN 5, UiB 2) and 42 sections (NTNU 21, UiT 9,
UiO 7, USN 5), each losing only names: no plan text goes. A dangling
“taught by, Professor of …” stays where the name stood. One name after
an affiliation in a list stays (“held by <names>, University of
Aberdeen, UK, Associate professor <name>, UiT”, a known gap). *Since:*
2026-11-25.

**Scripture references are no clock times.** A book of the Bible (or a
sura) followed by chapter:verse is hidden from the date and clock rules,
as a link’s digits are: a Norwegian or English name or abbreviation with
a capital, with a number before it where it has one (“Genesis”, “1.
Mos”, “2 Kor”, “Matt.”, “Salme”, “Luke”, “Sure”), then a chapter:verse,
a range, and the list after it joined by “;”, “,” or “og”/“and”
(“Genesis (1:1-3:24; 11:27-12:9)”, “Lukas 1:31-56; … 7:17-23, 36-50;
10:25-37”). The clock rule removed a two-digit chapter with a verse of
00-59 as a time (“Genesis (1:1-3:24;-12:9)”, “Deuteronomy 17:14–20” →
“Deuteronomy,”); a one-digit chapter (“Sure 3:30”) already stayed. Clock
times go because the spec counts them as administrative (exam, hand-in
and teaching times that change each year, with dates and semester
labels), not as personal data; that stays. *Why:* the Fjellhaug
close-out anonymization audit of 2026-11-25 found reading lists and
course content that lost verse references; the anonymizer also cuts
`course_plan`, so it may remove only personal data and boilerplate.
*Rejected:* dropping the HH:MM rule (it removes real hand-in and exam
times); any number after a book’s name, which would keep the time after
a room (“Rom 101, 12:15-14:00”), so the first reference after the book
must have a colon; verse lists in the Norwegian comma form (“21,1-21”),
which the clock rule never read. *Consequence:* of the raw texts with
such a reference (31,240 distinct texts of the build of 2026-11-25), 12
offerings’ pages change (Fjellhaug 8, NLA 2, MF 1, UiT 1): 12
`course_plan` texts and 12 sections (reading list 8, course content 3,
learning outcomes 1) get their verses back, and nothing else changes;
their plans get a new plan id. A two-digit chapter of 10-23 with a verse
of 00-59 that follows only a chapter range without a colon (“Gen 1-11;
12:10-19”) still goes, a known gap. *Since:* 2026-11-26.

**Module and teacher labels of UiB’s art pages go with their names.**
The staff labels read more forms: the module label
“Modulansvarleg/-ansvarlig” as a role; the teacher labels “Lærer:”,
“Lærar:”, “Lærarar:”, “Undervisar:” and “Gjestelærere:” over a name list
like “Lærere:” (the whole line; in a flattened lecture schedule, “Lærer:
<name> 27/1 Det store spranget …”, UiT, only the label and the name, the
session stays); a name in capitals filling the line after a role and its
colon (“Emneansvarlig: <NAME>”); “Teachers”, “Module leader”,
“Lærer/Lærar”, “Undervisar” and “Undervisningspersonale” as headings
over name lines, a name line that ends in ” - <institution>“; a line
that is only a name and a title of rank with its field (”<name>,
professor in textile”, “<name>, førsteamanuensis - skulptur”); and the
titles “Professor II”, “Førsteaman.”/“Aman.” and “Professor, dr.” before
a name after any staff label. *Why:* UiB’s art, music and design (KMD)
pages kept their staff in the module text (a professor’s name in 15 UiB
plans), and since 2026-12-01 “Utfyllende semesteromtale” goes to course
content, so the names would reach the sections too. *Rejected:* “lærer”
as a role anywhere in a line (it is also the verb: “Studenten lærer …”);
a name in capitals without a colon or with other words on the line
(headings in capitals: “Focus area: PAINTING”); names in prose (“The
course series is led by the artists <name> and <name>”, “The primary
professors leading the workshop are <name> and <name>”): “led by the
artists” also names the artists a course is about, so these stay, a
known gap with UiB’s “Guest Professor <NAME> <Name>” and a course
committee listed by institution (“<name>/<name> (NTNU);”).
*Consequence:* re-anonymizing every published plan text of the build of
2026-11-30 where one of the new forms could apply (600 distinct texts)
changes 141: UiB 101, UiT 20, NTNU 16 (a topic followed by “(førsteaman.
<name>)”), AHO 2, HiMolde 2 (a PhD course’s guest lecturers, “<name>,
Professor of …, <university>”), each losing only staff names, their
labels and titles. In the build of 2026-12-02, two versions of a course
that differed only in these names became one plan at UiB (19,003 →
19,001 plans) and at UiT (38,526 → 38,524), in the all-courses frame
only. *Since:* 2026-12-01.

## Sections

**Seven canonical sections** are cut from each plan by its headings,
mapped through one heading table (`R/section_heading_map.R`): course
content (99 % of plans), learning outcomes (99 %), assessment (99 %),
teaching methods (95 %), coursework requirements (94 %), prerequisites
(54 %) and reading list (23 %), and an eighth that overlaps them,
practice (17 %; below). Where a section is missing, the coders use the
whole plan.

**The section is the finest unit the harvest delivers; exam parts and
coursework requirements are units of the coding.** The harvest cuts a
plan into sections and no finer: one row per plan and section. Splitting
the assessment text into exams was examined on 2026-10-08. Splitting at
blank lines matched the number of exams in the page’s own exam table for
1% of the plans with two or more exams at INN, 0% at Volda, 28% at NTNU
and 62% at UiT (2022 on), since a blank line separates an exam from its
grading scale as often as from the next exam; only about a third of the
assessment texts come with a table that lists the exams (INN, Volda, UiT
from 2022, NTNU, UiS), so rules would leave two thirds unsplit; and what
counts as one exam (weighted parts, components graded together, a
portfolio, an oral that adjusts a grade, a thesis and its defence,
alternative arrangements) is a coding definition. *Choice:* exam parts
and coursework requirements are units of the coding project
(TEPS_course_content_coding): a language model segments the assessment
and coursework sections into verbatim passages, one per exam part or
requirement, each checked as a substring of its section. The harvest’s
part is clean input: table rows as lines, no words glued at a line
break, NTNU’s exam parts kept. *Rejected:* rule-based splitting in the
harvest, and splitting at blank lines (above). Learning outcomes are one
section too. A check of the teacher-ed frame’s 16,755 learning-outcome
sections on 2026-11-26 (build of 2026-11-25) found 91% laid out as a
list under the labels of the qualifications framework (“Kunnskap”,
“Ferdigheter”, “Generell kompetanse”, which stay as lines of the section
since 2026-10-01), 7% as a list without them (NIH, most of UiO, a fifth
of NTNU and UiB), 1% as prose and 1% with one or two items, a median of
11-17 items per section by institution. On an HTML page a line is an
element of the page; on a PDF page it is a layout line (UiS: 17% of the
item lines continue the item above, Steiner 28%). Learning outcomes are
not split. *Since:* 2026-10-08 (exams and coursework); learning outcomes
checked 2026-11-26.

**Coursework requirements are kept apart from assessment:** arbeidskrav
and obligatory-activity paragraphs inside an assessment block are moved
to coursework requirements (since 2026-10-01).

**NTNU’s coursework block under the assessment goes to coursework
requirements.** NTNU lists the arbeidskrav in “Mer om vurdering”, under
a line of their own (“OBLIGATORISKE ARBEIDSKRAV”, “Obligatoriske
aktiviteter:”), while its coursework section often says only
“Obligatoriske arbeidskrav iht. emnebeskrivelsen”. The split that Nord
and UiT use is on for NTNU, and a gate heading now takes the lines under
it, and the paragraphs after it that are list items or still speak of a
gate, up to the next heading or the first line about the exam
(“Eksamen:”, “Vurderingsordning …:”, “Muntlig eksamen.”, “Evaluering”).
Any lead-in or label in the split also stops at such an exam label.
*Why:* by the spec arbeidskrav are coursework requirements also when the
page lists them under assessment; the sections audit of 2026-10-17 found
them in 876 of 2,299 NTNU assessment sections. *Rejected:* an NTNU-only
rule; taking the block to the end of the section or to the next blank
line (NTNU’s paragraphs often have none, and the exam description
followed); moving every sentence that mentions arbeidskrav (“Arbeidskrav
må være godkjent før eksamen” follows the rule as at Nord: a line that
starts with the gate moves). *Consequence:* 891 NTNU plans change (875
in the teacher-education frame): their requirements move from assessment
to coursework requirements, 7 assessment sections that held only
requirements go, and one plan gets a coursework section. NTNU assessment
sections that mention arbeidskrav fall from 876 to 146, those with a
bare “Obligatoriske arbeidskrav” line from 555 to 0; the median NTNU
assessment section falls from 403 to 267 characters and the coursework
section grows from 53 to 103. At Nord (10 plans) and UiT (16) a gate
heading now also takes the lines under it that the old rule left in
assessment (the pass/fail rule of an attendance requirement, “Studenten
er forpliktet til å … levere … vurderingsskjema”, a requirement after a
lead-in). `course_plan` and the plan ids do not change. *Since:*
2026-10-20. On 2026-10-30 the block also ends at a line that opens on
the thesis (“Masteroppgaven skrives normalt i monografiform …”, which
NTNU writes after the arbeidskrav rules with no paragraph break), which
had moved with the arbeidskrav in 3 plans; and a line under teaching
methods that states the assessment form (“Vurderingsform: …”,
“Eksamensform: …”, “Vurderingsinnhold: …”) moves to assessment, with the
exam labels right under it (“Karakter: …”), since by the spec assessment
holds the design whatever heading the page puts it under. *Rejected:*
ending the block at any sentence after a sentence (NTNU’s unbulleted
arbeidskrav items end in a full stop: the coursework text of 130 plans
changed, most of it going back to assessment); moving “Vurdering: …” and
“Eksamen: …” lines too (at HiVolda, Nord and UiS they also give topics,
exam dates and workload, “Eksamen: 6 timer”); reading course content too
(two Nord plans of 2021 put a bare “Vurderingsform:” label there over
facts and exam lines, so one line would move and the rest stay); moving
the arbeidskrav prose in NTNU’s teaching methods (“Det er lagt inn
obligatoriske arbeidskrav hvor …”), which describes the teaching and
whose requirements the coursework section already lists. The arbeidskrav
list lines there had already moved with the reading of teaching methods
on 2026-10-28. *Consequence:* 23 plans change. At NTNU 19
teaching-methods sections give their “Vurderingsform:” line to
assessment (master’s theses of 2007–2018, NORD3901 2025, SARB8002 and
PED1010 2007; the 7 of GEOG3901, which held only that line, go;
SARB8002’s line takes “Undervisningen kan foregå på engelsk.” along),
and 3 coursework sections give the thesis paragraph back to assessment
(MGLU5222-A 2022, MGLU5215-A 2025). At OsloMet FARMAPRA10 2023 gives its
two practice-assessment lines to assessment.

**Nord’s abbreviated, counted and English gate lines go to coursework
requirements; a line naming a gate and an exam part stays in assessment
as well.** Nord also writes the gates by their abbreviation alone (“AK:
Inntil tre arbeidskrav”, “OD: Obligatorisk deltakelse, min. 80%
oppmøte”, “• AK Arbeidskrav, godkjent / ikke godkjent”), with a number
word (“To arbeidskrav. Godkjent/Ikke godkjent.”) and in English
(“Coursework requirements:”); the split now takes these, and English
gate headings and exam labels (“Compulsory assignments”, “Exam:”,
“Further on evaluation”) at NTNU and UiT. A lead-in also stops at a part
that counts towards the grade (“represents 100/100 of the grade”,
“Vektes 40 %”). A gate line that also names an exam part (“Arbeidskrav
og hjemmeeksamen (3 dager)”) or counts towards the grade stays in
assessment and is copied to coursework requirements. *Why:* by the spec
arbeidskrav are coursework requirements; the pilot sections audit of
2026-10-17 found such lines left in 14 of the 37 Nord sample plans
without a coursework section, and one plan whose only assessment line
had gone to coursework. *Rejected:* moving the line that names both
wholly (the plan loses its assessment) or leaving it wholly (coursework
loses the requirement); reading teaching methods for gate lines (2 Nord
sections: MET2000 spring 2022’s “Arbeidskrav:” block and SYK5026 autumn
2025’s OD and AK paragraphs; as at NTNU, the split reads only
assessment). *Consequence:* 248 Nord plans change (233 in the
teacher-education frame), 150 get a coursework section (138), and one
regains its assessment section. Nord assessment sections that mention
arbeidskrav or obligatory participation fall from 298 to 130, the median
Nord assessment section from 407 to 382 characters. 21 NTNU plans and 17
UiT plans change (15 UiT plans get a coursework section). `course_plan`
and the plan ids do not change. *Since:* 2026-10-21.

**Assessment holds the exam aids, the exam language and the notices
about the assessment.** A heading for the permitted aids (“Hjelpemidler
til eksamen”, “Hjelpemiddel ved eksamen”, “Tillatte hjelpemidler”) or
the exam language (“Eksamensspråk”) opens assessment, and “Fravær fra
obligatorisk aktivitet” coursework requirements; the heading stays as a
line, since the text under it is often a bare value (“Ingen”, “Alle”,
“Norsk.”). With nothing under it, or only a dash or a pointer (“-”, “Se
fagplanen.”), it goes. Rules for the use of AI (“Å generere besvarelse
ved hjelp av ChatGPT … er å regne som fusk”), plagiarism checks and
COVID changes of the exam form (“MERK: Skriftlig skoleeksamen endres til
hjemmeeksamen.”, Nord’s and UiB’s notices under the temporary
regulations) stay, and so does an exam table’s header row (Volda, INN,
UiS) and NMBU’s exam-table line. Still removed: pointers to an AI page
with no rule of their own (“Informasjon om ChatGPT/kunstig intelligens
mm. finner du her.”, HVL’s “For informasjon om bruk av kunstig
intelligens (KI) se …”), link labels (“Mer om hjelpemidler”; since
2026-10-30 also Nord’s “Generell informasjon om hjelpemidler til eksamen
finner du her.”, with the aids heading when it is all there is under it,
and “Praktisk informasjon og retningslinjer for eksamen.” or “Les meir
om retningslinjer og praktisk informasjon om eksamen”: 254 Nord
assessment sections, 26 of them losing an aids heading that held only
the pointer), OsloMet’s stock resit sentence. In USN’s text, a line that
repeats an entry of the page’s table of contents is a heading, so an
unmapped one (“Annet”: evaluation, organisation) ends the section
instead of running into the one before. *Why:* by the spec
(`course_plan_spec.md`) aids and language are assessment design, and a
notice that says something about the assessment is assessment text,
stock or not; an aids value without its heading, or an exam table’s
values without the header, does not say what it is. *Rejected:* removing
every AI, plagiarism and COVID line from assessment and coursework
(2026-10-01 to 2026-10-13), which also removed exam tasks that use
ChatGPT (“Studentene skal lage et måltid ved hjelp av ChatGPT”) and the
exam forms that replaced written exams; dropping aids and language as
exam logistics; dropping “Ingen” under an aids heading as a placeholder
(it says that no aids are permitted); mapping “Annet” to a dropped
heading everywhere (it is also a type label in Leganto reading lists).
*Consequence:* the assessment or coursework text of 6,401 plans changes,
`course_plan` and the plan ids do not. 4,386 assessment sections have an
aids or language heading (4 before); 556 assessment or coursework
sections hold AI text (19), 171 COVID text (none; Nord 124, UiB 47), 97
plagiarism text (none), 1,824 an exam-table header (9). 18 plans get an
assessment section, 14 of them at Nord, where a COVID change of the exam
form was the only assessment text. The median assessment section grows
from 261 to 325 characters. *Since:* 2026-10-13.

**UiT: the language field and 2008 coursework gates.** UiT’s field
“Undervisnings- og eksamensspråk” (“Language of instruction and
examination” on English pages, a heading of its own in 2008-2011) was
appended to teaching_methods on every such page; from 2026-10-22 it went
(`.drop`), as a language fact, not how the course is taught. From
2026-11-16 its exam language joins assessment, after the page’s own
assessment text and under the field’s label (`section_headings`
“.exam_language”, `.exam_language_text()`): the sentences that say what
language the exam or the work handed in is in (“Eksamensspråket er
norsk.”, “Examination questions will be given in English, but may be
answered either in English or a Scandinavian language.”, “The thesis
must be written in English.”, “Undervisnings- og eksamensspråket er
norsk”), and a bare value (“Norsk”, “English”, “Norsk og russisk.”),
which the label, naming both languages, makes the exam language as well;
it is the field’s value on most pages and the only statement of the exam
language on them, as UiO’s “Eksamensspråk: Norsk” is in assessment (as
above). Sentences on the teaching, supervision or syllabus language
alone (“Undervisningsspråket er norsk.”, “Samisk kan benyttes når alle
parter er samiskspråklig.”, “The language of instruction is English and
all of the syllabus material is in English.”, “Emnet er norskspråklig.”)
stay out, and the label with them when nothing else is left. INN’s field
of the same name stays out (`.drop`). In 2008 plans, “Beskriving av
arbeidskrav: … Beskriving av eksamen: …” and a numbered point on
“godkjente oppgaver” now move from assessment to coursework_requirements
like other inline gates. *Why:* the spec counts the exam language as
assessment design (user decision 2026-11-16; before, the field as a
whole was taken to be a fact about the course). *Rejected:* mapping the
heading to teaching_methods (the teaching language is not how the course
is taught) or the whole field to assessment (its teaching-language
sentences are not assessment); leaving the bare values out (they would
leave more than half of UiT’s plans without the exam language they
state). *Consequence:* on 2026-10-22 2,190 UiT teaching_methods sections
changed (median 532 to 460 characters, all frames), 4 plans got a
coursework section from the “Beskriving” rule and 1 from the numbered
point. On 2026-11-16, of 40,913 UiT plan source pages (stored blocks,
2008-2026), 34,929 assessment sections gain the field (23,056 of all
36,053 with a bare value only, 12,997 with sentences), 1,124 pages get
an assessment section only from it (820 of them a bare value), and the
median changed assessment section grows from 286 to 352 characters;
`course_plan`, the plan ids and the other sections do not change, nor do
other institutions. *Since:* 2026-10-22; exam language 2026-11-16.

**A sentence that makes the exam conditional on coursework goes to
coursework requirements, at every institution and from assessment,
teaching methods and course content; USN’s inline split is on.** A
sentence in assessment that names a gate (approval, arbeidskrav,
obligatory work, attendance, exercises) and makes it a condition for the
exam, for handing in or presenting the work that is assessed, for being
assessed or graded, or for passing the course moves to coursework
requirements by itself; the rest of its line stays (“Kurset avsluttes
med 4 t skriftlig eksamen. Tilgang til slutteksamen forutsetter
godkjente øvelser.”, “Godkjend obligatorisk arbeid er ein føresetnad for
å gå opp til eksamen.”, “Arbeidskrav inngår ikke i karakteren, men må …
være godkjent … for at emnet skal være bestått.”, “For å kunne
fremstille prosjektoppgaven til vurdering må deltakerne ha fått godkjent
på mellomperiodearbeidet.”, “Arbeidskrav må være godkjent for å få
endelig karakter i emnet.”, “The assignments have to be approved …
before students are allowed to sit the final exam.”). One that ends in a
colon takes the list under it, up to a paragraph that no longer speaks
of a gate, a label naming other information or a line about the exam.
UiT’s English labels “Requirements” and “Assignments:” are gate labels.
Sentences stay when they are about the exam’s own parts (“Begge
deleksamener må være bestått …”, “Mappen må … være vurdert til bestått
før … muntlig eksamen”, “alle delene må være godkjent … for å få endelig
karakter”, “… er deleksamen som må være godkjent …”), are a row of an
exam table, have no subject of their own (“Må være godkjent for å …”),
or count towards the grade (then they are copied, as for gate lines).
The label split (`section_inline_coursework`) is now on for USN: a
hard-wrapped sentence in USN’s text is read as one line, so it is no
longer cut in two, and a percentage in parentheses (“Obligatorisk arbeid
(40%)”) marks a graded part unless it is a share of attendance
(“Obligatorisk frammøte (80%)”). USN’s stock line
“Pensum-/litteraturliste er ikke publisert ennå.” also goes from the end
of a reading list, and “Ikke bestemt.” and “Ingen så langt.” alone are
placeholders. Teaching methods and course content are read the same way
(since the evening of 2026-10-22): their gate sentences move, a gate
heading (“Obligatoriske aktiviteter:”, “Compulsory requirements:”) takes
its block, and a line with Nord’s abbreviation (“Obligatorisk deltakelse
(OD) på laboratorieøvelser”) moves; the label split proper
(“Arbeidskrav: 20 timer” is a workload line at UiS, “Assignments” a
teaching form at NTNU) stays limited to assessment. In any of the three,
compulsory attendance stated alone (“Deltakelse på 80 % av
undervisning.”, “70 % obligatorisk deltakelse på seminarundervisning”;
not attendance in praksis, which is how a practice course is assessed)
and a sentence opened by a gate label inside a paragraph (“Mandatory
course work: Attendance is mandatory in all seminars …”, UiT 2008) move
too, and a gate that points back (“Begge disse kreves godkjent for
adgang til eksamen.”) takes the sentence it names. *Why:* by the spec
coursework requirements hold what must be approved before the exam, also
when the page writes it under assessment, teaching or content; after the
pilot sections audit of 2026-10-22 flagged them, the whole build had
such sentences in assessment in 360 plans (Nord 80; USN 79; UiT 77, 57
of them with no coursework section; NTNU 63; UiB 32; OsloMet 9; UiO 8;
UiS 5; HiØF, NLA and UiA 2 each; Steiner 1). *Rejected:* applying the
sentence rule only where the label split is on (other institutions write
the same sentences, 61 plans, and the rule needs no per-site layout);
moving the whole paragraph of a gate sentence (UiT 2008 plans put the
exam, the gate and the grading in one paragraph); counting any sentence
with “godkjent” and “eksamen” (the exam’s own parts and “48 timer før
eksamen trekker kandidaten …” matched); treating “bestått” as a gate
word (“Praksis må være bestått før eksamen kan avlegges” stays, praksis
being a graded part of many plans); only the exam as the condition (the
first version of the rule, the morning of 2026-10-22, left 103 sentences
such as “… for å få endelig karakter i emnet” and “… til vurdering”).
*Consequence:* the assessment and coursework text of 443 plans changes:
UiT 154, USN 85 (and 20 reading lists), Nord 80, NTNU 63, UiB 32,
OsloMet 9, UiO 8, UiS 5, HiØF, NLA and UiA 2 each, Steiner 1. 67 plans
get a coursework section (UiT 2,208 to 2,265, UiO 15 to 21, Nord 1,105
to 1,109, USN 1,224 to 1,225); the UiO median coursework section falls
from 677 to 506 characters, since the new ones hold one sentence.
Reading teaching methods and course content, and attendance stated
alone, changes 453 more plans (NTNU 227, UiT 65, Nord 44, USN 44,
HiVolda 26, UiA 15, UiS 9, HVL 6, UiO 6, OsloMet 5, NLA 4, INN 1, UiB 1;
2026-10-28). At UiT it is mostly the attendance line that ends an
arbeidskrav list (“70 % deltakelse på undervisning”), and in 4 plans the
rest of the list under “Følgende arbeidskrav må være godkjent …:”, which
the first version cut off when an item named the exam (“framlegg av
utkast til eksamensarbeid”). NTNU’s median coursework section grows from
103 to 179 characters and 3 NTNU teaching sections that held only
requirements go; coursework sections rise at Nord 1,109 to 1,118, NTNU
2,015 to 2,023, OsloMet 694 to 697, UiO 21 to 23 and UiT 2,265 to 2,267.
Plans with a gate sentence left in assessment fall from 360 to 5 (NTNU,
where it shares a line with a graded part and is copied). The admission
cleanup of prerequisites reads a line that ends in “eller” or “or” with
the next one, so an either/or entry condition keeps its second branch
(“… i bioingeniørfag, eller” over “Opptak til kompletterende utdanning
for bioingeniører”, OsloMet); not any line after a comma, which glued
Nord’s graded “Praktisk eksamen (PE)” to the gate line above it. A
conjunction that a dropped paragraph leaves dangling goes with it (a
line’s closing “eller”/“og” over it, or a line “eller” next to it; since
2026-10-30, 3 NLA plans, TEOL360 2023–2025, among 256 pages whose
prerequisites hold a line ending in a conjunction). `course_plan` and
the plan ids do not change. *Since:* 2026-10-22; corrected 2026-10-28.

**HVL: exam logistics and costs leave the sections.** A sentence goes
from any HVL section when it points to Studentweb or says where the
exam’s time, place or deadline will be announced (“Tid og sted for
eksamen blir opplyst på Studentweb.”, “Innleveringstidspunkt blir
oppgitt på Studentweb og digitalt eksamenssystem.”, “Tid og stad for
eksamen blir gitt på Canvas.”), when the exam is held (“Eksamen blir
avholdt i starten av januar.”) or what the student pays (“Kr 400 i
materialpenger betales inn ved studiestart”, “Materialkostnader (kr 500)
og ekskursjoner må dekkes av studentene.”, an excursion’s “egenandel” or
price); the rest of its line stays, and so does a sentence that also
names a coursework requirement. `course_plan` keeps them all. *Why:* by
the spec exam logistics and costs are plan text in no section; the
sections audit of 2026-10-17 found them in HVL’s assessment and teaching
methods, under the section’s own heading, where the `.drop` headings
cannot catch them. *Rejected:* removing every sentence on costs
(“forventet kostnad, se semesterplan”, “Ekskursjoner (studentene må
dekke egne kostnader)”), which would take coursework requirements and
teaching methods with them, and economics content (“kostnadsanalyse”);
removing the sentences in `course_plan` too. *Consequence:* 557 sections
of 541 HVL plans lose 700 sentences: 249 on Studentweb or announcements
(247 in assessment, 2 in course content on closed registration), 448
cost sentences (course content 90, coursework requirements 99, teaching
methods 259) and 3 exam dates; no section is left empty and
`course_plan` and the plan ids do not change. In the teacher-education
frame 527 sections of 515 plans. *Since:* 2026-10-19.

**In text read line by line only a whole heading opens a section.**
Pages without HTML structure (UiS PDF plans, USN’s rendered text,
Steiner’s PDFs) are cut at heading-shaped lines after a blank line; such
a line now opens a section only when it is a heading of the map as a
whole, with or without a closing colon (“Eksamen/vurdering”,
“Litteratur:”), not when it only contains one. UiS’s template headings
“Arbeidsformer”, “Eksamen/vurdering” and “Vilkår for å gå opp til
eksamen/vurdering” and Steiner’s “Vurderingsuttrykk”, which matched only
as part of a longer pattern, are whole headings in the map, with the
sections they had. *Why:* in UiS PDF plans content lines opened
sections: a topic (“Vurdering for læring” in a physical-education plan
opened assessment), a learning outcome (“Vekt på forberedelse knyttet
til kunnskapstilegnelse”, “Ha kjennskap til … pensumtekstene” opened the
reading list), a book or topic title (“Litteratur og det monstrøse”,
“Siri Pettersens Odinsbarn som flerkulturell litteratur”) or a sentence
(“Ingen forkunnskaper kreves”, “Som opptakskrav til mastergraden”, which
dropped the text after it); found 2026-10-22 while fixing USN’s
table-of-contents rule, on whose pages (USN) the rule already held.
*Rejected:* matching the pattern at the start of the line (“Litteratur
og det monstrøse” still opens the reading list); a list of UiS’s
template headings (the map holds them once for all readers).
*Consequence:* 26 UiS source pages lose a content line as heading, so
its text stays in the section it belongs to, and 5 more lose a repeated
heading line at the start of a section, as do one NMBU and one UiT plan
(the map’s exact headings are also what the cleanup removes as a
repeated heading). In the teacher-education frame 35 sections of 20 UiS
plans change; USN and Steiner do not change. `course_plan` and the plan
ids do not change. *Since:* 2026-10-28.

**Practicum stays in teaching methods** rather than a section of its
own: only HiOF and Nord give practicum its own heading (since
2026-10-01). This holds for stock text about practicum in the teaching
methods too (INN’s “Praksisstudiet er en integrert del av fagene …”): by
the codebook practicum is a teaching method. Since 2026-11-11 the text
under a practice heading is also copied to the overlay section practice
(next entry).

**Practice is an overlay section.** The text under a plan’s own practice
heading (“Praksis”, “Faget i praksis”, “Gjennomføring av praksis”,
“Practice”, “Supervised professional training”; UiT’s “Praksis” line in
the teaching methods) is also the section `practice`, and stays in the
section it was in (mostly teaching methods). OsloMet’s
“Praksistilknytning” and “Praksisopplæring”, parts of the subject’s
Fagplan that reached no section, go to practice only, after the lead
“Fagplanen sier:”, on pages with sections of their own. Exact headings
only: not a label with a bare value (“Praksisstudier: Ja”; since
2026-12-01 also a “Praksis” heading over a value of at most three words
with no length of time, USN’s “Videregående skole” or “1.-7. trinn”,
which was the whole practice section of 10 pages and now stays in
teaching methods as one line “Praksis: Videregående skole”), NTNU’s exam
rows, NTNU’s learning-forms list (a “Praksis” line followed by other
learning forms, “Utfyllende informasjon:” or “Obligatoriske
arbeidskrav:”; a practice line opens the copy only before a sentence,
since 2026-11-12: it took the list and coursework of 14 NTNU plans;
since 2026-11-15 also before a line with a count (“15 dager”) or three
words, not ending in “:”, since the sentence rule alone dropped UiS’s
“Praksis” / “15 dager veiledet praksis” from 65 plans), USN’s table of
contents or a heading that only mentions practice; a practice part that
only points to a practice plan (“se egen praksisplan”, “Praksisopplæring
er nærmere beskrevet i programplanen.”) or says there is none (“Det er
ingen veiledet praksis i emnet.”, which stays in teaching methods) is no
section (since 2026-12-01 also when the “none” is bound to a semester or
a part-time course, “Det er ikke veiledet praksis i 7. semester. Se
nærmere informasjon i programplan for … og Plan for praksis (1-7).”, and
when it points to the Kompetanseguide, the emnebeskrivelse or emneplan
for praksis, or nynorsk “elles eigen praksisplan”: the rule had missed
these wordings at HiOF, NLA, Nord, UiS and USN; since 2026-12-05 also
when the “none” excepts the programme’s compulsory practice, which has
plans of its own, Nord’s “Ingen praksis ut over obligatorisk praksis
knyttet til 3. studieår i utdanningen”, the whole practice part of 15
plans of the research-project courses PED2002 and PED2003, 2019-2026,
left in on 2026-12-01 because it names practice); passed practice as a
condition for the exam stays in coursework requirements. All courses,
not only teacher education. *Why:* practice is central to teacher
education and other professional programmes, and a study of it should
not have to find it inside teaching methods; an investigation of
2026-11-08 found a practice heading in 40 % of the 2,653
teacher-education courses of 2025 (25 % with a substantive block; 12 %
of all courses), stable over 2023-2025: HiOF 99 %, NLA 83 %, UiT 70 %
(mostly a pointer), INN 67 %, UiA 60 %, USN 58 % (often a pointer), Nord
44 %, OsloMet 24 %. *Rejected:* a flag `has_practice_section` (it says
that a plan has practice text, not what it says); nothing (practice text
stays findable only by reading teaching methods); moving the text out of
teaching methods (the codebook counts practicum as a teaching method,
and the teaching methods of every plan with practice would change
meaning). *Consequence:* sections overlap: section lengths summed per
plan, or shares of a plan’s text in its sections, count practice text
twice, so such sums leave practice out. No other section changes: the
copy reads the same blocks. `course_plan` and the plan ids do not
change. *Since:* 2026-11-11 (user decision).

**VID: topics join course content, practicum facts join teaching
methods, the plan’s facts-box items stay out of the sections.** VID’s
plans end with items that name a part of no section on most sites. From
2026-11-02 “Hovedtemaer” (a list of topics, under “Emnets innhold”) maps
to course content; “Praksisstudier” and “Omfang av praksisstudier” map
to teaching methods as labels, so an amount (“240 timer”) stays with its
heading and a bare “Ja” or “Nei” goes; “Emnetype”, “Obligatorisk
undervisning”, “Totalt antall studentarbeidstimer”, “Tilbys som
enkeltemne” and “Opptak til enkeltemne” join the plan’s facts list (in
`course_plan`, in no section, not in the plan id), as Nord’s “Type emne”
and UiA’s admission flags do. *Why:* by the spec topics are course
content and practicum a teaching method, while course type, workload and
admission are plan text in no section; the compulsory-teaching flag is a
bare yes or no, and the requirements it stands for are under
“Obligatoriske aktiviteter”. *Rejected:* mapping “Obligatorisk
undervisning” to coursework requirements (a bare “Ja” says nothing
there, and a “Nei” would make a coursework section for courses that have
none); leaving the facts-box items as headings (their programme lists
would split plans). *Consequence:* no section is gained or lost; VID’s
course content gains its topic list (56 of 59 pilot plans) and its
teaching methods the practicum amount (18). *Since:* 2026-11-02.

**Learning-outcome group labels stay when the page makes them headings
(INN).** INN marks “Kunnskap”, “Ferdigheter” and “Generell kompetanse”
as headings of their own (`div.label`), which opened learning outcomes
again and dropped the label, so the section read “Studenten … Studenten
…”. From 2026-10-29 such a heading stays as a line of the section, as
the same label does as a sub-heading at the other institutions. *Why:*
the label says what kind of outcome follows; the pilot sections audit of
2026-10-17 found it missing at INN only. *Rejected:* removing the
repeated “Studenten” (it opens each group on the page). *Consequence:*
INN’s learning outcomes gain their labels (about 3,000 sections, the INN
learning outcomes that had none); `course_plan` and the plan ids do not
change. *Since:* 2026-10-29.

**Course evaluation, approval stamps and exam pointers leave the
sections.** From 2026-10-29: INN’s “Emneevaluering – kvalitetssystem”
with its paragraph and UiS’s “Emneevaluering” paragraph at the end of
the teaching methods; OsloMet’s approval stamps in course content
(“Vedtatt i avdelingsstyret. Godkjent av rektor. Siste revisjon godkjent
av studieutvalget …”, “Emneplanen er godkjent av utdanningsutvalget ved
…”, “Revisjon godkjent på fullmakt …”, “Etablert av dekanen …”, “Pensum
oppdatert.”, “Gjeldende fra …”), removed by sentence where the sentence
opens with the stamp; in assessment, where the resit rights are and that
the student registers for a resit (“Studentens retter og plikter ved
ny/utsatt eksamen fremgår av forskrift … Studenter er selv ansvarlige
for å melde seg opp til eventuell ny/utsatt eksamen (på Studentweb)”,
OsloMet and HiOF), OsloMet’s “Skikkethetsvurdering” label over a pointer
to the programme plan (“Se programplanen for bachelorstudium i
barnehagelærerutdanning … for nærmere informasjon.”), and Nord’s “Det
tas forbehold om endringer i vurderingsform. Korrekte vurderingsform
vises i StudentWeb ved oppmelding til aktuelt emne.” `course_plan` keeps
them all. *Why:* by the spec course evaluation is plan text in no
section, approval stamps are out of the sections, and resit rules,
registration and pointers with nothing more are not the assessment
design (pilot sections audits, 2026-10-17). *Rejected:* removing every
sentence on resits (OsloMet’s “Studenter som på grunn av gyldig fravær …
kan melde seg opp til ny/utsatt eksamen. Ved framstilling til ny/utsatt
eksamen kan …”, which also says what a resit consists of; listed in the
spec’s known deviations); dropping the “Emneevaluering” heading’s text
everywhere (UiT’s coursework item “Emneevaluering” is a requirement);
removing approval sentences anywhere in a line (“Arbeidskravet må være
godkjent av faglærer.”). *Consequence:* re-cleaning the build: OsloMet
131 course-content and 2 assessment sections lose stamps (no section
empties; no other institution has a match), 43 assessment sections the
resit-rights sentences (HiOF 5 more), 63 assessment or coursework
sections the fitness pointer; Nord 282 assessment or coursework sections
the reservation; INN 6 and UiS 3 teaching-methods sections the
evaluation. `course_plan` and the plan ids do not change. *Since:*
2026-10-29.

**Admission text is not prerequisites** (opptakskrav, study-right
sentences; since 2026-10-01), and credit-overlap boxes are dropped.
Since 2026-10-15 the rule works by sentence, also under a prerequisites
heading: a sentence goes if it only gives admission or study right
(“Forutsetter opptak til femårig lektorutdanning …”, “Emnet er
forbeholdt studenter på …”, “Kan tas som enkeltemne.”), points to the
admission rules (“Som opptakskrav til studieprogrammet, se studiets
studieplan.”, “Se fagplanen under Opptakskrav.”) or says there is
nothing beyond admission (“Ingen utover opptakskravet.”). So does a
programme list such a sentence introduces, and a label left with nothing
under it (“Forkunnskapskrav:”). A sentence that also names a
prerequisite (a course code, “bestått”, credits, “bør”, “anbefales”)
stays whole (“Opptak til femårig lektorutdanning og beståtte eksamener i
henhold til forskrift.”). *Why:* by the spec prerequisites hold prior
knowledge, not admission. The rule of 2026-10-01 dropped admission
headings and whole lines with an admission phrase from a short list, so
most admission under a prerequisites heading stayed, and a line with
both lost both (“Opptak til studieprogrammet. Fullført Pedagogikk og
elevkunnskap 1A.”): in `data-2026-10-15`, 1,098 of 7,863 prerequisites
sections mentioned “opptak” (NTNU 695, Nord 264), most of them only
admission. *Rejected:* removing every sentence that mentions admission
(the mixed ones carry a progression rule); the line as the unit.
*Consequence:* against `data-2026-10-15`, 442 prerequisites sections go
(NTNU 201, Nord 200, OsloMet 13, USN 13, NLA 11, UiS 4) and 327 change;
11 regain text the old rule removed along with an admission sentence on
the same line (“Studiets fire første år må være gjennomført”). Plans
with a prerequisites section: Nord 915 → 718, NTNU 1,815 → 1,622, NLA
122 → 111, OsloMet 83 → 70. 456 sections still mention “opptak”, 334 of
them NTNU’s mixed sentence. `course_plan` and the plan ids do not
change. *Since:* 2026-10-15. From 2026-10-29 the rule also knows the
pointers it missed: “Studenter må oppfylle gjeldene opptakskrav ved
tilhørende studieprogram.” (Nord), “Studiets opptakskrav.” (HVL),
“Generelle opptakskrav (for …).” (USN, OsloMet), “Studenten må være tatt
opp på studiet.” (OsloMet), the Nynorsk “Sjå opptakskrav i
studieplanen.” (the old pattern missed “sjå”), and the English ones
(“Admission to the MA Programme in Global Journalism”, “View the
admission requirements …”, “According to admission requirements.”, “No
formal requirements over and above the admission requirements.”). A line
that opens with the admission rule or the applicants (“Opptakskrav er
…”, “Søkere må …”, “Applicants …”) is admission as a whole, and so are
sentences on study places, ranking and conditional admission (UiA’s
“Utdanningsdirektoratet fordeler studieplassene …”, “Det gis ikke
betinget opptak til studiet.”). A study-right sentence that also names a
requirement stays (“Studenten må være tatt opp på masterstudiet … og ha
autorisasjon som fysioterapeut.”), and English requirement words
(“passed”, “completed”, ECTS) keep a sentence like the Norwegian ones.
*Why:* the pilot sections audits (2026-10-17, 2026-10-21) found these
admission pointers kept as prerequisites at Nord, HVL, NLA, OsloMet and
UiA. *Rejected:* treating every sentence that names applicants or study
places as admission wherever it stands (NLA’s “Eksterne søkere … må ha
fullført og bestått …” states a prior-study requirement beside the one
for NLA’s own students, and stays). *Consequence:* re-cleaning the
prerequisites of the build of 2026-10-29, about 1,400 sections go
(OsloMet 557, Nord 335, HVL 251, USN 163, NLA 68) and about 1,600 change
(most lose a pointer line, some a trailing placeholder, below).
Admission rules written as requirements without a marker stay
(“Bachelorgrad eller tilsvarende utdanning av minst 180 studiepoengs
omfang …”, UiA). `course_plan` and the plan ids do not change. *Since:*
2026-10-29.

**FHS: “Opptakskrav” is prerequisites, “Målgruppe” is admission.** FHS’s
course pages give their sub-headings as plain paragraphs, which an
institution can map itself (`section_headings`) before the heading map.
At FHS “Opptakskrav” holds the courses a course requires (“Emnet
forutsetter bestått eksamen i … SPR1720 og SPR1721”), so it opens
prerequisites; “Målgruppe” says who may take the course and goes, like
other admission text; “Emnets oppbygning” (how the course is run:
semester, hours of guided activity) and “Arbeidsformer og
læringsaktiviteter” open teaching methods. *Why:* the sections audit of
the full FHS harvest (2026-11-05) found the heading map’s `.drop` for
“Opptakskrav” losing these prerequisites, and the unread sub-headings
leaving the organisation and teaching text of the Etterretningsskolen’s
plans in prerequisites. *Rejected:* mapping “Opptakskrav” to
prerequisites everywhere (at UiT, OsloMet, UiA, NMBU and UiO it heads
admission text, on some 19,000 pages); adding the other labels to the
shared heading map (no other institution was measured for them).
*Consequence:* of FHS’s 839 plans, 40 have prerequisites (35 before: 11
gain “Opptakskrav”, 6 lose a section that held only organisation text,
14 lose such text), 28 teaching-methods sections gain it, and 35
course-content sections lose the “Målgruppe” paragraph. `course_plan`
and the plan ids do not change. *Since:* 2026-11-05.

**Nord: the prerequisites in “Adgangsregulering” join prerequisites; its
admission text stays out.** Nord’s “Adgangsregulering” accordion, which
the heading map did not know and dropped, mixes admission (“Emnet er kun
åpent for studenter på studieprogrammet …”, “Det tas forbehold om ledig
kapasitet på emnet.”, “Søker må ha fullført en bachelorgrad …”) with the
courses the course requires (“Bestått 90 stp. i masterfaget og bestått
FoU-oppgave.”, “Gjennomført SAM1001 Samfunnsfag 1A eller tilsvarende.”).
Nord maps it itself (`section_headings`, which now also maps an
institution’s headings, not only its sub-headings) to a block of which
only the sentences that name a prior course, credits or a passed part
and are not admission (nor a quota, priority, prior-learning or
applicants’ rule, nor the pointer “Eventuelle forkunnskapskrav til emnet
må være oppfylt.”) join prerequisites, after the page’s own
“Forkunnskapskrav” and without those it already says; an “Opptakskrav:”
label goes from a sentence that names both (“Generell studiekompetanse
samt … bestått eksamen i emnet NO106L”), which stays whole by the spec.
*Why:* the sections audit of 2026-11-05 found prior-course requirements
lost from prerequisites. *Rejected:* mapping the block to prerequisites
whole (the admission drop leaves admission text in 8,563 of the 13,412
pages with the block: “Emnet er kun åpent for studenter …”, “Ta kontakt
med studieveileder.”); adding “Adgangsregulering” to the shared heading
map (only Nord was measured). *Consequence:* of the 13,412 Nord pages
with the block, 1,054 gain prerequisite text (524 plans; in about 231
the page’s own prerequisites were empty). Some admission rules written
as credits stay, as elsewhere (“For opptak stilles det krav om 30
studiepoeng … i pedagogikk.”). `course_plan` and the plan ids do not
change. *Since:* 2026-11-05. Nord’s English pages name the block “Access
regulation” (195 pages) and are read the same way since 2026-12-01: 12
pages (5 courses) gain or extend prerequisites (“SPO1311 Game Lab 2”,
“Students must have passed the course BIO5036 …”), and the admission
text (“Only for students accepted at the Bachelor program Film and TV
production”) stays out as before.

**PHS: attendance and feedback on coursework go to coursework
requirements, the workload out of the sections, the portfolio’s final
assessment to assessment, and the subject text before the outcomes to
course content.** PHS writes compulsory attendance under “Organisering
og læringsaktiviteter” as “Det er (krav om) (100 %) obligatorisk
deltakelse på samlingene.” or “All undervisning er obligatorisk”; the
sentence for attendance stated alone now also reads these forms, at
every institution (“Det er” with “obligatorisk” or “krav”, or “All(e)
undervisning/samlinger … er obligatorisk”; “Det er ikke obligatorisk
deltakelse …” stays). PHS’s feedback on the arbeidskrav, written under
“Vurdering” before the exam (“Studentene blir vurdert underveis gjennom
arbeidskrav, og får tilbakemeldinger på disse …”, “Noen av
tilbakemeldingene vil gjennomføres som en utviklingssamtale”), moves to
coursework requirements; “Deler av mappen vil være gjenstand for en
avsluttende vurdering.” moves from teaching methods to assessment; the
workload sentence (“Omfanget på videreutdanningen er anslått til ca. 420
timer.”) goes from the sections; and the instructor courses’ paragraphs
under “Læringsutbytte” before “Kunnskap” that describe the subject
(“Pedagogikk i instruktørutdanningen vektlegger …”, “Fagdidaktikken
binder faget og pedagogikken sammen.”) go to course content, while a
lead-in (“Etter gjennomført emne har studenten følgende
læringsutbytte:”) stays. *Why:* the pilot sections audit of PHS
(2026-11-03) found them in the wrong section; by the spec, coursework
requirements hold compulsory attendance, assessment the final assessment
design, course content the subject, and workload belongs to no section.
*Rejected:* moving the dog-handler courses’ continuous assessment
(“Studenten/ekvipasjen blir vurdert gjennom hele utdanningen …”, the
assessment those courses have) out of assessment; dropping the hours of
the gatherings (“Samlingene utgjør inntil 320 timer …”), which say how
the course is taught; dropping PHS’s credit-recognition text in course
content (“ikke aktuelt med godskrivinger eller fritak”, 4 plans) by
sentence, which would leave HUNDBOMBE’s list of creditable parts without
its lead; moving the PHS feedback, portfolio and intro rules to every
institution (measured only at PHS). *Consequence:* of PHS’s 142 plans
(2026-11-05 build), 80 lose an attendance sentence from teaching
methods, 89 the workload, 56 the feedback from assessment, 5 the
portfolio sentence from teaching methods, and 9 the subject paragraphs
from learning outcomes; 4 plans gain a coursework section (124 to 128).
The attendance forms move sentences in about 1,230 plans at other
institutions (counted on the plan sections of 2026-11-05): NTNU 528, UiA
203, HiVolda 124, UiT 112, Nord 87, HVL 49, USN 48, HiØF 33, NLA 18, INN
10, OsloMet 9, UiO 7, FHS 4, UiB 1. `course_plan` and the plan ids do
not change. *Since:* 2026-11-05.

*Widened, the evening of 2026-11-05:* the sections audit of that day
found attendance requirements these forms miss still in teaching methods
and assessment. The sentence for attendance stated alone now also reads,
in a sentence of up to 250 characters, an obligation right before the
attendance (“Det er derfor obligatorisk oppmøte i undervisningen.”, “Det
vil derfor være krav om obligatorisk deltakelse …”, “80% obligatorisk
oppmøte.”, “Det er pliktig fremmøte …”), attendance or teaching that is
compulsory (“Attendance to lectures and seminars is mandatory.”,
“Undervisningen er obligatorisk, og krever minimum 80 % oppmøte.”,
“Deler av undervisningen er obligatorisk.”), and a rule for absence
beyond a limit (“Dersom fravær overstiger 20 prosent, mister studenten
retten …”); “kreves” or “krav” with a condition is a gate (“Det kreves
75 % oppmøte for å kunne fremstille seg til eksamen.”), and an
attendance sentence “på disse” takes the sentence before it, which names
what it points to. They stay when they hold a negation (“Det vil ikke
være noe obligatorisk oppmøte”), optional or recommended attendance,
praksis, clinical studies or patients, the exam (“Eksamen blir
gjennomført i grupper … der deltaking … er obligatorisk”, “obligatorisk
frammøte under hele eksamen”), the learning outcomes, “krever aktiv
deltakelse” (a description of the teaching), or a list of teaching forms
with attendance in it (“Forelesninger, teoriøvinger og laboratoriearbeid
med obligatorisk tilstedeværelse.”) that does not open with the
requirement. *Rejected:* any sentence with an obligation word and an
attendance word (moves “krever aktiv deltakelse”, “krev deltaking og
medansvar”, “Det kreves påslått webkamera … for deltakelse”); splitting
such list sentences (no sentence boundary to cut at); leaving “på disse”
sentences behind (a requirement missing from coursework). *Consequence*
(counted on the plan sections of 2026-11-05, all frames): the sections
of 8,597 plans change (NTNU 2,629, UiT 1,647, UiA 1,095, Nord 902, HVL
570, USN 504, HiVolda 429, OsloMet 285, HiØF 143, INN 132, UiB 111, NLA
103, VID 16, UiS 8, FHS 7, NIH 4, NMH 4, PHS 3, HiMolde 2, UiO 2),
coursework requirements gain 10,005 sentences, and 1,091 plans gain a
coursework section (UiT 607, NTNU 248, Nord 147). Of the 2,885 distinct
attendance sentences the audit’s crude count left outside coursework,
1,850 now move; most that stay are descriptions (“krever aktiv
deltakelse”), clinical studies, the exam or lists of teaching forms.
`course_plan` and the plan ids do not change.

**UiA, NTNU, UiT: the workload leaves the sections.** A sentence that
gives only the student’s expected workload (“Emnet har et forventet
arbeidsomfang på rundt 200 timer.”, “Forventet arbeidsinnsats i emnet er
135 timer.”, “Forventet arbeidsbelastning for gjennomsnittsstudenten er
27 timer pr studiepoeng.”, “For å nå læringsmålene i emnet forventes det
at studentene arbeider 200 timer inkludert forelesninger, …”, “Estimated
workload is about 200 hours.”) goes from every section, as PHS’s does;
it stays in `course_plan`. It stays in the sections when it also says
how the course is taught or assessed: the hours of the teaching forms
(“…, der organisert undervisning utgjør: Forelesninger …”, “Forventet
arbeidsbelastning per uke er 4 timer forelesninger, …”), a split
(“fordelt slik:”, “hvorav”, “derav”), supervision (“Maximum workload for
the supervisor is 20 hours …”), the exam, praksis, a compulsory part (“…
270 timer. 80% av undervisningen er obligatorisk.”) or a grade. *Why:*
the sections audit of 2026-11-05 found the workload in teaching methods
in thousands of plans; by `course_plan_spec.md` workload belongs to no
section. *Rejected:* any sentence with a workload word and hours (takes
lecture and lab hours, supervision quotas and exam durations); the rule
at every institution (measured at these three only). *Consequence*
(counted on the plan sections of 2026-11-05): 5,585 sections in 5,534
plans lose a sentence (UiA 4,286 plans, NTNU 810, UiT 438), nearly all
in teaching methods; 5 NTNU teaching-methods sections held nothing else
and go. Some remain: NTNU’s “Forventet arbeidsmengde i emnet er 225
timer. (Forelesninger: ca 48 timer.” (55 plans; the split has no
sentence boundary), and sentences that open with something else (“Emnet
er normert til 10 studiepoeng, som tilsvarer en arbeidsinnsats på
250-300 timer.”). `course_plan` and the plan ids do not change. *Since:*
2026-11-06.

**UiT: admission in the course content, placeholders, and the law
programme’s progression rules.** UiT writes who may take the course in
the course content (“Emnet kan (ikke) tas som enkeltemne.”, “Emnet er
forbeholdt studenter med studierett ved …”, “This course may be taken as
a single course by students who meet the admission requirements …”);
such a sentence now leaves the sections (`.sentence_moves`, to `.drop`)
when every clause of it says who may take the course and it names no
prerequisite (`.uit_admission_sentence()`). A sentence that also says
something else about the course stays whole: “Emnet utgjør praksisdelen
i utdanningen og kan ikke tas som enkeltemne.”, “Theoretical. (Åpen for
UiT sine ph.d.-studenter …”, “Masteroppgaven er et selvstendig arbeid
forbeholdt studenter …”, “Emnet kan tas som enkeltemne, men man må ha
jobb i skolen …”, and so does a programme placement joined to it (“Emnet
er obligatorisk for studenter som følger studieprogrammet Bachelor i
barnevern, og kan ikke tas som enkeltemne.”). The law programme’s
progression rules (“Før studentene kan begynne på 4. avdeling, må de ha
bestått 3. avdeling.”, “Ex. fac. (JUR-0500) må være bestått før
studenten får avlegge avsluttende eksamen …”) move from assessment and
course content to prerequisites. Placeholders: “Contact the
department/faculty.”, “Please contact the faculty.”, “Se fagbeskrivelse
med pensum (for 4. avdeling)”, “Se vår hjemmeside:”, “Fagplan med
pensum”, and the reading list that is only on the learning platform or
at the bookshop (“Syllabus and reading list are available in Fronter, or
by contacting the teacher or the student adviser.”, “Pensumlitteratur
oppgis i Fronter ved semesterstart eller fås ved henvendelse til …”,
“Bøkene kan kjøpes på www.akademika.no”, “Se egen pensumliste for
studieenheten i Canvas.”), as a whole part or a line of its own. *Why:*
the sections audit of 2026-11-05 found them; by the spec admission and
pointers are in no section, and prior courses are prerequisites.
*Rejected:* `.is_admission_sentence()` alone in the course content (it
also takes “frittstående arbeid” and “det største enkeltemnet”, which
describe the course); dropping a mixed sentence whole (takes course
text; a section error weighs as much as a name left in); the rule at
other institutions (not measured). *Consequence* (counted on the plan
sections of 2026-11-05): the sections of 16,511 of UiT’s 35,464 plans
change. 16,100 admission sentences leave the course content of 15,452
plans (78 course-content sections held nothing else and go); 231 plans
gain prerequisites from the progression rules; the reading-list pointers
go from 987 plans and the other placeholders from 344 (reading-list
sections emptied 1,166, learning outcomes 173, teaching methods 13,
assessment 10); 438 of the plans lose the workload (the rule above).
Programme placements joined to admission stay in the course content.
`course_plan` and the plan ids do not change. *Since:* 2026-11-06.

**UiT: prior knowledge in “Opptakskrav” and the course content joins
prerequisites; course evaluation, intake capacity and programme
placement leave the sections.** UiT’s “Opptakskrav” (English “Admission
requirements”), which the heading map dropped, is mapped like Nord’s
“Adgangsregulering” (`section_headings` “.admission”): its sentences
that name a prior course, credits or a passed part join prerequisites
(“For studenter som tar emnet som videreutdanning er forkunnskapskravet
fullført lærerutdanning med minimum 60 studiepoeng i norsk.”, “Anbefalte
forkunnskaper er MAT-1001 Kalkulus 1 eller tilsvarende.”), while the
admission text in the block stays out, now also the engineering
admission routes (“bestått 1-årig forkurs …”, “2-årig teknisk fagskole
…”, “Matematikk R1 … programfag:”), grade averages and their
computation, motivation, work experience, a bare label, the
degree-and-specialisation rules for master courses without a course code
(“Avlagt bachelorgrad hvor det inngår en fordypning på minimum 80
studiepoeng …”, “Av de 80 stp må 60 stp være fra 1000-nivå …”) and “søke
opptak”, ranking and “vurderes for opptak” (`.admission_only_regex`,
`.degree_regex`; shared with Nord). In the course content, a sentence
that the course presupposes knowledge (“Det forutsettes grunnleggende
kunnskaper i kjemi …”, “Undervisningen forutsetter forkunnskaper
tilsvarende KVE-1006 …”) moves to prerequisites, not a bare “none”.
Intake capacity in course content or teaching (“Det forutsettes opptak
av minimum 10 studenter …”, “Det tas opp maksimum 22 studenter.”, “Det
er 30-40 studieplasser på kurset.”) and a 2008-2011 “Mål” sentence that
only places the course in programmes (“Valgfritt masteremne.”, “Kan
blant annet brukes som støtteemne i …”, “Emnet er obligatorisk i
bachelorstudiet i historie.”) go. In the teaching methods the course
evaluation goes by sentence with its label (“Kvalitetssikring (av
emnet)”, “Quality assurance”): “Alle emner evalueres en gang i løpet av
programperioden.”, “Programstyret avgjør hvilke emner som skal evalueres
…”, “Evalueringen gjennomgås av faglærer …”, “The course undergoes a
midterm evaluation …”; not a grade, an exam, or students evaluating each
other’s work. Reading lists that only say to contact the student adviser
about available projects or theses are placeholders. *Why:* sections
audit of 2026-11-15 (UiT); by the spec prerequisites hold prior
knowledge, and course evaluation, admission and programme lists are plan
text in no section. *Rejected:* mapping the block to prerequisites whole
(most of it is admission); the evaluation rule at all institutions
(NIH’s “Midtveisevalueringen gjennomføres som en minidisputas” and USN’s
“Sluttevalueringen gjennomføres sammen med praksisveileder” are
assessment); programme placement in the course content (a sentence there
usually goes on about the course). *Consequence* (UiT source pages of
the build of 2026-11-16, HEAD against the new code, on the stored
blocks): of 38,599 pages 10,625 change. Teaching methods change in 8,045
pages (the evaluation sentences and labels); 78 learning-outcome
sections that held only placement go and 114 change; 262 course-content
sections change (prior knowledge to prerequisites, capacity out); 97
reading-list placeholders go; prerequisites are new in 2,867 pages and
change in 536. Of the 63,853 sentences in the “Opptakskrav” blocks some
4,000 join prerequisites (about 3,250 pages); the rest stays out. Some
admission still gets through, written as credits (“minst 30 studiepoeng
på 2000-nivå (påbyggingsnivå)” in a list under a degree rule, “I tillegg
er det krav om grunnleggende kunnskaper på minst 30 studiepoeng innen
matematikk eller statistikk”), as elsewhere (course_plan_spec.md, known
deviations). At Nord the shared exclusions change the prerequisites of
34 of the 6,786 pages with an “Adgangsregulering” block, all by removing
admission rules (degrees, grade averages, work experience).
`course_plan` and the plan ids do not change. *Since:* 2026-11-16.

**NMH: the summary list’s prior knowledge, exam form and reading-list
size join their sections.** NMH’s plans open with a list of labelled
fields before “Kort om emnet” (“Gjennomføres:”, “Avsluttende
vurdering:”, “Forhåndskrav:”, “Undervisningsspråk:”, on some pages
“Emnetype:”, “Pensum:” and others), which no section read: the html
reader had no section open before the first heading, and in a few plans
(VEILED53) an extra “Kort om emnet” heading put the whole list into the
course content. The list is now read field by field
(`section_label_selector`, labels looked up in NMH’s `section_headings`
only). “Forhåndskrav” (and “Forkunnskaper”, “Anbefalte forkunnskaper”,
“Prerequisites”) is read like Nord’s “Adgangsregulering” (“.admission”):
the prior courses and passed parts it names join prerequisites
(“Bestått 1. avdeling i kandidatstudiet i utøving.”, “DIG10/MUSTEK10
(obligatorisk i 1. avdeling) eller tilsvarende”), without the label, and
admission alone (“Opptak til mastergradsstudiet i musikkpedagogikk.”)
and a passed admission audition (“… samt bestått opptaksprøve til
ordningen.”, `.admission_only_regex`) stay out. “Pensum” (“5-600 sider
felles og 250-300 sider selvvalgt”) goes to the reading list (user
decision 2026-11-16). The exam form (“Avsluttende vurdering:
Eksamenskonsert.”) and the permitted thesis languages go to assessment,
which by the spec holds the form and the exam language. The other fields
stay in no section: when the course runs, its teaching language, type,
level, credits, extent, teaching times, coordinator and programmes are
the facts box, timetable and programme lists of the spec. FHS’s move of
a course-content sentence that names only the courses the course builds
on to prerequisites now also applies to NMH, whose codes have two digits
(“Emnet bygger på Hovedinstrument I (UTHO13).”). *Why:* sections audit
of 2026-11-15 (NMH): “Forhåndskrav” is often the only prerequisite text
on the page, so 0 of 20 sampled NMH plans had prerequisites. *Rejected:*
dropping the exam-form field as part of the facts box (on 59 of 4,348
pages with the field it is the only assessment text, “Avsluttende
vurdering: Vurdering fra faglærer.”; on the others it repeats the form
in one line before the “Avsluttende vurdering” section); mapping
“Forhåndskrav” to prerequisites whole (mostly admission); a heading-map
row for the labels (the h2 “Avsluttende vurdering” shares the name, and
labels are not headings); reading every labelled list item on the page
(lists in the sections, “Del 1: …”, would lose their text).
*Consequence* (all 5,174 NMH raw pages of the harvests of 2021-2026,
HEAD against the new code): 4,386 pages change. Prerequisites are new on
799 pages (from none); assessment gains the exam-form line on 4,321
pages and is new on 54; the course content loses the “bygger på”
sentence on 312 pages and the summary list on 33 (VEILED53 and the
like); the reading list is new on 25. Kept prerequisites that name
admission together with a passed part (“Kvalifisert for opptak til et
ph.d.-programmet … og bestått opplæringsdel.”) stay whole, as the spec
says. FHS, Nord and UiT: no change in samples of 30 pages per year, and
none of their pages has a “Forhåndskrav:” label, “bestått opptaksprøve”
or a “bygger på” sentence with a two-digit code. `course_plan` and the
plan ids do not change. *Since:* 2026-11-16.

**AHO and Barratt Due: prior courses of the access fields, coursework of
the exam description, the final-assessment field.** AHO’s access field
(“Generell adgangsinformasjon for emnet”, “Admission requirements”) is
read like Nord’s “Adgangsregulering” (“.admission”): its prior courses
and credits join prerequisites (“Bestått alle emner i GK1 og GK2.
Bestått studiodelen av GK3 og GK4.”, “Passed foundation level … 180
ECTS.”), and so do AHO’s own course codes (“61 110”, “70 111 GK1
Introduksjon til design”, under “Gjennomført:”) and, after a
“Recommended previous knowledge” label, the lines it introduces (without
the label); admission and study right stay out. A completed study year
counts as a prior course everywhere (“Gjennomført 1.studieår bachelor i
utøvende musikk.”, “Normalt gjennomført 1. og 2. studieår”, Barratt
Due). AHO’s exam description is read with `section_inline_coursework`,
so its coursework labels (“Obligatorisk arbeidskrav”, “Compulsory work
requirements:”, also misspelt) take their text to coursework
requirements, and two such labels in a row each take their own paragraph
(a fix that also moves a UiT 2014 gate list after its lead-in). The
condition for being assessed in three plans (“Students need to present
and submit all projects … in order to be assessed”) and the
Industridesign attendance rule of two (“Kurset er praksisbasert der høyt
oppmøte … er en forutsetning for gjennomføring av kurset.”) move there
too; wordings found in one plan (“For å få semesterkarakter må
sluttleveranse … være innlevert …”) stay, as the known deviation of
2026-11-11 says; a line the coursework section already has is not added
twice. Barratt Due’s facts field “Avsluttende vurdering: Mappevurdering”
joins assessment, as at NMH, and its unlabelled field “Bestått KAM3300
…” joins prerequisites; the obligatory course in DID’s sub-course topics
(“Obligatorisk kurs: instrumentalteknikk og kroppsbevissthet”) moves
from course content to coursework requirements. AHO’s exam-system and
Moodle notices, the diploma’s withdrawal deadline and the Leganto notice
alone go, as logistics and placeholders by the spec. *Why:* sections
audit of 2026-11-22 (Codex): prerequisites missing in 6 of 16 AHO
controls and 3 of 20 Barratt Due plans; coursework left in AHO’s
assessment (AHO’s coursework gate 0.28). *Rejected:* mapping the access
field to prerequisites whole (it mixes admission, study right and
programme notes); moving one Design Studio track’s “LEARNING OUTCOMES”
line out of the course content (it describes one track, not the course).
*Consequence* (all 72 AHO and 88 Barratt Due pilot pages, HEAD against
the new code): AHO prerequisites on 24 of 72 pages (from 1), coursework
requirements on 26 (from 20; 0.28 to 0.36), 5 Leganto-only reading lists
gone; Barratt Due assessment gains the final-assessment line on 78
pages, prerequisites on 6 more pages. Elsewhere (15 pages per raw
partition of every institution) one UiT and one NMBU page change (the
gate list, a doubled line). `course_plan` and the plan ids do not
change. *Since:* 2026-11-22.

**AHO: coursework gates in the teaching text and the exam comment.** AHO
writes most of its gates in running text under the teaching or in the
exam description’s comment, or under an “Attendance:”/“Oppmøte:” label,
not under a coursework heading. A sentence there about attendance or
submission now moves to coursework requirements when it states a
requirement (mandatory, compulsory, required, obligatorisk, må:
“Students are required to attend weekly seminars.”, “Final reviews are
mandatory”, “Obligatorisk innleveringer av en del mindre skriftlige
oppgaver underveis i kurset.”, “Oppmøte påkrevd: Ja”), a consequence
(“Alle oppgaver må være levert for å bli sensurert i kurset.”, “The
student must submit all assignments in the course to receive final
assessment.”, “… in order to pass the course”) or an attendance
threshold, also when phrased as an expectation (“det forventes 80 %
oppmøte på forelesninger”, “There is at least a 90 % expected attendance
…”). A bare expectation without a threshold stays where it is: the stock
“Fysisk oppmøte til undervisning, veiledning og andre
undervisningsaktiviteter er forventet og nødvendig for å oppfylle
læringsutbytte.” (21 plans), its English versions (27), “Det forventes
oppmøte på forelesninger, workshops og annen kursaktivitet for øvrig.”,
“Attendance is expected.”. The assessment design stays in assessment:
what is assessed and how (“Students are assessed based on … two
mandatory coursework assignments”), the final work (“Et avsluttende
obligatorisk essay … må leveres.”), the parts of the portfolio (“Alle
prosjektoppgavene må leveres.”, 6 plans; “Alle moduler må være levert og
presentert.”; “Deliveries from all three phases are required.”),
deadlines and the exam system. Whole sentences move; an
“Attendance:”/“Oppmøte:” label goes with the paragraph under it when all
of it moves and otherwise stays (the earlier rule moved the bare
“Oppmøte” label of three pages alone, leaving the expectations under
it). The rule replaces the two wording rules of 2026-11-22, whose
sentences it also moves. *Why:* AHO’s coursework gate was 0.37 of its
pilot sample (68 plans; threshold 0.70), and 20 of the 42 sample plans
without coursework mention attendance or submission in other sections.
Gates in running text are AHO’s usual way of writing them, so the rule
goes by meaning, not by recurring wording: an exception for AHO to the
known deviation of 2026-11-11, where a sentence moves by meaning only
where its wording recurs (most AHO gate sentences occur in one or two
courses). *Rejected:* a rule per wording (about 15 wordings, most in one
course); moving every sentence that mentions attendance (the stock
expectations are teaching text, no gate); moving the stock lead-in “In
order to be assessed in this course, the student must have completed the
following activities and assignments:” (15 plans of 2026), which most
fill with the exam’s description (“The portfolio consists of …”); moving
the “final submission … which both are compulsory” of AHO 700-1 and
module deliveries that must be approved (the exam’s own parts,
assessment by the spec). *Consequence* (all 316 AHO raw pages, HEAD
against the new code): 39 pages of 20 courses change; coursework
requirements are new on 25 pages and gain a sentence on 14; assessment
loses sentences on 25 pages and teaching methods on 14. On the pilot
sample the coursework share rises from 0.37 to 0.49 (25 to 33 of 68
plans). The rest of the 42: plans without a gate (exam text only,
diploma and master’s courses), bare expectations, the stock lead-in over
exam text, and the portfolio’s parts. Other institutions: no change (5
pages per raw partition of every institution). `course_plan` and the
plan ids do not change. *Since:* 2026-11-23.

**DMMH’s and LDH’s reading-list pointers alone are placeholders.** A
reading list that is only “Her finner du pensumliste for studieåret”
(DMMH: the label of a link to the list, its academic year removed by the
anonymizer), or only LDH’s Leganto notice and its links’ labels
(“Pensumlister finnes i Leganto og er lenket til under. Obs! For å få
tilgang til kompendiefiler, … Kjernelitteratur finner du her.
Emnespesifikk litteratur finner du her.”), is dropped, like the other
pointers elsewhere (`.placeholder_phrases`). A row with references under
the label stays. *Why:* sections audit of 2026-11-22 (Codex, DMMH) and
the metrics check of the 2026-11-23 build (LDH, two plans of 2026): a
pointer alone is no section by the spec. *Rejected:* moving the approval
sentence of one DMMH plan’s teaching methods (“Godkjenning av fagnotat
og presentasjon av utviklingsarbeid gjøres av faglærer, og vurderes som
godkjent/ikke godkjent.”) to coursework requirements: its wording occurs
in one plan, so it stays, as the known deviation of 2026-11-11 says; a
generic rule for “vurderes til godkjent/ikke godkjent” would also take a
pass/fail exam or placement out of its section. The placement reports’
approval in assessment (“Praksisrapport (praksisrapport vurderes til
godkjent/ikke godkjent).”) stays as part of the placement’s assessment.
*Consequence:* 3 reading lists go (one DMMH plan of 2019, two LDH plans
of 2026); on 20 pages per raw partition of every institution no other
section changes. *Since:* 2026-11-23.

**UiA and NIH: the prerequisites in the admission field join
prerequisites; its admission text stays out.** UiA’s field for
single-course students, “Opptakskrav hvis tilbudt som enkeltemne” (“om
tilbydd”, “Admission Requirement if given as a free-standing course”),
and NIH’s “Hvem kan ta dette emnet?” (“Admission to the course”), which
the heading map dropped whole as admission, often name the courses or
credits the course requires (“BE-110 Introduction to management
Accounting or equivalent in addition to Higher Education entrance
qualifications.”, “Individual course applicants must have completed 60
ECTS credits in outdoor studies to qualify for admission.”, “Emnet
bygger på LKI105 og LKI106.”). Both institutions now map these headings
themselves to `.admission`, read like Nord’s “Adgangsregulering”: only
the sentences that name a prior course, credits or a passed part and are
not admission join prerequisites, after the page’s own and without those
it already says. New admission wordings stay out, shared with the other
`.admission` fields: a degree named as the admission rule (“Opptakskrav
er bachelorgrad … (180 studiepoeng).”, “Krav til opptak er bachelorgrad
(180 studiepoeng) i helse- og sosialfag.”), a completed teacher
education without credits in a subject (“For enkeltemnestudenter:
fullført lærerutdanning …, samt ordinære forkunnskapskrav.”; “…, og
minst 60 stp i engelsk.” stays), the pointer “I tillegg må eventuelle
forkunnskapskrav vere oppfylte.”, who is pre-approved, and a bare
lead-in of up to six words left last (“I tillegg:”, “Recommended
prerequisites:”). *Why:* sections audit of the English-tree pages,
2026-11-25 (Codex): required prior study lost in 36 English plans (UiA
31, NIH 5); the Norwegian pages do the same. *Rejected:* changing the
shared heading map for every institution with these headings (UiO 14,000
pages, OsloMet 6,000, NMBU 3,500: their blocks hold registration
notices, “Eksterne søkere …” rules and, at NMBU, the credits and
workload, so each needs its own reading); mapping the field to
prerequisites whole (it is mostly programme lists, “Same admission
requirements as for the master’s programme …”, upper-secondary
subjects); keeping “Higher Education Entrance Qualification” out of a
sentence that also names a course (the spec keeps a sentence that names
both whole). *Consequence* (all raw pages of the 3,594 UiA and NIH
offerings with the field, HEAD against the new code): prerequisites gain
text on 256 UiA pages of 73 courses (on 23 of them the page had none)
and 20 NIH pages of 15 courses (9 had none); no page loses prerequisite
text, and no other section changes. Where the page already words the
same requirement slightly differently, both stay (“Bestått første år av
idrett, bachelorprogram.” and “Generell studiekompetanse og bestått
første år av idrett, bachelorprogram.”, 4 UiA pages). At Nord and UiT 39
distinct admission blocks change (the nynorsk pointer, one degree rule,
trailing labels such as “Recommended prerequisites:”). Some admission
rules written as credits stay, as elsewhere (“Minimum 180 studiepoeng
innen lærerutdanning”). `course_plan` and the plan ids do not change.
*Since:* 2026-11-25.

**UiA and NIH (both trees): NIH’s exam-forfeit gates, English
placeholders, Canvas pointers and exam-session sentences.** A sentence
that takes the right to the exam for want of coursework or attendance is
a gate and moves to coursework requirements (`.gate_sentence_regex`,
every institution: NIH’s “… and forfeit the right to take the final
examination (see below) if the group assignments are unsatisfactory.”
and “… mister retten til å gå opp til avsluttende eksamen dersom
arbeidskravene ikke er tilfredsstilt.” in teaching methods; UiT’s
“Student som ikke oppfyller arbeidskrav mister retten til å framstille
seg til eksamen.”), not the right to feedback or supervision.
Placeholders (`.placeholder_phrases`, every institution): a bare “No”,
NIH’s “No subjects (in the program / at program level).”, its English
archive notice “As we are in a transition phase between two systems, we
refer to the Study Handbook …” next to the Norwegian one, and “Core
reading for.” / “Reading list for” without their year. Logistics
(`.logistics_sentences`): UiA’s pointers to Canvas alone, on both trees
(“Nærmere informasjon gis i Canvas ved semesterstart.”, “Nærmere
informasjon om krav til mappen blir gitt i Canvas.”, “Please refer to
Canvas for more information.”), and its exam held both semesters for the
auditors’ grade requirement (“Due to grade requirements for state
authorised auditors, a regular examination will be held both autumn and
spring.”, “Av hensyn til karakterkrav for statsautoriserte revisorer
arrangeres det ordinær eksamen i dette emnet både høst og vår.”); NIH’s
submission period (“Prosjektoppgaven leveres i Wiseflow i en oppgitt
innleveringsperiode på slutten av semestret.”, also in English). *Why:*
sections audit of the English-tree pages, 2026-11-25 (Codex). A pointer
alone, an exam session and the exam system are out of the sections by
the spec; the Norwegian pages hold the same wordings, so one rule covers
both trees. *Rejected:* moving an approval-only item in assessment
(“Group assignment in the format of oral presentation during course.
Approved/not approved.”, NIH MAS449; “Participants submit individual
written essay of 6000-8000 words. Approved/Not approved.”, UiA) to
coursework requirements: the words alone do not tell a gate from a
pass/fail exam; a pointer sentence that also says something (“Approved
mandatory assignment, further information will be given in Canvas …”,
“Alle obligatoriske øvelser … må være godkjent, se Canvas for mer
informasjon.”) stays whole; a bare “Core reading.” (one plan) stays,
since “Core reading” also labels lists. *Consequence* (current build,
sections of the plans’ source pages): UiA loses Canvas pointers on 2,478
pages (coursework requirements 1,873 rows, assessment 903, teaching
methods 300) and the auditors’ sentence on 79; NIH loses “No subjects”
prerequisites on 26 pages, the archive notice on 31 reading lists, 3
bare labels and the Wiseflow sentence on 6; the forfeit gates move on
NIH 10, UiT 20, USN 6 and NTNU 2 pages; a bare “No” goes from 2 UiA
sections and 19 elsewhere (NLA 9, NTNU 3, HVL 2, Nord 2, HiVolda 1, INN
1, VID 1). On 2 pages per raw partition of every institution only UiA’s
pointer and auditor sentences change. `course_plan` and the plan ids do
not change. *Since:* 2026-11-25.

**Fjellhaug: the English layout’s assessment, attendance requirements,
the final assessment after the arbeidskrav, aid-list labels.** The pages
for courses taught in English put the assessment and the coursework
under one heading, “Exam and Assessment” (sub-headings “Course
Requirements:” and “Final Assessment:”), which now maps to assessment
(an exact row of the heading map; no other institution has the heading).
“Oppmøte og fravær” (also “(gjelder samlingsbasert BTM)”) and
“Attendance and absence” hold the attendance requirement for the final
assessment, the absence limit, its consequence and the alternative when
too few students enrol: coursework requirements by the spec (Fjellhaug’s
`section_headings`), as are the rarer wordings of “Organisering og
arbeidsmåter” teaching methods. The final assessment follows the
arbeidskrav in the same paragraph group, so the walk stayed in
coursework: a paragraph opening with “Sluttvurdering” (bold alone,
before a line break, or a sentence, “Sluttvurdering i emnet er
mappevurdering …”) and the exam table’s header row (first cells
“Vurderingsform”, “Varighet” or “Form of assessment”, “Duration”) now
switch back to assessment, with the grading sentence after them
(`.text_subheading_rules`, a sub-heading in all but markup). The aid
list’s heading, “Hjelpemiddeliste ved eksamen” (sic) or
“Hjelpemiddelliste ved eksamen”, is a label like “Hjelpemidler ved
eksamen”: it stays over its value (“Liste A”, “Ingen”), and with only
“N/A” under it both go. *Why:* close-out sections audit, 2026-11-25
(Codex and the headings of the whole build): the 48 plans with the
English layout had no assessment and no coursework section, 34 of the 67
plans with an attendance heading no coursework section, 7 of 17 sampled
plans their graded assessment in coursework, and “Liste A” stood bare.
*Rejected:* mapping the attendance headings for every institution (their
wording is Fjellhaug’s, and its bracketed variant only there); a
boundary at “Sluttvurdering” inside the joined coursework text (it would
also take a second arbeidskrav group of the page); taking the resit
sentences out (“Ved stryk avlegger studenten en tre-timers skoleeksamen
i perioden for ny og utsatt eksamen.”, “In case of “fail”, the students
are allowed to revise and resubmit their essay …”): they say what the
resit consists of, which stays at every institution. *Consequence* (all
429 raw pages of 2026, two harvests, before and after the change):
assessment gains a section on 108 pages (32 course codes) and changes on
209, coursework requirements gain one on 98 (30 codes) and change on
104, teaching methods gain one on 5 and change on 20; no section is
lost. Pages with assessment 316 → 424 and with coursework requirements
259 → 357; the coursework moved to assessment is the exam form, the
table and the grading sentence (200 lines), and 66 bare “N/A” go.
`course_plan` and the plan ids do not change. *Since:* 2026-11-26.

**Assessment labels “Grading scale”, “Vurderingsuttrykk”, “Permitted
Support Material”; NHH’s coursework validity rule, regulations pointer
and logistics.** The three headings join the `label` headings (with
“Karakterskala”, “Hjelpemidler til eksamen”): the heading stays as a
line over its value (“A - F”, “Pass/Fail”, “Calculator”), at every
institution that has them (“Grading scale”: DMMH, HVL, NHH, OsloMet,
UiO; “Vurderingsuttrykk”: FHS, HVL, NHH, OsloMet, Steiner, USN). At NHH
the stock sentence “Compulsory activities (work requirements) is valid
for one semester after the semester it was obtained.”, which many pages
give under both “Compulsory Activity” and “Assessment”, moves to
coursework requirements and is kept once (`.sentence_moves`); the
pointer to the exam regulations after the permitted aids (“All in
accordance with Supplementary provisions to the Regulations … Ch.4
Permitted support material https://…”, “Alt i henhold til Utfyllende
bestemmelser til Forskrift om fulltidsstudiene ved Norges
Handelshøyskole Kap 4 https://…”, “For details see …”, “See also:
Forskrift om …”) goes, with the aids heading when it is all there is
under it (`.section_noise`); and a hand-out or deadline stated alone
(“The assignment will be distributed in January.”, “The submission
deadline will be in April.”, “Submission deadline is 7 weeks after the
last lecture.”) and the stock resit rule (“Re-take is offered the
semester after the course was offered for students with valid compulsory
activities (work requirements).”) go as logistics
(`.logistics_sentences`). *Why:* NHH’s first sections audit, 2026-11-25
(Codex): a value without its heading does not say what it is, and the
spec keeps the grading scale and the aids with their heading; a rule for
coursework belongs with the coursework; a pointer alone, deadlines and
resit rules are out of the sections. *Rejected:* making the labels NHH’s
own (the label list is shared, and “Karakterskala” is already one
everywhere); taking out a sentence that also gives the time to do the
work (“The assignment will be distributed after the final lecture and
must be submitted within three weeks.”, “… and students have 4 weeks to
complete it.”: the duration is design). *Consequence* (all 864 raw NHH
pages of 2026): assessment changes on 836 pages: “Grading Scale” stays
on 626, “Permitted Support Material” on 222, “Vurderingsuttrykk” on 204;
the regulations pointer goes from 334 (the median assessment section 422
→ 250 characters); the validity sentence leaves assessment on 4 pages,
the re-take rule goes from 18 and a hand-out or deadline sentence from
20. Elsewhere only the label line is added, on pages where the heading
opened assessment on its own (25 pages drawn of each institution with
the heading): OsloMet’s “Vurderingsuttrykk” (all 25; some 31,000 raw
pages have it), Steiner’s (25; 138 pages), DMMH’s English “Grading
scale” (25; 73 pages) and USN’s (2 of 3); at UiO, HVL and FHS the
heading is a sub-heading inside assessment, which already kept it as a
line, and nothing changes. `course_plan` and the plan ids do not change.
*Since:* 2026-11-26.

**NMH: sub-headings in the plan body map only by their whole text.**
NMH’s plans put `h3`s under an `h2` for course topics (“Orgelkunnskap”),
exam parts (“Dokumentere gjennomført eksamenskonsert 1”), numbered
requirements (“1. Offentlige fremføringer”) and now and then a part of
the plan: the exam’s “Avsluttende vurdering” after the numbered
requirements under “Arbeidskrav” (KUNSTHO71B), “Pensum”,
“Pensumlitteratur” and “Anbefalt litteratur” under “Avsluttende
vurdering” (ALEX20). Read as text, the exam stayed in coursework and the
reading list in assessment. Now an `h3` after an `h2` is a sub-heading
that maps only by its whole text (`section_subheading_exact`; “Anbefalt
litteratur” joins NMH’s `section_headings`), and an unmapped one is a
line of the section it is in. Pages with `h3` headings and no `h2`
(PERFPRAK20, DANS22, PRAKSADM20 before autumn 2024) are read from their
text as before. *Why:* close-out sections audit, 2026-11-25. *Rejected:*
the substring patterns of the heading map for these `h3`s (they read
course topics and exam parts as learning outcomes and assessment); an
unmapped `h3` handing the text back to its `h2`’s section, as at other
institutions (UTHO20’s numbered requirements under an `h3` “Arbeidskrav”
inside “Organisering” fell back to teaching methods); every `h3` as a
sub-heading (the pages without an `h2` lost all their sections: 10 pages
in the first preview). *Consequence* (all raw NMH pages, before and
after): 232 pages and 456 section rows change, and no page loses section
text (the largest net change is -31 characters, ALEX20). Lines move from
assessment to the reading list (332), from course content to the reading
list (104), from coursework to assessment (83, the exam after the
requirements), from course content and coursework to practice (30; 15
pages gain a practice section), and 55 otherwise; heading labels now
read as headings leave the text (Pensum 111, Ny vurdering 76,
Avsluttende vurdering 43, Arbeidskrav 33, Praksis 15). PRAKSADM20 from
autumn 2024 gets course content (its “Innhold” text was in learning
outcomes). `course_plan` changes on 9 PIANO21 pages by one blank line
after the `h3` “Final assessment”, and their plan ids change. *Since:*
2026-11-26.

**Prerequisites keep the heading that says required or recommended.**
The headings that say whether prior knowledge is required or recommended
join the `label` headings (with “Karakterskala”, “Hjelpemidler til
eksamen”): “Krav til forkunnskaper/-ar”, “Forkunnskapskrav” (also “…
utover opptakskrav”, “… - emner”), “Anbefalte forkunnskaper/-ar”,
“Anbefalt forkunnskap”, “Tilrådde forkunnskapar”, “Absolutte
forkunnskaper”, “Obligatoriske forkunnskaper”, “Obligatorisk
forkunnskapskrav”, “Forutsatte forkunnskaper”, “Required/Recommended
prerequisite(s/ knowledge)”, “Recommended/Required previous knowledge”,
“Formal prerequisite knowledge”, “Obligatory prerequisites” and HVL’s
“Entry requirements”. Such a heading stays as a line over its text
(“Tilrådde forkunnskapar” over “Engelsk 1, 2, 3 og 4”); over only
“Ingen”, “-” or a pointer it goes with its text, since “Ingen” is the
placeholder in prerequisites it was before; a label line whose text the
cleanup takes (an admission sentence) goes too (`.drop_empty_labels()`).
The admission fields that join prerequisites keep the label of what they
keep (“Krav til forkunnskaper: BSY-100”, LDH, Barratt Due; AHO’s
“Recommended previous knowledge.”). “Forkunnskaper”, “Forkrav” and
“Prerequisites” only name the section and stay out. *Why:* the coding
project (2026-11-26) could not tell whether a bare list (“Engelsk 1, 2,
3 og 4”) is required or recommended: in the teacher-ed frame of
2026-11-25 none of 1,108 HVL, 864 NTNU, 620 HiØ and 557 UiB plans with
such a heading kept it; the spec has the harvest deliver the qualifying
headings as the page words them (`course_plan_spec.md`, “Prerequisites”,
which now says so; its known deviation is removed). *Rejected:* a
required/recommended code per line (a coding category, not the
harvest’s); only the “recommended” headings (at NTNU, Nord, OsloMet, UiA
and UiS “Forkunnskapskrav” is the required half of the pair, so text
above an “Anbefalte forkunnskaper” line would stay unmarked); keeping
“Ingen” under a label (it would add a prerequisites section of only
“Krav til forkunnskaper / Ingen” to many plans that have none today).
*Consequence* (`preview_change()`, 4 pages per raw partition of every
institution but UiT and Samas, at most 1,296 pages): prerequisites
change on 421 pages at 22 institutions (NTNU 57, UiB 54, HiØ 46, UiS 44,
DMMH 31, Hivolda 27, HVL 26, HiMolde 25, Nord 21, …); the heading lines
added are mostly “Forkunnskapskrav” (158), “Anbefalte forkunnskaper”
(153), “Krav til forkunnskaper/-ar” (64), “Forkunnskapskrav - emner”
(27, DMMH) and “… utover opptakskrav” (23, HiØ). No line of plan text
leaves a section: lines lost are “Ingen” under a label (3) and the
admission fields’ values, which come back with their label. A short
prerequisites section of labels and short values (“Anbefalte
forkunnskaper / Etter avtale med Instituttet / Forkunnskapskrav / …”,
NTNU) is no longer read as a list of headings (`.is_heading_list()`).
`course_plan` and the plan ids do not change. *Since:* 2026-11-26.

**Small section fixes of the 2026-11-26 re-audit.** (1) HiMolde SYD204:
numbered requirements written as list items (“Arbeidskrav I”) over a
bold title keep title and text in coursework requirements (before, all
but “Arbeidskrav I” fell back to teaching methods; 5 pages); a numbered
list item in coursework now acts as a `keep` sub-heading. (2) NMH
DISTUD78: with `section_subheading_exact`, an `h3` “Praksis” is a part
of the `h2` it is under, so under “Arbeidskrav” its text stays in
coursework requirements and is also practice (11 pages). Rejected: a
practice sub-heading inside coursework at every institution, which would
move 477 OsloMet and 16 HVL “Praksis” parts that mostly describe the
practicum. NMH’s other `h3` “Praksis” (INSTENS20, 3 pages, a part of the
course under “Innhold”) now stays a line of course content instead of
opening teaching methods. (3) Fjellhaug BTM2506: “… undervisningstimer i
form av forelesninger og seminarer med obligatorisk oppmøte, …”
describes the teaching and stays in teaching methods (the attendance
rule’s exception for a list of teaching forms now also takes “i form av
… med obligatorisk”; of 1,830 “i form av” sentences in teaching methods
and coursework, only this one changes); its absence limit (“… som ikke
må ha et fravær på mer enn 30%”) stays in teaching methods, a one-course
wording. (4) Placeholders: a reading list that is only its label
(“Pensum.”, “Pensumliste”, “Pensumlitteratur”, “Litteraturliste”,
“Reading list”; in the 2026-11-26 build NIH 12, NTNU 75, UiT 69, UiB 24,
Hivolda 13, HiMolde 3 rows), NHH’s “Se de engelske sidene for
emnebeskrivelse” (SOL23) and NHH’s unfilled template (“Læringsutbytte på
bokmål”, “Tekst om hva du lærer”) of the test course TEST “Testemne”:
with no section left, their pages are shells and get no plan, as the
spec has for a pointer to the English page and a page of placeholders.
*Why:* close-out sections audit of 2026-11-25 and re-audit of
2026-11-26. `course_plan` does not change. From 2026-11-27 the
empty-label and placeholder checks also run after anonymizing, which can
take the text under a label: in that build UiS loses 5 prerequisites
rows of “Forkunnskapskrav / Ingen” over a PDF page break (4 plans), NIH
14 reading lists that were only “Pensum høsten 2022” (the anonymizer
takes “høsten 2022” as a semester label), and 59 UiT offerings of
2012-2019, whose page is only “Om emnet / Forkunnskapskrav / Ansvarlig
enhet”, lose their plan as shells. *Since:* 2026-11-26.

**A reading list that only says when or where the list comes, or that
there is none, is a placeholder.** “Pensumliste vil foreligge innen 15.
juni”, “For emner som starter om høsten, vil pensumliste foreligge 15.
juni. …”, “Pensum publiseres i Blackboard ved oppstart av emnet”,
“Litteraturliste foreligger ved semesterstart.”, “Pensum kommer
senere.”, “Det er ikke noe pensum knyttet til mastergradsoppgaven.”,
“Reading list will be published in Leganto.”, “Syllabus and reading list
will be announced prior to course start.” leave the sections when they
are the whole section, or a line of their own before the list
(`.placeholder_phrases`); they stay in `course_plan`. What follows the
phrase may only say where or when (60 characters, no digits but a
date’s), so a text that also gives the size (“Pensum er på ca. 1000
sider.”), a reference, what the material is (“Pensum foreligger i
kompendier og bøker:”) or a condition (“Det er ikke pensum knyttet til
faget, men studenten må …”) stays whole. *Why:* by the spec placeholders
and pointers with nothing more are in no section; a check of the reading
lists on 2026-11-28 found these wordings in 238 of UiT’s 889 teacher-ed
reading lists. *Rejected:* a rule for UiT’s wordings only (NTNU, HiØ and
others write the same with “publiseres”); a longer free tail after the
phrase (the sections are squished before the test, so a reference on the
next line without a full stop would go too). *Consequence* (build of
2026-11-28): reading-list sections dropped, teacher-ed frame UiT 240
(889 to 649; median length 728 to 2,004 characters), NTNU 9, HiØ 5; all
frame NTNU 797, UiT 652, HiØ 64, UiB 15, NMBU 8, HiMolde 3, NHH 2, AHO
1, USN 1; a leading placeholder line goes before a real list in about
100 more (mostly NTNU, “Publiseres i Canvas ved oppstart av emnet.” over
“Lenke til pensumliste i Leganto”). No other section and no
`course_plan` changes (`preview_change()` on these pages and on a sample
of UiT and NTNU). *Since:* 2026-11-28.

**Barratt Due: the PPU degree requirement, stock resit rules, the
electives’ admission rule.** The PPU plans’ prerequisite field “Krav til
forkunnskaper: Bachelorgrad i musikk og Opptak til Praktisk-pedagogisk
utdanning” now joins prerequisites whole: a sentence that joins a degree
in a named subject to the admission names both prior knowledge and
admission, which the spec keeps whole (`.admission_prerequisites()`,
shared; before, the degree rule dropped it as admission). A bare degree
or a bare admission (“Opptak til …”) stays out. The stock resit rules
under “Ny vurdering” leave assessment, as logistics by the spec: the PPU
plans’ “Den delen som ikke er bestått må gjennomføres på nytt. Deretter
gis det ny samlet vurdering.” (kept on 2026-11-21 as saying what the
resit is), “Studenten må gjennomføre hele eller deler av emnet på nytt.”
and “Individuell vurdering av faglærer/seksjonsleder”
(`.logistics_sentences`); resit lines that say what the resit consists
of stay (“Ny muntlig eksamen.”, “Ny innlevering av refleksjonsnotat,
repertoarrapport og ny praktisk eksamen.”). The elective chamber-music
courses’ admission rule in course content (“Opptak i emnet forutsetter
at kriterier som besetning og repertoar oppfylles på bakgrunn av
søkermasse og tilgjengelig undervisningsressurs.”, KAMFOR5100 and
KAMP5100) is admission and goes on the section side; `course_plan` keeps
all of these. *Why:* sections audit of 2026-11-23 (Codex): DID1’s
prerequisites missing; resit rules recurring in assessment; elective
admission in course content. *Rejected:* removing these in `course_plan`
(`exclude`/`post_fn` may cut only personal data and boilerplate);
dropping SPIN5110’s priority and allocation sentences (“Avgangsstudenter
prioriteres. Fordeling skjer forøvrig …”) and its other one-off mixed
text: their wording occurs in one plan, so they stay, as the known
deviation of 2026-11-11 says; keeping a degree without a course code
anywhere (the degree rule takes UiT’s and others’ programme admission
out). *Consequence* (all 88 Barratt Due pages of the 2026-11-23 run,
HEAD against the new code): prerequisites are new on the 4 pages of DID1
and PED1; assessment loses a resit sentence on 30 pages of 16 courses
(PPU rule: 8 pages of DID1, DID2, PED1 and PED2; repeat rule: 18 pages
of 10 courses; resit assessor: 4 pages of SGRU1300 and SGRU2300); course
content loses the admission rule on the 4 pages of KAMFOR5100 and
KAMP5100. No section of another institution changes (5 pages per raw
partition of every institution). `course_plan` and the plan ids do not
change. *Since:* 2026-11-23.

**Resit and examiner rules stay in assessment at UiT, NTNU, Nord and
FHS, a known deviation from the spec.** The spec puts resit,
postponement and examiner rules outside the sections; the sections audit
of 2026-11-05 found them in the assessment of these four (“Det er adgang
til å kontinuere for studenter med studierett, jf. …”, “Eksamen
sensureres av to sensorer.”). *Why they stay:* their wordings vary from
course to course and often share a sentence with what the resit consists
of, which is assessment design. *Rejected:* a rule per wording (many
guards, each a risk of cutting design); dropping any sentence with a
resit word (takes the resit’s form). *Consequence:* listed under “Known
deviations” in `course_plan_spec.md`; the sections do not change.
*Since:* 2026-11-06. The same holds at HVL, INN, MF, NMBU, OsloMet,
Steiner, UiB, UiO, UiS and VID (and HiOF): their stock sentences leave
assessment since 2026-11-09, and the rules worded once or sharing a
sentence with the design stay (“Oppgaven vurderes av intern og ekstern
sensor på grunnlag av læringsutbyttebeskrivelser for emnet.”, HVL; “Hvis
oppgaven vurderes til karakteren F, ikke bestått, kan kandidaten levere
ny oppgave til angitt frist.”, Steiner). *Why:* the sections audit of
2026-11-08 found them at each; they are extraneous text that does not
hide the design. *Rejected:* a rule per wording (user 2026-11-11: not
crucial, and the code should stay short). *Since:* 2026-11-11.

**UiB: “Utfyllende kursomtale” is teaching methods, “Utfyllende
semesteromtale” course content.** Two UiB fields were in no section. The
ph.d. courses’ “Utfyllende kursomtale” (366 pages), after “Kursinnhold”,
mostly says how the course is run (seminars, lectures, hours,
attendance; about 60% of its pages), at times describes the content
(about 30%: “GCP er ein internasjonal etikk og vitskapleg
kvalitetsstandard …”, a meta-analysis course’s “Objectives” and
“Content”); these pages have no other teaching heading. KMD’s
“Utfyllende semesteromtale” (274 pages, from 2022) describes the module
taught that semester (its theme, focus area and work), next to the
course’s own “Mål og innhold”. *Why:* found among the unmapped headings
with plan text while fixing the section errors the coding project’s
quality check of the 2026-12-01 hand-over reported. *Rejected:* course
content for both, as FHS’s “Utfyllende informasjon om emnet” (the ph.d.
pages would keep no teaching methods while their content text is already
under “Kursinnhold”); leaving them in no section (loses the teaching
methods of the ph.d. courses and the module descriptions); a sentence
rule per wording. *Consequence:* of 557 pages (70 courses), 313 gain
teaching methods and 17 longer, 203 longer course content, 83 gain
coursework requirements (the attendance lines, “Participation in
lectures (requirement 80 % attendance)”, move there as from any teaching
text); a content description in the ph.d. field is teaching methods, and
a teaching sentence in the module text course content, known deviations
of the kind below. The notice “Utfyllande semesteromtale for komande
semester vil bli publisert så snart som råd er.” (36 pages) and “Sjå den
engelske kursomtalen.” are placeholders. `course_plan` and the plan ids
do not change. *Since:* 2026-12-01.

**A mixed paragraph under a mapped heading stays with its heading, a
known deviation from the spec.** The spec files text by meaning,
whatever the heading. Where a heading is mapped right but one of its
paragraphs holds another section’s text in a wording found in one course
only, the paragraph stays: teaching sentences under “Kort om emnet” (NIH
LKI236, UiO NOR4515 and PROMO4) or “Mål og innhold” (UiB INF367), thesis
design in course content or coursework (NMBU M30-LUN, OsloMet SSA5910,
Steiner M-PEL2.2, UiB LOGO345), aims written as outcomes under the
content heading (INN SOSP3002), subject descriptions in learning
outcomes and capability sentences in course content (MF PPU1010,
RL5075), practice assessment under “Gjennomføring av praksis” (UiO
HIS4015L). *Why:* rare: 9 one-off wordings in the 280 plans of the
sections audit of 2026-11-08, a sample skewed to suspects; a sentence
rule per wording costs code and maintenance for one course each.
*Rejected:* a sentence move per wording (moves stay for wordings that
recur over many plans, as for HiVolda and FHS below). *Consequence:*
listed under “Known deviations” in `course_plan_spec.md`; the sections
do not change; such a section may hold a sentence of another section’s
meaning. *Since:* 2026-11-11 (user decision).

**HiVolda and FHS: a prior course in coursework or course content is a
prerequisite.** HiVolda’s Didaktikk 2 courses open their coursework
requirements with “Bestått didaktikkemne 1.”; FHS writes in the course
content which courses a course builds on (“Emnet bygger på ING1502
Matematiske metoder 1.”, “The course is based on ING1501 …”). Both move
to prerequisites (`.sentence_moves`); an FHS sentence that names no
course code, or goes on about the course (“… og skal gi studentene …”,
“… og vil gi studenten …”), stays. *Why:* the sections audit of
2026-11-05. *Rejected:* any “bygger på” sentence (many describe the
subject: “Dette temaet bygger på de to andre temaene …”). *Consequence:*
89 HiVolda plans and 102 FHS plans gain prerequisites (the sentence
leaves coursework or course content). `course_plan` and the plan ids do
not change. *Since:* 2026-11-06.

**Outgoing progression rules are in no section.** What passing this
course permits later is no prior knowledge for it: “Emnet må være
bestått for å kunne fortsette på Kunst og Håndverk 2 (GLU 1-7).”, “Må
tas for å fortsette med masterfag …”, “Studenten må stå i emnet for å
kunne fortsette på …”, VID’s “Emnet må være bestått for å kunne starte
på avsluttende praktisk-teologisk utdanning (APTU).” and “Studenter kan,
ved å gjennomføre dette emnet og emnet … gå videre til …”. The sentence
leaves every section, and a colon-ended rule takes the course list it
introduces. A sentence that names a course first (“En må ha fulgt Kunst
og håndverk 1 for å kunne fortsette på Kunst og håndverk 2”) goes only
when that course is this one by its title; in the later course’s plan it
is a prerequisite and stays, and so do rules for later study that name
earlier courses (“Studenten må ha bestått Norsk 1 og gjennomført Norsk 2
for å kunne starte på emner i syklus 2.”). The spec’s prerequisites now
say this. Also: NMBU’s and NTNU’s “Emnet er obligatorisk for studenter
(som er) tatt opp …” is admission and leaves prerequisites. *Why:* the
sections audit of 2026-11-08 found NLA’s “Progresjonskrav” (mapped to
prerequisites) to be the whole prerequisites row of its arts-and-crafts
plans. *Rejected:* a heading rule for “Progresjonskrav” (some hold real
requirements: “Norsk 1.”); moving the rule to another section (the spec
puts it in none); UiO’s “Opptak til emnet” as admission text whose
prerequisite sentences join the section, to keep “Opptak på emnet
forutsetter … at 80-gruppen i geofag er fullført.” (five lektor theses
in a sample of 30 UiO pages per year, but 13 other plans gained place
counts, joint admission and pointers, since a course code counts as a
prerequisite). *Consequence* (re-cleaning the plan sections of
2026-11-06, all frames, without the title form): 151 prerequisites
sections of 148 NLA plans lose the rule (56 held nothing else and go),
and 18 sections of other plans lose it from course content or assessment
(USN 5, UiT 5, Nord 4, NTNU 2, VID 2); the admission sentence leaves 12
prerequisites sections (NTNU 10, NMBU 2). `course_plan` and the plan ids
do not change. *Since:* 2026-11-08.

**Placeholders are dropped** (“Ingen”, “-”, “Se fagplanen.”,
reading-list pointers; since 2026-10-01). From 2026-10-29 the list also
holds HVL’s “\_” and bare “Ja” (“Ja, vert spesifisert i semesterplan ved
semesterstart”) as coursework, OsloMet’s “Ingen info”, Volda’s “Sjå
pensumliste for emnet her”, NLA’s “Follow this link for reading list and
academic resources.” and “Litteratur og faglige ressurser finnes her.”,
UiT’s older reading lists “Ta kontakt med instituttet/fakultetet”, “Se
hjemmeside.” and “Available on request”, HiOF’s “Ny pensumbok
vurderes.”, and the coursework answers that there is none (“Ingen
arbeidskrav i emnet.”, “Det er ingen arbeidskrav knyttet til emnet.”,
“Ingen arbeidskrav eller obligatorisk aktivitet.”, “No coursework
requirements.”), which say the same as “Ingen” under the coursework
heading. UiT’s Leganto notice and the list’s title (“Du kan se og få
tilgang til deler av pensum via Leganto. Pensumliste for LER-3101 …”)
are widget text: the list itself is loaded by a script and is not on the
page. A placeholder paragraph after a section’s own text goes too,
outside assessment: the empty part that follows it (“Ingen.”, “None.”,
“Se studieplan for praksis.” from NLA’s Praksis part after the teaching
methods; “Ingen” from an empty field after the prerequisites or
coursework at HiOF, Nord, USN and UiB), when the text before it ends a
sentence. *Why:* by the spec a part whose only text says that it is
empty or elsewhere is not a section (pilot sections audits, 2026-10-17
to 2026-10-22). *Rejected:* keeping “Ingen arbeidskrav i emnet.” as a
statement (the spec drops “Ingen” under the same heading, so the two
would differ only in wording); stripping a trailing “Ingen” in
assessment, where it may answer an aids label. *Consequence:*
re-cleaning the build of 2026-10-29: UiT keeps about 880 of its 4,351
reading-list sections (3,467 held only the notice and title), Volda
loses 166 of 238 and NLA 90 of 1,155; about 460 coursework sections go
(OsloMet 218, HiOF 93, NLA 82, HVL 43); about 2,000 teaching-methods
sections lose a trailing placeholder (NLA 1,360, HiOF 395). Still kept,
though the spec covers them: “Ingen forkunnskaper.”-type prerequisites.
Also from 2026-10-29 (later the same day): a reading list that only says
it comes later or on the learning platform (“Endelig pensumliste legges
ut på Blackboard før studiestart. Den kan også søkes opp på Innsida.”,
“Endelig semesterplan og pensumliste legges ut på den digitale
læringsplattformen før studiestart.”, “Oppgis ved semesterstart”,
“Pensum oppgis ved semesterstart”, “Se pensumliste.”) is no section, and
as a leading line before references it goes from the list. A sentence
that says something about the literature stays (“Litteraturen er basert
på matematikkdidaktiske forskningsartikler og oppgis ved
semesterstart.”, “Kursmaterialet er hovedsakelig vitenskapelige artikler
skrevet på engelsk. Endelig pensumliste …”). Re-cleaning the build: NTNU
905 reading lists go and 4 lose a leading line, HiOF 31 and 11, UiT 1.
`course_plan` and the plan ids do not change. *Since:* 2026-10-29.

**A section that only copies an earlier one goes.** When a section’s
whole text, whitespace aside and at least 100 characters long, equals an
earlier section’s on the same page, the later one is dropped. The pages
themselves copy it: KHiO’s RE305 repeats its teaching methods under
“Vurdering”, DA502 its learning outcomes under “Undervisning og
læringsformer”, INN’s PUB3000 its course content under the teaching
methods. *Why:* the copy says nothing about its own part, so by the spec
it is no section; RE305’s page has no assessment of its own (sections
audit of 2026-11-15). *Rejected:* a KHiO-only rule (INN has the same
defect); no length floor (short values that two sections each state,
NTNU’s “Individuelt.” as prerequisites and reading list, FHS’s “Må
bestås”, UiS’s “Må ha bestått all tidligere praksis.”, are not copies);
dropping a section that only begins with another’s text (in a survey of
about 5,900 pages the six such pairs were a lead sentence or a first
label repeated, not a copied section). Practice is exempt, since it
copies its heading’s section by design. *Consequence:* all 878 KHiO
pages: 4 lose a section (2 courses, 2 offerings each); a sample of about
5,000 pages at 25 other institutions: 1 (INN). `course_plan` and the
plan ids do not change. *Since:* 2026-11-16.

**Prerequisites written inside the course description are
prerequisites:** a “Forkunnskapskrav” label in course content (UiT’s “Om
emnet”, two MF courses) takes the paragraph it names to prerequisites.
At UiT that paragraph is almost always “Jf. opptakskrav og
progresjonskrav i studieplanen …”, a pointer to the programme’s
admission rules, which is dropped like other admission text, so most UiT
plans lose it from course content without gaining a prerequisites
section. *Rejected:* treating the label as a sub-heading (the course
description continues after the pointer and would be filed as
prerequisites). *Since:* 2026-10-07.

**Nord’s short description is course content:** the lead paragraph above
the accordions (pages from 2019 on) opens course content, without the
title and course code above it; “Se kursinnhold.” there is a
placeholder. A paragraph of 40 or more characters that a section repeats
is kept once (Nord’s lead is often the start of “Beskrivelse av emnet”;
UiS PDF plans repeat their lead sentence). *Rejected:* filing all text
before the first heading as course content (would take in the title and
code). *Since:* 2026-10-07.

**OsloMet teaching methods that only say “Se fagplanen.”** take the text
of the subject’s Fagplan on the same page (“Fagets arbeids- og
undervisningsformer”), marked “Se fagplanen. Fagplanen sier: …”: 163
plans. *Why:* the emneplan delegates the teaching methods to the subject
plan, which applies to the course. *Since:* 2026-10-06. Since 2026-11-29
also on pages that write the Fagplan’s part labels as plain paragraphs,
not bold (most 2020 pages, some to 2025: 46 teacher-ed plans had no
teaching methods, and their Fagplan parts on practice made no practice
section): a configured label written so marks the page, and on it the
Fagplan’s recurring part labels (the configured ones, the stop labels
and a list of the others, such as “Forskningsforankring”, “Digital
kompetanse”, “Utvikling av endringskompetanse”) end a part. The same
rule cuts back the teaching methods of pages that mix bold and plain
labels, which ran on through the Fagplan’s cross-subject themes
(M1GKP2100 2020: 6,285 characters). A text the page gives under both
practice labels goes in once. *Rejected:* ending a part at any short
heading-shaped paragraph (cut the lists a part gives as paragraphs:
M5GMU2100’s teaching methods lost its hours per subject, “Metodikk”,
“Klassesang”, and its “Studietur” paragraph); filling from the course
pages that only point to another course’s Fagplan (97 plans: the text is
not on the page).

**OsloMet’s pointer to the course that holds the Fagplan leaves the
sections:** “Fagplanen tilhørende dette emnet er lagt på emne MGMU4100
Musikk og musikkdidaktikk 1.” (and “som høyrer til dette emnet”, “lagt
til emne”, “som tilhører masterprogram i grunnskolelærerutdanning”)
opened course content in 167 teacher-ed plans; by the spec a pointer is
in no section. `course_plan` keeps it. *Rejected:* reading the other
course’s Fagplan into the plan (another page, another version). *Since:*
2026-11-29.

**OsloMet coursework requirements take the Fagplan’s rules for
coursework and attendance:** when the page holds the subject’s Fagplan,
its parts on coursework and attendance (“Arbeidskrav”, “Obligatorisk
deltakelse”, “Faglig aktivitet med krav om deltakelse” and the like)
join the course’s own coursework section after “Fagplanen sier:”, up to
the label of the next part (exam forms, suitability, grading): 250
plans. *Why:* the Fagplan sets these rules for all its courses
(deadlines, valid absence, resubmission, usually 80 % attendance with
compensatory work), and the course’s section often points to it
(“beskrevet i den innledende delen av fagplanen”). Before, they were
only in `course_plan`: in 167 plans, the absence rules were in no
section. *Rejected:* keeping them out of the sections as text not
written for the course (the coders read the sections); giving a course
without coursework of its own a section from the Fagplan alone
(practicum courses whose sections only point to the Fagplan keep none,
below). *Since:* 2026-10-15 (user decision).

**OsloMet practicum courses (M1GP/M5GP) whose sections only say “Se
fagplanen.” have no sections** (45 of 105 practicum plans; the others
have text of their own and get its sections): the page’s Fagplan is the
programme’s practicum plan for all study years, with no markup
separating the years. Their plan text keeps the whole page, which the
coders read where a section is missing. *Rejected:* reading the whole
practicum plan into each course, or slicing it by year (fragile).
*Since:* 2026-10-02. Confirmed 2026-11-11 (user), after the sections
audit of 2026-11-08 asked to read it: the Fagplan is not a course plan
but a layer between the programme plan and the course plans, for the
subject’s progression over the study years.

**Stock resit, appeal, examiner and pointer wordings leave the sections
(UiT, NTNU, UiS, USN, Nord; UiA’s lab attendance and UiT’s FoU group
size move).** After the coding project read 109 plans of the dev release
(2026-11-29), the stock wordings that the spec puts in no section go
from the sections at five institutions: UiT’s resit, postponement,
registration and thesis-deadline sentences (“Ved karakter F/ikke bestått
tilbys kontinuasjonseksamen i begynnelsen av påfølgende semester.”, “Ved
gyldig forfall tilbys utsatt eksamen …”, “Frist for oppmelding til
kontinuasjonseksamen er 15. januar …”, “Innleveringsfrist er 15. mai i
vårsemesteret og 1. november i høstsemesteret.”, also in nynorsk), with
the label “Kontinuasjonseksamen” when nothing is left under it; NTNU’s
resit pointer (“Ny/utsatt eksamen blir gjennomført i samsvar med
gjeldende studieforskrift ved NTNU.”) and appeal rules (“Studenten kan
framsette klage på sensur …”, “Det er anledning til å klage på
delvurderinger i emnet …”); UiS’s “Eksamenssystem WISEflow” line; USN’s
examiners stated alone (“Intern og ekstern sensur.”, “Vurderes av
faglærer og sensor.”), its notice “Endringer i emneplanen kan
forekomme.” and its practice-plan pointers (“Fremkommer av
studieprogramplan.”, “Følger utdanningens praksisplan.”, “Emnet skal
gjennomføres i samsvar med emneplan i praksis.”, “Ikke relevant.”);
Nord’s programme placement in prerequisites (“Emnet er en integrert del
av Sørsamisk grunnskolelærerutdanning 1-7.”) and “ingen formelle
forkunnskapskrav bortsett fra generell studiekompetanse”. UiS’s
source-use and AI rules under “Kildehenvisning og KI” move from
coursework to assessment, UiA’s “Praktisk undervisning i form av lab,
felt og prosjektarbeid krever minimum 80 % deltakelse.” from teaching
methods to coursework requirements, and UiT’s “FoU-oppgaven skal normalt
skrives i gruppe på inntil tre personer. Det kan søkes om å få skrive
individuell oppgave.” from course content to assessment, a recurring
wording (29 plans) that states group work, which the coders read from
assessment only. A sentence the target section already has with other
punctuation is not appended again. *Why:* by `course_plan_spec.md` resit
and appeal rules, the examiner arrangement, exam systems, pointers and
programme placement are in no section, and the coders found these
wordings in the assessment they code. *Kept:* what the resit consists of
(“Arbeidene kan fremlegges for ny sensur i bearbeidet eller supplert
form.”, “Ved karakteren F/ikke bestått på gruppeeksamen, er det
individuell kontinuasjonseksamen.”), the parts as separate assessments
(“Delvurderinger kan tas opp eller forbedres enkeltvis.”, “For å bestå
emnet, må alle deler være bestått.”), an exam system that says what the
exam is (“Eksamenssystem Papirbasert”), a placement that names a prior
course (“Faget er en integrert del av Grunnskolelærerutdanning 1-7, og
Norsk 1B (NOR1003) er en fortsettelse av Norsk 1A (NOR1002) …”), and
Nord’s assessment semester on the line of the design (a known
deviation). *Rejected:* a rule for each resit or appeal wording that
occurs in a few plans (the spec’s known deviation stands for them);
removing “Ikke relevant” only outside assessment (under “Hjelpemidler
til eksamen” it says as little as “-”, and both lines go). *Consequence*
(counted by applying the rules to the plan sections of 2026-11-28,
teacher-ed frame): UiT 1,254 assessment sections lose stock sentences;
NTNU 473 lose appeal sentences (99 of them in teaching methods) and 151
the resit pointer; UiS 122 the exam-system line; USN 91 examiner
sentences, 84 the notice, 306 plans a pointer (62 practice sections, of
a pointer only, go); Nord 24 plans (9 prerequisites sections go); UiA 21
sentences move, UiT 29, and UiS’s “Kildehenvisning og KI” in 25 plans.
No other institution’s sections change. *Since:* 2026-11-29.

**UiS’s guidance on AI as study support is teaching methods, whole.**
UiS’s pages for 2026 have a block “Bruk av KI som studiestøtte i
studiearbeidet” (on English pages “Using AI to support learning and
study activities”), mostly right after the working methods: how students
may use AI to learn the subject, often closed by a sentence on assessed
work (“All bruk av KI i vurdert arbeid skal følge emnets retningslinjer
…”). The heading was not in the heading map, so its text was only in
`course_plan`. Now the whole block is in teaching methods, with its
heading as a line. *Why:* it is about the study work and stands with the
working methods; the heading tells the guidance from the teaching
itself. *Rejected:* assessment, which holds the rules for the use of AI
in the exam (“Kildehenvisning og KI”, NMBU’s “Om bruk av KI”): the block
is mostly not about the exam; splitting off the last sentence to
assessment: it only points to the course’s rules or says that the use
must be declared, and is worded for each course. *Consequence* (the
plans of the build of 2026-12-02, all courses): 344 UiS plans, all of
2026, gain the block in teaching methods (317 with the Norwegian
heading, 27 with the English one); 30 of them had no teaching methods
before: 3 that state none, and the 27 English pages, whose working
methods come in with the next entry. Two plans whose block only forbids
AI in the reflective part of the report (ENP300, PET695) follow the same
rule. No plan in the teacher-ed frame has the block, and no other
section or institution changes. *Since:* 2026-12-15, in the data from
the next build.

**UiS’s “Method of work” is teaching methods, and the AI rule under “Om
KI:” and the nynorsk labels is assessment.** UiS’s English pages head
the working methods “Method of work”, which was not in the heading map,
so their text was in no section. The stock text on independent work,
source use and AI in exams was moved from coursework to assessment only
under “Kildehenvisning og KI” on web pages (2026-11-29); now also under
“Om KI:”, “Kjeldehenvising og KI” and “Kjeldetilvising(ar) og KI”, and
in UiS’s PDF plans. The label stays as a line. *Why:* the same text
under another label belongs in the same section, and the spec puts rules
for the use of AI in assessment. *Kept:* a requirement after the AI text
stays in coursework (“Forberedelser og gjennomføring av praksis er
obligatorisk.”, MGL1064). *Rejected:* moving the same stock text where
it has no label (58 coursework sections of 2026, 8 in the teacher-ed
frame): it stands between the rules for the coursework, and in 15 of
them attendance rules follow it. *Consequence* (the plans of the build
of 2026-12-02): 44 plans of 2026 get the text under “Method of work” in
teaching methods, none in the teacher-ed frame, 17 of them without the
AI guidance above; in 27 plans (24 in the teacher-ed frame) the AI text
moves from coursework to assessment: 17 under “Om KI:”, 6 under the
nynorsk labels, 4 PDF plans of 2025 under “Kildehenvisning og KI”.
*Since:* 2026-12-15, in the data from the next build.

**A sentence that opens with a share ends the sentence before it.** The
section rules move requirements sentence by sentence, but a sentence was
split off only before a capital, so “Individuelt arbeid og praktisk
utprøving. 70% obligatorisk fremmøte i emnet.” (UiA PED426-PED429) was
one sentence: the attendance requirement took the teaching sentence
before it into coursework requirements, and the teaching methods lost it
(“The instruction will be a mix of lectures, assignments, group work and
discussions. 75% attendance is mandatory …”, HiMolde; “Forelesninger og
øvinger. 75% av regneøvingene kreves …”, NTNU). Now a sentence also ends
before a share (“70%”, “80 prosent”, “90 percent”) after a word of four
letters or more or a “)”; not after an abbreviation (“min. 80%”, “ca.
50%”, “dvs. 100%”, “hhv. 20 %”, “maks. 20 %”). A share “av disse” that
is a requirement only with the sentence that names what it counts takes
that sentence along, as before the split (“I løpet av kurset blir det
gitt kortere oppgaver/øvelser … 70 % av disse skal være besvart for å
kunne gå opp til eksamen.”, UiT; also “Det gis 12 øvingsoppgaver. Av
disse må minst 8 være bestått før …”, NTNU, which stayed in assessment).
*Why:* reported by the coding project for the release data-2026-12-18;
the spec puts teaching forms in teaching methods and the attendance
requirement in coursework requirements. *Rejected:* taking the sentence
before along for any back-reference (“på disse”, “i desse”) or a share
further in (“der 8 av disse må …”): in a preview that moved a grading
rule (FHS), a course description (UiB) and “Frivillig nettbasert
øvingsopplegg.” (NTNU) into coursework requirements. *Kept:* a bare
share under “Praksis” (“I emnet inngår 9 uker praktiske studier. 90 %
tilstedeværelse.”, Nord SYK348H) now stays there, apart from the
requirement after it, which moves. *Consequence* (`preview_change()` on
the 965 plans with a share after a sentence end or a share “av disse”,
latest offering of each): 299 plans change, NTNU 192, UiT 49, UiA 17,
UiO 17, Nord 9, USN 7, HVL 4, HiMolde 4. In the build of 2026-12-20, 9
plans of the teacher-ed frame change against the release
data-2026-12-18: UiA PED426-PED429 and the four versions of Nord ENG2002
in teaching methods and coursework requirements, and NTNU MGLU4106-A,
whose stock “Spesielle vilkår: Obligatorisk aktivitet fra tidligere
semester kan godkjennes av instituttet.” was glued to “75% obligatorisk
oppmøte …” and now stays in assessment, where the page has it (as in 209
other NTNU plans), while the attendance moves. In 194 of 214 changed
teaching methods a teaching sentence comes back; an attendance share
that stood alone after teaching text moves to coursework requirements
(“80% tilstedeværelse ved undervisningen er obligatorisk.”, Nord
ENG2002); a workload sentence that was glued to an attendance share is
now dropped as the expected workload stated alone (UiA, “Emnet har et
forventet arbeidsomfang på ca. 405 timer.”). *Since:* 2026-12-20, in the
data from the next build.

**Attendance in the course up to the placement is no placement
attendance.** Compulsory attendance stated alone goes to coursework
requirements, but not a sentence that names the placement, which is how
a practice course is assessed, unless the attendance is at teaching.
UiA’s “Grunnskolelærerstudenter må ha 70% obligatorisk tilstedeværelse i
emnet frem til praksis (inkludert fellessamlinger) og etter praksis
deltagelse i obligatoriske aktiviteter …” (PED426, PED428, 2025 and
2026) therefore stayed in teaching methods, and the coursework
requirements lacked its share. Now attendance “i emnet”, “i faget”, “i
kurset” or “in the course” counts like attendance at teaching. *Why:*
reported by the coding project (the plan is in its test set); the spec
puts compulsory attendance in coursework requirements. *Rejected:*
dropping the placement exception, which keeps “For å bestå praksis må
studenten … ha 100 % oppmøte” out of coursework requirements.
*Consequence* (the release data-2026-12-18, a scan of every sentence the
rule reads): 4 plans change, all in the teacher-ed frame (UiA PED426 and
PED428, teaching methods and coursework requirements). *Since:*
2026-12-20, in the data from the next build.
