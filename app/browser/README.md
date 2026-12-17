# Course Plan Browser

A static web app for reading, searching and downloading the harvested course
plans. It runs in the browser without a server, so it can be published on
GitHub Pages; the data are Parquet files next to the page. It replaced a
Shiny app and an Observable page (retired 2026-11-20).

For users: the [user guide](GUIDE.md), also the app's Help view. This README is the developer spec.

Status: under construction. It holds two data sets: the teacher-education
frame (the default, `data/`) and all courses (`data/all/`, `?data=all`),
loaded a study type at a time (Data Contract, "Shards"). The page is not
published until the terms of use of the plan text are settled.

## Build and run

```sh
# data: targets::tar_make() rebuilds it (targets browser_data_files, the
# teacher-ed frame, and browser_all_files, all courses in public/data/all/); by
# hand, from the repository root (R, reads data/processed/, data/interim/ and data/input/):
Rscript -e 'for (f in c("utils", "fetch_html_cols", "extract_fulltext", "institution_config", "pipeline", "anonymize", "deduplicate_plans", "browser_data")) source(file.path("R", paste0(f, ".R"))); build_browser_data("teacher_ed")'
# all courses: build_browser_data("all", out_dir = "app/browser/public/data/all", shards = TRUE)
# app:
cd app/browser
npm ci
npm run dev      # development server
npm test         # vitest
npm run build    # static site in dist/
```

Node 22.12 or later (vitest needs it; `.nvmrc` names the version CI uses).
`public/data/` and `dist/` are build output (gitignored).

## CI and Publishing

- `.github/workflows/browser.yml` runs `npm ci`, `npm test` and
  `npm run build` in `app/browser` (Node from `.nvmrc`, npm cache) on a push
  or pull request to `main` that touches `app/browser/` or
  `data/variables.csv` (built into the downloads). The build has no data:
  it checks that the app compiles.
- `.github/workflows/browser-pages.yml` publishes the page on GitHub Pages
  with the data of a finalized release, downloaded from Zenodo when the site
  is built (record id and file name as inputs, the file checked against
  Zenodo's MD5), so that no plan text enters the git history. It is
  **disabled** (`if: false` on its build job, run only by hand) until
  publishing is decided: the terms of use of the plan text, and a first
  finalized release that holds the browser data as a ZIP of `public/data/`.
  The top of the file says how to enable it. No browser data are published
  yet. When the site is enabled it takes the teacher-ed frame only (the
  workflow unpacks the archive flat into `public/data/`): the all-courses
  data (`public/data/all/`, in folders per shard) are for trying the browser
  on one's own machine (`npm run dev`) until they are needed on the site
  (2026-11-28).

## Decisions

- **One row per course.** A course (institution + course code) is the unit
  of the results list; its plan versions are grouped under it, with the years
  each was in force. A course matches when one of its versions in the
  selected years matches.
- **Count course-years, never DBH rows.** DBH lists a course once per
  semester and programme (46,882 rows for 24,634 course-years in the
  teacher-ed frame). Trends are the share of course-years in force that have a
  matching plan, never the number of new plans per year (that mostly measures
  which sites keep old plans). Every number is shown with its coverage (the
  share of course-years with a plan) and can be clicked to list its plans.
  "No plan" and "no match" are shown apart.
- **Study types as checkboxes.** The programme filter is a tree of DBH study
  types (table 347 `Studiumkode`: GLU 1-7, lektor, nursing, law, ...),
  grouped, with counts. A course-year belongs to a study type when DBH
  registers the course under a programme of that type in that year. The
  preset "Five-year teacher education" ticks the study types of the
  teacher-ed frame.
- **Say which institutions a study type leaves out** (2026-11-27, so that a
  filter's coverage is honest: law without Høyskolen Kristiania is not all
  law). Under the study type tree, one line with the number of institutions
  with DBH courses of the ticked types that are not harvested (no raw files:
  no config, or a former institution's own code), from the whole DBH input,
  not the frame. A click lists each institution once: those with courses in
  the current year (DBH's last) with their courses per ticked type, then the
  former ones with their last year. Until 2026-12-17 the list stood open,
  per ticked type, and with every type ticked it was longer than the
  filters. Not per selected year range: the note says what the data cannot
  hold, not what the filter shows.
- **All courses in shards by study type** (2026-11-27, so that every
  profession and discipline can be read and downloaded like the teacher-ed
  frame). The all frame (97,878 courses, 225,294 plan versions, 950 million
  characters of plan text) is too large to load at once, so it is a second
  data set in `data/all/`, split by DBH study type: nothing is loaded at
  first, and ticking a study type loads its shard (Data Contract, "Shards").
  A second data set, not a mode of one: the teacher-ed data stay as they
  were, and the app treats unsharded data as one shard loaded at start, so
  one code path serves both. A course goes whole into the shard of each of
  its study types (rather than each plan once, in one shard, with the others
  pointing to it): a shard is complete on its own, so loading is a fetch and
  a merge that keeps the first copy of a course. The copies are few: 2,977
  courses have more than one study type, and the shards hold 239,027 plan
  versions for the 225,294 (6% more text). Shards per study type rather
  than per group: the large generic types (HUMAN, REALFAG, SAMVIT,
  TEKNOLOGI) are already 80-130 million characters each, a group of them
  would be too much at once. With nothing loaded the list's pane shows the
  study types by group with their courses, plan versions and download size
  (`StudyTypeChoice`, 2026-12-11, instead of "No course matches."): a click
  loads only that type, *Load every study type* loads them all at once (its
  size and memory are beside it, so it does not ask again); the counts line
  says that no study type is loaded. In the tree a
  type not loaded shows its courses in the whole data and the size of its
  shard.
- **Search all courses by loading every shard** (2026-11-29, so that a
  query can cover the whole harvest: every profession and discipline at
  once). The preset *All study types* ticks every shard, through the
  warning for large selections (Loading); the search engine is the same.
  Measured in Chromium with all 64 shards (2026-11-29; 225,414 plan
  versions, 920 million characters): the tab holds 2.6 GB (the worker
  1.26 GB of heap, the page 0.4 GB), 3.8 GB once a search in the sections
  has read their text; a search over all plans takes 0.5-0.7 s (a word, a
  phrase, a regular expression), the first in the sections 13.5 s and later
  ones 0.1-0.2 s; loading takes 15 s from the browser cache. A desktop
  browser holds that; a phone does not. Rejected: a word index (each word
  with the plans it is in) would hold 61.7 million word-plan pairs, 66 MB
  even delta-coded, no less to download than the plans themselves (69 MB, since
  the versions of a course compress against each other), and would answer
  only words in the whole plan: phrases, regular expressions across words,
  the scopes of AND, keyword in context, screening, downloads and the plan
  view need the text anyway, so it would be a second search engine to keep
  in step with the first. A mode that reads a downloaded release from disk
  needs the same memory (it only spares the site the files), and reading
  the shards anew for every query (0.4 GB) takes 10-25 s per query and per
  unticked word form.
  Arriving at the all-courses data without a selection in the URL (the
  link *All courses* from the teacher-ed data with no type ticked, a bare
  `?data=all`) ticks every shard, held by the warning, so nothing is
  downloaded until *Load anyway*; while held with nothing loaded, a
  click on a type or group picks only it, which then loads as usual
  (2026-11-30). In that state (every type held, nothing loaded) the warning
  is not shown, nor the years, which the data have only once courses are
  loaded: the middle pane's choice of study types says the sizes, and its
  *Load every study type* is the warning's *Load anyway* (2026-12-11). Why: the label *All courses* promises everything, and the
  empty tree meant "all" in the teacher-ed data but "none" here, so the same
  boxes should mean the same in both; loading everything on one click would
  crash a phone, and unticking 63 of 64 boxes to read one type is no choice.
- **The bare URL opens the front page** (2026-12-14; About the data from
  2026-12-11, the user's idea, so that the facts of the data as a whole sit
  on a first page from which one clicks through to the browser). The front
  page (`home`) has the search box, the data in one line with a link to About
  the data, example searches and the views of Search; About the data keeps
  the facts and tables and is now always `view=about`. Only the address
  without parameters opens the front page; every address with parameters
  opens what it names, as before, so permalinks and the guide's examples are
  unchanged. So that clearing the search and filters inside the app stays in
  the list, the list writes `view=list` when nothing else is written, and the
  front page writes no `view` when nothing else is written (`?view=home`
  beside other state). Going to another page pushes a history entry, so Back
  returns to it. Neither page gates the browser nor replaces its numbers:
  coverage per selection stays in Institutions and Trend (every number is
  shown with its coverage). Cost: a bookmark of the bare address is one click
  further from the list. URL changes of 2026-12-14 (the site was not yet
  published, so without aliases): the bare URL is the front page, not About;
  About is `view=about` also when nothing else is written (it was the bare
  URL); `view=home` is new.
- **Four pages in the header** (2026-12-14, after the sister project's
  browser, so that a first visit sees where it can go): *Front page*,
  *Search*, *About the data* and *Help*, real links with `aria-current`.
  *Search* is the browser itself: the filters, the view tabs and the panes;
  its link returns to the view of Search used last. The views of a selection
  stay tabs inside Search, not pages. The pages take the whole width,
  without filters, tabs or search row. *Keys* left the header: the shortcuts
  open with `?` and from Help. The data set and data version, beside the
  app's name from 2026-12-11 so that every view and every screenshot says
  which data it shows, moved to the top of the filter column (every view of
  Search has it), quietly in grey; the front page and About the data state
  them in their text.
- **The Coverage view is called Institutions** (2026-12-14, renamed by the
  user). Since 2026-12-11 the view shows the search's matches per
  institution beside the coverage, so it is about institutions, not only
  coverage; "coverage" stays the name of the measure (the share of
  course-years with a plan). The URL key changed with it, `view=coverage` to
  `view=institutions`, with no alias, since the site was not yet published:
  an old link opens the list, as any unknown view does. `cov` (the no-plan
  reasons or the sections) is unchanged.
- **Search is loose by default and exact on request** (below), and every
  term shows the word forms it matched, so a query can be checked and
  reported.
- **Subject matter apart from exam rules** (2026-12-15, the user's
  request: `"kunstig intelligens"` finds about 7,000 plans in all courses,
  but only 19% name it in course content or learning outcomes; 68% name it
  only in assessment or coursework requirements, as rules for using AI in
  the exam, and 11% in no section, mostly links). Such text is plan text and
  stays in the data (`course_plan_spec.md`), so the search lets the reader
  tell the two apart: *content and learning outcomes* as a choice of the
  *in* control (the prefix `content_outcomes:`, Query Syntax), and *Where are
  the matches?* beside the counts (Layout). The same helps for *plagiat*,
  *muntlig* or *gruppe* (95%, 58% and 35% of their teacher-ed plans name them
  only in those two). On request, not always shown, since it reads the
  sections' text (Performance Budgets). The prefix is not `subject:` or
  `fag:`: the filter column has a filter of that name (DBH's subject), so
  `fag:matematikk` would read as that filter. Rejected: a filter for
  sentences repeated across plans. UiS writes the course code and topic into
  its AI text and NMBU words the same rule in many ways, so it would miss
  many.
- **Only anonymized text.** The page holds `course_plan` and the sections from
  `data/processed/`, never `html` or `extracted_text`.
- **Norwegian or English UI, plan text as it is** (2026-11-26, so that
  Norwegian users can work in Norwegian and others in English). Every UI
  string is in `src/lib/i18n.js` in English and Norwegian Bokmål; the header's
  language button switches, the choice is remembered in the browser
  (localStorage, guarded), and the first visit follows the browser's language
  (`nb`, `nn` or `no`: Norwegian, else English). Section and study type names
  come in both languages from `meta.json`; numbers follow the language
  (`1 234,5 %`). Not translated: the plans, the user guide (`GUIDE.md`,
  English only, marked `lang="en"`), the query parser's error messages,
  and downloads (column names, CSV text).
- **Plain labels, not pipeline codes** (2026-12-11, UI audit; reverses
  "coverage reasons from the data are not translated"; decided by the
  supervisor while the user was away, reversible). The users read course
  plans; they do not run the harvest. The no-plan reasons (`no_plan_reason`)
  and the plan-year basis (`plan_year_basis`) show plain labels in both
  languages (`REASONS`, which also holds what each reason means, and
  `reasonLabel()` in `src/lib/i18n.js`; a combined
  code such as `404 + page, no plan` labels each part; an unknown code shows
  as it is). The codes stay in the tooltips and the downloads. Loading notes
  say what loads ("the plan text"), not the file; a failed load or search
  says so in a sentence, with the technical message in its tooltip and the
  console, and a *Try again* button that reloads the page (the files
  already loaded come from the browser's cache, so only the failed one is
  fetched again; a failed shard is otherwise never asked for again,
  2026-12-11). A disabled *Download* says in its tooltip why: the plan text
  is still loading, no study type is loaded, or the search runs. No timing on screen: the search time is in the counts line's
  tooltip, the term lists' in `console.debug`.
- **WCAG 2.1 AA** (2026-11-26): visible focus on everything that takes it, a
  skip link to the results, labels on every control, the counts line as a
  polite live region, dialogs as native modal `<dialog>` (Esc closes, the
  focus returns), text at 4.5:1 and control borders at 3:1 in both themes
  (`--ctl`, `--tag-*`, `--cell-max` in `app.css`; rechecked on the palette
  of Look and Voice, 2026-12-14: the light `--tag-include` and `--cell-max`
  and the dark `--tag-*` were adjusted). Graphics at 3:1
  (2026-11-27): the year strip's cells and the coverage bars on `--bg`,
  `--bg-2` and `--accent-bg` (`--cell-plan` darker; a year without a plan
  keeps its pale fill inside a 3:1 outline, `--cell-none-edge`, so it differs
  from a plan by shape, not only colour), and the trend lines on `--bg` (light
  `--c3`, `--c4`, `--c5`, `--c-other` darkened; the dark ones passed). The
  strip's empty cells (no course-year) keep a faint outline: they mark a
  position, not a value.

## Data Contract

`build_browser_data(frame)` (`R/browser_data.R`) writes `public/data/` (the
teacher-ed frame) or, sharded, `public/data/all/` (the all frame). All
Parquet files are zstd-compressed (level 19). Text files are sorted by
institution, course code and first year, so that consecutive versions of a
course sit next to each other and compress to a fraction (the teacher-ed
plans: 5.5 MB sorted, 18 MB unsorted). It stops before writing when a text
column holds personal data (the patterns of target `privacy_check`).

A plan version is `plan_content_id` + `institution` + `course_code`: the id
is a hash of the normalized text, which two courses of an institution can
share while their `course_plan` differs (16,574 ids for the 17,005 teacher-ed plans,
2026-11-19). `plan_id` is that key in one column
(`{institution}_{course_code}_{first 10 characters of plan_content_id}`): join
plans, sections and course-years on it. The data built before 2026-11-19 lack
it, and `browser_tables()` makes it from the three columns.

| File | One row per | Columns |
|---|---|---|
| `meta.json` | | `version` (the data version, used as cache key: frame and time of `course_plans.RDS`), `built_at`, `frame`, counts, institutions (code, latest name, `plan_year_basis`), study types (every row of `data/study_types.csv`: `code`, `name_no`, `name_en`, `group`, `group_label_en`, `group_label_no`, `te_frame`, plus `courses`, the courses with a course-year of the type, 0 when not in this data; a type of the data missing from the CSV is added with DBH's name (`study_type_name`) in group `other`), shards (sharded data only, below: `code`, `dir`, `courses`, `plans`, `bytes`), uncovered (`year`, DBH's last year, and `by_type`, one row per study type and institution code not harvested with a DBH course of the type: `study_type`, `institution_code`, `institution_name` (latest), `courses` (all years), `courses_current` (courses in `year`), `year_last`; from tables 208 and 347 of the DBH snapshot, `uncovered_study_types()`), nus_fields (the NUS subject groups without the level, from the latest `data/input/nus_{date}.parquet`, `nus_fields()`: `code`, digits 2-3 of a `nus_code`, `name_no`, `name_en`, `field`, digit 2, `field_name_no`, `field_name_en`), sections (`code` as in `sections.parquet`, `query` its name in the query syntax, `label_no`, `label_en`) |
| `courses.parquet` | course | `institution`, `course_code`, `course_name`, `level_code`, `credits`, `language_code`, `subject_code`, `subject_name`, `nus_code`, `department_name` (from the latest offering), `year_first`, `year_last` |
| `course_years.parquet` | course-year x programme x plan | `institution`, `course_code`, `year`, `programme_code`, `study_type`, `plan_id`, `plan_content_id` (both NA without a plan), `had_students` (any offering of the course-year), `no_plan_reason` (`reason` of `data/interim/plan_gaps.RDS`; NA with a plan) |
| `programmes.parquet` | programme | `institution`, `programme_code`, `programme_name`, `study_type` |
| `plans.parquet` | plan version | `plan_id`, `plan_content_id`, `institution`, `course_code`, `year_from`, `year_to`, `source_url`, `harvested_at` (NA where the harvest did not record it), `course_plan` |
| `sections.parquet` | plan x section | `plan_id`, `plan_content_id`, `institution`, `course_code`, `section`, `text` |

A course-year belongs to every programme DBH lists it under that year and has
every plan of its offerings that year (a new plan in the autumn gives two), so
a course-year with two programmes and two plans has four rows. Its study type
is the programme's study type that year, `study_type_code` of
`course_offerings` (DBH table 347 `Studiumkode`, registered per semester;
where a programme changes type within the year, the type of most of the
course's offerings).

### Shards

The all frame is split by study type (`write_browser_data(shards = TRUE)`,
`browser_shards()`). `public/data/all/` holds `meta.json` and a folder per
study type, `st/{code}/` (lower case, `ÆØÅ` as `AOA`, other characters as
`_`), with the five Parquet files above. A course goes whole (every
course-year, programme, plan and section) into the shard of every study type
it has a course-year of, so a shard needs no other; the page and the worker
keep the first copy of a course or plan they have loaded (`src/data/shards.js`
`mergeShard()`). Course-years whose programme has no study type get the type
`unknown` (added to `study_types`, group `other`), so every course is in a
shard. `meta.shards` lists them in the order of the study type tree: `code`,
`dir`, `courses`, `plans` (rows of the shard's files) and `bytes` (their
size). Everything else in `meta.json` is of the whole frame: the counts, and
the `courses` of each study type, which the tree shows for the types not
loaded. Data without `shards` are one shard, in the data folder itself.

Sizes in the all frame (built 2026-11-28): 64 shards, 152.5 MB in all
(plans 69.0, sections 69.4, course-years 11.9); the largest HUMAN (13,251
courses, 32,424 plan versions, 19.3 MB), REALFAG, SAMVIT and TEKNOLOGI
(12-14 MB each). The worker holds a shard's text as the teacher-ed frame's
(about 140 MB of heap per 100 million characters of plans; all 64 shards:
1.26 GB for 920 million characters, Decisions).

### Loading

The page loads `meta.json`, `courses`, `course_years` and `programmes` first
(well under 1 MB for the teacher-ed frame), shows the list, and loads the
plan text in a Web Worker in the background. Until the courses are in,
Search shows its panes as they will be: an empty filter column and, under
"Loading the courses…", a few grey rows shaped like the result rows, with a
slow pulse unless the reader asks for reduced motion (2026-12-14; a blank
pane with one line before). The front page needs no data to show its band
and search box. Of `sections.parquet` the
worker reads at first only which sections each plan has (the sections
filter); their text is read on first need: a query with a section prefix or the *in* control,
*Where are the matches?*,
the section scope of AND, the Sections tab or margin of an opened plan, a
section download ("loading sections…" meanwhile). The files are cached in the
browser under `meta.version`, so a second visit starts from the cache. In
sharded data the page loads `meta.json` only, and then, for each study type
ticked, the shard's `courses`, `course_years` and `programmes` (merged with
those loaded, and the model rebuilt) while the worker reads its plans (and
its sections' text at once when the sections were needed before). A shard
stays loaded when its type is unticked; with no type ticked the filters
show every course loaded. The shards ticked together are applied
together, since every change of the model rebuilds the view: their
courses, course-years and programmes in one merge and one model, their
plans' metadata and their section lists each when the last shard's has
come from the worker (rebuilt per shard, all 64 took 26 s to load from the
cache instead of 15; 2026-11-29).

A large selection asks first (2026-11-28: a generic group is about 45 MB of
shards and 600 MB of tab memory, enough to make a tab slow or crash it on a
phone). `planLoad()` in `src/data/shards.js` sums the bytes of the shards
loaded and of those the ticked types add (`meta.shards[].bytes`); when the
sum reaches a further step of `WARN_BYTES` (30 MB) than the bytes the user
last accepted (0 at first), the new shards are held, not loaded, and a
warning (`role="alert"`) above the study type tree says how much they
download, the shard data the tab would then hold and the tab memory, about
`MEMORY_FACTOR` (16) times that and `SECTIONS_MEMORY_FACTOR` (24) times
after a search in the sections (all shards, 2026-11-29: 2.6 and 3.8 GB),
with two buttons: *Load anyway* loads them
and records the sum as accepted, so that a small addition later loads at
once and the warning returns at the next 30 MB step; *Undo* unticks the
types held. With nothing loaded yet and a smaller selection held, the
second button is *Pick study types yourself*, which clears the selection;
with every type held (on arrival, Decisions) the warning is not shown. With
nothing loaded, a click on a type or a group replaces the selection with
it (`clickTypes()`). A selection restored from a link is held the same way.
Unsharded data (the teacher-ed frame) never ask.

## Query Syntax

| Query | Matches |
|---|---|
| `didaktikk` | the letters anywhere, also inside words: *matematikkdidaktikk* |
| `fremmedspråk* morsmål*` | both terms (AND is the default) |
| `utforsk*` | words that start with *utforsk*; `*didaktikk` words that end with it; `ut*ing` both |
| `"ikt"` | the whole word only (not *konflikt*) |
| `"folkehelse og livsmestring"` | the exact phrase, whole words at both ends |
| `dybdelæring OR "deep learning"` | either |
| `-praksis`, `NOT praksis` | plans without it |
| `(lesing OR skriving) vurdering` | grouping |
| `outcomes:dybdelæring` | in one section only (`content`, `outcomes`, `prerequisites`, `teaching`, `coursework`, `assessment`, `reading`, `practice`; or `innhold`, `læringsutbytte`, `forkunnskaper`, `undervisning`, `arbeidskrav`, `vurdering`, `pensum`, `praksis`) |
| `content_outcomes:ikt` | in course content or learning outcomes, what the course is about (or `innhold_læringsutbytte`) |
| `/utforsk(e\|ende\|ing)/` | a regular expression (JavaScript, case-insensitive) |

Precisely (`src/search/`):

- `OR`, `NOT` and an optional `AND` are operators only in upper case. `NOT`
  and `-` bind tightest, then `OR`, then the implicit AND: `a b OR c` is
  *a* and (*b* or *c*), `-a OR b` is (not *a*) or *b*. `-` must be attached
  to its term (`-praksis`); a hyphen inside a term is a letter (`1-7`).
- `*` stands for any letters and digits (not hyphens) and may appear anywhere
  in a term; the match is the whole word (for marking and word forms).
  Quoted terms take no wildcards.
- A quoted term or phrase needs a non-letter, non-digit before and after it;
  a hyphen counts as one, so `"ikt"` also matches *IKT-basert* (shown as the
  word form *ikt-basert*, which can be unticked).
- Regular expressions run with the flags `i`, `u` and `m` (`^` and `$` match
  at line breaks). In JavaScript `\b` knows only ASCII letters and fails next
  to æ, ø and å: use `(?<!\p{L})økonomi(?!\p{L})`.
- A section prefix can apply to a group, `outcomes:(lesing OR skriving)`; a
  prefix inside the group wins.
- `content_outcomes:` searches two sections as one (`sectionParts()` in
  `parse.js`, 2026-12-15): a term matches when it is in either, its hits and
  word forms are those of both, and `-content_outcomes:ikt` finds plans with
  it in neither. A hit keeps the section it is in (screening, downloads). In
  the scopes of AND the two stay two texts: the same section means both terms
  in the content or both in the outcomes.
- The *in* control of *Search options* (one section, or content and learning
  outcomes, instead of the full plan) puts
  that section's prefix on the whole query (`inSection()` in `parse.js`):
  `samisk content:urfolk` in learning outcomes runs as
  `outcomes:(samisk content:urfolk)`, so a term's own prefix wins for its
  term and the result, the term keys (word forms, unticked forms, screening
  tags) and the query in a download manifest are those of the prefixed query. `-outcomes:praksis` finds plans whose
  outcomes section lacks *praksis* (plans without that section included).
- Hit counts are all matches in the plan (or the term's section), also
  outside the unit that satisfied the scope of AND.

Matching ignores case (æ, ø and å included). A word is a run of letters and
digits, with inner hyphens (*IKT-basert*); a hyphen before a space is kept,
so split compounds show up as a form of their own (*fremmedspråks-* in
"fremmedspråks- og morsmålsdidaktikk").

**Scope of AND.** A setting chooses where all terms must occur: in the plan
(default), the same section, the same paragraph, the same sentence, or within
N words. A paragraph is a line (the extraction puts each paragraph, heading
and list item on a line of its own). A sentence ends at a line break or at
`.`, `!` or `?` followed by whitespace and a capital letter or digit (so
"bl.a. lesing" does not end one). Within N words: the matched words are at
most N words apart (`lese x x skrive` is 3 apart). OR is evaluated inside the
unit; NOT always on the whole plan, or on its section with a prefix. The
section scope, and the paragraph, sentence and word scopes when a term has a
section prefix, use the sections' text: a term without a prefix then matches
in any section.

**Word forms.** Under the search box each term lists the distinct words it
matched in the plans in the filters, with the number of plans. Unticking a
form drops the matches inside that word: `fremmedspråk*` matches
*fremmedspråksdidaktikk* but also *Fremmedspråksenteret*, an institution's
name. Unticked forms are part of the
query, in the URL and in the download manifest. Forms are lower-cased and
belong to a term (as written, lower-cased, with its section prefix); a match
that spans words (a phrase, a regular expression) has those words as its
form.

Why it matters, measured on the teacher-ed plans (2026-11-19):
`fremmedspråksdidaktikk AND morsmålsdidaktikk` finds no plan, while
`fremmedspråk* morsmål*` finds 48. The words vary: *fremmedspråksdidaktikk*
occurs 122 times, *fremmedspråkdidaktikk* 14 times, *utforsking* is in 1,421
plans and *utforskning* in 850, and 91% of the plans have a split compound
such as "lese- og skrivevansker".

## Look and Voice

The browser should feel like a reading room, not an admin console
(2026-12-14: the user found it harsh, technical and intimidating; usability
and legibility come first, formality does not). The readers are researchers,
teacher educators and students who want to know what courses say. Frontend
work follows this section and the `frontend-design` skill.

- **Voice.** Speak to the reader as *du* / *you*, in plain verbs and
  sentence case. Friendly, never jokey: no jokes, exclamation marks or
  apologies. Name things by what the reader knows (plans, courses, years,
  institutions), not by how the data are built (files, shards, frames,
  codes). Say first what the reader can do, and leave definitions to
  tooltips, disclosures and the guide. An empty or failed state says what
  happened and what to try. Norwegian is written as Norwegian (bokmål),
  not translated from English.
- **Numbers keep their coverage** (Decisions), told as sentences rather than
  strings of clauses joined by dots.
- **Type.** The UI uses Lexend, a typeface made for reading ease and common
  in education, at 14 px with 1.5 line height (Lexend is wide and reads
  larger than most faces at the same size; 14 px keeps the 260 px filter
  column, the header rows and the result rows on their lines at 1280 x 800). It replaced
  Atkinson Hyperlegible Next on 2026-12-14, whose slashed zero no OpenType
  feature removes, so that in Norwegian text "2007" and "80,5 %" read as
  "2ØØ7" and "8Ø,5"; Lexend's zero is a plain oval. Plan text (the course
  pane's plan, sections and versions, and Compare's columns) uses Literata,
  a serif made for long reading on screens, at 16-16.5 px with 1.6 line
  height and lines under about 75 characters. The tokens are `--font`,
  `--serif` and `--mono` in `app.css`. Both faces are self-hosted
  (`@fontsource-variable`, the weight axis only, loaded per Unicode
  subset), so the page asks no font service and sends visitors' addresses
  nowhere. There is no monospace except in query syntax (the query error,
  keys, a term's key above its word forms, the term lists' queries).
  Course codes, data versions and numbers use the UI face with tabular
  figures.
- **Colour.** Heather (*lyng*), the browser's own colour (2026-12-14, chosen
  by the user from three directions tried on the app: a softened blue, pine
  green and heather; the first palette, a cool blue "fjord", read as
  technical, and its dark theme, near-black with bright cyan, as garish; the
  sister project's colours were not to be reused). Paper with a hint of
  heather and plum-black ink (light / dark): paper `#fcfbfc` / `#1e1c22`
  (`--bg`), panel `#f4f2f5` / `#26232b` (`--bg-2`), ink `#231f29` /
  `#e2dee8` (`--fg`), muted ink `#5d5766` / `#a9a2b3` (`--fg-2`), heather
  `#6a4787` / `#c3a6dd` (`--accent`), heather wash `#eee7f4` / `#362c42`
  (`--accent-bg`), control borders `#878191` / `#847e8e` (`--ctl`), and a
  quiet rule between regions, `#e3dfe6` / `#37333e` (`--line`, not a control
  border). The dark theme is plum-grey, not near-black, with softened
  marks and section colours. Text on a filled heather (the main action, a
  chosen segment, a badge) is `--on-accent`, the paper. All of these keep
  WCAG 2.1 AA: text 4.5:1 and borders 3:1 on paper, panel and wash. The
  data colours (year strip, trend lines, sections) keep their own tokens;
  the year strip's match is the heather (`--cell-match`).
- **Light and dark** (2026-12-14, the user's request): a switch in the
  header, *Light* / *Dark*. Without a choice the page follows the system
  setting, also when it changes; a choice is kept in the browser
  (localStorage `teps-courses-theme`, guarded), and choosing the same as the
  system forgets it. The theme is `data-theme` on `<html>`, set by a script
  in `index.html` before the first paint, so the page never flashes in the
  wrong theme (`lib/theme.svelte.js`, `lib/ThemeSwitch.svelte`, the dark
  tokens under `:root[data-theme='dark']` with `color-scheme`).
- **The front page's band** (2026-12-14, after the structure of the sister
  project's front page, in colours of our own): a band across the width in
  deep heather with light text, in both themes; in dark a muted heather,
  lighter than the plum-grey paper but not glaring. Tokens in `app.css`
  (light / dark): band `#45305a` / `#3a2b49` (`--band`), its wash
  `#553f6b` / `#47375a` (`--band-2`: hover, the random pill, the tracks of
  the coverage bars), text `#f6f1f9` / `#ebe5f1` (`--band-fg`), muted text
  `#d6c9e1` / `#c8bbd4` (`--band-fg-2`), light heather `#e3cdf2` /
  `#d9c0ec` (`--band-accent`: links, the focus ring, the bars, the filled
  *Search*), borders `#a690ba` / `#9883ab` (`--band-ctl`), and the search
  field inside it, `--band-field`, `--band-field-fg`, `--band-field-fg-2`
  (paper and ink in light, the panel in dark). The band redefines `--fg`,
  `--fg-2`, `--accent`, `--ctl`, `--accent-bg`, `--on-accent` and `--line`
  for its children, so pills, links, the main button and the focus ring
  need no rules of their own. Text 4.5:1 and borders, bars and focus 3:1
  on the band and its wash; the field's edge 3:1 (its fill against the
  band in light, its border in dark). The question is set in Literata, the
  face of the plan text, since it asks what the plans say. The band's one
  figure is data: the share of course-years with a plan by year, a cell per
  year like the year strip, filled from the foot, with its caption, end
  years and each year's numbers on hover. No gradients, shadows or
  capitals.
- **Where the character goes.** The plan text and the marks of the search
  are the memorable part: a well-set page with highlighter-like marks. The
  chrome around them stays quiet: no ALL-CAPS labels, no strings of meta
  joined with middle dots, no cards with shadows, one weight of border, and
  buttons ranked so that the main action stands out: the main action of a
  page (*Download*; *Search* on the front page) is a filled heather button
  (`.dlbutton.primary`), the others outlined. Search marks have a
  slight radius and padding that reaches into the neighbouring space, so
  the text does not move; each term keeps its colour (`--m0` to `--m5`).
  Institution codes stay in capitals: they are acronyms, not labels.
- **Hierarchy.** Show what the reader looks for first, in the most prominent
  place (a course's name before its codes). Show what a first visit needs
  (the search box) and fold the rest (options of AND and section) behind a
  control that says what it holds.

## Layout

- **Header:** a top line with the app's name (the page's `h1`, a link to
  the front page), the pages *Front page*, *Search*, *About the data* and
  *Help* (`nav`, links with `aria-current`; Decisions, "Four pages in the
  header"), and at the right the language and the switch between light and
  dark (Look and Voice). Below it, on the views of Search only: the search
  box (`SearchBox`, also on the front page: a ✕ while it has text clears the
  query only and keeps the focus in the field; 2026-12-17), *Search options* and *Download* (the main action, filled). *Search
  options* folds the scope of AND and the section searched (*in*, a select
  of the sections, with *content and learning outcomes* together first; in
  the URL as `in=outcomes`, `in=content_outcomes`; above, Query Syntax): a
  button with `aria-expanded` that opens a line with the two selects, and
  names what is set when either is not at its default ("Search options: same
  sentence, in learning outcomes"), so the state is never hidden
  (2026-12-14). Then the word forms, one line per term: the term, its number
  of word forms and their matches, how many are left out (bold, in
  `--warn`), and *Show word forms*, which opens that term's checkboxes
  (2026-12-14; two terms filled 4-5 lines of chips before). Then a line of
  counts in two groups (2026-12-11), each a sentence or two (2026-12-14, Look
  and Voice): the result ("312 courses match (1,204 plan versions), in 12.9%
  of course-years with a plan (980 of 7,600)."; without a match test "4,399
  courses with 17,172 plan versions."), then, after a rule and in grey, the
  coverage it rests on ("71% of 10,700 course-years have a plan. In 2024:
  8.2% match, 75% have a plan."; the match share is of the course-years with
  a plan in the last year of the filter). What a course-year is, and what
  the year's numbers are, are in tooltips. Loading notes are sentences
  after it ("Loading the plan text (12.0 MB of 40.0 MB).", "You can type your
  search meanwhile."). An empty list says why and what to try: with a query
  "No courses match “…” in these years. Try fewer words, a wildcard
  (vurder*) or more years.", else "No courses in this selection. Try more
  years or fewer filters."
  Beside the counts, *Where are the matches?* (a quiet button with
  `aria-expanded`, `MatchPlaces.svelte`, 2026-12-15) opens four lines under
  them: how many of the plan versions found have a match in content or
  learning outcomes; not there but in assessment or coursework requirements;
  only in other sections; in no section (headings, links, course facts). Each
  plan counts once, in the first line that fits, so the lines add up to the
  plan versions of the counts line; with several terms a match of any term
  not excluded counts (unticked word forms left out), whatever the scope of
  AND. *Practice* overlaps other sections and counts as other. The numbers
  follow the search and the filters while open, and empty while they are
  counted ("Loading the sections…" meanwhile). The first line is a button
  that sets *in* to content and learning outcomes; the focus then goes to
  *Search options*, which names it. With one term that search finds the
  plans of the line; with several, only those where the whole query holds
  there. Not offered where it has no meaning (`hasPlaces()` in `parse.js`):
  no query or no match, a term with a section (a prefix or *in*), and a query
  that a plan can match without a match in it (`-praksis`, `-a OR b`). Open
  or closed is not in the URL: a link should not start the reading of the
  sections.
  The years run by default from the first year with a plan in the data (2007
  in the teacher-ed data) to the last; earlier DBH years can be selected.
- **Left:** filters, each a collapsible section: the data set, with the
  data version under it in grey (the date of `meta.version`; the full
  version and the build time on hover; Decisions, "Four pages in the
  header"), and links to
  *Teacher education* and *All courses* (`data=all` in the URL) when
  the site has both (the page checks for the other `meta.json`; a link
  reloads the page and keeps the filters and query; with no type ticked it
  writes no `st`, so the all-courses data arrive with every type ticked),
  years (with *Clear* when narrowed), study type tree (`st` in the URL; empty means all in the
  teacher-ed data and is not written; in the all-courses data an empty
  selection is written as `st=`, and a URL without `st` ticks every type),
  institution, subject (DBH `subject_name`, its subject codes `subject_code`
  on hover; DBH's codes are per institution, so a name can have several),
  NUS field (the course's `nus_code` by its subject group, digits 2-3, under
  its field, digit 2, whatever the level digit, with KLASS's names from
  `meta.nus_fields`; a tree like the study types', a tri-state box per
  field), level, credits (in ranges), language, sections the plan has (a version qualifies when it has every
  ticked section, a course when a matching version does). The Sections
  filter applies in every view that counts matches, as one test of a plan
  (it matches the query and has every ticked section; `planTest` in
  `model.js`, 2026-12-11, so that one selection gives one set of numbers):
  the list and its counts with the latest-year share, Trend, Screening, Term
  lists and the downloads' matching columns; without a query a ticked section is the match, so
  Trend's lines and the counts line show the share of plans that have it.
  The Institutions view's coverage counts plans, not matches, and is unchanged by it. Each value shows
  the courses matching the query and every other filter (its own ignored).
  Every filter starts folded, in both data sets and also with values ticked
  in the link: a badge beside its name counts them (2026-12-17, so that the
  pane is an overview; Study type and Institution stood open before, and all
  courses, which arrive with every type ticked, unfolded the whole tree).
  Inside, only a group with some of its study types ticked is open.
  The study type tree follows the groups of `data/study_types.csv`, with a
  tri-state checkbox per group, English names (Norwegian on hover), per type
  the courses and the coverage of its course-years (headed above the tree,
  the full sentence in the tooltip and for screen readers; long Norwegian
  compounds may break before "utdanning", `soft()` in `format.js`, since
  Chromium on Linux has no Norwegian hyphenation), and the presets "Five-year
  teacher education", "All study types" (sharded data: every shard,
  Decisions) and "Clear"; types without courses in this data are
  greyed and folded in their group under "N more in All courses" (the
  all-courses data adds them). In
  sharded data a type not loaded shows, in italics, its courses in the whole
  data and the size of its shard, and a large selection waits above the
  tree for confirmation (Loading). Below
  the tree, with types ticked, one line on the institutions not harvested
  that have courses of them, which unfolds to the list (Decisions, "Say which institutions a study type leaves
  out").
- **Headings** (2026-12-11): the app's name is the only `h1`, each view's
  and page's name an `h2` (the guide in Help is shifted one level down, its
  title the `h2`), so no level is skipped.
- **Colours for warnings:** `--warn` (amber) for warnings and low values
  (the large-load warning, the screening view's note that tags are not kept,
  section shares under half, which are also bold), `--error` for errors.
- **View header** (2026-12-11): each view opens with its name (`h2`) and its
  settings on one row (modes as `Segmented.svelte` buttons, actions as
  bordered buttons), one line on what its numbers are, and a scope line where
  it differs from the selection; how to operate it is in tooltips and the
  guide.
- **Tabs:** above the middle pane, the views of the selection (List, Trend,
  Institutions, Screening, Compare), then, after a gap and a thin vertical rule
  (presentational, `aria-hidden`), *Term lists*, a tool that runs its own
  terms rather than the search (2026-12-11). Underlined like the pages above
  them (the current one in ink over a heather bar), at 13.5 px with little
  padding, so that all six fit in Norwegian at 1280 x 800 with a course open
  (*Termlister* was cut off before); in a narrower pane they wrap onto a
  second line (2026-12-14).
- **Middle:** results, one row per course: the course's name first, larger
  and semibold; under it, in grey, the institution and the course code; then
  a strip of the years with the matching versions marked, the first and last
  year at its ends (left out where the pane is too narrow for them and the
  hits, a container query), and beside it the hits and matching versions
  ("1 hit, 2 versions"); then the keyword in context (2026-12-14: the name
  first, and cells of 10 x 10 px instead of 9 x 6; a row is 88 px high with
  a query, 84 before, since the name now has the row's width and rarely
  wraps). A span of years that is one year shows as that year ("2018",
  `yearSpan()` in `format.js`).
- **Right:** the course: full plan with the matches marked and a coloured
  margin showing which section each line went to (a dotted mark for lines in
  no section; a legend, which can switch it off); tabs for sections (those
  the plan lacks greyed), versions (word-level comparison of any two, the
  shown one and the previous by default, matches kept) and source (URL,
  harvest date where recorded, programmes and years using the plan, other
  courses of the institution with the same text). Sections are cut from the
  plan and cleaned, so a line goes to the section that holds the same line
  (case and whitespace ignored); on the teacher-ed plans 99% of the section
  lines are found in their plan, and 64% of the plan's lines are in a section
  (headings and course facts are not; 2026-11-19).
- **Panes:** the course pane takes room only while a plan is open in the
  list view; in Trend and Institutions, or with no course open, the middle pane
  takes the width. In the plan tab the section legend sits above the text,
  which scrolls on its own, and the margin switch is remembered in the
  browser (localStorage; without storage it starts on). Below 1250 px the
  filters narrow; below 900 px an open course replaces the list; below 640 px
  the panes stack in one column and the page scrolls.
- **Views** beside the list (List | Trend | Institutions | Screening | Compare |
  Term lists, in the URL as `view`): trend: by year, the share of the course-years in force in the
  filter whose plan matches the query, out of those with a plan (a
  course-year matches when any of its plans does); one line overall, per
  institution or per study type (`by`; a course-year counts in each of its
  study types; a type by its name, the DBH code on hover), at most 8 lines (the largest 7 by course-years with a plan,
  the rest under "others", each course-year once); under it the coverage per
  year as bars, so missing plans are not read as absence; with neither a
  query nor a ticked Sections filter the lines are the coverage. A tooltip gives the counts (matching / with a
  plan / all course-years), a table under the chart the numbers, and
  clicking a point, bar or cell sets the year (and institution or study type)
  and shows the list. Institutions (`view=institutions`; Coverage until
  2026-12-14): per institution the course-years, those with
  a plan, the share, how plan years were found (`plan_year_basis`; sites that
  show only the current plan are flagged) and the most common no-plan
  reasons, as plain labels with the code on hover; a cell without a plan in the year strip gives its reason on hover.
  With a query or a ticked Sections filter, also per institution the
  course-years that match (`planTest`, as in the list and Trend) and their
  share of those with a plan, so the *All* row equals the counts line's "M
  of W"; coverage itself stays the same, since it does not depend on the
  query (2026-12-11, after users found the tab deaf to the search). A count
  sets the institution and shows the list; while a match test is on, the
  list shows only matching courses, so only the matching count is a link
  then. `coverage()` counts all of it in one pass over the course-years, as
  `trend()` does, on each change of the filters or the matches.
  With *sections in the plans* (`cov=sections`) the last columns are instead
  the plan versions of the course-years in the filter (each once) and, per
  section (headed by its name, its query prefix on hover), the share of them that have it (the sections index the Sections
  filter uses; shares under half marked, the section or sections of the *in* control
  highlighted), so that a user sees what a section search cannot find; a
  share sets the institution and the Sections filter and shows the list
  (not a link with a query, which the list would apply too). This mode
  leaves out the search and the Sections filter, and says so; it is
  counted on the page once per change of the filters, not of the query.
  Screening (needs a query): a random sample of N hits of the selection (the
  hits of the download unit *hit*: each match in the matching plans, 80
  characters of context on either side), drawn with a seed; size and seed
  are in the URL (`sample`, default 50; `seed`, six digits drawn on entering
  the view, or any text), so a precision check can be cited and redrawn.
  Each hit is equally likely and drawn at most once (a partial Fisher-Yates
  shuffle on a seeded generator); the sample is listed in the order of the
  results, so the hits of a plan stay together, and N at or above the number
  of hits takes them all. Step through it with `j`/`k` (or the arrow keys),
  tag a hit `i` include, `e` exclude or `m` maybe (the same key again clears
  it; tagging moves on), `n` writes a note, `o` opens the plan. A line counts
  the tags and the precision (include of include + exclude). Tags are kept in
  the browser (localStorage; every access guarded, and a warning when the
  browser does not keep them) under the data frame and the query (with its
  scope and unticked word forms), per hit (plan version, term, section,
  position): another seed, sample size or filter keeps the tags of the hits
  it shares. Export CSV writes the sample, one row per hit (`sample_rank`,
  institution, course code and name, `plan_id`, years, section, term,
  position, the context before, match and after, tag, note, query, seed).
  Compare: two plan versions side by side (any two, or two versions of one
  course), each picked by institution, code or name, or with *compare* in a
  course's plan pane (side A, or B when A holds another plan); B is by
  default the version before A. With *mark differences* (default) the words
  only in A are struck through on the left and those only in B underlined on
  the right (the word-level comparison of the versions tab); without it each
  side shows the plan with its section margin. Or one year across
  institutions: the plans in force that year of the courses in the list
  (filters and query, matching versions only; set the subject or study type
  to line up one subject, as *Matematikk 1* in GLU 1-7), a column per
  institution, at most `max(2, ceil(40 / institutions))` plans a column, the
  first of each institution in list order (a cap on the whole list dropped
  the institutions that sort last, 2026-12-11). Either mode shows the whole plan or one
  section; the matches of the query stay marked. In the URL: `cm` (`pair` or
  `across`), `ca`, `cb` (`institution:course_code@version`), `diff=0`,
  `cyear` and `csec`.
  Term lists: named lists of terms, each a query (Norwegian and English
  variants joined by OR), kept in the browser (localStorage, every access
  guarded, a warning when the browser does not keep them), imported from and
  exported to YAML (below, "Term Lists"). The list is run in the worker, a
  term at a time in chunks of plans, with the scope of AND of the header, as
  a heatmap (in the section of the *in* control of *Search options*, when one is
  chosen): rows a term, or a term per institution (`trows=inst`); columns
  the years of the filter; cells the share of the course-years with a plan
  whose plan matches the term, or their number (`tval=count`), counted as
  the trend view counts (the filters apply; the shade is relative to the
  95th percentile of the cells, nearest rank, so one outlier does not pale
  the rest, and cells above it are as dark; the definition line states that
  value). A cell sets the term as the query, its year (and
  institution) and shows the list. Export CSV writes the matrix in long form,
  one row per term, institution (`all` for the total) and year: `list`,
  `term_id`, `term_label`, `query` (as run, with the *in* section's prefix),
  `scope`, `institution`, `year`, `course_years`, `with_plan`, `matching`,
  `share`. The list shown is in the
  URL by name (`tl`); its terms are only in the browser that holds it, so
  share the YAML file with the link.
- **Download:** the button in the header opens a dialog for the current
  selection, exactly what the list shows (filters, query, unticked word
  forms), as one row per course, plan version, course-year, section or hit
  (keyword in context, 80 characters on either side), with a preview of the
  row count. Formats: CSV (UTF-8 with BOM for Excel, RFC 4180, line breaks
  kept inside quoted cells), XLSX (text over Excel's 32,767 characters per cell
  is cut and the row flagged in `truncated`; 41 teacher-ed plans exceed it),
  Parquet, or QDA: one UTF-8 text file per plan version (named
  `{institution}_{course code}_{years}`, the plan under a short header) with a
  classification sheet (CSV and XLSX, one row per document; the import format
  of NVivo, MAXQDA and ATLAS.ti, with a README on importing). Every download is
  one ZIP named after the data version, unit and time
  (`course-plans_{version}_{unit}_{UTC time}.zip`), so that a table never
  travels without: `manifest.json` (query, scope, excluded forms, filters, data
  version, the study types loaded in sharded data (`shards_loaded`), time, counts, the link to the view), `variables.csv` (the
  exported columns, described from `data/variables.csv` or, for the
  browser's own columns, in `src/download/bundle.js`), `keys.csv` (the plan
  versions: `plan_id` and its parts), `course_year_keys.csv` (for the course
  and course-year units) and `rebuild.R`/`rebuild.py`, which read the release
  files (`course_offerings`, `course_plans`, `plan_sections`; Parquet or RDS)
  and keep the rows by those keys; the query is not re-run, so hits are
  rebuilt as the plans they are in. The worker builds the file (it holds the
  text) and the page saves it.
- **Front page** (`home`; the bare URL, Decisions; 2026-12-14): the whole
  width under the header's top line, without the filters, tabs or search
  row. At the top the band (Look and Voice), in two columns that stack
  below 900 px: the question, one line on what the browser does, a large
  search box (submitting sets the query and shows the list) with *Search*
  and *Browse the courses*; example searches as pills (they set the query as
  the guide's links do and keep the filters), chosen for teacher-education
  research and each with hits in the teacher-ed data on 2026-12-14
  (assessment, digital competence, inclusion, reading, Sami, research-based
  teaching, one in the outcomes section, one with a wildcard); and *Random
  course*, which opens a course with a plan drawn from the courses of the
  current selection (all of them on a first visit; its tooltip says so) in
  Search. Beside them the data in one sentence (data set, courses, plan
  versions, institutions, and the coverage computed as About the data does:
  the course-years from the first year with a plan, so the app shows one
  figure; in sharded data `meta.counts`, all years), the coverage by year as
  a small strip, *More about the data* and the data version. The band and
  search box render before the data arrive; the sentence and strip have
  their space reserved, so nothing moves when they do. Below the band the
  views Trend, Institutions, Compare, Screening and Term lists, a line
  each, and a line pointing to About the data and Help. Its links carry the
  current state; `/` goes to its search box.
- **About the data** (`view=about`): a page like the front page, with
  headed sections and tables. A paragraph on what the data are;
  the data sets this site has with their courses,
  plan versions, institutions and study types (the other data set's
  `meta.json` is fetched for it) and a link that opens the other one's About;
  the data version and build time; the coverage: in unsharded data the
  course-years from the first year with a plan, as the list counts them on
  arrival, and a table by year (`trend()` over the default state, with bars
  as in Trend), in sharded data one line from `meta.counts` (every year; the
  course-years are in the shards); the institutions harvested, grouped by
  `plan_year_basis`, with what each basis means; those not harvested with
  courses of the data's study types (`meta.uncovered`): those with courses
  in the current year by their courses per type, the former ones folded;
  the no-plan reasons with what each means (`REASONS` in `i18n.js`) and their
  code, counted in unsharded data (a combined reason under each part); links
  to the guide and to the data files, data notes and methods (the guide's
  repository links, `href()` of `markdown.js`). Its links go to views
  carrying the current state. Its search box moved to the front page
  (2026-12-14).
- **Help** (`view=help`): a page (in the middle pane until 2026-12-14) with
  the user guide, `GUIDE.md`, its contents and a *Keyboard shortcuts* button
  that opens the `?` dialog; `Esc` goes back to the view it came from. The
  guide is the one source, read on GitHub
  too; its example queries are links (`?q=...`) that in the app set the
  query, scope, section searched (*in*), sections filter, view and its
  settings, and keep the other filters.
- **State in the URL**, so every view can be bookmarked and cited.
- **Keyboard:** `/` search, `j`/`k` next and previous course (the row takes
  the focus, so a screen reader reads it; `↓`/`↑` too on a row), `Enter`
  open, `Esc` back (the focus returns to the course's row), `?` (or
  *Keyboard shortcuts* in Help) a dialog listing the keys in the UI language, with a
  button to the guide; in Screening the keys above. No key acts while the focus
  is in a field or a dialog.

## Term Lists

A term list is YAML in the format of `emneplan_LK20/LK20_terms.yaml` (a
sibling project), so that the same file serves R (`yaml::read_yaml()`) and
the browser:

```yaml
name: LK20 terms          # optional: the file name otherwise
categories: {...}         # any other field is kept as it is
terms:
  - id: dybdelaering
    label: "Dybdelæring"
    query: 'dybdelæring OR "deep learning"'   # the browser's query syntax
  - id: livsmestring
    label: "Livsmestring"
    regex: 'folkehelse|livs(meistring|mestring)'   # without query: /regex/
    nynorsk: livsmeistring                          # (kept; the regex holds it)
  - id: utforsking
    variants: [utforsk*, inquiry]       # without query and regex: joined by OR
    english: inquiry-based learning     # nynorsk and english are variants too
```

A term's query is its `query`, else its `regex` as a regular expression,
else its `variants`, `nynorsk` and `english` (a string or a list each) joined
by OR, a variant with spaces as a quoted phrase. Every other field of a term
or of the list (LK20's `category`, `strength`, `notes`, `categories`) is kept
and written back; `query` is written only where it differs from the one the
other fields give, so an imported `LK20_terms.yaml` exports in its own shape.
Shorter forms are read too: `terms` as a list of strings or as a map from a
term to its query (a string) or variants (a list), and a file without
`terms` as several lists, `{list name: {term: [variants]}}`. YAML is read
and written with the `yaml` package (no dependencies; a separate chunk of
100 kB, loaded on the first import or export): the LK20 file uses nested
maps, folded strings and quoting that a small parser would get wrong.

## Performance Budgets

| Step | Budget |
|---|---|
| list and filters usable | < 2 s on a 50 Mbit/s line |
| plan text loaded | < 5 s |
| literal search over the teacher-ed plans | < 100 ms (a plain scan takes 30-50 ms) |
| regular expression | < 500 ms |
| a new query while a slow one runs | as if alone, plus at most one chunk of the old (1,000 plans) |
| open a plan | < 50 ms |
| second visit | from the browser cache |
| all courses, every shard (desktop): loaded from the cache | < 20 s (15 s, 2026-11-29) |
| all courses: a search over all plans | < 1 s (0.5-0.7 s) |
| all courses: the first search in the sections | < 15 s (13.5 s; later ones 0.1-0.2 s) |
| where the matches are, the sections' text read / not yet | < 0.5 s / as the first search in the sections (all courses 0.1-0.2 s / 12.6 s, teacher-ed 1.2 s; 2026-12-15) |
| all courses: tab memory | about 2.6 GB, 3.8 GB with the sections' text |

## Code

- `src/search/`: query parser, matcher, word forms, keyword-in-context, where
  in the plans the matches are (`matchPlaces()`); pure
  functions with tests (`*.test.js`). `text.js` also holds `FoldedText`, a
  text kept once: its folded (lower-cased) copy, which the matchers read,
  plus the offsets and characters where the original differs (3% of the
  characters), from which the original or a piece of it is rebuilt for
  display. A regular expression runs on the folded copy, which is exact
  with the flags `i` and `u` unless a character folds otherwise than it
  lower-cases (as *İ*); such a text is searched in the original. `chunks.js`:
  a scan in chunks that yields between them and stops when a newer request
  makes it stale.
- `src/data/`: everything but the view, with tests (`*.test.js`).
  - `keys.js`: the identity of a course and of a plan version (`planKey()`;
    the only place that knows how a version is identified).
  - `shards.js`: the data sets and their shards (which to load for the
    ticked study types, which to hold for confirmation, merging shards'
    tables into those loaded).
  - `load.js`: fetching the files through the Cache API (keyed on
    `meta.version`, the app works without it) and reading Parquet.
  - `model.js`: courses with their course-years and versions; the filtered,
    matched view (one row per course), its counts and the counts of each
    filter value (ignoring its own filter); the year strip.
  - `trend.js`: course-years by year and institution or study type, matching
    and with a plan (the trend view), and coverage per institution, of
    course-years (with the matching ones, `coverage()`) and of sections
    (`sectionCoverage()`).
  - `filters.js`: the course filters (institution, subject, NUS subject
    group, level, credits, language), their values and readable names.
  - `url.js`: the state in the URL (the bare URL is the front page; the views of Search and the pages; data set, query, scope, section searched, excluded forms, filters,
    course, version, tab, compared version, view, trend lines, coverage
    columns, screening
    sample size and seed, the plans or year compared, the term list and
    the heatmap's rows and cells).
  - `overlay.js`: the section of each line of a plan.
  - `related.js`: the programmes and years that use a version, other courses
    with the same text.
  - `compare.js`: the plans of the compare view (a plan as
    `institution|course_code@version`, the course picker, the plans of a year
    a column per institution).
  - `termlists.js`: term lists (their YAML, the query of a term, storage),
    the heatmap matrix (counted with `trend.js`) and its CSV.
  - `screening.js`: the seeded sample, the identity and storage of a hit's
    tags, and the screening CSV.
  - `client.js`: the page's side of the worker (requests as promises).
- `src/worker.js`: fetches and holds the plan and section text (a shard at
  a time: each `load` adds a shard's plans not yet loaded) and runs the
  search engine; the page gets the plans' metadata, the matches, the word
  forms, keyword-in-context lines and the text of the plan it shows. The text
  stays in the worker, each text once as a `FoldedText`, folded while the
  Parquet is decoded: the teacher-ed plans take a JavaScript heap of 150 MB
  there, 270 MB with the sections (2026-11-19, Chromium; before, the text plus
  its folded copy took 500 MB in node, 250 MB of heap plus the originals
  outside it in Chromium; the tab's memory fell from 575 to 260 MB). Searches
  and word forms run in chunks of 1,000 plans: a new search stops a running
  one (and its word forms) at the next chunk, so a slow regular expression
  no longer holds up the next query (in node, a literal search sent during a
  1 s regular expression answered after 120 ms instead of 1,060), and reading
  the sections gives way to them. The word forms are counted over the plans
  in the filters (the page sends their keys).
- `src/App.svelte`: loading, state, URL, keyboard, the panes, the UI
  language (the page re-renders under `{#key lang}` when it changes).
- `src/lib/`: components: `Header` (the pages, search options,
  counts), `SearchBox` (the search field with its clear button), `WordForms` (a line per term, its forms folded), `MatchPlaces`
  (where in the plans the matches are, on request),
  `Filters` (with `StudyTypes`, the study type tree, and `CheckList`, a
  collapsible checkbox filter with counts),
  `Results`, `CourseView` (with `PlanText`, the plan with the section
  margin, `Versions`, the comparison, and `Source`); `format.js` (numbers,
  marked text); `diff.js` (word-level comparison, and its two sides for the
  compare view; jsdiff is loaded on first use, a separate chunk of 22 kB); `Download` (the download dialog);
  `Home` (the front page, the page of the bare URL), `About` (About the
  data), `StudyTypeChoice` (the
  study types to load, all courses with nothing loaded),
  `Trend` (plain SVG, colours from CSS custom properties), `Institutions` (the
  Institutions view) and
  `Screen` (the screening view; the worker draws the sample from the hits),
  `Compare` (the compare view; the worker sends the texts with their
  sections), `TermLists` (term lists and the heatmap; the worker runs the
  terms), `Shortcuts` (the `?` dialog), `i18n.js` (the UI strings in English
  and Norwegian, the language, the keyboard shortcuts; its test checks that
  every key a component uses exists in both), `Help` (the Help page: the user guide, `GUIDE.md` imported as text and rendered by
  `markdown.js`, a small renderer of the Markdown the guide uses; its test
  checks that every example link of the guide parses).
- `src/download/`: downloads, with tests (`download.test.js`). `table.js`: the
  selection as tables of each unit; `encode.js`: CSV, XLSX (a minimal writer on
  fflate) and Parquet (hyparquet-writer); `rebuild.js`: the R and Python code;
  `bundle.js`: the column descriptions, manifest, QDA files and the ZIP;
  `dictionary.js`: `data/variables.csv`, built in. The libraries and the
  dictionary are loaded in the worker on the first download (about 100 kB).
