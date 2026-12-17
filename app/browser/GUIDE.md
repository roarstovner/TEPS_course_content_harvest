# User Guide

A quick guide to the course plan browser: how to search, what the numbers
mean, and what each view does. *Help* at the top opens it, `Esc` closes
it. The top line has four pages: *Front page* (the browser's name leads
there too; an address without parameters opens it), with a search box and
examples; *Search*, the browser itself, with the filters and the views;
*About the data*; and *Help*. The browser speaks English or Norwegian: the button at the right of the
header switches (the plans and this guide are not translated). The examples are links: in the browser they run the query
and keep your other filters; the line under the search box then gives the
counts in the data the browser holds. The precise rules are in the
[developer README](README.md#query-syntax).

## The Data

[*About the data*](?view=about) (at the top, beside *Search*) gives the facts
of the data as a whole: what they hold and their version, the coverage by
year, the institutions harvested and how their plan years are found, those
not harvested, and what each reason for a missing plan means. In short:

- **Course plans** (emneplaner) harvested from the institutions' web pages,
  one plan per course and year, matched to the courses DBH lists. A plan
  that did not change between years is one *plan version*.
- **Anonymized.** Staff names, e-mail addresses and phone numbers are
  removed; the plan text otherwise stays as published.
- **Sections** (learning outcomes, content, assessment, ...) are cut from
  the plan by rules per institution. They are not perfect: a heading the
  rules do not know leaves its text out of every section, and an
  institution's pages may have no such section at all (see
  [Searching Within a Section](#searching-within-a-section)).
- **Only what the sites hold** and **only the institutions harvested**:
  years without a plan are counted, not hidden (see
  [What the Numbers Mean](#what-the-numbers-mean)); *About the data* lists
  the institutions not harvested, and with study types ticked a line under
  the study type tree counts them; click it for their names.
- **Pick study types first.** There are too many courses to load at once, so
  *Search* starts by asking which study types you want: *Five-year teacher
  education*, every study type, or one from the list with their sizes. Tick
  more under *Study type* on the left at any time; the link you copy keeps
  them. The examples here and on the front page search five-year teacher
  education when you have picked nothing. Beside each type in the tree are
  its courses and its coverage
  (before it is loaded: its download size). Searches, views and downloads
  cover the study types ticked. A
  large selection (more than 30 MB, such as a whole group, and again at
  every further 30 MB) asks first, above the study types, with the download
  size and the memory the tab will need, since it can make the tab slow or
  crash it, phones especially. *Load every study type* (or *All study
  types* above the tree) loads all the data, about 150 MB: it needs a
  computer, not a phone, and about 2.6 GB of memory (3.8 GB after a search in the
  sections); a search then takes under a second, the first one in the
  sections about 15 seconds.
- More: [what the data files hold](../../docs/data-files.md),
  [per-institution notes](../../data/data_notes.md), and the
  [methods notes](../../methods.md).

## Searching

Type in the search box (`/` jumps there, ✕ clears it and keeps your
filters). Case never matters, æ, ø and å
included. Terms separated by spaces must all match (AND).

| Query | Finds |
|---|---|
| [`samisk`](?q=samisk) | the letters anywhere, also inside words: *nordsamisk*, *samiskfaget* |
| [`"samisk"`](?q=%22samisk%22) | the whole word only (and *samisk-norsk*, a hyphen counts as a word end) |
| [`samisk*`](?q=samisk*) | words that start with *samisk*: *samiske*, *samiskspråklige* |
| [`*samisk`](?q=*samisk) | words that end with *samisk*: *sørsamisk*, *lulesamisk* |
| [`"samisk kultur"`](?q=%22samisk%20kultur%22) | the exact phrase |
| [`samisk urfolk`](?q=samisk%20urfolk) | plans with both words |
| [`samisk OR urfolk`](?q=samisk%20OR%20urfolk) | plans with either |
| [`urfolk -samisk`](?q=urfolk%20-samisk) | *urfolk* but not *samisk* (same as `urfolk NOT samisk`) |
| [`(samisk OR urfolk) lesing`](?q=(samisk%20OR%20urfolk)%20lesing) | grouping: either of the first two, and *lesing* |
| [`/urfolk(et\|ene)?/`](?q=/urfolk(et%7Cene)?/) | a regular expression (JavaScript) |

- `OR`, `NOT` and `AND` are operators only in capitals; `or` is a word.
- `-` must touch its term (`-praksis`); a hyphen inside a word is a letter.
- `a b OR c` means *a* and (*b* or *c*): OR binds tighter than the space.
- In a regular expression `\b` fails next to æ, ø and å: write
  `(?<!\p{L})økonomi(?!\p{L})` instead.

**Check the word forms.** Under the search box each term has a line with
the number of words it matched and their matches; *Show word forms* lists
them, each with the number of plans. Untick a form to drop it: `samisk`
also matches *samiskfaget* and *samisk-norsk*; if you meant only the
adjective, untick the rest (or search `"samisk"`). The term's line then says
how many are left out. Unticked forms are kept in the link and in downloads.

**Where must all terms occur?** The setting *all terms in the same ...*
under *Search options* beside the search box (the scope of AND; the button
names it when it is not *plan*):

| Scope | [`samisk urfolk`](?q=samisk%20urfolk) in the same ... |
|---|---|
| plan (default) | [plan](?q=samisk%20urfolk&scope=plan) |
| section | [section](?q=samisk%20urfolk&scope=section) |
| line (a paragraph, heading or list item) | [line](?q=samisk%20urfolk&scope=paragraph) |
| sentence | [sentence](?q=samisk%20urfolk&scope=sentence) |
| within N words (here 5) | [within 5 words](?q=samisk%20urfolk&scope=words&n=5) |

A narrower scope usually finds fewer courses (run them in turn and watch the
counts): the words used together rather than somewhere in the same plan. The section scope reads only the sections' text, so text outside
every section cannot match there. NOT is always tested on the whole plan.

## Searching Within a Section

Two ways, which give the same result:

- **The *in* control** under *Search options* beside the search box (the
  button names the section when one is set): *full plan* (default), *content
  and learning outcomes* together (what the course is about), or one
  section. The whole query then searches that section. It stays in the link
  (`in=outcomes`) and applies in every view: the counts, Trend, Screening,
  Compare, Term lists and downloads.
- **A section prefix**: a section name and a colon before a term, for one
  term only.

| Query | Searches |
|---|---|
| [`samisk` in learning outcomes](?q=samisk&in=outcomes) | the learning outcomes (the control) |
| [`outcomes:samisk`](?q=outcomes:samisk), the same as [`læringsutbytte:samisk`](?q=l%C3%A6ringsutbytte:samisk) | the same, with the prefix |
| [`outcomes:samisk content:urfolk`](?q=outcomes:samisk%20content:urfolk) | *samisk* in the outcomes and *urfolk* in the content |
| [`samisk content:urfolk` in learning outcomes](?q=samisk%20content:urfolk&in=outcomes) | the same: a term's own prefix wins over the control |
| [`outcomes:(samisk OR urfolk)`](?q=outcomes:(samisk%20OR%20urfolk)) | a whole group in one section |
| [`reading:samisk`](?q=reading:samisk) | the reading list |
| [`samisk` in content and learning outcomes](?q=samisk&in=content_outcomes) | either of the two (the control) |
| [`content_outcomes:samisk`](?q=content_outcomes:samisk) | the same, with the prefix |

**How they combine.** The control puts its section's prefix on every term
that has none: with the control on *learning outcomes*, `samisk
content:urfolk` is `outcomes:samisk content:urfolk`. The word forms show it:
each term is listed with the section it searched (`outcomes:samisk`).
Without the control, a term without a prefix searches the whole plan.

Section names, English or Norwegian:

| English | Norwegian | Section |
|---|---|---|
| `content` | `innhold` | course content |
| `outcomes` | `læringsutbytte` | learning outcomes |
| `prerequisites` | `forkunnskaper` | prerequisites |
| `teaching` | `undervisning` | teaching and learning methods |
| `coursework` | `arbeidskrav` | coursework requirements |
| `assessment` | `vurdering` | assessment |
| `reading` | `pensum` | reading list |
| `practice` | `praksis` | practice (placement) |
| `content_outcomes` | `innhold_læringsutbytte` | course content or learning outcomes |

`-outcomes:samisk` (or `-samisk` with the control on learning outcomes)
finds plans whose outcomes do not mention *samisk*, including plans without
an outcomes section.

**What the course is about, or rules for the exam?** Many words stand
mostly in rules: [`"kunstig intelligens"`](?q=%22kunstig%20intelligens%22)
finds over a thousand teacher-education plans, but most of them name it only
where they say how AI may be used in the exam. The same goes for
[`plagiat`](?q=plagiat) and [`muntlig`](?q=muntlig).
*Where are the matches?*, beside the counts, shows it for your search, as the
number and share of the plan versions found:

- *in content or learning outcomes*: what the course is about. Click it to
  [search only there](?q=%22kunstig%20intelligens%22&in=content_outcomes).
- *not there, but in assessment or coursework requirements*: mostly rules.
- *only in other sections*: teaching methods, prerequisites, reading list or
  practice.
- *in no section*: headings, links, course facts, and text the rules did not
  sort.

Each plan version counts once, in the first line that fits, so the four add
up. With several terms, a plan counts in a line when any of them is there
(terms you exclude with `-` aside), so a search of content and learning
outcomes, which needs all of them there, can find fewer. The numbers follow
your filters. The button is not there when the search already names a section,
or when a plan can match without containing any of your terms (`-samisk`). In
all the courses at once the first count takes about 15 seconds, as the first
search in the sections does.

**The limits.** A section search can only find plans where that section was
extracted, and that share differs by section and by institution: almost
every plan has learning outcomes, content and assessment, but far fewer
have a reading list or a practice section, and some institutions have none.
[`reading:samisk`](?q=reading:samisk) therefore misses most of the courses
of [`samisk`](?q=samisk), and says nothing about an institution whose plans
have no reading list. Before you compare institutions on a section search:

- Open [section coverage](?view=institutions&cov=sections) (Institutions, *sections
  in the plans*): per institution, the share of the plan versions in the
  filter that have each section. A low share means the section search sees
  few of that institution's plans.
- Run the plain query too, and compare. The difference is what the section
  search leaves out: text in other sections, text outside every section, and
  plans without the section.
- Open a plan and its *Sections* tab (sections the plan lacks are greyed).
  In the plan tab the coloured margin shows which section each line went
  to; lines with a dotted mark are in no section.

**The *Sections* filter is not a search scope.** Ticking *Learning outcomes*
there keeps the plans that *have* such a section; the query still searches
the whole plan. Compare [`samisk` with that filter](?q=samisk&sec=learning_outcomes)
with [`samisk` in learning outcomes](?q=samisk&in=outcomes). The filter applies in every view: a plan
counts as a match in the list, the counts line, Trend and Term lists only
when it matches the query *and* has every ticked section. Without a query,
Trend and the counts line show the share of plans that have the sections.

## What the Numbers Mean

The line under the search box has two parts. First the result, with
made-up numbers *600 courses match (2,200 plan versions), in 12.8% of
course-years with a plan (2,500 of 19,500).*, then, set apart in grey, the
coverage it rests on: *79.5% of 24,500 course-years have a plan. In 2026:
11.8% match, 90.0% have a plan.* Without a query it reads *4,400 courses
with 17,000 plan versions.* and the coverage. Hover over the coverage for
what a course-year is.

- **Courses**: an institution and a course code. A course matches when one
  of its plan versions in force in the selected years matches.
- **Plan versions**: distinct plan texts of those courses.
- **Course-year**: a course in a year in which DBH lists it (counted once,
  however many programmes or semesters DBH lists it under). This is the
  unit of the shares, so a course offered for ten years weighs ten times as
  much as a course offered once.
- **Match share**: course-years whose plan matches, out of the course-years
  *with a plan*. A year without a plan is neither a match nor a miss.
- **Coverage**: the share of course-years that have a plan. Read every
  share with its coverage: a low coverage means the share rests on few
  plans.
- **In YEAR**: the match share and the coverage of the last year of
  the filter.

The Institutions view shows these numbers per institution: *Matching* and
*Match share* beside the coverage, and its *All* row adds up to this line.
Coverage itself does not change with the query: a plan is there or not
whatever you search for.

**Which plan is in force in a year** depends on the site (*Plan years* in
the Institutions view; *About the data* lists the institutions of each kind):

- *From the address*: the year is in the page's web address; the site keeps a page per academic year. An autumn course
  reads the plan of its academic year, a spring or summer course the
  academic year that began the autumn before.
- *Current plan only*: the site shows only the plan in force now (flagged
  with * in the Institutions view). A harvest counts only for the academic year
  it was made in, so such a site has plans only for the years it was
  harvested, and earlier years have no plan.

**Why a course-year has no plan** (the Institutions view's last column, and the tooltip
of a year without a plan in the list's year strip; *About the data* counts
them over the whole data; the code in brackets is the one in the tooltip and
the downloads, `no_plan_reason`):

- *no web address found* (`no URL`): the site has no page for the course in
  that year, or the harvest could not find its address.
- *page not found* (`404`): the site answered that the page does not exist.
- *page could not be fetched* (`fetch error`): another error, such as a
  timeout or a server error.
- *page without a plan* (`page, no plan`): a page was fetched, but it holds
  no plan (an empty shell or another page).
- *page not harvested* (`no page`): the address is known, but no harvest
  fetched it in that year (mostly sites that show only the plan in force).
- *not recorded*: no reason in the data.

A course taught in two semesters can fail in two ways; both are shown,
joined by "+".

## The Views

The tabs above the results. Each view opens with its name and its settings,
then a line saying what its numbers are; a number that lists courses says so
in its tooltip. Each keeps the query and the filters, and each applies them,
except where the view says so in a line in italics under that one: *Compare*
with two plans takes any two plans, whatever the filters, and the search
only marks its words in the text; the Institutions view's *sections in the plans* leaves
out the search and the *Sections* filter. *Term lists*, set apart at the end
of the row, is a tool rather than a view: it runs the list's terms, not the
search, with the filters applied.

- **List**: one row per course, with a strip of years (matching versions
  marked; hover a cell without a plan for the reason) and, with a query, the
  hits in its latest matching version and the number of matching versions.
  Click a course (or `Enter`) to read its plan with the matches marked and
  the section margin. Tabs: *Sections*, *Versions* (word-level differences
  between any two versions), *Source* (the page, when it was harvested, the
  programmes and years that use the plan, other courses with the same text).
  Example: search [`outcomes:samisk`](?q=outcomes:samisk), open a course,
  and see where the matches sit in its outcomes.
- **Trend**: by year, the share of course-years with a plan whose plan
  matches; overall, per institution or per study type; coverage as bars
  underneath. With neither a query nor a ticked *Sections* filter the lines
  show coverage. Click a point or a bar (or a cell of the *Table*) to list
  its courses. Example:
  [`samisk` per institution](?q=samisk&view=trend&by=inst).
- **Institutions**: per institution, course-years, those with a plan, the share,
  how plan years are found, and the most common reasons for a missing plan.
  With a query or a ticked *Sections* filter, also *Matching* (course-years
  whose plan matches) and *Match share* (of those with a plan); click a
  matching count to list its courses. The other counts are links only
  without a query or *Sections* filter, since the list would show just the
  matching courses. *Show* switches to *sections in the plans*: the share of
  the plan versions that have each section (the search is not applied
  there); without a query, click a share to list those courses (it ticks the
  section in the *Sections* filter). Shares under half are in bold. Example: [open it](?view=institutions)
  before comparing institutions,
  [`samisk` per institution](?q=samisk&view=institutions), and
  [section coverage](?view=institutions&cov=sections) before a section search.
- **Screening**: a random sample of hits (each match with 80 characters of
  context), drawn with a seed so it can be redrawn and cited. Tag each hit
  include (`i`), exclude (`e`) or maybe (`m`), add a note (`n`), open the
  plan (`o`), move with `j` / `k`, and read the precision. *New sample*
  draws another seed. *Export CSV* writes the sample with tags and notes.
  Tags are kept in this browser only. Example:
  [50 hits of `samisk`](?q=samisk&view=screen&seed=123456) to check how
  often it means something else.
- **Compare**: *Show* two plan versions side by side, differences marked:
  find a course on each side by institution, code or name, or click
  *compare* in a plan; B is by default the version before A. Or one year
  across institutions: the plans of the courses in the list in a column per
  institution, about 40 plans shared out over the institutions (at most 14
  a column for three institutions, at least 2 however many; narrow the filters to see the rest; set the subject or
  study type to line up one subject). Either can show one section
  only. Example: in a course with several versions, click *compare*, then
  pick an older version as B.
- **Term lists**: named lists of terms, each a query (Norwegian and English
  variants joined by OR, as `dybdelæring OR "deep learning"`), run with the
  search bar's scope of AND and section as a heatmap of terms (or terms per
  institution) by year; the darkest shade is the value 95% of the cells are
  at or below (the line under the title gives it), so one high cell does not
  make the rest pale. Click a cell to list its courses. Import and export the lists as
  YAML (the format of `LK20_terms.yaml`; see
  [Term Lists](README.md#term-lists) in the developer notes). Lists are kept
  in this browser only: send the YAML file along with a link. Example: *New
  list*, then *Add the current query* after searching
  [`samisk OR urfolk`](?q=samisk%20OR%20urfolk).

**The front page and About the data** are not tabs but pages at the top
(see [The Data](#the-data)). The front page has a search box, which shows
the results in the list, *Browse the courses*, example searches and links to
the views. An address without parameters opens it; every link with
parameters, like the examples here, opens the view it names. *Search* at the
top returns to the view you used last.

Every view is in the address bar: copy the link to cite or share exactly
what you see. The data version is at the top of the filters on
every view of Search.

## Downloads

*Download* in the header saves exactly what the list shows (filters, query,
unticked word forms), one row per course, plan version, course-year,
section or hit (keyword in context), as CSV, XLSX, Parquet, or text files
for NVivo, MAXQDA and ATLAS.ti. The ZIP also holds:

- `variables.csv`: the data dictionary, a description of every column;
- `manifest.json`: the query, scope, filters, data version and the link;
- `keys.csv`: the plan versions, to join with the published data files;
- `rebuild.R` and `rebuild.py`: code that rebuilds the table from a data
  release.

XLSX cuts text over Excel's limit of 32,767 characters per cell and flags
the row in `truncated`.

## Keyboard

| Key | Does |
|---|---|
| `/` | go to the search box |
| `j` / `k` | next / previous course in the list |
| `↓` / `↑` | the same, when a course in the list has the focus |
| `Enter` | open the course |
| `Esc` | leave the search box; close a dialog, the course or this guide |
| `?` | list the keyboard shortcuts (also *Keyboard shortcuts* at the top of Help) |
| Screening: `j` / `k`, `i` / `e` / `m`, `n`, `o` | next / previous hit; include / exclude / maybe; note; open the plan |

The keys do nothing while you type in a field; `Esc` leaves it.
