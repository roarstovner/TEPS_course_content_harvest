# Data Quality Notes


Generated: 2026-12-18

## Overview

| Institution | Rows | Codes | Years | Extracted OK | Rate | Median chars | Unique plans | Dedup % |
|:---|---:|---:|:---|---:|:---|---:|---:|:---|
| aho | 1411 | 384 | 2023-2026 | 316 | 22.4% | 3398 | 200 | 18.4% |
| barrattdue | 136 | 71 | 2026 | 46 | 33.8% | 2668 | 46 | 0.0% |
| dmmh | 5151 | 609 | 2013-2026 | 2732 | 53.0% | 5230 | 951 | 37.4% |
| fhs | 6752 | 1040 | 2017-2026 | 2384 | 35.3% | 4522 | 997 | 58.2% |
| fjellhaug | 1064 | 295 | 2025-2026 | 215 | 20.2% | 4636 | 153 | 28.8% |
| hfy | 30 | 30 | 2026 | 0 | 0.0% | NA | 0 | NaN% |
| himolde | 9468 | 979 | 2017-2026 | 4188 | 44.2% | 2918 | 2276 | 20.9% |
| hiof | 42678 | 6852 | 1994-2026 | 19142 | 44.9% | 4224 | 11000 | 20.3% |
| hivolda | 23892 | 2889 | 2000-2026 | 5725 | 24.0% | 4189 | 4758 | 16.9% |
| hvl | 45232 | 4983 | 2017-2026 | 32579 | 72.0% | 3815 | 15081 | 53.6% |
| inn | 31672 | 3427 | 2018-2026 | 17469 | 55.2% | 3647 | 3802 | 41.1% |
| khio | 896 | 356 | 2025-2026 | 347 | 38.7% | 1992 | 328 | 5.5% |
| ldh | 1237 | 165 | 2019-2026 | 313 | 25.3% | 3187 | 107 | 64.0% |
| mf | 1233 | 348 | 2025-2026 | 346 | 28.1% | 3504 | 317 | 7.8% |
| nhh | 1511 | 698 | 2025-2026 | 455 | 30.1% | 4111 | 423 | 1.6% |
| nih | 12793 | 1460 | 1990-2026 | 800 | 6.3% | 2458 | 704 | 11.2% |
| nla | 18647 | 2110 | 2001-2026 | 8423 | 45.2% | 5097 | 3946 | 53.2% |
| nmbu | 5584 | 1590 | 2025-2026 | 1055 | 18.9% | 3918 | 1031 | 2.3% |
| nmh | 10026 | 1000 | 2021-2026 | 5430 | 54.2% | 3070 | 1164 | 77.3% |
| nord | 39221 | 5419 | 2016-2026 | 36217 | 92.3% | 3298 | 9169 | 58.4% |
| ntnu | 266689 | 22376 | 1997-2026 | 181083 | 67.9% | 2838 | 63620 | 64.7% |
| onh | 100 | 100 | 2026 | 0 | 0.0% | NA | 0 | NaN% |
| oslomet | 37353 | 4113 | 2018-2026 | 37353 | 100.0% | 3939 | 12745 | 59.3% |
| phs | 2589 | 321 | 2021-2026 | 316 | 12.2% | 3800 | 154 | 31.6% |
| samas | 519 | 209 | 2025-2026 | 0 | 0.0% | NA | 0 | NaN% |
| steiner | 370 | 128 | 2025-2026 | 30 | 8.1% | 5027 | 15 | 50.0% |
| uia | 60346 | 5239 | 2012-2026 | 13844 | 22.9% | 2882 | 7094 | 45.7% |
| uib | 114529 | 7678 | 2004-2026 | 51793 | 45.2% | 3118 | 19002 | 59.0% |
| uio | 20850 | 5731 | 2025-2026 | 4143 | 19.9% | 3951 | 4046 | 1.6% |
| uis | 6527 | 2083 | 2007-2026 | 4814 | 73.8% | 4812 | 2940 | 37.3% |
| uit | 140699 | 11168 | 2004-2026 | 51992 | 37.0% | 3368 | 38524 | 21.2% |
| usn | 42755 | 5504 | 2018-2026 | 14954 | 35.0% | 5910 | 13994 | 6.3% |
| vid | 5312 | 995 | 2023-2026 | 1342 | 25.3% | 3636 | 852 | 32.9% |

**Total**: 957272 rows, 499846 with extracted text (52.2%), 225135
unique plans.

**Columns:**

- **Rows**: Total course-semester rows in harvested data (from DBH)
- **Codes**: Unique course codes (course_code_raw)
- **Extracted OK**: Rows with successfully extracted course plan text
- **Rate**: Extraction success rate (Extracted OK / Rows)
- **Median chars**: Median character count of extracted text
- **Unique plans**: Distinct course plans after normalization and
  deduplication
- **Dedup %**: Percentage of rows removed by deduplication (1 -
  unique/has_plan)

## Year coverage

Sites that show only the plan in force (`plan_years = "current"` in
`R/institution_config.R`) give, at each harvest, the plan of that
academic year only. Each harvest is kept, and an offering gets the plan
from a harvest made in its own academic year, or none
(`docs/harvesting.md` “Sites that show only the current plan”). In this
data their plans come from the harvests of 2025/26 (2026-04-04, 195
offerings) and 2026/27 (2026-10-17 to 2026-11-26, 6382 offerings), so
their offerings of other academic years have no plan. They are
barrattdue, fjellhaug, hfy, khio, mf, nhh, nmbu, onh, samas, steiner,
uio. The others have historical plans as far back as the site still
serves them. Share of offerings with a plan, by period:

| Institution | –2014 | 2015–17 | 2018–19 | 2020–21 | 2022–23 | 2024– |
|:------------|:------|:--------|:--------|:--------|:--------|:------|
| aho         |       |         |         |         | 0%      | 36%   |
| barrattdue  |       |         |         |         |         | 34%   |
| dmmh        | 4%    | 32%     | 65%     | 90%     | 92%     | 92%   |
| fhs         |       | 0%      | 5%      | 34%     | 79%     | 85%   |
| fjellhaug   |       |         |         |         |         | 20%   |
| hfy         |       |         |         |         |         | 0%    |
| himolde     |       | 0%      | 38%     | 49%     | 53%     | 49%   |
| hiof        | 34%   | 47%     | 51%     | 58%     | 59%     | 63%   |
| hivolda     | 0%    | 30%     | 45%     | 45%     | 48%     | 48%   |
| hvl         |       | 34%     | 73%     | 72%     | 74%     | 83%   |
| inn         |       |         | 0%      | 0%      | 100%    | 100%  |
| khio        |       |         |         |         |         | 39%   |
| ldh         |       |         | 0%      | 6%      | 25%     | 46%   |
| mf          |       |         |         |         |         | 28%   |
| nhh         |       |         |         |         |         | 30%   |
| nih         | 0%    | 0%      | 0%      | 0%      | 16%     | 40%   |
| nla         | 0%    | 10%     | 65%     | 71%     | 82%     | 83%   |
| nmbu        |       |         |         |         |         | 19%   |
| nmh         |       |         |         | 28%     | 57%     | 60%   |
| nord        |       | 77%     | 92%     | 97%     | 99%     | 99%   |
| ntnu        | 45%   | 70%     | 89%     | 92%     | 93%     | 93%   |
| onh         |       |         |         |         |         | 0%    |
| oslomet     |       |         | 100%    | 100%    | 100%    | 100%  |
| phs         |       |         |         | 0%      | 4%      | 23%   |
| samas       |       |         |         |         |         | 0%    |
| steiner     |       |         |         |         |         | 8%    |
| uia         | 0%    | 0%      | 0%      | 43%     | 43%     | 49%   |
| uib         | 25%   | 40%     | 48%     | 54%     | 58%     | 70%   |
| uio         |       |         |         |         |         | 20%   |
| uis         | 92%   | 96%     | 95%     | 91%     | 92%     | 64%   |
| uit         | 37%   | 31%     | 37%     | 40%     | 40%     | 39%   |
| usn         |       |         | 28%     | 33%     | 36%     | 42%   |
| vid         |       |         |         |         | 0%      | 35%   |

## Semester registration in DBH

DBH lists most courses under both spring and autumn of a year, also when
the course is taught, and its plan published, in one semester only. How
this shows up depends on the website:

- **Semester-specific pages** (HiOF, Hivolda, INN, NIH, NLA, UiA, USN):
  the other semester has no page (a 404, no USN version, or an INN page
  that shows a version starting later, see INN), so about half of the
  rows lack text by design. In 2026 this is most offerings without a
  plan in the teacher-education frame (INN 247, UiA 195, USN 171; gap
  analysis of 2026-11-15).
- **One page per course or year**: both rows get the same page, and
  deduplication collapses them.

The row-level **Rate** in the overview therefore understates coverage
for the first group. To compare institutions, count course-years (code ×
year) that have a plan in at least one semester:

| Institution | Course-years | Both semesters in DBH | Both reg., plan in one | Both reg., plan in both | Both reg., no plan | Course-years with plan | Row rate |
|:---|---:|:---|---:|---:|---:|:---|:---|
| aho | 799 | 77% | 180 | 5 | 427 | 30% | 22.4% |
| barrattdue | 71 | 92% | 42 | 0 | 23 | 65% | 33.8% |
| dmmh | 2853 | 81% | 884 | 262 | 1152 | 44% | 53.0% |
| fhs | 3609 | 87% | 15 | 1080 | 2048 | 36% | 35.3% |
| fjellhaug | 552 | 93% | 205 | 0 | 307 | 39% | 20.2% |
| hfy | 30 | 0% | 0 | 0 | 0 | 0% | 0.0% |
| himolde | 4985 | 90% | 2311 | 165 | 2007 | 54% | 44.2% |
| hiof | 24872 | 72% | 9302 | 1300 | 7204 | 50% | 44.9% |
| hivolda | 13514 | 77% | 4880 | 216 | 5282 | 41% | 24.0% |
| hvl | 23994 | 89% | 4295 | 13286 | 3657 | 80% | 72.0% |
| inn | 16658 | 90% | 3990 | 950 | 10074 | 33% | 55.2% |
| khio | 452 | 98% | 341 | 0 | 103 | 77% | 38.7% |
| ldh | 661 | 87% | 37 | 117 | 422 | 27% | 25.3% |
| mf | 640 | 93% | 274 | 26 | 293 | 50% | 28.1% |
| nhh | 775 | 95% | 430 | 0 | 306 | 55% | 30.1% |
| nih | 7265 | 76% | 611 | 42 | 4875 | 10% | 6.3% |
| nla | 10170 | 83% | 924 | 3539 | 4014 | 48% | 45.2% |
| nmbu | 2927 | 91% | 947 | 11 | 1699 | 36% | 18.9% |
| nmh | 5125 | 96% | 410 | 2285 | 2206 | 55% | 54.2% |
| nord | 21236 | 85% | 1066 | 9639 | 7280 | 58% | 92.3% |
| ntnu | 137222 | 72% | 8308 | 68333 | 21666 | 69% | 67.9% |
| onh | 100 | 0% | 0 | 0 | 0 | 0% | 0.0% |
| oslomet | 19751 | 89% | 2224 | 13808 | 1570 | 89% | 100.0% |
| phs | 1352 | 91% | 140 | 35 | 1062 | 14% | 12.2% |
| samas | 273 | 90% | 0 | 0 | 246 | 0% | 0.0% |
| steiner | 251 | 47% | 15 | 0 | 104 | 12% | 8.1% |
| uia | 31774 | 90% | 11664 | 265 | 16643 | 40% | 22.9% |
| uib | 57906 | 89% | 328 | 21808 | 29199 | 41% | 45.2% |
| uio | 10710 | 95% | 3878 | 42 | 6220 | 38% | 19.9% |
| uis | 3529 | 85% | 1183 | 1542 | 273 | 89% | 73.8% |
| uit | 73965 | 90% | 27265 | 9281 | 30188 | 54% | 37.0% |
| usn | 22756 | 88% | 12710 | 504 | 6785 | 63% | 35.0% |
| vid | 2755 | 93% | 910 | 133 | 1514 | 41% | 25.3% |

## Course-years without a plan

Why a course-year (code × year) has no plan in any semester, from
`data/interim/plan_gaps.RDS` (target `gaps`, `plan_gaps()` in
`R/pipeline.R`). **No URL**: the site has no page for that year, or URL
discovery found none (hivolda, uit, usn). **404**: the page was not
found. **Fetch error**: another error (ntnu’s “no information” pages,
uib). **Page, no plan**: a page shell, a page that is not the plan, or a
year missing from NLA’s JSON. **No page**: a current site without a
harvest in that year. **Between plans**: the course has a plan the year
before and the year after, so the gap is the likeliest to be a wrong URL
or a missed page; these are the ones to check by hand (`url_tried`, and
`url_next_door`, the page of an adjacent year that worked).

| Institution | Without plan | 404 | No URL | Fetch error | Page, no plan | No page | Between plans |
|:---|---:|---:|---:|---:|---:|---:|---:|
| aho | 534 | 0 | 516 | 0 | 30 | 0 | 0 |
| barrattdue | 25 | 0 | 25 | 0 | 0 | 0 | 0 |
| dmmh | 1592 | 1009 | 563 | 0 | 198 | 0 | 51 |
| fhs | 2298 | 8 | 2290 | 0 | 0 | 0 | 4 |
| fjellhaug | 337 | 0 | 135 | 0 | 0 | 202 | 0 |
| hfy | 30 | 0 | 7 | 0 | 0 | 23 | 0 |
| himolde | 2230 | 0 | 2158 | 0 | 321 | 0 | 122 |
| hiof | 12340 | 4522 | 7173 | 0 | 1841 | 0 | 379 |
| hivolda | 7884 | 0 | 7884 | 0 | 0 | 0 | 154 |
| hvl | 4772 | 4748 | 0 | 0 | 41 | 0 | 29 |
| inn | 11074 | 0 | 7408 | 0 | 3666 | 0 | 74 |
| khio | 105 | 0 | 0 | 0 | 0 | 105 | 0 |
| ldh | 479 | 0 | 479 | 0 | 0 | 0 | 0 |
| mf | 322 | 0 | 0 | 0 | 2 | 320 | 0 |
| nhh | 345 | 0 | 262 | 0 | 25 | 58 | 0 |
| nih | 6444 | 6441 | 0 | 0 | 7 | 0 | 6 |
| nla | 5228 | 3555 | 0 | 0 | 1689 | 0 | 7 |
| nmbu | 1723 | 0 | 0 | 0 | 0 | 1723 | 0 |
| nmh | 2199 | 0 | 2080 | 0 | 154 | 0 | 0 |
| nord | 8763 | 1577 | 0 | 147 | 7039 | 0 | 0 |
| ntnu | 42557 | 2474 | 0 | 39948 | 645 | 0 | 23 |
| onh | 100 | 0 | 18 | 0 | 0 | 82 | 0 |
| oslomet | 2264 | 0 | 0 | 0 | 2264 | 0 | 17 |
| phs | 1155 | 24 | 1150 | 0 | 73 | 0 | 0 |
| samas | 273 | 0 | 273 | 0 | 0 | 0 | 0 |
| steiner | 201 | 0 | 192 | 0 | 0 | 9 | 0 |
| uia | 18894 | 18882 | 0 | 0 | 759 | 0 | 587 |
| uib | 34215 | 28828 | 0 | 2841 | 2568 | 0 | 22 |
| uio | 6617 | 0 | 7 | 0 | 48 | 6562 | 0 |
| uis | 368 | 153 | 0 | 18 | 197 | 0 | 0 |
| uit | 32252 | 0 | 31886 | 0 | 1905 | 0 | 1900 |
| usn | 8042 | 0 | 8042 | 0 | 22 | 0 | 515 |
| vid | 1619 | 290 | 950 | 0 | 379 | 0 | 21 |

To list the gaps between plans:
`readRDS("data/interim/plan_gaps.RDS") |> dplyr::filter(between_plans)`.

Checked 2026-10-07 and 2026-10-08, all 208 gaps between plans: one was a
wrong URL, UiT’s ENG-2980 spring 2017 (an English twin, see UiT), so 207
remain. The 404s at HiOF (11 of 12 URLs; the twelfth is now an empty
page), HVL (5 of 5, soft 404) and NIH (4 of 4) are still 404. No URL
means the site has no page for that year: UiT’s semester picker has no
option for it (all 49; UiT’s other 3 are pages without a plan), USN
shows another year’s plan for every version number (all 30, both
semesters), and Hivolda’s course page lists no version for it (all 10,
mostly 2024). NTNU’s 3 (2010) still say “Det finnes ingen informasjon
for dette studieåret”; INN’s 7 show a later plan version. UiA’s 91 are
its autumn-2023 page shells (see UiA), and REL410 2024 is registered in
spring while UiA publishes it under autumn (the only such case among
UiA’s 74 course-years since 2020 that are 404).

## Coverage over course-years that had students

DBH lists courses that did not run in a year. Coverage is therefore also
given over two smaller sets of course-years (code with version × year),
from DBH’s latest student counts, a snapshot dated apart from the course
list (`docs/data-files.md`, “Input Data”; methods.qmd, “Population and
sampling frame”): **With students**, course-years with exam
registrations (table 905) or credits earned (table 900) in some semester
of the year (`had_students`); **With exam registrations and credits**,
both. **All** is every course-year in the data. A share is the
course-years in the set with a plan in some semester over the
course-years in the set: a plan of a course-year without students counts
only under All, and no plan is dropped. The counts sit in the exam
semester and DBH publishes them about a semester late: years marked
**provisional** (`counts_provisional`) lack the latest autumn, and their
sets with students and with both can still grow (the set with both holds
only complete years).

All years, by institution:

| Institution | Some year provisional | All | With students | With exam registrations and credits |
|:---|:---|:---|:---|:---|
| aho | TRUE | 240 / 799 (30%) |  |  |
| barrattdue | TRUE | 46 / 71 (65%) |  |  |
| dmmh | TRUE | 1256 / 2853 (44%) |  |  |
| fhs | TRUE | 1304 / 3609 (36%) | 885 / 1511 (59%) | 733 / 1223 (60%) |
| fjellhaug | TRUE | 215 / 552 (39%) | 69 / 219 (32%) | 0 / 108 (0%) |
| hfy | TRUE | 0 / 30 (0%) |  |  |
| himolde | TRUE | 2713 / 4985 (54%) | 2374 / 3119 (76%) | 2085 / 2692 (77%) |
| hiof | TRUE | 12499 / 24872 (50%) | 10883 / 17519 (62%) | 9609 / 14296 (67%) |
| hivolda | TRUE | 5509 / 13514 (41%) | 4570 / 10445 (44%) | 3955 / 9006 (44%) |
| hvl | TRUE | 19220 / 23994 (80%) | 15161 / 16474 (92%) | 12845 / 13585 (95%) |
| inn | TRUE | 5502 / 16658 (33%) | 4162 / 12163 (34%) | 2972 / 10132 (29%) |
| khio | TRUE | 347 / 452 (77%) | 226 / 316 (72%) | 0 / 79 (0%) |
| ldh | TRUE | 180 / 661 (27%) |  |  |
| mf | TRUE | 318 / 640 (50%) | 139 / 318 (44%) | 22 / 167 (13%) |
| nhh | TRUE | 430 / 775 (55%) | 169 / 261 (65%) | 0 / 49 (0%) |
| nih | TRUE | 751 / 7265 (10%) | 619 / 4995 (12%) | 460 / 4291 (11%) |
| nla | TRUE | 4884 / 10170 (48%) | 3803 / 6593 (58%) | 3149 / 5106 (62%) |
| nmbu | TRUE | 1044 / 2927 (36%) | 562 / 1657 (34%) | 8 / 879 (1%) |
| nmh | TRUE | 2842 / 5125 (55%) | 1797 / 2251 (80%) | 1108 / 1306 (85%) |
| nord | TRUE | 12381 / 21236 (58%) | 9068 / 14082 (64%) | 7359 / 11484 (64%) |
| ntnu | TRUE | 94170 / 137222 (69%) | 71626 / 103004 (70%) | 62204 / 87313 (71%) |
| onh | TRUE | 0 / 100 (0%) |  |  |
| oslomet | TRUE | 17487 / 19751 (89%) | 14386 / 14995 (96%) | 12103 / 12335 (98%) |
| phs | TRUE | 190 / 1352 (14%) | 142 / 611 (23%) | 116 / 456 (25%) |
| samas | TRUE | 0 / 273 (0%) | 0 / 94 (0%) | 0 / 8 (0%) |
| steiner | TRUE | 30 / 251 (12%) | 21 / 125 (17%) | 5 / 45 (11%) |
| uia | TRUE | 12810 / 31774 (40%) | 9525 / 21391 (45%) | 7712 / 17811 (43%) |
| uib | TRUE | 23582 / 57906 (41%) | 19301 / 37151 (52%) | 16326 / 30349 (54%) |
| uio | TRUE | 4068 / 10710 (38%) | 1724 / 5033 (34%) | 32 / 2655 (1%) |
| uis | TRUE | 3149 / 3529 (89%) | 2236 / 2414 (93%) | 957 / 1037 (92%) |
| uit | TRUE | 39593 / 73965 (54%) | 31687 / 39636 (80%) | 26599 / 31788 (84%) |
| usn | TRUE | 14425 / 22756 (63%) | 12896 / 16133 (80%) | 11073 / 13301 (83%) |
| vid | TRUE | 1136 / 2755 (41%) | 930 / 1715 (54%) | 631 / 1261 (50%) |

By year since 2010 (a panel per institution; empty panels are sites that
publish only the current plan, whose 2026/27 offerings are not yet in
DBH):

![](data_notes_files/figure-commonmark/coverage-by-year-1.png)

## Interpreting the dedup ratio

High dedup (\>40%) is expected for current-year-only institutions where
DBH registers courses for both semesters but only one plan page exists
(see “Semester registration in DBH”).

Low dedup (\<10%) means most rows have genuinely different content,
typically because plans change between years/versions (HiOF, USN) or
each row is truly distinct (NIH, Steiner, UiO).

## robots.txt

The robots.txt of every host the harvests request, and of the new
institutions’ sites, was read on 2026-10-16; `data/robots_txt.csv` has
the date, the crawl delay and the disallowed paths that touch course
plans per host. The rules for all user agents apply: no robots.txt names
the harvest’s user agent.

- **Crawl delay.** NTNU asks for 10 seconds between requests and USN for
  5, which the harvest waits (`request_delay`; USN’s resolver waited 2
  seconds before 2026-10-16). UiB is harvested at 10 seconds since
  2026-09-30, although its robots.txt asks this only of one crawler
  (Scrapy) on 2026-10-16. BI’s course information site
  (programmeinfo.bi.no) asks for 10 seconds
- **Disallowed paths the harvests used.** Two sources of plans in the
  harvests up to 2026-10 are paths robots.txt disallows for all user
  agents: UiS’s PDF archive on `www6.uis.no` (see UiS) and Steiner’s
  subject PDFs under `/dokumenter/` (see Steiner). No other path the
  harvests request is disallowed. Since 2026-10-17 the harvest does not
  request a disallowed path unless a permission is recorded in the
  config: no institution has granted one (the project asks UiS);
  Steiner’s PDFs are fetched by the project lead’s decision of
  2026-10-19 (open data, five files), not by Steiner’s permission, and a
  host whose robots.txt has not been read stops the harvest. At the new
  institutions’ sites robots.txt disallows only the CMS’s own paths,
  search and staff pages, except that BI’s main site disallows PDF and
  Word files: a BI plan published as such a file would not be harvested

## Per-Institution Notes

Figures are in the tables above; the notes say why.

------------------------------------------------------------------------

### AHO (Oslo School of Architecture and Design)

- Added 2026-11-20 (all-courses frame); piloted 2026-11-21, harvested
  2026-11-23 from 2026 back to 2023, where no offering had a page and
  the harvest stopped (the years before are not harvested). Course pages
  from 2025 (three pages in 2024, none before; checked 2026-11-20), so
  DBH’s offerings of 2000-2024 have no plan. Course-years with a plan
  (build of 2026-11-24, counted 2026-11-25): none of 260 in 2023, 2 of
  185 in 2024 (61 110, EXFAC), 114 of 167 in 2025 and 122 of 160
  in 2026. A page per course and semester,
  `https://www.aho.no/studier/emner/{year}/{var|host}/{code}.html`, or
  in the English tree `/english/studies/courses/{year}/{spring|autumn}/`
  for a course taught in English; found in the sitemap
  (`resolve_urls_aho_batch()`), DBH’s code with a space as the page’s
  with a dash (“40 333” at `40-333.html`)
- Against the sitemap of 2026-11-20, 114 of DBH’s 167 course-years of
  2025 and 151 of 160 of 2026 have a page. Of the 53 course-years of
  2025 without one, 37 have no page in any year (the PhD courses,
  PHD-FRAMING, PHD-READING; the Master of Landscape Architecture’s
  61-series; 85 301) and 16 only in another year. DBH registers most
  courses in both semesters, the site in the semester taught: the other
  semester gets no page
- Of the 38 course-years of 2026 without a plan (counted 2026-11-25), 9
  have no page (MARV1-3, SOD1-2, SELVPROG, PHD-SPESIAL, 60 417, 85 301)
  and 29 a page that does not serve them: most are offerings DBH
  registers in spring 2026 whose only page is of autumn 2025, for that
  semester alone (40 333, 40 569-576, 60 315; `page_end_term`)
- Read from `#vrtx-content`, as at PHS: the title (with its semester,
  `page_term`), the facts list (credits, department, semester, language,
  level, duration) and the programme list, in no section, and the plan’s
  h2s (“Emnets innhold”, “Læringsutbytte for emnet”,
  “Undervisningsmetode for emnet”, “Beskrivelse av eksamen for kurset”;
  on English pages “Course description”, “Learning Outcome”, “Teaching”,
  “Examination”); not the course leaders (“Emneansvarlig”, “Course
  Leaders”), the reading-list link (Leganto), the table of contents’
  heading and the FS fetch stamp
- robots.txt (www.aho.no, read 2026-11-20) disallows only `/vrtx`, which
  the harvest does not request

------------------------------------------------------------------------

### Barratt Due (Barratt Due Institute of Music)

- Added 2026-11-20 (all-courses frame); piloted 2026-11-21 and harvested
  2026-11-23 (the pages of DBH 2026’s courses: 88 of its 136 offerings
  fetched, the other 48 without a page). Only the plan in force is
  published (`plan_years = "current"`; see “Year coverage”): no plan for
  offerings before the academic year of the first harvest (2026/27; DBH
  has Barratt Due from 2001). So 46 of the 71 course-years of 2026 have
  a plan, from their autumn offering, and the spring 2026 offerings
  (2025/26) none (counted 2026-11-25); the 25 without are the codes
  without a page (below)
- A page per course under its programme,
  `https://barrattdue.no/studier/hoyere-utdanning/{programme}/{code}/`
  (HØR1100 at `hoer1100/`; some with the title after the code; electives
  under `valgemner/`), and for courses taught in English under
  `/en/studier/`; found in the studies sitemap
  (`resolve_urls_barrattdue_batch()`). Against the sitemap of
  2026-11-20, 46 of DBH’s 71 codes of 2026 have a page; none for the
  master’s courses (UTPR*, EXHINS*: the master’s programme has a
  study-plan page, not course pages), the further-education courses
  VU-MUSDID and VU-PRAKSIS, PRAKSIS1-2, “UNGFIL I-III”, MIP2100 and some
  electives (EKS5100, KKOR5110, OORK5110, SPIN5120, GRUSKU5120)
- Two Norwegian pages of a code: VERK2100 has `verk2100/` (the plan in
  force) and `verk2100-2025/` (“tilhørende studieår t.o.m. 2025/2026”),
  PED2 `ped2/` and `ped2-2/` (the second adds “Innhold”); the page named
  by the code alone is taken. Which of PED2’s is meant for 2026/27 is
  not known
- Read from `main#main`: the code and name (in no section), the facts
  column “Kort om emnet” (credits, level, semesters, admission, place,
  final assessment; in no section), the columns “Læringsutbytte” and
  “Undervisning og læringsformer” and the accordions under “Mer om
  emnet”; not the breadcrumb. No staff names on the pages tested. One
  page’s learning outcomes open with a split word (“S” / “tudenter”,
  VERK2100), as on the site
- robots.txt (barrattdue.no, read 2026-11-20) disallows nothing

------------------------------------------------------------------------

### DMMH (Queen Maud University College of Early Childhood Education)

- Added 2026-11-20 (all-courses frame); piloted 2026-11-21, harvested
  2026-11-23 to 2026-11-24 from 2026 back to 2013, where no offering had
  a URL and the harvest stopped (the years before are not harvested). A
  page per course and semester on DMMH’s course catalogue,
  `https://studier.dmmh.no/nb/emne/{CODE}/{year}-{host|var}` (the
  catalogue software of INN’s), DBH’s code as it is. The catalogue’s
  semester menu starts in autumn 2014, so offerings before have no URL;
  the oldest versions are of autumn 2014 (BDBUL1000, BDKKK1010,
  BDPRA100, VUMEP6010; the other 39 pages of autumn 2014 show later
  versions)
- DMMH says plans before autumn 2017 are only sent by e-mail, and few of
  them are in the catalogue. Course-years with a plan (build of
  2026-11-24, counted 2026-11-25): 4 of 223 in 2014, 25 of 254 in 2015,
  64 of 286 in 2016, 108 of 295 in 2017 and 120 of 308 in 2018; 74-87% a
  year in 2019-2023 (117 of 158 in 2019, 129 of 148 in 2022); 102 of
  114, 101 of 113 and 117 of 127 in 2024-2026 (89-92%)
- A code without any page redirects to the course search (MATE2010,
  MVBBB6100 in 2017; the variants with `-TD` and `-OV1`/`-OV2`,
  2017-2018, such as BHKKK1010-TD, whose base code has a page): outcome
  `not_found` (`fetch_html_cols_single_dmmh()`). The variants are not
  given their base code’s page, which may be another programme’s plan
- Why course-years have no plan (counted 2026-11-25): in 2015-2018,
  89-94 codes a year have no page (`not_found`) and no plan in any year,
  in 2018 mostly courses DBH marks as discontinued (old codes such as
  DRAMA126, EDU3070) and bachelor theses (BHBAC3910, BMBAC3900), and in
  2017 and 2018 87 variants a year; the rest have a page of a later
  version only (49 in 2015, 33 in 2016, 6-8 in 2017-2018). From 2019,
  9-26 course-years a year have no page, most of them bachelor theses (9
  of the 10 of 2026: BDBAC4900, BHBAC3910, BKBAC3900, BLBAC4915 and
  others; the catalogue search finds none, checked 2026-11-21), and 0-15
  a page of a later version only
- Where a semester has no version, the page shows the latest one, with
  or without the notice “The course description for the semester you
  wanted is not published yet” (BLSRL1010 spring 2025 shows autumn 2025;
  BUPRA300 spring 2025, English only, autumn 2026; BPBUL1000 in 2016 and
  2017 the version of autumn 2015). The version’s first teaching
  semester (“Undervisningssemester”, `page_term`) decides: an offering
  before it gets no plan, one after it gets that version, as at INN
- Read from `section#main-content`: the title, the facts list (credits,
  semesters, level, programme, language; in no section, except the
  prerequisites) and the plan; not the table of contents, the approval
  (approver’s initials, date), the course leaders (“Emneansvarlig”,
  “Person in charge”) and the wide copy of the coursework and assessment
  tables (the narrow copy holds the same rows under the labels
  “Obligatoriske arbeidskrav:” and “Vurderinger:”, which open those
  sections). The reading list on current pages is loaded from Leganto by
  script and is not in the page: “Pensumliste” is empty; older pages
  (2015-2017) hold the list
- Courses taught in English (NECEC\*, BUPRA300) have English pages under
  `/nb/`, with English headings mapped in the config
  (`section_headings`)
- robots.txt (studier.dmmh.no, read 2026-11-20) asks a Crawl-delay of 10
  seconds (`request_delay = 10`) and disallows only Drupal’s defaults

------------------------------------------------------------------------

### FHS (Norwegian Defence University College)

- Added 2026-11-04 (all-courses frame). Course pages on Forsvaret’s site
  from autumn 2018, a page per version of the plan; an offering gets the
  latest version that starts in or before its semester, the one in force
  (`resolve_urls_fhs_batch()`). DBH’s offerings before the
  reorganisation of FHS’s education (2016-2019; codes such as M5-023,
  SEF1001MAD, VBU1-LED) have no page: in the pilot of 2026-11-04 none of
  47 course-years of 2018 and 3 of 47 of 2019 had one, against 36 of 39
  in 2022 and 40 of 45 in 2025
- A page is `/utdanning/emner/{CODE}/{year}-{HØST|VÅR}`; the code’s
  page, `/utdanning/emner/{CODE}`, lists the versions and answers 404
  for a code without pages. Read from `#main-container article`: the
  title, the facts box (credits, academic year, programmes, English
  title) and the plan; not the “Oppdatert” stamp and the versions menu.
  The title and facts box are in no section
- Forsvaret’s site has no robots.txt (404, read 2026-10-16); its sitemap
  answers 500

------------------------------------------------------------------------

### Fjellhaug (Fjellhaug International University College)

- Added 2026-11-05 (all-courses frame). Only the plan in force is
  published (`plan_years = "current"`; see “Year coverage”): no plan for
  offerings before the academic year of the first harvest (2026/27).
  Earlier plans are only in PDFs (the programmes’ study plans per
  semester from 2007, a course catalogue for autumn 2026;
  `/om-fih/arkiv-studieplaner`), which the harvest does not read
- A page per course code, `/emne/{code}` or, for most courses taught in
  English, `/en/subjects/{code}`, a few with the title after the code;
  found in the subject sitemaps (`resolve_urls_fjellhaug_batch()`,
  `docs/institutions.md`). Two pages have the slug of another code with
  a number (`/emne/btm1003-2` is RLE1003N’s, `/emne/rle1001-2`
  RLE1001N’s): until the resolver read their code from the title
  (2026-11-25), BTM1003 and RLE1001 had those pages (the harvests of
  2026-11-05 and 2026-11-15: their autumn 2026 offerings had another
  course’s plan) and RLE1003N and RLE1001N no URL. DBH’s courses at the
  Danish campuses (`-DK1` København, `-DK2` Aarhus; 206 of the 532
  offerings of 2025) and the variants `-IS` and `-EVU` take the page of
  the code without the suffix, which names the campuses in its facts box
- Read from `main#main`: the title, the facts box (code, credits,
  campus, language, start, duration) and the plan; not the breadcrumb,
  the menu of the plan’s parts, the plan’s second copy in accordions for
  phones and the label of the “Les mer” button that opens a long part
  (from 2026-11-25). The title and facts box are in no section
- Sections (2026-11-26): the pages for courses taught in English put the
  assessment and the coursework under “Exam and Assessment” (“Course
  Requirements:”, “Final Assessment:”), which the heading map did not
  know, so the 48 such plans of 2026 had neither section. “Oppmøte og
  fravær” and “Attendance and absence” hold the attendance requirement
  and the absence limit, coursework requirements. The final assessment
  follows the arbeidskrav in the same paragraph group (“Sluttvurdering”,
  the exam table), and goes back to assessment from there. The aid
  list’s heading (“Hjelpemiddeliste ved eksamen”) stays over its value
  (“Liste A”); “N/A” under it is no assessment text
- Sections (2026-11-26): “Emnet består av totalt 40 undervisningstimer i
  form av forelesninger og seminarer med obligatorisk oppmøte, …”
  (BTM2506) describes the teaching and stays in teaching methods; its
  absence limit after it (“… som ikke må ha et fravær på mer enn 30%”)
  stays there too. “Anbefalte forkunnskaper” over “Ingen” after a
  required course (PT1501) is no longer in prerequisites
- A private college; the site states no terms of use, only a privacy
  statement for visitors (checked 2026-11-05)
- robots.txt (fih.fjellhaug.no, read 2026-11-05) disallows only Craft
  CMS’s `/cpresources/`, `/vendor/`, `/.env` and `/cache/`
- The harvests of 2026-11-05 and 2026-11-15 join DBH 2026: 212 of its
  275 course-years have a plan (autumn; spring 2026 belongs to 2025/26).
  62 have no URL, codes the subject sitemaps have no page for:
  continuing-education variants (`-EVU`), online variants at the Danish
  campuses (BTM2008N-DK2, GRE1002N-DK1) and a few others (MET502,
  MET503, SJE1010; pilot of 2026-11-05; counted 2026-11-25)

------------------------------------------------------------------------

### HfY (Høyskolen for yrkesfag)

- Added 2026-12-07 (all-courses frame), harvested 2026-12-08 (the pilot
  sample was all 30 offerings of 2026). Only the plans in force are
  published (`plan_years = "current"`; see “Year coverage”): no plan for
  offerings before the academic year of the first harvest (2026/27; DBH
  has HfY from 2020). DBH’s offerings of 2026 are all of spring 2026
  (2025/26), so none has a plan until DBH registers the autumn of 2026:
  the 23 plans of the harvest wait for those offerings
- The course plans are in the programmes’ study plans, PDFs on
  `s3-gustav.imgix.net` linked from the programme pages
  (`/bachelor-i-byggeplassledelse`,
  `/bachelor-i-ledelse-av-tekniske-og-baerekraftige-bygningsinstallasjoner`,
  found on `/studieprogram`). Each PDF is split by course heading
  (“BPL1001 – Realfaglige redskap (10 studiepoeng)”, “11.1 Emneplan
  ITB1000 Realfaglige redskap”; `hfy_pdf_courses()`), and an offering
  takes its code’s plan (`strategy = "cohort_plans"`,
  `hfy_plan_index()`). The split text is the raw data; a run keeps each
  PDF’s bytes on the first row its text joined to (`pdf`), as LDH’s.
  Byggeplassledelse has three PDFs (the general part, without course
  plans; the fagskole part, BPL1001-BPL2002; the innfasing part,
  BPL2009-BPL3002), bygningsinstallasjoner one (the whole plan, linked
  as “2024”)
- In the PDFs of 2026-12-07, 23 of DBH’s 30 codes of 2026 have a plan;
  none for BPL2003-BPL2008, which the plan in force does not have (its
  courses after BPL2002 are BPL2009, BPL3001 and BPL3002; DBH registers
  BPL2003-BPL2008 in spring 2026), and ITB4001, which no PDF names
- A course is read as text after its metadata lines (“Studieprogram:”,
  “Undervisningsspråk:”; ITB’s table of code, name, programme, credits
  and language; `section_text_header`). Its headings “Eksamen og
  vurdering”, “Hjelpemidler til vurdering/eksamen”, “Arbeidskrav for
  emnet” and “Litteraturliste” are mapped in the config
  (`section_headings`); on the 23 plans of 2026-12-07 each has course
  content, learning outcomes and assessment, 22 coursework requirements
  (BPL3001 has none) and 22 a reading list. No staff names in the plans
  read
- robots.txt (hfy.no, read 2026-12-07) asks a Crawl-delay of 10 seconds
  (`request_delay = 10`) and disallows `/actions/`, which the harvest
  does not request; s3-gustav.imgix.net disallows nothing

------------------------------------------------------------------------

### HiOF (Ostfold University College)

- A plan sits in a faculty or department folder that DBH does not give,
  and a course no longer taught moves to `historiske-emner/`
  (`docs/institutions.md`); since 2026-10-21 `resolve_urls_hiof_batch()`
  reads the folder listings of the harvested years, where before only
  the teacher-education folders were built (11 of the 2026-10-17 pilot’s
  100 course-years had a page; 50 after the re-harvest of 2026-10-21).
  The selector lists fallbacks for the old and new page layouts
- Course-years without a page in the pilot sample (2026-10-21): the site
  lists no page of that code in that year’s folders. Most are DBH codes
  the site never used: 18 of the 25 in 2007 (the site’s 2007 codes are
  others, e.g. `hsaku10107` where DBH has AKU200), the PhD courses (no
  PhD folder under `/studier/emner/`), the administration’s courses
  (FEDV316, FEHP1509; `fellesemner/` starts in 2022) and the Academy of
  Performing Arts (`nta/` lists 6 pages in 2019 and none after 2021, so
  0 of its 10 course-years). A few have their page in the year before
  only: LMUKRLE11323 and LMUSPA11219, registered in 2025, are in
  `lusp/lusp/2024/`
- Courses taught in English may have their page only in the English tree
  (`/english/studies/courses/`), which the URL discovery reads since
  2026-10-28: the PhD courses (PHDDS, `iio/iio/`), the Academy of
  Performing Arts (`nta/`, 2024 and 2025) and the English master’s
  programmes (IRMGR, ITI). In the full harvest of 2026-10-28, 128 of the
  1833 offerings of 2024 and 2025 without a URL have a page there (ITI
  28, IRMGR 17, PHDDS 16, the Academy 35). Of the rest, 853 are the
  other semester of a course with a page in one, 259 are Academy and PhD
  offerings with no page in either tree, and some 590 are codes the site
  lists no page for in that year (an old code version DBH still
  registers, 198 of them with status “Avviklet”, or a course not taught
  that year; direct URLs checked 2026-10-28 answer 404)
- The offerings of 2024 and 2025 still without a URL after the retry of
  2026-11-02/03 (1042) are not a gap in the URL discovery. Over
  course-years: 560 of them are the other semester of a course-year with
  a plan, and only 77 course-years with students (`had_students`; 43
  with both exam registrations and credits) have no plan and an offering
  without a URL. Read again on 2026-11-04 (the listings of 2023–2025,
  both trees), the listings give none of the 1042 a page, and direct
  URLs in the likely folders answer 404 (IRF14121, HOVPAM10320, LUVTM113
  in 2025; FEUHPDIG20, HSSHV40517 in 2024). Of the 77, 58 have their
  code’s page only in another year, mostly the autumn before (IRF14121
  “Høst 2024”, none in 2025): the site no longer publishes the course,
  while DBH registers students in it (35 of the 77 have status
  “Avviklet” or “Avviklet med aktive studenter”), and the spring
  offering takes that autumn page but gets no plan, since the page is
  for that autumn only; 17 have no page in 2023–2025 at all (the
  Academy’s AACT and ASC, FEUHPDIG20, KUDRKUNST); 6 are an old version
  or variant of a code whose new one has a page that year (ITF20119 and
  ITF20123, IRM25016 and IRM25021, LSNOR10221FN and LSNOR10221), which
  is a different plan and is not matched. Of all 1369 course-years with
  students in 2024 and 2025, 111 have no plan: the 77, 29 whose page was
  fetched but is a page shell, the title and facts box only (ITI41222,
  HOVVEIL123, DIGLED10122: 270–740 characters of text) or shows a later
  semester (`videre/2025/host/lskas10116`, “Høst 2026”), and 5
  teacher-education course-years whose URL in `lusp/lusp/` answered 404
  on 2026-09-30 (LMAGENT21, LMBPED10522)
- Needs a browser-like user agent (`user_agent = "browser"`) to avoid
  403s
- Most rows without a plan are the other semester of a course registered
  in both (see “Semester registration in DBH”)
- Reading lists are part of the plan text; `.anon_hiof()` removes only
  the “Litteraturlista er sist oppdatert” line
- The table of contents’ heading (“Innholdsfortegnelse”,
  `h2.vrtx-toc-header`) is not read, as at NIH and HiMolde (2026-11-11;
  before, it was in every `course_plan`)
- Two `videre/` pages show a later semester’s plan than their URL
  (`videre/2019/var/lskno22215` is titled “Vår 2020”,
  `videre/2022/host/lskas10116` “Høst 2023”): `page_term` reads the
  semester in the page title, so the two offerings get no plan
  (2026-10-22). No offering of the teacher-education frame and no page
  in another folder is affected (their title semester equals the URL’s,
  or the title has none).

------------------------------------------------------------------------

### HiMolde (Molde University College)

- Added 2026-10-31 (all-courses frame). Pages from autumn 2018: DBH’s
  offerings of 1994-2017 (some 8 700) have no plan on the site (the full
  harvest of 2026-11-07 found no page for any of the 757 offerings of
  2017, and stopped there). Course-years with a plan: 2018 147 of 378
  (autumn only), 2019 236 of 378, 2022 321 of 512, 2025 375 of 604, 2026
  367 of 604 (counted 2026-11-25). Some DBH courses have no page in the
  year’s listings (checked for 2025: most PhD courses, DRL and DRHS, and
  several health master’s courses, MAK7xx; direct URLs answer 404). In
  the pilot (2026-11-06), 56 of 100 sampled course-years have a page
  (2018 10 of 25, 2019 16, 2022 16, 2025 14); the listings of 2022 and
  2025 hold no page for the others (JUR216, PMP300, SCM410; SND102,
  SNH102 and VIVO-2 only in 2022, ADM499 only in 2025)
- A spring offering whose only page is the autumn before’s, for that
  autumn alone, gets no plan (25 of the pilot’s 189 offerings; the
  page’s plan ends the term before, `page_end_term`; accepted by the
  user 2026-11-14). One page, VPL023 spring 2019, is a page shell
- A plan sits in a department folder DBH does not give, Norwegian or
  English tree; `resolve_urls_himolde_batch()` reads the folder listings
  (`docs/institutions.md`). An offering whose code the listings of its
  year do not hold gets no URL
- robots.txt disallows only `/vrtx`, which the harvest does not request
- Read from `#vrtx-fs-emne-content`: the title, the facts list (credits,
  department, campus, language, level, duration) and the plan; not the
  course coordinator, a guest lecturer’s line or biography in the plan’s
  text (“Lecturer:”, seminar courses), the timetable and reading-list
  links, the reading-list widget (“Pensumoversikt” and the titles of the
  course’s Leganto lists), the table of contents’ heading and the FS
  fetch stamp. The programme list is in the facts. The reading list
  itself is in Leganto: most plans’ “Pensum” holds only a link or a
  notice, which is no `reading_list` section
- Sections (2026-11-26): where the numbered requirements are list items
  (“Arbeidskrav I”, “Arbeidskrav II”) over a bold title (SYD204,
  2021-2024), title and text stay in coursework requirements; before,
  all but “Arbeidskrav I” fell back to teaching methods

------------------------------------------------------------------------

### Hivolda (Volda University College)

- Semester-specific pages have numeric ids
  (e.g. `/emne/MGL5-10NO2B/12177`) that metadata cannot give;
  `resolve_urls_hivolda_batch()` reads them from the course’s base page,
  matching “Haust” to “Høst”
- Rows without a plan are mostly semesters in which the course was not
  taught
- All DBH courses since 2000 were harvested 2026-10-20. The course pages
  list versions from autumn 2015 on, so none of the 6,326 course-years
  before 2015 has a plan (3,981 of them are codes with no page on the
  site), nor has spring 2015. In 2016–2025, 4,769 of 5,830 course-years
  have a plan (82%); of the rest, 162 are codes with no page and 899 are
  pages that list no version for that year

------------------------------------------------------------------------

### HVL (Western Norway University of Applied Sciences)

- A page that says the plan is only in English (a shell) is fetched from
  the English site instead (`english_page` in the config):
  “Emnebeskrivelsen finnes kun på engelsk” since 2026-10-14; “Dette
  emnet er kun beskrevet på engelsk”, “Dette emnet er berre skildra på
  engelsk” and “Se engelske nettsider for mer informasjon” since
  2026-10-17 (English-taught master’s courses of 2025 in the pilot
  sample: ADA512, BI4-301, MAS538, MMO5010; their 7 offerings, whose
  pointer had counted as a plan, were fetched again that day and got the
  English plan). The retry harvest of 2026-10-15 gave all 86 offerings
  with such a page and no plan an English plan (46 plans, mostly the
  English subject modules MGBEN and MGUEN); their English headings map
  like the Norwegian ones. The 5 MGBPE201E offerings of 2023-2025 were
  not retried, since their pointer had counted as a plan; a second retry
  harvest the same day gave them their English plan (3 plans)
- Year in the URL: the academic year the page is for (`/2025/` is
  “Emneplan for studieåret 2025/2026”), so a spring offering reads the
  year before (since 2026-10-14; until then it read the next study
  year’s plan). 42 of the 162 spring 2020 offerings have no plan: HVL
  has no 2019/20 page for them (“Vi kunne ikkje finne emnet du ser
  etter” in every harvest up to 2026-10-15); 39 of them had read
  2020/21’s plan before. Soft-404 “course not found” pages are detected
  at fetch time (`fetch_html_cols_single_hvl()`) and stored as no HTML
- The drug-calculation exams (“Medikamentregning”: SYKB001, SYKF001,
  SYKH001, SYKS001, SYKDB001, SYKDH001, BSDAUT001 and others, 0 credits,
  up to 750 exam registrations a year) have no course page:
  `/emne/2026/SYKF001` answers “Vi kunne ikkje finne emnet du ser etter”
  (checked 2026-11-20). They are exams within the nursing programmes,
  not courses, so their 10 course-years of 2026 have no plan
- Read from `div.l-body`: the title, the facts aside (credits, campus,
  semesters, language, programmes) and the plan; not the year stamp and
  links, and from the aside not the course coordinators (names), the
  semester’s exam schedule and the reading-list button

------------------------------------------------------------------------

### INN (Inland Norway University of Applied Sciences)

- No plans before 2022: INN’s site starts in 2022, so the URL builder
  returns NA for earlier years
- Some pages are the course search page (“Emnesøket gjelder kun fra …”)
  instead of a plan; the anonymizer turns them into NA
- Some courses are published in both Norwegian and English
- Where the requested semester has no version, the page shows the latest
  one, mostly with the notice “Emnebeskrivelsen for valgt semester er
  ikke publisert enda. Her er den siste versjonen vi har tilgjengelig.”,
  sometimes without it (2MNK172-2 and 2MNK172S-2 spring 2022 to spring
  2025 show the version from autumn 2025; INN3024-1 in 2023 “Teaching
  semester 2027 Spring”). Where the version’s start semester (the
  selected “Startsemestre”, `page_term`) is after the offering’s
  semester, the offering gets no plan: 1,151 offerings, 388 of the 407
  from 2022 (since 2026-10-20; before, the notice alone decided, and
  briefly the academic year, which kept a version starting the spring
  after an autumn offering: 15 offerings, 2023-2025). The banner
  “Statusmelding / Kun tilgjengelig på engelsk” (or “Kun tilgjengelig
  på” with the language left out, 26 pages) over a plan published in
  English only is cut as site boilerplate (since 2026-10-20). The April
  2026 harvest shows the same notice on the same pages
- DBH lists most INN courses in both semesters, while INN publishes one
  version a year: the other semester’s page shows the version that
  starts later and gets no plan (see “Semester registration in DBH”; 247
  of the 258 teacher-education offerings of 2026 without a plan,
  2026-11-15)
- No `practice` section: “Praksis” is a bold paragraph (`<p><strong>`)
  inside “Arbeids- og undervisningsformer”, not a heading, and under it
  stands one stock paragraph of the primary teacher programmes
  (“Praksisstudiet er en integrert del av fagene …”, 284
  teacher-education sections of the build of 2026-11-16) that says
  nothing about the course. It stays in teaching methods; the gap is
  recorded, not fixed (user decision 2026-11-14)

------------------------------------------------------------------------

### KHiO (Oslo National Academy of the Arts)

- Added 2026-11-01 (all-courses frame). Only the plan in force is
  published (`plan_years = "current"`; see “Year coverage”): no plan for
  offerings before the academic year of the first harvest (2026/27)
- A page per course version, `/emner/{code}-{version}` (DBH’s code with
  its version number, lower case: KK202-4 is `/emner/kk202-4`); the code
  without a version has no page. A version no longer taught keeps a page
  with its title, facts list and the plan’s headings and no text under
  them (KK202-3, 2026-11-01): outcome `not_found`, no plan
- Read from `main section.content`: the title, the facts list (credits,
  code, the programmes the course belongs to) and the plan; the title
  and facts list are in no section. The page has no year: it shows the
  version’s plan as it is now
- Courses taught in English (61 of the 703 offerings of 2025) have a
  full Norwegian page, which is used, and an English one at
  `/en/courses/{code}`
- robots.txt (read 2026-10-16) has only comments: nothing disallowed
- Three doctoral courses in DBH (DG900-1, DG930-1, DG950-1) have no
  page: the site answers 404 (pilot harvest, 2026-11-01)
- The full harvest of 2026-11-08 (DBH 2026) gives a plan to 347 of the
  352 course-years of 2026; the other 5 are `not_found` (a 404 or a
  version’s empty page; counted 2026-11-25)

------------------------------------------------------------------------

### LDH (Lovisenberg Diakonale University College)

- Added 2026-11-20 (all-courses frame); piloted 2026-11-21, harvested
  2026-11-23 from 2026 back to 2019, where no offering matched a plan
  and the harvest stopped (the years before are not harvested). A plan
  per programme cohort (`strategy = "cohort_plans"`,
  `harvest_cohort_plans()`): the bachelor in nursing’s course pages of
  the cohorts BIS24-BIS26
  (`/studietilbud/bachelor-i-sykepleie/emnerBIS/emnerBIS25/bsy-321`, in
  the sitemap), and the programme study plans (PDFs) linked from the
  programme pages and the page of earlier plans
  (`/student/semester-og-eksamensoversikt/tidligere-studieplaner`), each
  split by course heading (`ldh_pdf_courses()`): the older bachelor
  cohorts (BIS19-BIS23, the plan of 2019-2023 with the codes BSY-100 to
  BSYP-503) and every master’s and further-education programme, whose
  current plans are PDFs too. The split text is the raw data; a run
  keeps each PDF’s bytes on the first row its text joined to (`pdf`), as
  Steiner’s
- Which cohort’s plan an offering gets: a cohort that starts in a term
  (BIS25: autumn 2025; MAPRA “Kull V2025”: spring 2025) has a course in
  the plan’s semesters k1 to k2 (“Semester: 5 og 6”; “Tredje semester,
  høst”; on a course page the code’s first digit, BSY-321 in semester 3,
  as the page’s “3. semester: høst 2026” says), so in its terms start +
  k1 - 1 to start + k2 - 1 (the plan’s semesters are consecutive terms,
  also in part-time plans). An offering takes the cohort whose terms
  hold the offering’s term (a course page before a PDF), else the cohort
  that had the course last before it (a re-sit or delayed student: DBH
  registers codes of the plan of 2019-2023 up to 2025). BSY-321 in
  autumn 2026 is BIS25’s; MFSY-500 of MAPRA V2025 is in spring and
  autumn 2027. A course page whose term (“3. semester: høst 2026”,
  `page_term`) is not the offering’s gives no plan
- Without a plan: the exchange-practice codes (MOBP-6 to MOBP-30, eight
  codes), “BIS-EMNE” codes, the variants BSYP-300B, BSYP-400B, BSYP-501B
  to BSYP-503B, and the further education in palliative care (VIP),
  whose plan names its modules “EMNE 1”-“EMNE 3” without DBH’s codes
  (PALEKS1, PALEKS2 are its exams). MAKS has a full-time and a part-time
  plan of the same cohort (H2022), which the match does not tell apart
  (the first linked is taken)
- The oldest plan linked is the bachelor’s “Fagplan BIS12, justert for
  kull 2019” (autumn 2019); the master’s plans from 2021 (MAKNY V2021,
  MAKS H2021). On a sample of three study plans (MAPRA 2025, BIS21,
  BIS22; 2026-11-20) the split found every course; their text is the
  plan’s (purpose, content, learning outcomes, teaching, coursework,
  assessment) without staff names
- Course-years with a plan (build of 2026-11-24, counted 2026-11-25):
  none of 76 in 2019, 3 of 85 in 2020, 10 of 80 in 2021, 20-22 of 83-84
  a year in 2022-2024, 41 of 84 in 2025 and 64 of 84 in 2026. The site
  links the plans of the current cohorts and a few earlier ones only:
  DBH’s codes of the plans before 2019 (BIS-EMNE, K-MODUL, MAKS-*, VNS*,
  VOPS*; all of 2019’s) are in no linked plan, and a master’s course in
  its second semester or later has none in a year whose cohort started
  before the oldest linked plan of its programme (2025: MINA-200,
  MISY-300, MALSY-300, MFSY-500 and others). The 20 of 2026 without one
  are codes of the bullet above (MOBP-*, BIS-EMNE 2A, BSYP-501B to
  BSYP-503B, PALEKS1-2) and MAKS-EMNE D, MALME-200, MALSY-400,
  MFPAL-123, MNSY-400 and VPED-100
- A course page is read from `main`: the title, the cohort (“Gjelder
  BIS25”) and the facts box (“Om emnet”: English name, programme,
  credits, semester and term, language, prerequisites) in no section,
  and the plan’s h2s; not the breadcrumb, the facts box’s copy in the
  sidebar and the publication dates. A PDF’s course is read as text
  after its metadata lines (`section_text_header`)
- ldh.no has no robots.txt (404, read 2026-11-20): nothing disallowed

------------------------------------------------------------------------

### MF (MF Norwegian School of Theology)

- Only the plan in force is published (`plan_years = "current"`; see
  “Year coverage”). Selector `article .content-body`: the title and
  code, the facts box (credits, semester, language, programmes; without
  its buttons) and the plan; the title and facts box are in no section
- `.anon_mf()` cuts from “Emneansvarlig” to the end (names, contact
  details, marketing)
- The reading list is on a separate page; the plan holds only a link and
  a library notice, which `.anon_mf()` removes, so MF plans have no
  `reading_list` section
- Some course pages are closed to the public and answer HTTP 403 to
  every user agent, a browser’s too (access-restricted Drupal nodes: the
  PHI courses, such as PHI2030 and PHI2115, on 2026-10-17): outcome
  `forbidden`, no plan, not fetched again by `retry = TRUE`
- No `practice` section: the practice part of the PPU courses (“DELEMNE
  C: PRAKSIS 30 DAGER”, PPU1010, PPU1015, PPU1020) is an upper-case
  paragraph (`<p>`) inside the course description beside the other parts
  (DELEMNE A, B), not a heading, so it stays in course content (checked
  2026-11-16)

------------------------------------------------------------------------

### NHH (Norwegian School of Economics)

- Added 2026-10-31 (all-courses frame). Only the plan in force is
  published (`plan_years = "current"`; see “Year coverage”): no plan for
  offerings before the academic year of the first harvest (2026/27)
- A page per course in its teaching language, `/emner/{slug}/`, named
  from the title; `resolve_urls_nhh_batch()` finds it with the site
  search by course code (`docs/institutions.md`). A code the search does
  not find gets no URL (outcome `no_url`, no plan). In the pilot sample
  (2025, checked 2026-11-02) these are 81 of 195 offerings, in three
  groups:
  - The translator exams (programme “Translatøreksamen”, AUT1*, AUT2*,
    TRA1*, TRA2*, 0 credits; 11 codes, 20 offerings): the state
    authorisation exam for translators, an exam without teaching, so no
    course plan by nature
  - The NHH Executive courses (department “Avdeling for eksternt rettet
    virksomhet”, 261 of the 837 codes of 2025; 28 codes, 55 offerings):
    continuing education under `/executive/`, where a programme or a
    module open to all has a page for applicants (credits, start, target
    group, fee, contacts), without a course code; a few also hold
    learning outcomes and assessment (the module “Innovasjon og
    omstillingskraft (NHH)”, EXECUTIVE685). Most codes are parts of a
    programme with no page of their own: project papers and assignments
    (AFA211O, MØS412O, SEA416), thesis parts (FINTECH3O, SEAF5D, MØM5),
    company-internal modules (INT102D for DNB, INT161D), and Executive
    MBA modules that the programme page describes in a few lines (MAS403
    “Kilder til konkurransefortrinn”). A match by name would be unsafe
    (MODUL4 “Corporate Finance”, 9 credits, matches the 30-credit
    “Corporate Finance” programme), so they get no plan
  - Courses no longer taught (BAN436 “(expired)”, ELE428 and ENE433
    “(not offered)”; 3 codes, 6 offerings): the master’s course list
    (`/for-studenter/emner2/valgfrie-emner_master/`) names them without
    a link, and the site search has no page for them
- The page shows the current semester’s version (“Høst 2026”); a course
  taught in spring links to the next semester’s version (“Vår 2027”),
  which is not fetched, so its spring offering gets the autumn version
  (user decision 2026-11-14: the next semester’s version is not fetched)
- The full harvest of 2026-11-08 (DBH 2026) gives a plan to 432 of the
  675 course-years of 2026; 220 have no URL, the groups above (counted
  2026-11-25). DBH’s spring 2026 offerings belong to the academic year
  2025/26 and get no plan (see “Year coverage”)
- Read from `main#mainContent`: the code and title, the semester
  heading, the plan’s accordion and the facts aside (credits, language,
  teaching semester, programmes); not the course responsible box (names)
  and the link to the next semester’s version. A page fetched at
  `/emner/` has the Norwegian labels in the facts box, also for a course
  taught in English (the plan’s headings are the course’s own)
- Sections (2026-11-26): “Grading Scale”, “Vurderingsuttrykk” and
  “Permitted Support Material” stay over their values (“A - F”,
  “Calculator”); the pointer to the exam regulations after the aids
  (“All in accordance with Supplementary provisions …”, “Alt i henhold
  til Utfyllende bestemmelser …”) is in no section, nor are the stock
  re-take rule and a hand-out or deadline stated alone. The stock rule
  that approved coursework is valid for one semester, which many pages
  state under “Assessment” too, is in coursework requirements once
- Sections (2026-11-26): a page whose only text is the pointer “Se de
  engelske sidene for emnebeskrivelse” (SOL23) has no section, and so no
  plan; nor has the test course TEST “Testemne”, whose page holds the
  template text (“Læringsutbytte på bokmål”, “Tekst om hva du lærer”)
- robots.txt disallows only `/paraplyen` (the intranet)

------------------------------------------------------------------------

### NIH (Norwegian School of Sport Sciences)

- Short year range. Most 404s are the other semester of a course
  registered in both (see “Semester registration in DBH”)
- Pages exist by year folder,
  `/studier/emner/{year}/{host|var}/{code}.html`, and the site publishes
  them for few courses before 2025. The year indexes
  (`/studier/emner/{year}/{host|var}/`, read 2026-10-21) list 5 pages
  for 2021 (teacher education, LKI), 22 for 2022 (LKI, and FRI100,
  FRI101, IDR107, IDR111, IDR113, SPM100, TI100) and 163 for 2025 (both
  semesters). Every 404 of the pilot sample’s 2021 and 2022 course-years
  is a course the index of that year does not list (2021: 33 of 33
  course-years, 2022: 31 of 33), so NIH has no page for them; the code
  form is not the cause (`/studier/emner/faf314.html` is 404 too). The
  pilot sample’s 2025 404s are the other semester of a course registered
  in both, and the codes with Norwegian letters: the page of KRØ100 is
  `kro100.html`, which the harvest requested as `krø100.html` until
  2026-10-21 (`add_course_url_nih()` now writes ø as o)
- A course taught in English may have its page only in the English tree,
  `/english/studies/courses/{year}/{spring|autumn}/{code}.html` (THP111,
  LKI152, SPM123; from 2023): since 2026-11-23 an offering whose
  Norwegian URL answered 404 takes that page when the English tree lists
  it, as at UiA (148 offerings of 2023-2026 on 2026-11-23, before their
  retry harvest)
- Codes with a space or hyphen that are not course codes (MAS- ESSAY,
  UTV-ESSAY, essays on the master’s programmes) have no page in any year
- Read from `#vrtx-fs-emne-content`: the title, the facts list (credits,
  department, semester, duration, language) and the plan; not the course
  coordinator, the table of contents’ heading and the FS fetch stamp
- Sections (2026-11-26): a reading list that is only its label
  (“Pensum.”, “Pensum”, “Litteraturliste”; 12 plans in the build of
  2026-11-26) is no section

------------------------------------------------------------------------

### NLA (NLA University College)

- All DBH years (`plan_years = "url"`): a page per course and academic
  year, `/emneplan/{CODE}/{YYYY-YYYY}` (autumn 2024 and spring 2025 →
  2024-2025), whose embedded JSON holds the plan of that year only; the
  json block reader (`R/blocks.R`) takes the year of the row
- Harvests until 2026-10-17 fetched one page per course code, the URL of
  its first offering, and gave it to every year of the course. In the
  data built on 2026-10-16, 1,554 of NLA’s 2,074 teacher-ed offerings
  have another year’s page and so no plan (a plan for 2-8 % of the
  course-years 2018-2023), and 271 carry the HTTP 404 of the one URL
  requested for their course. Their own pages are fetched by a retry
  (`harvest_all(retry = c(RETRY_OUTCOMES, "not_found"))`: the 404 was
  recorded at URLs never requested); the pilot sample’s 125 were fetched
  on 2026-10-17 (61 plans, 42 not found, 22 pages of another year), and
  the other 1,811 teacher-ed offerings the same day (998 URLs: 1,459
  plans, 271 not found, 81 pages of another year; teacher-ed offerings
  with a plan 263 → 1,722)
- For a year it has no plan for, the site answers the year’s URL with
  another year’s plan (the JSON names the year), which gives the
  offering no plan: 22 of the 125 pages fetched on 2026-10-17, 14 of
  them spring 2017 (2016-2017: no NLA page in the raw store holds that
  year). So a row with a page but no plan has another year’s page: the
  site’s answer, or a harvest until 2026-10-17 not yet fetched again
- The `/studietilbud/emner/` URLs are rendered in the browser, so the
  harvest uses
  `/for-studenter/Studie-%20og%20emneplaner/emneplan/{CODE}/{YYYY-YYYY}`
- Courses taught in English (the Global Journalism master’s, GJ and IKF
  codes) have a plan with English headings, the same JSON fields as the
  Norwegian ones. Since 2026-10-21 they map like the Norwegian ones
  (“Introduction” course content, “Teaching and learning methods” and
  “Practice” teaching methods, “Final assessment” assessment, “Syllabus”
  the reading list, as “Pensum”); before, their 14 plans (none in the
  teacher-education frame) had no teaching methods and lost the
  introduction, the final assessment and the syllabus. “Scope”, “Course
  evaluation”, “Relevance within study programme”, “Credit reductions”,
  “Incompatible courses” and “Other rules” map to nothing, as their
  Norwegian headings do

------------------------------------------------------------------------

### NMBU (Norwegian University of Life Sciences)

- Only the plan in force is published (`plan_years = "current"`; see
  “Year coverage”); few course codes. Rows without a plan are 404s for
  discontinued courses, or spring 2025 offerings
- Of the 392 course-years of 2026 without a plan (checked 2026-11-20),
  most are codes without a course page: continuing-education courses
  with a `VU-` code (78 of the 91 in DBH 2026; `/emne/VU-APL375` and
  `/emne/VU-VET330` answer “Ikke funnet”), UNIS courses that DBH lists
  under NMBU (105: AB-202, AGF-216, “The University Centre in Svalbard”
  in the title; UNIS publishes them on unis.no), master’s theses and
  veterinary research and elective modules (79: M30-VET, VETFORSK403,
  22FRIE-VET), and courses DBH marks as discontinued (68)
- A course whose plan is only in English (M60-IES and NOVA-416 in the
  pilot sample, 4 offerings) has a Norwegian page with “Se engelsk
  emnebeskrivelse” or “See English text” under every heading; since
  2026-10-22 the English page (`/en/course/{code}`) is fetched instead
  (`english_page` in the config). A page fetched before gives no plan
- A course code with a Norwegian letter is in the site’s URL without it
  (MILJØ300 is `MILJO300`); until 2026-10-22 the harvest requested the
  letter and got 404

------------------------------------------------------------------------

### NMH (Norwegian Academy of Music)

- Added 2026-10-31 (all-courses frame). A study handbook per cohort,
  `/studiehandboker/startkull-{year}/`, from 2021: offerings before
  autumn 2021 get no URL. So 2021 has plans for autumn only: its 741
  spring offerings belong to the academic year 2020/21, which has no
  handbook, and 381 of its 753 course-years have a plan, against 413-491
  of 783-857 in 2022-2026 (autumn 2021: 397 of 777 offerings, autumn
  2022: 437 of 820; counted 2026-11-25). An offering takes the page of
  its code in the handbook of the cohort that starts in its academic
  year, else in the latest earlier handbook that lists the code
  (`resolve_urls_nmh_batch()`, `docs/institutions.md`). A handbook holds
  one cohort’s plans for all its years of study, so a second-year course
  gets the plan published for that year’s new cohort, not necessarily
  the version its students follow
- About half of DBH’s codes are in no handbook and get no URL: the
  exchange students’ courses (UTV\*), courses not taught any more and
  others. Ensembles, choirs and orchestra projects registered per number
  of projects (BLENS21-BLENS27, KAKOR20-KAKOR27, OSINF60-OSINF72,
  BFO20-BFO24) take their series’ one page (BLENS20, KAKOR, BFO) by code
  stem, only these four series (user decision 2026-11-14): 188 more
  offerings of 2021-2026 with a page, the ensemble’s general plan rather
  than one for the project. OSINF has no page in any handbook.
  CBE20-CBE32 and JAENS20-JAENS29 (Christiania Blåseensemble,
  Jazzensemble) joined the series on 2026-11-22 (user 2026-11-20): 256
  offerings of 2021-2026 (131 course-years, 22 of 2026); JAENS’s page is
  in the handbooks of 2021 and 2022 only, so later projects take the
  2022 page
- In 56 cases a code has two pages in one handbook (29 in 2021, 22 in
  2022). The page listed for the code alone (“OPERA21 - Operaseminar
  II”, DBH’s title and credits) is used rather than one listed for
  several codes (“OPERA20/21 - Operaseminar”): 81 offerings of eight
  codes. Of two pages listed alike, the first: compared on 2026-11-16,
  they are the same text (KPIMP10, MUSTEK21, BARIMP20) or the second is
  a later copy (in 2021 the 2022 cohort’s, without the facts list);
  INSTENS20 of 2022 has a second page with another title than DBH’s
- Read from `main#main`: the title, the facts box (code, level,
  category, credits, cohort) and the plan; not the breadcrumb and the
  publication stamp. The plan begins with a list of facts (“Emnetype”,
  “Gjennomføres”, “Avsluttende vurdering”, “Forhåndskrav”,
  “Undervisningsspråk”); since 2026-11-16 its labelled fields go to
  sections (“Forhåndskrav” the prior knowledge it names to
  prerequisites, “Pensum” to the reading list, “Avsluttende vurdering”
  to assessment), the rest to none. Courses taught in English have
  English pages in the Norwegian handbook (“Course description”,
  “Learning objectives”)
- Sections (2026-11-26): an `h3` under an `h2` in the plan is a
  sub-heading only when its whole text names a part: “Avsluttende
  vurdering” after the numbered requirements under “Arbeidskrav” starts
  assessment (KUNSTHO71B), “Pensum”, “Pensumlitteratur” and “Anbefalt
  litteratur” under “Avsluttende vurdering” the reading list (ALEX20);
  course topics, exam parts and numbered requirements stay lines of
  their section. Pages with `h3` headings and no `h2` (PERFPRAK20,
  DANS22, PRAKSADM20 before autumn 2024) are read from their text
- Sections (2026-11-26): an `h3` “Praksis” is a part of the `h2` it is
  under: under “Arbeidskrav” (DISTUD78) it stays in coursework
  requirements, as a line over its text, which is also practice, and
  under “Innhold” (INSTENS20) in course content; before, it opened
  teaching methods
- Some plans name the teacher in the text, “Faglærer i emnet: <name>.”
  (electives and ensembles: 10 of the 106 pages of the pilot sample,
  2026-10-31), which the generic anonymizer rules did not catch
  (“Emneansvarlig: <name>” and “Kontaktperson: <name>” they do); since
  2026-10-31 the names go and the role stays (the inline role rule
  allows “i emnet” after the role; 21 plans of the pilot pages)
- robots.txt disallows only Craft CMS’s `/cpresources/`, `/vendor/` and
  `/cache/`

------------------------------------------------------------------------

### Nord (Nord University)

- Year and semester in the URL, with Norwegian characters
  (`HØST`/`VÅR`); ASCII `HOEST` falls back to a generic page without
  year-specific content
- For a year it has no plan for, the page shows the current plan, headed
  “Gjeldende emnebeskrivelse (sist oppdatert 2026/27)” instead of
  “Emnebeskrivelse for 2023/24”. Where the year it names is after the
  offering’s academic year, the offering gets no plan (since
  2026-10-14): all offerings of 2016-2018 and 205 later ones, 761 in
  all. Where it is not, the page is the version in force that year
- A course taught in English (2025 in the pilot sample: BIO5023,
  BIO5031, BIO5036) has a Norwegian page with only the title, facts and
  “Emnet foregår på engelsk. Se engelske nettsider ved å velge engelsk
  språk.” (a shell); since 2026-10-17 the English page of the same year
  and semester is fetched instead
  (`/en/studies/courses/{code}?year=…&semester=…`, `english_page` in the
  config). It has the same accordions with English headings, and its
  year stamp (“Course description for 2025/26”, “Current active course
  description (last updated 2026/27)”) is read like the Norwegian one.
  The 3 pilot offerings were fetched again that day and got the English
  plan
- Accordion pages, read with a multi-element selector
- Read from `div.node__content`: the plan and the sidebar’s facts
  (language, credits, faculty, campus) after it, in no section; not the
  sidebar’s semester picker, staff and Leganto link
- The arbeidskrav and compulsory attendance are mostly lines inside the
  assessment text (“Arbeidskrav (AK): …”, “OD: Obligatorisk deltakelse
  …”, “To arbeidskrav.”, “Coursework requirements:”); they move to
  coursework requirements (`section_inline_coursework`; abbreviations,
  number words and English since 2026-10-21). “Arbeidskrav og
  hjemmeeksamen (3 dager)” stays in assessment and is copied. Gate lines
  under Læringsaktiviteter stay in teaching methods (MET2000 spring
  2022’s “Arbeidskrav:” block, SYK5026 autumn 2025’s OD and AK
  paragraphs)

------------------------------------------------------------------------

### NTNU (Norwegian University of Science and Technology)

- Year in the URL, no semester: the academic year the page is for
  (`/2025` is “Studieår 2025/2026”), so a spring or summer offering
  reads the year before (since 2026-10-14; until then it read the next
  study year’s plan). The site has no plans before 2007/08 (“Det finnes
  ingen informasjon for dette studieåret”), so the 150 spring and summer
  2007 offerings, which read 2006/07, have none; 147 of them had read
  2007/08’s plan before. DBH’s codes with a one-letter variant suffix
  are fetched without it: “-A” (MGLU1101-A, the primary teacher courses)
  and, since 2026-11-22, “-B”, “-C”, “-E”, “-K” and “-X” (SOL420-B,
  BØA2020-C, LVUT8005-K; 136 course-years, 7 of 2026); with the suffix
  the site has no information. Pages saying no information is available
  raise `ntnu_no_info_error`; robots.txt asks for a 10-second crawl
  delay
- The exam tab (FS’s exam registration: assessment form, grading scale,
  and per exam session the exam parts with weight, duration and
  permitted aids) is in `course_plan` without dates, times, rooms and
  comments; the assessment section and the plan id keep one session of
  it (`exam_sessions`). The timetable tab (from 2025) is not read.
  `.anon_ntnu()` removes the contact block (course coordinator,
  teachers); the responsible unit stays, and the dedup hash ignores it
- The arbeidskrav are listed under “Mer om vurdering” (“OBLIGATORISKE
  ARBEIDSKRAV”, “Obligatoriske aktiviteter:”), often with only
  “Obligatoriske arbeidskrav iht. emnebeskrivelsen” under the coursework
  heading; since 2026-10-20 the block moves from the assessment section
  to coursework requirements (`section_inline_coursework`). Arbeidskrav
  and “Vurderingsform:” lines under Læringsformer stay in teaching
  methods (52 and 19 sections)
- A course whose plan is only in English (master’s courses at Gjøvik in
  the pilot sample: IMT4127 2022, IMT4312 2025, MACS490 2025, SMF1081
  spring 2022) has a Norwegian page whose course content, and mostly
  every other part, says only “See English version.”, “Se engelsk
  beskrivelse.” or “Se engelsk tekst.”; since 2026-10-19 the English
  page on www.ntnu.edu is fetched instead (`english_page` in the
  config), with the same layout and English headings. Such a page
  fetched before gives no plan, though its exam tab would make it one.
  The 7 pilot offerings were fetched again on 2026-10-19 and got the
  English plan, as did GEOG2500 spring 2022, autumn 2022 and spring 2023
  (3 teacher-education offerings), whose course content says only “Se
  engelsk tekst.”
- The spring and autumn offerings of a year read the same page, fetched
  at different times. Between the fetches NTNU reworded the stock
  credit-overlap note (“Dette emne har …” / “Dette emnet har …”) and
  changed programme lists, so 555 pages gave two plans until 2026-10-13.
  The admission programme list, the credit-reduction box and the subject
  areas are now outside the plan id, and the banners (“Nytt fra
  studieåret …”, “Undervises ikke studieåret …”) are not read
- UNIS courses that DBH lists under NTNU (164 course-years of 2026:
  AB202, AG335, AGF216, AT324, AS101; UNIS publishes them on unis.no)
  answer “Det finnes ingen informasjon for dette studieåret”
  (`ntnu_no_info_error`, outcome fetch error), also for 2026/27 (AB202,
  checked 2026-11-20). They are most of NTNU’s 211 fetch errors of 2026;
  the others are courses DBH marks as discontinued (33) and 8 codes with
  a variant suffix other than -A (SOL420-B, BØA2020-C, LVUT8005-K),
  whose page is at the code without it (`/SOL420/2026` has the plan,
  `/SOL420-B/2026` has no information); the URL builder dropped only -A
  until 2026-11-22 and drops any one-letter suffix since, so a retry
  fetches them

------------------------------------------------------------------------

### ONH (Oslo New University College)

- Added 2026-11-20 (all-courses frame); its pilot and full harvest wait.
  Only the plan in force is published (`plan_years = "current"`; see
  “Year coverage”): no plan for offerings before the academic year of
  the first harvest (2026/27; DBH has ONH from 2021)
- A page per course code, its URL named from the title, code and credits
  in several spellings
  (`/Emner/Psykologi-som-fag-og-vitenskap-PSY1120-15-sp`,
  `/emner/okad3110-Etikk-...-15-sp`,
  `/digital-markedsforing/emner/okad1110-bedriftsokonomi`); found in the
  sitemap (`resolve_urls_onh_batch()`). DBH’s ØKAD codes are the site’s
  OKAD (or ØKAD, percent-encoded). Against the sitemap of 2026-11-20,
  196 of DBH’s 234 codes of 2026 have a page; none for most
  international-studies master’s courses (INT6010-INT6940), the
  psychology master’s PSY4410-PSY4430 and PSY6120-PSY6160, the
  statistics courses (STAT1120, STAT1125, STAT3210), the medical
  preparatory courses (MB1110-MB1820, “Ungarsk 1”, “Ungarsk 2”) and
  “Valgemne 22,5 sp”. PSY2281 has two pages (“Fremtidens arbeidsliv 2”
  and “II”): the first is taken
- Read from `main > article`: the title, the summary under it, the facts
  (study form, credits, place, start, exam form) and the plan, “Om
  emnet:” and accordions (“Innhold i emnet”, “Læringsutbytte”,
  “Arbeidskrav og eksamen” with the sub-headings “Arbeidskrav” and
  “Eksamen”); not the breadcrumb, the price and its notice
  (“Registreringsavgift og utgifter til materiell kommer i tillegg”),
  the link to the exam dates, the application form and the sidebar. No
  staff names on the pages tested
- robots.txt (oslonyehoyskole.no, read 2026-11-20) disallows only
  Drupal’s defaults

------------------------------------------------------------------------

### OsloMet (Oslo Metropolitan University)

- The URL always uses `HØST`: spring URLs return 404. `/{YEAR}/HØST` is
  the plan of study year YEAR/YEAR+1, so a spring offering reads YEAR-1
  (since 2026-10-14). Pattern:
  `https://student.oslomet.no/studier/-/studieinfo/emne/{CODE}/{YEAR}/HØST`
- Re-harvested 2026-02-14 after the site moved to server-side rendering.
  Error pages (“Siden du leter etter finnes ikke”) become NA in the
  anonymizer
- `.anon_oslomet()` removes the “Emneansvarlig” block whole, up to
  “Emneoverlapp” or the end of the page: it holds one or more names,
  with a title, a part (“Delemne …: <name>”) or a role (“… coordinator:
  professor <name>”) (since 2026-10-17)
- **Practicum courses whose sections only say “Se fagplanen.” have no
  sections** (M1GP\*/M5GP\*, 132 of 248 offerings with a plan on
  2026-10-15; the others have text of their own and get its sections).
  The page’s “Fagplan” block is the programme-wide practicum plan for
  all study years, with no markup separating the years, so it is not
  read into the course’s sections. Their `course_plan` keeps the full
  page text. The Fagplan is not a course plan but a layer between the
  programme plan and the course plans, for the subject’s progression
  over the study years, so it stays unread (confirmed 2026-11-11, after
  the sections audit of 2026-11-08 asked to read it)
- The 2026/27 pages no longer carry the programme-wide “Fagplan” block
  (0 of 175 teacher-education plans, against 54 of 169 in 2025/26), so
  the median teacher-education plan is 12% shorter in the build of
  2026-11-15. This is composition, not lost text: a course’s plan of
  2026/27 has the same length per section as its plan of 2025/26 (median
  ratio 1.00), and nothing was cut by the pipeline

------------------------------------------------------------------------

### PHS (Norwegian Police University College)

- Added 2026-11-02 (all-courses frame). Course pages from autumn 2022:
  DBH’s offerings of 2012-2021 (some 5 600) have no plan on the site.
  The year folders’ listings hold every page (offerings they do not list
  answer 404, checked 2026-11-02), and few of DBH’s offerings have one:
  in the listings of 2026-11-02, 7 of the 463 offerings of 2022, 29 of
  460 in 2023, 110 of 434 in 2024 and 112 of 392 in 2025. Most
  continuing-education courses (Etter- og videreutdanning) and every
  Master i politivitenskap course of 2024-2025 have no course page; many
  continuing-education programmes publish a study plan (a PDF, or an FS
  programme page under
  `/studier/master-etter-og-videreutdanninger/{programme}/studieplaner/`)
  instead, which the harvest does not read
- A page is `/studier/emner/{year}/{var|host}/{code}.html` (code in
  lower case, Norwegian letters as ASCII: AVHØRUTD is `avhorutd.html`),
  or in the English tree
  `/english/studies/courses/{year}/{spring|autumn}/` (the NCFI861
  courses of the Nordic Computer Forensic Investigators programme);
  `resolve_urls_phs_batch()` reads the listings. The English pages hold
  the title (“NCFI861-1 null (Spring 2025)”), the facts and the
  programme list, and no plan: `fetch_html_cols_single_phs()` counts a
  page without plan text as not found (outcome `not_found`, since
  2026-11-02; the pilot harvest of 2026-11-02 stored the 7 English pages
  of its sample as fetched, before that check) A course over two
  semesters has one page, under its autumn (“PATRULJE01 Politipatruljen
  B1 (Høst 2025–Vår 2026)”); a spring offering whose autumn page is for
  the autumn alone gets no plan (`page_end_term`)
- robots.txt (read 2026-10-16) disallows only `/vrtx`, which the harvest
  does not request
- Read from `#vrtx-content`: the title, the facts list (credits,
  department, semester, duration), the programme list and the plan; not
  the reading-list link (Leganto), the table of contents’ heading and
  the FS fetch stamp. The title, facts and programme list are in no
  section

------------------------------------------------------------------------

### Samas (Sámi University of Applied Sciences)

- `noop` strategy, no plans: the website’s course codes (SÁM-1005,
  DUO-1014, …) do not correspond to DBH codes (V1SAM-1100-1, …), and the
  V1/V5 teacher education courses appear only in programme PDFs without
  per-course descriptions

------------------------------------------------------------------------

### Steiner (Rudolf Steiner University College)

- Only the plan in force is published (`plan_years = "current"`; see
  “Year coverage”). Plans come from five subject PDFs linked from
  wrapper pages at `steinerhoyskolen.no` (the PDFs themselves on
  Webflow’s CDN `cdn.prod.website-files.com` since 2026; its robots.txt,
  read 2026-11-15, is a 403, read as nothing disallowed, and the project
  lead allowed the harvest that day), split by course heading; the split
  text is the raw data. Runs until 2026-10 do not store the PDFs; since
  2026-11-06 a run keeps each PDF’s bytes on the first row its text
  joined to (`pdf`), and every harvest downloads the PDFs anew (until
  then a PDF kept in `temp/steiner/` from an earlier harvest was split
  again, so a harvest in a later academic year would have read last
  year’s PDFs). The runs until 2026-11 have no `url`: the PDF’s wrapper
  page is in `url.y`, which `read_harvest()` reads as `url` (since
  2026-11-06; until then the pipeline left it out and their offerings
  had no URL); later runs give it in `url` (and the fetch ledger). Their
  fetch ledger has no URL, so an offering of theirs takes its own
  outcome (`ok`)
- The site’s robots.txt (read 2026-10-16) disallows `/dokumenter/`,
  where the five PDFs are, for all user agents. Every Steiner plan comes
  from that path. Since 2026-10-19 they are fetched by the project
  lead’s decision (open data, five files, negligible traffic), not by a
  permission from Steiner, which was not asked (`robots_permission` in
  the config)
- The five PDFs are those of the bachelor Steinerpedagogisk
  lærerutdanning: they cover 15 emner of five subjects, which the course
  names of that programme and of the 1-7 teacher programme (M- codes)
  match. Of DBH 2025’s 125 Steiner course codes (106 without the emne
  suffix, 244 offerings), the all-courses harvest of 2026-10-19
  (2026/27, which joins DBH 2026) found a plan for 30 (60 offerings).
  The others have no source: the kindergarten teacher programmes, the
  master in Waldorf education, social pedagogy, further education, the
  practicum modules (M-LP1/2/3, BDP, BLP, DLP) and the bachelor theses.
  The 2026 run (2026-11-15, the first from the CDN; until then the new
  host had no robots.txt reading and its requests were refused) gives 30
  of DBH 2026’s 126 offerings a text and 15 a plan: the autumn 2026
  offerings, since spring 2026 is before the academic year of the
  harvest (TE frame 15 of 18)
- M-PEL2.1/M-PEL2.2 get the PDF’s PEL1.4/PEL1.5 plans
  (`.steiner_remap_pel_emne()`), and since 2026-10-19 (run
  `2026-10-19_121636`) the bachelor’s PEL1.4/PEL1.5 too: before, the
  remap replaced their key, so the run `2026-10-19` gave those 4
  offerings no plan (56 offerings with a plan, then 60). That M-PEL2
  emne 1/2 is PEL1 emne 4/5 is unconfirmed (2026-11-14): it rests on the
  course names, not on the programme description

------------------------------------------------------------------------

### UiA (University of Agder)

- The site has plans from 2020 on; earlier years return 404
- DBH registers most courses in both semesters, but UiA publishes one
  page, so most 404s are the other semester (see “Semester registration
  in DBH”)
- Autumn 2023: 95 pages are shells (title and facts box, no plan), so 91
  course-years have no plan between two that do. They are courses UiA
  now teaches in spring (94 pages say “Undervisningssemester: Vår”).
  Every copy UiA has rebuilt from FS since (2026-09-30, 10-06 and 10-08,
  by the page’s “Sist hentet fra FS”) is a shell, the English pages too;
  the full pages seen at 13:40 on 2026-10-07 were old copies, last
  fetched from FS in July 2024. The site no longer has these plans, so
  the offerings stay without one
- URL pattern:
  `https://www.uia.no/studier/emner/{year}/{semester}/{course_code}.html`;
  the semester folders are `host` and `var`. A course taught in English
  may have its page only in the English tree,
  `/english/studies/courses/{year}/{spring|autumn}/{course_code}.html`
  (MF-102, ME-112, ORG208): since 2026-11-23 an offering whose Norwegian
  URL answered 404 takes that page when the English tree lists it
  (`docs/institutions.md`, UiA; 1,743 offerings of 2020-2026 on
  2026-11-23, before their retry harvest)
- DBH’s variant suffixes `-G`, `-G2` and `-D` (MA-015-G, TFL011-G2,
  PRA090-D) are not in the site’s code: ma-015, tfl011, pra090 answer,
  the codes with the suffix never do (checked 2026-10-21). Until then
  the builder kept the suffix and the 41 such offerings in the raw
  store, and 37 of the pilot’s, were 404. The builder now drops the
  suffix. A few such courses have no page under either form (IKT623,
  IKT454, MA-015 and others in the 2022 and 2025 pilot years, 404 in
  both semesters): the site does not publish them, so they stay without
  a plan

------------------------------------------------------------------------

### UiB (University of Bergen)

- Year in the URL; accordion pages read with a multi-element selector;
  harvested at 10 seconds a page (`request_delay`, set 2026-09-30 for
  the crawl delay robots.txt was read to ask; on 2026-10-16 it asks it
  only of Scrapy, and the pace is kept)
- The page’s semester picker is dropped when the HTML is parsed
- Read from `div.region-inner.grid`: the title, level and facts list
  (credits, semester, code, number of semesters, language) and the main
  column; not the sidebar (contact e-mail, the semester’s exam schedule,
  a link to the department, so the responsible unit is not in
  `course_plan`)
- About 280 pages say “Vi opplever problemer med å hente inn
  eksamensinformasjon”: UiB’s exam information service fails for these
  courses, in every year. Fetching the 294 affected pages again on
  2026-10-02 fixed 7, so it is not a harvest error. The banner is
  removed from the sections, and these courses have no assessment text
- 72 pages say “Inga emnebeskriving tilgjengeleg” (no plan for that
  semester) and give no plan; 30 of them also carry “Feil i visning av
  emnebeskrivelse”. Fetched again on 2026-10-14, 29 still carry both and
  none gives a plan, so the plan is not on the site
- All courses (pilot sample of 100 course-years, 2010/2019/2022/2025):
  on 2026-10-17, 74 course-years answered 404 and 3 failed. Fetched
  again on 2026-10-21, 29 gave a page (HIS101, STAT260, PED322 among
  them): UiB’s site sometimes answers 404 for a page it has. The other
  48 have no page on UiB’s site, in any semester and without
  `start_semester` (12 of them checked so): 25 courses DBH last lists
  before 2025 or as discontinued (UiB keeps no page for a course it no
  longer offers, even for the semesters it ran), 14 PhD courses, 4
  master’s theses and other milestones (JUS399, MABARN351, MEDFLMIDT,
  GEO310), 2 UNIS courses (AB206, AG335, on unis.no), and 3 design
  semester blocks whose DBH code has a space (`BAR 3`, `UTV VISK 5H`;
  also not as `bar3` or `bar-3`). Every course-year of the sample with a
  page is of a course DBH still lists in 2025
- Codes with Æ, Ø or Å (ITØK\*, HELØK610, OD2RØNT, MED7-ØYE, LÆFR101,
  TPBARØN) were requested with the letters until 2026-11-22 and answered
  404 (543 offerings, 2009-2026); the page is named with them as ASCII
  (`itok264`, `laefr101`), which the URL builder writes since (18
  course-years of 2026, 367 of 2004-2026)
- 10 of 17,441 UiB plans say only “Informasjonen fins ikkje på norsk.”
  (also “TInformasjonen …”, with “Sjå dei engelske nettsidene.”):
  courses described only in English, whose English page is not fetched
  (UiB has no `english_page` setting). They count as no plan; fetching
  the English pages is not worth a harvest for 10 plans (2026-11-11,
  confirmed by the user 2026-11-14)

------------------------------------------------------------------------

### UiO (University of Oslo)

- Only the plan in force is published (`plan_years = "current"`; see
  “Year coverage”). Semester URLs (`/h24/`, `/v25/`) hold logistics
  (teachers, timetable, exam dates), not the plan
- The URL holds a faculty and department folder
  (`https://www.uio.no/studier/emner/{faculty}/{department}/{CODE}/`),
  read from UiO’s sitemap, which lists only the courses taught now; a
  course not listed gets the folder of the listed courses with its code
  prefix, else of its DBH department (`docs/institutions.md`). On
  2026-10-16, 3,689 of the 5,163 course codes active in DBH 2025 were
  listed. Of the 1,474 not listed (822 PhD level, 107 UNIS courses), a
  sample of 40 guessed URLs gave 11 pages; the rest were 404s: UNIS
  courses (on unis.no), PhD reading-list codes (`SP`) and odontology
  specialist codes have no page at UiO
- Read from `#vrtx-content`: the title, the plan and the facts box after
  it (“Fakta om emnet”: level, credits, semesters, language,
  department), in no section
- `.anon_uio()` cuts the generic “Mer om eksamen ved UiO” link list, up
  to the facts box

------------------------------------------------------------------------

### UiS (University of Stavanger)

- Current plans come from the course web page, older ones from the PDF
  archive linked in its semester dropdown (`html_pdf_discovery`); the
  PDFs are not stored, so their text is the raw data
- The PDF archive is on `www6.uis.no`, whose robots.txt (read
  2026-10-16) disallows every path but `/ansatt/` for all user agents.
  The harvests up to 2026-10 fetched it: 2,201 of the 2,719 UiS
  offerings with a plan text (2009-2025) have it from a PDF, the other
  518 from the course page on `www.uis.no`, which robots.txt allows.
  Since 2026-10-17 a UiS harvest does not request the PDFs (outcome
  `robots`) until UiS gives permission
- A dropdown entry is an academic year (“2024 - 2025”; its PDF says
  “studietilbudet for studieår 2024-2025”), so a spring or summer
  offering reads the year before (since 2026-10-14; until then it read
  the next academic year’s plan). For a year the dropdown lacks, the
  course page itself is fetched. It shows the latest version, the one
  selected in the dropdown; where that is after the offering’s academic
  year, the offering gets no plan (since 2026-10-14): 97 offerings, most
  of 2007-2018. A course page without a dropdown names no year and stays
  (96 offerings)
- Web pages are read from the blocks of `div.article`, without
  navigation and contact footer; the facts box (“Fakta”: code, credits,
  semesters, language) is in `course_plan` without its timetable and
  Leganto links, and in no section
- The 2026 plans come from the course web pages alone, since the PDF
  archive is disallowed (requests refused since 2026-10-17, outcome
  `robots`). A web page’s plan differs from a PDF’s: no reading list, a
  shorter exam table, and the “Vilkår” block in coursework requirements;
  so a 2026 plan is not comparable in length or sections with the PDF
  plans of earlier years (all courses 2026: 2,069 of 3,606 offerings
  with a plan; teacher education 327 of 353)

------------------------------------------------------------------------

### UiT (The Arctic University of Norway)

- **Historical plans** via document ids from the course page’s semester
  picker, plus the document the page itself shows (the latest; the
  picker leaves it out, so before 2026-10-21 the latest document of
  every course was missed, e.g. autumn 2025 for courses whose plan for
  spring 2026 was not yet published)
- Course-years without a document (pilot sample of all courses,
  2026-10-21, checked on the course pages: 33 of 100 course-years, after
  the shown document gave 7 more their URL). UiT’s documents follow the
  semesters a course is taught (LER-3101: every spring 2021-2026), while
  DBH also lists courses in years without a document:
  - The page exists but has no document for the DBH year (21): the
    documents stop years before (the PhD special-curriculum courses
    KJE-8810, MED-8815, SVF-8044: last document spring 2012, DBH 2025;
    PSY-3027 last spring 2021; HIF-3113 last spring 2023), start after
    it (2008: the earliest documents are autumn 2008, so spring 2008 has
    none; KJE-8897 and MED-3881 start in 2009), or skip it (SAM-1013:
    autumn 2024, then autumn 2026)
  - No course page at all (12): the page says “Error rendering
    component” for the code, also with DBH’s version suffix and in lower
    case. These are old doctoral programme codes of 2008 (FARMDG, FILDG,
    SOSANTDRSP2, SOSIODRSP1), codes such as XXX-1000 and BB351, and,
    likely, courses discontinued before the documents begin (REL-1012,
    SAM-0100 in 2008)
  - AG- and AGF- codes (DBH unit “UiT (uspesifisert underenhet)”,
    e.g. AG-323 “Sequence stratigraphy”) are by their codes and titles
    courses of UNIS on Svalbard, which publishes its plans on its own
    site; UiT’s pages have at most a 2012 document or none. They are not
    harvested
  - The semester picker can lack semesters whose documents uit.no still
    serves (checked 2026-11-20 and 2026-11-25): FIL-0700 (Examen
    philosophicum, about 1,200 exam registrations a year in DBH
    2024-2025) and JUR-1003 list documents up to spring 2023 and show
    spring 2027; MUS-2218 lists autumn 2024, then spring 2027. Their
    documents for autumn 2023 to autumn 2026 are no longer listed on the
    course page but are served by id, and UiT’s course list of each
    semester (`/utdanning/emner?ar=2025&semester=H`) still links them.
    Since 2026-11-25 an offering whose semester the picker lacks takes
    its document from that list, and a document serves only the semester
    it names (methods.qmd). In the build of 2026-11-24 this gives a
    document to 206 of the 5,664 course-years of 2023-2026 without a URL
    (167 of the 964 with students in DBH; 2026: 71 of 1,556), once a
    retry harvest has fetched them. The rest are courses with no
    students, discontinued courses, PhD courses and UNIS courses (153 of
    the course-years with students)
- The plan is read from `#maincontents`: the course code and title, the
  facts (campus, semester, credits, level) and `.mainContent` (since
  2026-10; the old `.hovedfelt > main > div.col-md-12` matched nothing
  after a site change, so the 2026-10 harvest first had no text); not
  the breadcrumbs and the apply button with the application period
- `.pre_uit()` removes the “OBS! Dette emnet tilhører et tidligere
  semester / år” banner and cuts from “Andre år og semester” / “Kontakt
  oss” (staff names and e-mails) to the end; the responsible unit from
  the contact block (“Ansvarlig enhet”, without its e-mail) stays, at
  the end of the text and in no section, and the plan id leaves it out
- Some pages say “Error rendering component” where the plan should be:
  the plan failed to render on UiT’s site, and these rows have only the
  title and facts, a page shell without a plan
- The semester picker can list a semester twice: an English document
  (“Course code:”, in all 5 cases an empty page) beside the Norwegian
  one. The Norwegian one is used; the first option was used before
  2026-10-08, and a retry harvest
  (`harvest_all(institutions = "uit", retry = TRUE)`) gave these 5
  offerings their plan

------------------------------------------------------------------------

### USN (University of South-Eastern Norway)

- Most rows without a plan are the other semester of a course registered
  in both (see “Semester registration in DBH”)
- The URL holds a plan version (1-3 are tried; all URLs found are 1
  or 2) that metadata cannot give:
  `https://www.usn.no/studier/studie-og-emneplaner/#/emne/{CODE}_{VERSION}_{YEAR}_{SEMESTER}`.
  Invalid version/year combinations silently show another page, so
  `resolve_urls_usn_batch()` renders each candidate in Chrome and checks
  the displayed year (`docs/institutions.md`)
- Content is rendered in Shadow DOM and read with `read_usn_live_html()`
- A semester with no plan of its own shows another semester’s plan under
  the banner “MERK: Emneplanen for dette semesteret er ikke klar ennå. …
  viser vi derfor emneplanen fra et tidligere semester.” Its displayed
  year is that other semester’s, so no URL is kept for it. Six pages of
  the 2026-09 harvest (HI-MOD4000 spring 2019, HI-MIG4000 and LH-HID1200
  spring 2022, LR-PRA3000 spring 2023, LRMF510 and MG1PP2 spring 2024)
  still carry the banner although they show the requested semester’s
  plan. The page read before them had shown the same plan, and the site
  keeps the banner until the page is reloaded. Loaded again on
  2026-10-13, they show the same plan text without the banner.
  `.cleanup_usn_text()` removes the banner, and the resolver now reloads
  a page that has the requested year and the banner
- A course taught in English has an English page (“Applies to: Course
  start autumn 2022”, banner “Note: The course plan for this semester is
  not available yet.”). Until 2026-10-21 the resolver read only
  “Undervisningsstart”, so such a course got no URL in any semester; it
  now reads both. In the pilot sample (all courses, 100 course-years)
  this gave 12 course-years a page (46 → 58), all of them English
  (MAR4020 autumn 2022, MET9000 spring 2025, FEMLI20 autumn 2018, …)
- The pilot’s other 42 course-years without a page (2026-10-21, version
  1 rendered in Chrome, versions 2-3 by the resolver): 21 show another
  semester’s plan under the banner (e.g. EK5420 autumn 2022 shows autumn
  2021, 4013 autumn 2025 shows spring 2024), 10 show a cohort plan from
  before USN (“Planen gjelder for: Kull 2017 HØST”, “Class of 2014
  Autumn”: 3489, 9210, RET2000D and four more in 2018, SAM 501, VVL1,
  PHDMOD500 in 2019; no plan of USN’s own), and 11 show an empty page
  with only the banner (no plan in any version: e.g. ALDSU122 and 9228
  in 2025, STREKON1 in 2022, HRM100 and SAMH in 2018). The old numeric
  codes (3489, 4013, 4505, 9210, 9228) are USN’s codes too; they have no
  plan of their own for the year
- English pages are read like the Norwegian ones (since 2026-10-21): the
  facts box ends at “Table of contents” as at “Innholdsfortegnelse”, and
  the English headings map like their Norwegian relatives
  (“Participation/Compulsory work”, “Compulsory Activity” coursework
  requirements, “Forms of assessment” assessment, “Supervised
  professional training” teaching methods, as “Praksis”; “Course is part
  of these studies”, “Approved course plan” and “Change description” are
  dropped, as their Norwegian headings are). “Miscellaneous” maps to
  nothing, as “Annet” does. Before, the 12 English pilot plans had no
  plan text (so their plan id held the facts box), the programme list
  went into their reading list (all 12), the approval stamp and change
  log into their assessment (7), and only 1 of them had a coursework
  section (now 11; assessment 11 → 12)
- The table of contents (“Innholdsfortegnelse”, “Table of contents” and
  the section names under it) stays in `extracted_text`, where the text
  reader takes the headings and the end of the facts box from it, and
  leaves `course_plan` and the plan id (`.anon_usn()`, 2026-11-11;
  before, it was in every `course_plan`)
- 99 GLU offerings of 2026 (55 codes, e.g. MG1PP1 spring, MG1NO1 autumn)
  have no URL: USN has not published their 2026 plans yet. Their pages
  show the 2025 plan under “MERK: Emneplanen for dette semesteret er
  ikke klar ennå”, and no later version exists (checked in Chromium
  2026-11-15), so the resolver is right to keep none. Retry after USN
  publishes:
  `harvest_all(institutions = "usn", years = 2026, retry = TRUE)`

------------------------------------------------------------------------

### VID (VID Specialized University)

- Added 2026-11-01 (all-courses frame). The course page holds the plans
  of every year and semester the course is taught in, from spring 2024
  (many spring 2024 entries have no text) to the next academic year:
  offerings before 2024 have no plan (DBH has VID from 2016)
- A page per course, `/studier/emner/{slug}-{code}` (slug from the
  title), found in the sitemap; a few codes have a second page with a
  numeric id after the code, for another programme or semester, and the
  offering takes the one with a plan for its semester. DBH codes without
  a course page (pilot, 2026-11-01: BASP1010, BATEOL1020, DIA5230,
  MAPS5010, MVBL1010, SOS-203 UTV, VULEVE8010; the site has, e.g.,
  BASP1010-O and MVBL1021) have no plan. Since 2026-11-22 a code that
  ends no page’s URL takes a page whose URL ends in it once a suffix of
  one or two letters is stripped from both (BASOS3030-H and -D:
  `...-basos3030`, BASP1010: `...-basp1010-o`, BAVER2040:
  `...-baver2040-d`, MACOMM5360-O: `...-macomm5360-s`): 13 codes, 35
  course-years from 2024 (10 of 2026); the suffix names a campus or form
  of delivery, so the plan may be another campus’s (`methods.qmd`)
- The plan is in the page’s JSON, not its HTML; `vid_plan_html()` reads
  the offering’s year and semester from it. A page whose JSON has no
  plan with text (MATRS5120) is outcome `not_found`. A page with plans
  for other semesters only gives the offering no plan: in the pilot, 25
  of the 70 course-years with a page had no plan for their year (most a
  course taught in other years, such as BAERG1050: spring 2025-2027
  only, DBH 2024)
- Read as HTML built from the JSON: the plan’s title, a facts list
  (code, credits, language, campus, duration, the programmes the course
  belongs to; in no section) and an h2 per paragraph and accordion. The
  reading list is a link (Leganto) and is not in the plan
- robots.txt (read 2026-10-16) allows everything for all user agents; it
  blocks AI crawlers by name
