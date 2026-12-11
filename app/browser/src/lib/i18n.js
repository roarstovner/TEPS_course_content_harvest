// The UI strings in English (en) and Norwegian Bokmål (nb), and the active
// language. The course plans themselves are not translated. `t(key, params)`
// reads the language at render time: App.svelte re-renders the page under a
// {#key} block when it changes, so plain module state suffices here.
import { setNumberLocale } from './format.js'

export const LANGS = ['en', 'nb']
const KEY = 'ui-lang'
let lang = 'en'

/** The language at start: the one chosen before, else the browser's
 *  (nb, nn or no: nb), else English. */
export function initialLang() {
  try {
    const l = localStorage.getItem(KEY)
    if (LANGS.includes(l)) return l
  } catch {
    // storage blocked: the browser's language
  }
  const nav = (typeof navigator !== 'undefined' && (navigator.languages?.[0] ?? navigator.language)) || ''
  return /^(nb|nn|no)\b/i.test(nav) ? 'nb' : 'en'
}

/** Make `l` the active language: strings, numbers, <html lang>, the title;
 *  remembered in the browser when `remember` is set. */
export function setLang(l, remember = false) {
  lang = LANGS.includes(l) ? l : 'en'
  setNumberLocale(lang)
  if (typeof document !== 'undefined') {
    document.documentElement.lang = lang
    document.title = t('app.title')
  }
  if (remember) {
    try {
      localStorage.setItem(KEY, lang)
    } catch {
      // storage blocked: the choice lasts until the page is left
    }
  }
}
export const getLang = () => lang

/** A UI string with `{name}` replaced from `params`; the key when missing. */
export function t(key, params) {
  const e = D[key]
  const s = e ? (e[lang === 'nb' ? 1 : 0] ?? e[0]) : key
  return params ? s.replace(/\{(\w+)\}/g, (m, k) => (k in params ? String(params[k]) : m)) : s
}

/** A field of the data in the active language: `label_no` or `label_en`
 *  (meta.json's sections, study types and groups); `other` the other one,
 *  for hover titles. */
export const local = (o, field) => (lang === 'nb' ? (o[`${field}_no`] ?? o[`${field}_en`]) : (o[`${field}_en`] ?? o[`${field}_no`]))
export const other = (o, field) => (lang === 'nb' ? o[`${field}_en`] : o[`${field}_no`])

/** The Norwegian names of filter values (data/filters.js has the English). */
export const NB_VALUES = {
  lvl: { LN: 'Lavere grad', HN: 'Høyere grad', AR: 'Årsstudium', VS: 'Videregående', 50: 'Eldre kode (50)' },
  lang: {
    NOR: 'Norsk', NOB: 'Norsk (bokmål)', NNO: 'Norsk (nynorsk)', ENG: 'Engelsk', SME: 'Nordsamisk', SMA: 'Sørsamisk',
    SMJ: 'Lulesamisk', SWE: 'Svensk', DAN: 'Dansk', FIN: 'Finsk', FRE: 'Fransk', GER: 'Tysk', SPA: 'Spansk',
    ITA: 'Italiensk', RUS: 'Russisk',
  },
}

/** Plain labels of the no-plan reasons in the data (`no_plan_reason`, set
 *  by plan_gaps() in R/pipeline.R): [English, Norwegian, and what each means
 *  in English and Norwegian (About the data)]. A course-year whose offerings
 *  (semesters) failed in different ways has the codes joined by " + ". The
 *  codes stay in tooltips and downloads (2026-12-11). */
export const REASONS = {
  'no URL': [
    'no web address found', 'fant ingen nettadresse',
    'The site has no page for the course in that year, or the harvest could not find its address.',
    'Nettstedet har ingen side for emnet det året, eller høstingen fant ikke adressen.',
  ],
  404: ['page not found', 'siden finnes ikke', 'The site answered that the page does not exist.', 'Nettstedet svarte at siden ikke finnes.'],
  'fetch error': [
    'page could not be fetched', 'siden kunne ikke hentes',
    'Another error, such as a timeout or a server error.', 'En annen feil, for eksempel tidsavbrudd eller serverfeil.',
  ],
  'page, no plan': [
    'page without a plan', 'side uten plan',
    'A page was fetched, but it holds no plan (an empty shell or another page).',
    'En side ble hentet, men den har ingen plan (et tomt skall eller en annen side).',
  ],
  'no page': [
    'page not harvested', 'siden ble ikke høstet',
    'The address is known, but no harvest fetched it in that year (mostly sites that show only the plan in force).',
    'Adressen er kjent, men ingen høsting hentet den det året (for det meste nettsteder som bare viser gjeldende plan).',
  ],
}

/** The plain label of a no-plan reason code (each part of a combined code);
 *  an unknown code as it is; none recorded: "not recorded". */
export const reasonLabel = (code) =>
  code == null
    ? t('src.notRecorded')
    : code
        .split(' + ')
        .map((c) => REASONS[c]?.[lang === 'nb' ? 1 : 0] ?? c)
        .join(' + ')

/** What a no-plan reason code (one part) means, in the UI language. */
export const reasonNote = (code) => (code == null ? t('ab.notRecorded') : (REASONS[code]?.[lang === 'nb' ? 3 : 2] ?? ''))

/** The keyboard shortcuts, for the overlay: [keys, dictionary key]. */
export const SHORTCUTS = {
  general: [
    [['/'], 'key.search'],
    [['j', 'k'], 'key.move'],
    [['↓', '↑'], 'key.arrows'],
    [['Enter'], 'key.open'],
    [['Esc'], 'key.esc'],
    [['?'], 'key.help'],
  ],
  screen: [
    [['j', 'k'], 'key.hit'],
    [['i', 'e', 'm'], 'key.tag'],
    [['n'], 'key.note'],
    [['o'], 'key.openplan'],
  ],
}

// key: [English, Norwegian Bokmål]
const D = {
  'app.title': ['Course Plan Browser', 'Emneplanleser'],
  'app.skip': ['Skip to the results', 'Hopp til resultatene'],
  'app.views': ['View', 'Visning'],
  'app.loading': ['Loading courses…', 'Laster emner…'],
  'x.show': ['Show', 'Vis'],
  'x.list': ['Click to list these courses', 'Klikk for å liste emnene'],
  // all courses with nothing loaded: the study types to choose from, in the middle pane
  'pick.title': ['All courses: choose the study types to load', 'Alle emner: velg studietypene som skal lastes'],
  'pick.intro': [
    '{c} courses of {n} study types, {mb} in all. Nothing is loaded yet: click a study type to load its courses and plans, or tick several in the tree on the left.',
    '{c} emner av {n} studietyper, {mb} i alt. Ingenting er lastet ennå: klikk en studietype for å laste emnene og planene, eller kryss av for flere i treet til venstre.',
  ],
  'pick.all': ['Load every study type', 'Last alle studietyper'],
  'pick.allNote': ['{mb}; needs a desktop browser and about {mem} of memory', '{mb}; krever en nettleser på PC og omtrent {mem} minne'],
  'pick.size': ['Download', 'Nedlasting'],
  'pick.loadTitle': ['Load only {name} ({code})', 'Last bare {name} ({code})'],
  'view.list': ['List', 'Liste'],
  'view.trend': ['Trend', 'Trend'],
  'view.coverage': ['Coverage', 'Dekning'],
  'view.screen': ['Screening', 'Gjennomgang'],
  'view.compare': ['Compare', 'Sammenlign'],
  'view.terms': ['Term lists', 'Termlister'],

  // header
  'h.search': ['Search', 'Søk'],
  'h.placeholder': ['Search the plans, e.g. fremmedspråk* morsmål*  (press / to focus)', 'Søk i planene, f.eks. fremmedspråk* morsmål*  (trykk / for å gå hit)'],
  'h.scope': ['all terms in the same', 'alle termer i samme'],
  'h.scopeAria': ['Scope of AND', 'Rekkevidde for AND'],
  'scope.plan': ['plan', 'plan'],
  'scope.section': ['section', 'seksjon'],
  'scope.paragraph': ['line', 'linje'],
  'scope.sentence': ['sentence', 'setning'],
  'scope.words': ['within N words', 'innenfor N ord'],
  'h.in': ['in', 'i'],
  'h.inAria': ['Search in', 'Søk i'],
  'h.inTitle': [
    'Search the whole plan or one section: a term without a section prefix searches the section chosen here; a term with its own prefix (content:urfolk) keeps it. The same as putting the section\'s prefix on every term.',
    'Søk i hele planen eller i én seksjon: en term uten seksjonsprefiks søker i seksjonen som er valgt her; en term med eget prefiks (content:urfolk) beholder det. Det samme som å sette seksjonens prefiks på hver term.',
  ],
  'h.full': ['full plan', 'hele planen'],
  'h.download': ['Download', 'Last ned'],
  'h.downloadTitle': ['Download the selection', 'Last ned utvalget'],
  'h.dlLoading': ['Download: available once the plan text has loaded', 'Last ned: mulig når planteksten er lastet'],
  'h.dlNothing': ['Download: nothing to download until a study type is loaded', 'Last ned: ingenting å laste ned før en studietype er lastet'],
  'h.dlSearching': ['Download: available once the search has finished', 'Last ned: mulig når søket er ferdig'],
  'h.help': ['Help', 'Hjelp'],
  'h.helpTitle': ['User guide', 'Brukerveiledning'],
  'h.keys': ['Keys', 'Taster'],
  'h.keysTitle': ['Keyboard shortcuts (?)', 'Hurtigtaster (?)'],
  'h.about': ['About the data', 'Om dataene'],
  'h.aboutTitle': ['What the data hold, their version, coverage and sources', 'Hva dataene inneholder, versjon, dekning og kilder'],
  'h.version': ['data version {v}', 'dataversjon {v}'],
  'h.versionTitle': ['Data version {v}, built {b}', 'Dataversjon {v}, bygget {b}'],
  'h.lang': ['Norsk', 'English'],
  'h.langTitle': ['Bytt språk til norsk', 'Switch the language to English'],
  'c.courses': ['courses', 'emner'],
  'c.versions': ['plan versions', 'planversjoner'],
  'c.match': ['of {w} course-years with a plan match ({p})', 'av {w} emneår med plan treffer ({p})'],
  'c.latest': ['in force in {y}: {p} match (coverage {c})', 'i {y}: {p} treffer (dekning {c})'],
  'c.coverage': ['coverage {p} of {n} course-years', 'dekning {p} av {n} emneår'],
  'c.waiting': ['search runs when the plan text has loaded', 'søket kjøres når planteksten er lastet'],
  'c.searching': ['searching…', 'søker…'],
  'c.loading': ['loading {f} {a} / {b}', 'laster {f} {a} / {b}'],
  // what each data file holds, for the loading notes
  'c.f.courses': ['the courses', 'emnene'],
  'c.f.course_years': ['the course-years', 'emneårene'],
  'c.f.programmes': ['the programmes', 'studieprogrammene'],
  'c.f.plans': ['the plan text', 'planteksten'],
  'c.f.sections': ['the sections', 'seksjonene'],
  'c.ms': ['search took {n} ms', 'søket tok {n} ms'],
  'c.failed': ['Loading or searching the data failed.', 'Lasting eller søk i dataene mislyktes.'],
  'c.retry': ['Try again', 'Prøv igjen'],
  'c.retryTitle': ['Reload the page: what has loaded comes from the browser\'s cache, the rest is fetched again', 'Last siden på nytt: det som er lastet, hentes fra nettleserens hurtigbuffer, resten hentes på nytt'],
  'c.preparing': ['preparing text…', 'klargjør teksten…'],
  'c.nothing': ['no study type loaded yet', 'ingen studietype er lastet ennå'],
  'c.sections': ['loading sections…', 'laster seksjonene…'],
  'wf.none': ['no match', 'ingen treff'],
  'wf.title': ['{c} matches in {p} plans', '{c} treff i {p} planer'],
  'wf.fewer': ['fewer', 'færre'],
  'wf.more': ['+{n} more', '+{n} til'],
  'wf.label': ['Word forms of {t}: untick one to leave it out', 'Ordformer av {t}: fjern krysset for å utelate en'],

  // results
  'r.label': ['Courses', 'Emner'],
  'r.def': ['Years:', 'År:'],
  'r.kMatch': ['the plan matches', 'planen treffer'],
  'r.kPlan': ['a plan', 'plan'],
  'r.kNone': ['no plan', 'ingen plan'],
  'r.kNot': ['not taught', 'ikke undervist'],
  'r.defHits': [
    'Hits: in the latest matching version; versions: the matching ones.',
    'Treff: i den siste versjonen som treffer; versjoner: de som treffer.',
  ],
  'r.none': ['No course matches.', 'Ingen emner treffer.'],
  'r.hit': ['{n} hit', '{n} treff'],
  'r.hits': ['{n} hits', '{n} treff'],
  'r.versions': ['{n} versions', '{n} versjoner'],
  'r.noPlan': ['{y}: taught, no plan ({r})', '{y}: undervist, ingen plan ({r})'],
  'r.code': ['{r}; code "{c}"', '{r}; kode «{c}»'],
  'r.more': ['Show more ({n} left)', 'Vis flere ({n} igjen)'],

  // filters
  'f.label': ['Filters', 'Filtre'],
  'f.data': ['Data', 'Data'],
  'f.data_te': ['Teacher education', 'Lærerutdanning'],
  'f.data_te_title': ['Courses of the five-year teacher-education master programmes', 'Emner i de femårige masterprogrammene i lærerutdanning'],
  'f.data_all': ['All courses', 'Alle emner'],
  'f.data_all_title': ['Every course of the harvested institutions, of every study type', 'Alle emner ved de høstede institusjonene, av alle studietyper'],
  'f.years': ['Years', 'År'],
  'f.from': ['From year', 'Fra år'],
  'f.to': ['To year', 'Til år'],
  'f.inst': ['Institution', 'Institusjon'],
  'f.subj': ['Subject', 'Fag'],
  'f.nus': ['NUS field', 'NUS-fagfelt'],
  'f.lvl': ['Level', 'Nivå'],
  'f.cr': ['Credits', 'Studiepoeng'],
  'f.lang': ['Language', 'Språk'],
  'f.sec': ['Sections', 'Seksjoner'],
  'f.secNote': ['a plan has all ticked', 'planen har alle avkryssede'],
  'f.loading': ['loading…', 'laster…'],
  'f.notGiven': ['(not given)', '(ikke oppgitt)'],
  'f.clear': ['Clear', 'Nullstill'],
  'f.filterValues': ['Filter {n} values', 'Filtrer {n} verdier'],
  'f.filterAria': ['Filter {t}', 'Filtrer {t}'],
  'st.title': ['Study type', 'Studietype'],
  'st.te': ['Five-year teacher education', 'Femårig lærerutdanning'],
  'st.all': ['All study types', 'Alle studietyper'],
  'st.allTitle': ['Every course, to search them all: loads {mb}; a desktop browser', 'Alle emner, for å søke i alle: laster {mb}; en nettleser på PC'],
  'st.filter': ['Filter {n} study types', 'Filtrer {n} studietyper'],
  'st.filterAria': ['Filter study types', 'Filtrer studietyper'],
  'st.collapse': ['Collapse {g}', 'Lukk {g}'],
  'st.expand': ['Expand {g}', 'Åpne {g}'],
  'st.count': [
    '{c} courses match the query and the other filters; coverage: {w} of {n} course-years have a plan',
    '{c} emner treffer søket og de andre filtrene; dekning: {w} av {n} emneår har plan',
  ],
  'st.absent': ['{n} not in this data', '{n} ikke i disse dataene'],
  'st.absentTitle': ['{name} ({code}): not in this data; the all-courses data adds it', '{name} ({code}): ikke i disse dataene; dataene med alle emner tar den med'],
  'st.none': ['No study type matches.', 'Ingen studietype treffer.'],
  'st.headCourses': ['courses', 'emner'],
  'st.headCov': ['coverage', 'dekning'],
  'st.headCovSize': ['coverage or size', 'dekning eller størrelse'],
  'st.groupCount': ['{a} of its {b} study types have courses in this data', '{a} av de {b} studietypene har emner i disse dataene'],
  'st.unloaded': ['{c} courses in the data; not loaded: ticking it loads {mb}', '{c} emner i dataene; ikke lastet: avkrysning laster {mb}'],
  'st.big': [
    'Loading this selection downloads {more}; with the study types already loaded the tab holds {all} of data, about {mem} of memory, {memSec} after a search in the sections. A large selection can make the tab slow or crash it, phones especially.',
    'Dette utvalget laster ned {more}; med studietypene som alt er lastet, holder fanen {all} data, omtrent {mem} minne, {memSec} etter et søk i seksjonene. Et stort utvalg kan gjøre fanen treg eller få den til å krasje, særlig på mobil.',
  ],
  'st.bigLoad': ['Load anyway', 'Last likevel'],
  'st.bigUndo': ['Undo', 'Angre'],
  'st.bigFirst': ['Or click a study type below to load only that one.', 'Eller klikk en studietype nedenfor for å laste bare den.'],
  'st.bigPick': ['Pick study types yourself', 'Velg studietyper selv'],
  'st.uncAria': ['Institutions not harvested', 'Institusjoner som ikke er høstet'],
  'st.unc': [
    'Not harvested: institutions with courses of the ticked study types in DBH, with their courses in {y}',
    'Ikke høstet: institusjoner med emner av de avkryssede studietypene i DBH, med emnene deres i {y}',
  ],
  'st.uncInst': ['{name} ({n} courses)', '{name} ({n} emner)'],
  'st.uncNone': ['none with courses in {y}', 'ingen med emner i {y}'],
  'st.uncFormer': ['{n} former, without courses in {y}', '{n} tidligere, uten emner i {y}'],
  'st.uncFormerInst': ['{name}: {n} courses, last in {last}', '{name}: {n} emner, sist i {last}'],
  'st.uncAll': [
    'Every institution with courses of the ticked study types in DBH is harvested.',
    'Alle institusjoner med emner av de avkryssede studietypene i DBH er høstet.',
  ],

  // help
  'help.toc': ['Guide contents', 'Innhold i veiledningen'],
  'help.enOnly': ['', 'Brukerveiledningen finnes foreløpig bare på engelsk.'],

  // course pane
  'cv.back': ['← list', '← liste'],
  'cv.backTitle': ['Back to the list (Esc)', 'Tilbake til listen (Esc)'],
  'cv.credits': ['{n} credits', '{n} studiepoeng'],
  'cv.level': ['level {l}', 'nivå {l}'],
  'cv.taught': ['taught {y}', 'undervist {y}'],
  'cv.versions': ['Plan versions', 'Planversjoner'],
  'cv.tabs': ['Plan pane', 'Planpanel'],
  'cv.plan': ['Plan', 'Plan'],
  'cv.sections': ['Sections', 'Seksjoner'],
  'cv.versionsTab': ['Versions', 'Versjoner'],
  'cv.source': ['Source', 'Kilde'],
  'cv.compare': ['compare', 'sammenlign'],
  'cv.compareTitle': ['Show this plan in the compare view (side A, or B when A holds another plan)', 'Vis planen i sammenligningsvisningen (side A, eller B når A har en annen plan)'],
  'cv.sourceLink': ['source ↗', 'kilde ↗'],
  'cv.newTab': ['(opens in a new tab)', '(åpnes i ny fane)'],
  'cv.noPlan': ['No plan was found for this course.', 'Det ble ikke funnet noen plan for dette emnet.'],
  'cv.loadingText': ['Loading the plan text…', 'Laster planteksten…'],
  'cv.loadingSections': ['Loading the sections…', 'Laster seksjonene…'],
  'cv.notIn': ['not in this plan', 'ikke i denne planen'],
  'pt.legend': ['Sections in the margin', 'Seksjoner i margen'],
  'pt.toggle': ['sections in the margin', 'seksjoner i margen'],
  'pt.notIn': ['{s}: not in this plan', '{s}: ikke i denne planen'],
  'pt.none': ['in no section', 'i ingen seksjon'],
  'v.one': ['Only one version of this plan was harvested.', 'Bare én versjon av denne planen ble høstet.'],
  'v.compare': ['Compare', 'Sammenlign'],
  'v.with': ['with the shown', 'med den viste'],
  'v.words': ['words from {a} to {b}', 'ord fra {a} til {b}'],
  'v.comparing': ['Comparing…', 'Sammenligner…'],
  'v.spacing': ['The two texts differ only in spacing.', 'De to tekstene skiller seg bare i mellomrom.'],
  'src.source': ['Source', 'Kilde'],
  'src.harvested': ['Harvested', 'Høstet'],
  'src.notRecorded': ['not recorded', 'ikke registrert'],
  'src.inForce': ['In force', 'Gjelder'],
  'src.years': ["(the plan's years); course-years using it: {y}", '(planens år); emneår som bruker den: {y}'],
  'src.none': ['none', 'ingen'],
  'src.same': ['Same text', 'Samme tekst'],
  'src.sameAs': ['same text as {c}', 'samme tekst som {c}'],
  'src.progs': ['Programmes using the plan', 'Studieprogrammer som bruker planen'],
  'src.prog': ['Programme', 'Studieprogram'],
  'src.type': ['Study type', 'Studietype'],
  'src.yearsHead': ['Years', 'År'],
  'src.noProg': ['No programme in the frame lists the course in the years of this plan.', 'Ingen studieprogrammer i rammen har emnet i årene til denne planen.'],

  // coverage
  'cov.title': ['Coverage', 'Dekning'],
  'cov.intro': ['Course-years in force in the filter and how many have a plan (coverage).', 'Emneår i filteret og hvor mange som har plan (dekning).'],
  'cov.introQ': [
    'Course-years in force in the filter, how many have a plan, and how many of those match the search and the ticked sections (coverage does not depend on them).',
    'Emneår i filteret, hvor mange som har plan, og hvor mange av dem som treffer søket og de avkryssede seksjonene (dekningen avhenger ikke av dem).',
  ],
  'cov.matching': ['Matching', 'Treff'],
  'cov.matchingTitle': ['Course-years with a plan that matches the search and has every ticked section', 'Emneår med en plan som treffer søket og har alle avkryssede seksjoner'],
  'cov.matchShare': ['Match share', 'Treffandel'],
  'cov.matchShareTitle': ['Matching, of the course-years with a plan', 'Treff, av emneårene med plan'],
  'cov.noSearch': ['The search and the Sections filter are not applied here.', 'Søket og seksjonsfilteret brukes ikke her.'],
  'cov.reasons': ['reasons for no plan', 'årsaker til manglende plan'],
  'cov.bySection': ['sections in the plans', 'seksjoner i planene'],
  'cov.secDef': [
    'Of the plan versions in force in the filter, the share that has each section; a search in a section cannot find a plan without it. Shares under half are in bold.',
    'Av planversjonene i filteret, andelen som har hver seksjon; et søk i en seksjon finner ikke en plan uten den. Andeler under halvparten er uthevet.',
  ],
  'cov.inst': ['Institution', 'Institusjon'],
  'cov.cy': ['Course-years', 'Emneår'],
  'cov.withPlan': ['With a plan', 'Med plan'],
  'cov.share': ['Share', 'Andel'],
  'cov.versions': ['Plan versions', 'Planversjoner'],
  'cov.versionsTitle': ['Plan versions in force in the filter, each once', 'Planversjoner i filteret, hver én gang'],
  'cov.planYears': ['Plan years', 'Planår'],
  'cov.planYearsTitle': ['How the years of a plan were found', 'Hvordan årene til en plan ble funnet'],
  'cov.common': ['Most common reasons for no plan', 'Vanligste årsaker til manglende plan'],
  'cov.cellTitle': ['{k} of {n} plan versions have {s}', '{k} av {n} planversjoner har {s}'],
  'cov.url': ['from the address', 'fra adressen'],
  'cov.urlTitle': ["The year is in the page's web address", 'Året står i sidens nettadresse'],
  'cov.current': ['current plan only', 'bare gjeldende plan'],
  'cov.currentTitle': ['The site shows only the plan in force now', 'Nettstedet viser bare planen som gjelder nå'],
  'cov.all': ['All', 'Alle'],
  'cov.foot': ['* The site shows only the current plan; earlier years come from earlier harvests.', '* Nettstedet viser bare gjeldende plan; tidligere år kommer fra tidligere høstinger.'],

  // About the data (the page of the bare URL)
  'ab.intro': [
    "Course plans (emneplaner) of Norwegian universities and university colleges, harvested from the institutions' web pages and matched to the courses that DBH, the Database for Statistics on Higher Education, lists for each year. Each version of a plan is shown with the years it was in force. Staff names, e-mail addresses and phone numbers are removed as far as the program finds them, and so are the pages' menus and other boilerplate; otherwise the text is as published.",
    'Emneplaner fra norske universiteter og høgskoler, høstet fra institusjonenes nettsider og koblet til emnene som DBH, Database for statistikk om høyere utdanning, har registrert for hvert år. Hver versjon av en plan vises med årene den gjaldt. Navn på ansatte, e-postadresser og telefonnumre er fjernet så langt programmet finner dem, og det samme er sidenes menyer og annen standardtekst; ellers står teksten slik den ble publisert.',
  ],
  'ab.browse': ['Browse the courses', 'Bla gjennom emnene'],
  'ab.data': ['Data sets', 'Datasett'],
  'ab.courses': ['Courses', 'Emner'],
  'ab.plans': ['Plan versions', 'Planversjoner'],
  'ab.insts': ['Institutions', 'Institusjoner'],
  'ab.types': ['Study types', 'Studietyper'],
  'ab.holds': ['Holds', 'Inneholder'],
  'ab.shown': ['(shown)', '(vises)'],
  'ab.switch': ['Open this data set', 'Åpne dette datasettet'],
  'ab.allLoad': [
    'The all-courses data are loaded a study type at a time, as you tick them; all of them take {mb} and a desktop browser.',
    'Dataene med alle emner lastes én studietype om gangen, etter hvert som du krysser av; alle sammen tar {mb} og krever en nettleser på PC.',
  ],
  'ab.version': ['Data version', 'Dataversjon'],
  'ab.built': ['built {b}', 'bygget {b}'],
  'ab.cite': ['Every download records it; cite it with the link to the view.', 'Hver nedlasting oppgir den; oppgi den sammen med lenken til visningen når du siterer.'],
  'ab.covLine': ['{w} of {n} course-years from {a} to {b} have a plan ({p}).', '{w} av {n} emneår fra {a} til {b} har plan ({p}).'],
  'ab.covLineAll': ['{w} of {n} course-years in the data, every year, have a plan ({p}).', '{w} av {n} emneår i dataene, alle år, har plan ({p}).'],
  'ab.covDef': [
    'A course-year is a course in a year in which DBH lists it; coverage is the share of them that have a plan. Every share in the browser is of the course-years with a plan: read it with its coverage.',
    'Et emneår er et emne i et år der DBH har det registrert; dekningen er andelen av dem som har plan. Alle andeler i leseren er av emneårene med plan: les dem sammen med dekningen.',
  ],
  'ab.covFrom': ['The years start at {a}, the first year with a plan, as the browser does.', 'Årene begynner i {a}, det første året med plan, slik leseren gjør.'],
  'ab.covSel': ['For any selection of courses:', 'For et hvilket som helst utvalg av emner:'],
  'ab.covInst': ['coverage by institution', 'dekning per institusjon'],
  'ab.covYear': ['by year', 'per år'],
  'ab.covShards': ['By year and by institution for the study types you load: the Trend and Coverage views.', 'Per år og per institusjon for studietypene du laster: visningene Trend og Dekning.'],
  'ab.byYear': ['Coverage by year', 'Dekning per år'],
  'ab.harvested': ['{n} institutions are harvested. How the years of a plan are found depends on the site:', '{n} institusjoner er høstet. Hvordan årene til en plan finnes, avhenger av nettstedet:'],
  'ab.means': ['What it means', 'Hva det betyr'],
  'ab.urlNote': [
    'The site keeps a page per academic year. An autumn course reads the plan of its academic year, a spring or summer course that of the academic year that began the autumn before.',
    'Nettstedet har en side per studieår. Et høstemne leser planen for sitt studieår, et vår- eller sommeremne planen for studieåret som begynte høsten før.',
  ],
  'ab.currentNote': [
    'The site shows only the plan in force. A harvest counts only for the academic year it was made in, so the site has plans only for the years it was harvested; earlier years have no plan.',
    'Nettstedet viser bare gjeldende plan. En høsting gjelder bare for studieåret den ble gjort i, så nettstedet har planer bare for årene det ble høstet; tidligere år har ingen plan.',
  ],
  'ab.notHarvested': ['Not harvested', 'Ikke høstet'],
  'ab.uncIntro': [
    "Institutions with courses of this data's study types in DBH in {y} that are not harvested, with their courses of each type in {y}:",
    'Institusjoner med emner av studietypene i disse dataene i DBH i {y} som ikke er høstet, med emnene deres av hver type i {y}:',
  ],
  'ab.uncNone': ["Every institution with courses of this data's study types in DBH in {y} is harvested.", 'Alle institusjoner med emner av studietypene i disse dataene i DBH i {y} er høstet.'],
  'ab.uncTypes': ['Study types (courses in {y})', 'Studietyper (emner i {y})'],
  'ab.uncFormerInst': ['{name} (last {last})', '{name} (sist {last})'],
  'ab.uncTree': ['In the browser, the same note is under the study type tree, for the types ticked.', 'I leseren står den samme oversikten under studietypetreet, for typene som er krysset av.'],
  'ab.reasons': ['Why a course-year has no plan', 'Hvorfor et emneår mangler plan'],
  'ab.reasonsIntro': [
    'The reasons are shown in the Coverage view and, on hover, for a year without a plan in the list; the code is the one in the downloads (no_plan_reason).',
    'Årsakene vises i Dekning-visningen og, når du holder over, for et år uten plan i listen; koden er den i nedlastingene (no_plan_reason).',
  ],
  'ab.reason': ['Reason', 'Årsak'],
  'ab.code': ['Code', 'Kode'],
  'ab.notRecorded': ['No reason in the data.', 'Ingen årsak i dataene.'],
  'ab.reasonsBoth': [
    'A course taught in two semesters can lack a plan for two reasons; both are shown, joined by "+".',
    'Et emne som undervises i to semestre, kan mangle plan av to grunner; begge vises, med «+» mellom.',
  ],
  'ab.reasonsCounts': ['The course-years are those from {a} to {b}; one with two reasons counts under each.', 'Emneårene gjelder {a}–{b}; et emneår med to årsaker telles under hver.'],
  'ab.more': ['More', 'Mer'],
  'ab.guideNote': ['searching, what the numbers mean, the views (also Help in the header)', 'søk, hva tallene betyr, visningene (også Hjelp øverst)'],
  'ab.files': ['What the data files hold', 'Hva datafilene inneholder'],
  'ab.notes': ['Notes per institution', 'Merknader per institusjon'],
  'ab.methods': ['Methods notes', 'Metodenotater'],
  'ab.inEnglish': ['', '(på engelsk)'],

  // trend
  't.lines': ['Lines', 'Linjer'],
  't.all': ['overall', 'samlet'],
  't.inst': ['per institution', 'per institusjon'],
  't.st': ['per study type', 'per studietype'],
  't.allLabel': ['All course-years in the filter', 'Alle emneår i filteret'],
  't.others': ['others', 'andre'],
  't.othersTitle': ['the course-years of every other group', 'emneårene i alle andre grupper'],
  't.wait': ['The trend shows when the search has run.', 'Trenden vises når søket har kjørt.'],
  't.noYears': ['No course-years in the filter.', 'Ingen emneår i filteret.'],
  't.headQ': ['Share of course-years with a plan whose plan matches', 'Andel emneår med plan der planen treffer'],
  't.headSec': ['and has the section(s) {s}', 'og har seksjonen(e) {s}'],
  't.headSecOnly': ['Share of course-years with a plan whose plan has the section(s) {s}', 'Andel emneår med plan der planen har seksjonen(e) {s}'],
  't.headCov': ['Coverage: the share of course-years in force in the filter that have a plan.', 'Dekning: andelen emneår i filteret som har plan.'],
  't.defMatch': [
    '. A course-year counts when any of its plans does; the bars are the coverage, so that missing plans are not read as absence.',
    '. Et emneår teller når en av planene gjør det; søylene er dekningen, slik at manglende planer ikke leses som fravær.',
  ],
  't.chart': ['Trend chart; the table below has the numbers', 'Trenddiagram; tabellen under har tallene'],
  't.listYear': ['{y}: list the courses', '{y}: list emnene'],
  't.coverage': ['coverage', 'dekning'],
  't.countsQ': ['matching / with a plan / all', 'treff / med plan / alle'],
  't.counts': ['with a plan / all', 'med plan / alle'],
  't.allShort': ['all', 'alle'],
  't.tip': ['{n} course-years, {w} with a plan (coverage {c})', '{n} emneår, {w} med plan (dekning {c})'],
  't.tipMatch': [', {m} matching', ', {m} treff'],
  't.table': ['Table', 'Tabell'],
  't.year': ['Year', 'År'],
  't.matching': ['matching', 'treff'],
  't.withPlan': ['with a plan', 'med plan'],
  't.of': ['{a} of {b}', '{a} av {b}'],
  't.foot': ['* The site shows only the current plan; earlier years come from earlier harvests.', '* Nettstedet viser bare gjeldende plan; tidligere år kommer fra tidligere høstinger.'],

  // download
  'dl.title': ['Download the selection', 'Last ned utvalget'],
  'dl.what': ['What the list shows: {c} courses, {p} plan versions', 'Det listen viser: {c} emner, {p} planversjoner'],
  'dl.matching': [', matching', ', som treffer'],
  'dl.filters': [', with the filters', ', med filtrene'],
  'dl.excl': [' and unticked word forms', ' og utelatte ordformer'],
  'dl.unit': ['One row per', 'Én rad per'],
  'dl.format': ['Format', 'Format'],
  'unit.course': ['course', 'emne'],
  'unit.plan': ['plan version', 'planversjon'],
  'unit.course_year': ['course-year', 'emneår'],
  'unit.section': ['section', 'seksjon'],
  'unit.hit': ['hit (keyword in context)', 'treff (nøkkelord i kontekst)'],
  'fmt.qda': ['QDA: text files + classification sheet (NVivo, MAXQDA, ATLAS.ti)', 'QDA: tekstfiler + klassifiseringsark (NVivo, MAXQDA, ATLAS.ti)'],
  'dl.needsQ': [' (needs a query)', ' (krever et søk)'],
  'dl.rows': ['rows', 'rader'],
  'dl.counting': ['counting…', 'teller…'],
  'dl.excel1': ['Excel holds at most {n} characters in a cell: longer texts are cut, and the column', 'Excel tar høyst {n} tegn i en celle: lengre tekster kuttes, og kolonnen'],
  'dl.excel2': ['flags the row', 'markerer raden'],
  'dl.excelHere': ['({n} here)', '({n} her)'],
  'dl.excel3': ['. CSV and Parquet keep the whole text.', '. CSV og Parquet beholder hele teksten.'],
  'dl.zipQda': ['A ZIP with the text files and the classification sheet,', 'En ZIP med tekstfilene og klassifiseringsarket,'],
  'dl.zipTable': ['A ZIP with the table,', 'En ZIP med tabellen,'],
  'dl.zip2': ['(query, filters, data version, counts, the link to this view),', '(søk, filtre, dataversjon, antall, lenken til denne visningen),'],
  'dl.zip3': [', the keys of the rows and', ', nøklene til radene og'],
  'dl.zip4': [', which take the same rows from the published release.', ', som henter de samme radene fra den publiserte utgaven.'],
  'dl.cancel': ['Cancel', 'Avbryt'],
  'dl.building': ['Building…', 'Bygger…'],
  'dl.download': ['Download', 'Last ned'],

  // screening
  'sc.title': ['Screening', 'Gjennomgang'],
  'sc.needQ': ['Screening needs a query: it draws a random sample of its hits (keyword in context).', 'Gjennomgangen krever et søk: den trekker et tilfeldig utvalg av treffene (nøkkelord i kontekst).'],
  'sc.sample': ['Sample', 'Utvalg'],
  'sc.hits': ['hits', 'treff'],
  'sc.seed': ['seed', 'frø'],
  'sc.new': ['New sample', 'Nytt utvalg'],
  'sc.of': ['{a} of {b} hits', '{a} av {b} treff'],
  'sc.drawing': ['drawing…', 'trekker…'],
  'sc.export': ['Export CSV', 'Eksporter CSV'],
  'sc.def': [
    'A random sample of the hits (keyword in context), drawn with the seed; the size and the seed are in the link, the tags only in this browser, per query and data set.',
    'Et tilfeldig utvalg av treffene (nøkkelord i kontekst), trukket med frøet; størrelsen og frøet står i lenken, merkingene bare i denne nettleseren, per søk og datasett.',
  ],
  'sc.notStored': ['This browser does not store them: export before leaving.', 'Denne nettleseren lagrer dem ikke: eksporter før du går.'],
  'sc.untagged': ['untagged', 'umerket'],
  'sc.precision': ['precision', 'presisjon'],
  'sc.precisionNote': ['(include of include + exclude)', '(ta med av ta med + utelat)'],
  'tag.include': ['include', 'ta med'],
  'tag.exclude': ['exclude', 'utelat'],
  'tag.maybe': ['maybe', 'kanskje'],
  'sc.open': ['open the plan', 'åpne planen'],
  'sc.moveTitle': ['Next / previous hit: j / k (or the arrow keys)', 'Neste / forrige treff: j / k (eller piltastene)'],
  'sc.openTitle': ['Open the plan in the list (o)', 'Åpne planen i listen (o)'],
  'sc.notePh': ['Note (n)', 'Notat (n)'],
  'sc.noHits': ['No hits in the selection.', 'Ingen treff i utvalget.'],
  'sc.list': ['Hits in the sample', 'Treff i utvalget'],

  // compare
  'cmp.pair': ['two plans', 'to planer'],
  'cmp.across': ['one year across institutions', 'ett år på tvers av institusjoner'],
  'cmp.text': ['Text', 'Tekst'],
  'cmp.whole': ['whole plan', 'hele planen'],
  'cmp.diff': ['mark differences', 'marker forskjeller'],
  'cmp.swap': ['Swap A and B', 'Bytt A og B'],
  'cmp.onlyA': ['words only in A', 'ord bare i A'],
  'cmp.onlyB': ['only in B', 'bare i B'],
  'cmp.year': ['Year', 'År'],
  'cmp.loading': ['loading…', 'laster…'],
  'cmp.def': [
    'Any two plan versions side by side; B is by default the version before A.',
    'To vilkårlige planversjoner side om side; B er som standard versjonen før A.',
  ],
  'cmp.scope': ['The filters are not applied; the search only marks its words in the text.', 'Filtrene brukes ikke; søket markerer bare ordene sine i teksten.'],
  'cmp.another': ['another course…', 'et annet emne…'],
  'cmp.find': ['find a course: institution, code or name', 'finn et emne: institusjon, kode eller navn'],
  'cmp.findTitle': [
    "Find a course by institution, code or name, or use compare in a course's plan pane",
    'Finn et emne etter institusjon, kode eller navn, eller bruk sammenlign i planpanelet til et emne',
  ],
  'cmp.pickAria': ['Course for side {k}', 'Emne for side {k}'],
  'cmp.version': ['Version', 'Versjon'],
  'cmp.oneVersion': ['This course has one version: pick another plan.', 'Dette emnet har én versjon: velg en annen plan.'],
  'cmp.noPlan': ['No plan chosen.', 'Ingen plan valgt.'],
  'cmp.notIn': ['{s}: not in this plan.', '{s}: ikke i denne planen.'],
  'cmp.open': ['open', 'åpne'],
  'cmp.openTitle': ['Open in the list view', 'Åpne i listevisningen'],
  'cmp.acrossDef': [
    'The plans in force in {y} of the courses in the list, a column per institution',
    'Planene som gjelder i {y} for emnene i listen, en kolonne per institusjon',
  ],
  'cmp.section': [', section {s}', ', seksjon {s}'],
  'cmp.capped': [
    'A column shows at most {m} plans, the first of its institution in the list (narrow the filters to see the rest).',
    'En kolonne viser høyst {m} planer, institusjonens første i listen (snevre inn filtrene for å se resten).',
  ],
  'cmp.ofPlans': ['{m} of {n} plans', '{m} av {n} planer'],
  'cmp.plansN': ['{n} plans.', '{n} planer.'],
  'cmp.noneYear': ['No plan of the courses in the list is in force in {y}.', 'Ingen plan for emnene i listen gjelder i {y}.'],
  'cmp.plan1': ['plan', 'plan'],
  'cmp.plans': ['plans', 'planer'],

  // term lists
  'tl.list': ['List', 'Liste'],
  'tl.name': ['Name of the list', 'Navn på listen'],
  'tl.new': ['New list', 'Ny liste'],
  'tl.newName': ['New list', 'Ny liste'],
  'tl.import': ['Import YAML', 'Importer YAML'],
  'tl.exportYaml': ['Export YAML', 'Eksporter YAML'],
  'tl.delete': ['Delete list', 'Slett listen'],
  'tl.yamlTitle': ['YAML in the format of LK20_terms.yaml (see the guide)', 'YAML i formatet til LK20_terms.yaml (se veiledningen)'],
  'tl.confirm': ['Delete the term list "{n}" from this browser?', 'Slette termlisten «{n}» fra denne nettleseren?'],
  'tl.scope': [
    "Runs the list's terms, not the search, with the search bar's scope of AND and section; the filters are applied.",
    'Kjører listens termer, ikke søket, med søkefeltets rekkevidde for AND og seksjon; filtrene brukes.',
  ],
  'tl.defShare': [
    'A cell is the share of course-years with a plan whose plan matches the term, as in Trend (empty: none with a plan).',
    'En celle er andelen emneår med plan der planen treffer termen, som i Trend (tom: ingen med plan).',
  ],
  'tl.defCount': [
    'A cell is the number of course-years whose plan matches the term, as in Trend (empty: none with a plan).',
    'En celle er antallet emneår der planen treffer termen, som i Trend (tom: ingen med plan).',
  ],
  'tl.darkest': [
    'Darkest: {v} or more (95% of the cells are below it).',
    'Mørkest: {v} eller mer (95 % av cellene ligger under).',
  ],
  'tl.stored': ['Lists are kept in this browser.', 'Listene lagres i denne nettleseren.'],
  'tl.none': ['No term list yet: make a new one or import a YAML file.', 'Ingen termliste ennå: lag en ny eller importer en YAML-fil.'],
  'tl.rows': ['Rows', 'Rader'],
  'tl.term': ['term', 'term'],
  'tl.termInst': ['term per institution', 'term per institusjon'],
  'tl.cells': ['Cells', 'Celler'],
  'tl.share': ['share (%)', 'andel (%)'],
  'tl.cy': ['course-years', 'emneår'],
  'tl.running': ['running {n} terms…', 'kjører {n} termer…'],
  'tl.termHead': ['Term', 'Term'],
  'tl.inst': ['Institution', 'Institusjon'],
  'tl.all': ['all', 'alle'],
  'tl.cell': ['{t} · {i} · {y}: {m} matching of {w} with a plan ({p}); {n} course-years', '{t} · {i} · {y}: {m} treff av {w} med plan ({p}); {n} emneår'],
  'tl.terms': ['Terms ({n})', 'Termer ({n})'],
  'tl.label': ['Label', 'Etikett'],
  'tl.query': ['Query', 'Søk'],
  'tl.queryTitle': [
    'A query in the search syntax; Norwegian and English variants joined by OR',
    'Et søk i søkesyntaksen; norske og engelske varianter forbundet med OR',
  ],
  'tl.remove': ['remove', 'fjern'],
  'tl.removeAria': ['Remove {t}', 'Fjern {t}'],
  'tl.add': ['Add a term', 'Legg til en term'],
  'tl.addQ': ['Add the current query', 'Legg til gjeldende søk'],

  // shortcuts overlay
  'key.title': ['Keyboard shortcuts', 'Hurtigtaster'],
  'key.general': ['Everywhere', 'Overalt'],
  'key.screenHead': ['In the Screening view', 'I gjennomgangsvisningen'],
  'key.search': ['go to the search box', 'gå til søkefeltet'],
  'key.move': ['next / previous course in the list', 'neste / forrige emne i listen'],
  'key.arrows': ['the same, on a course in the list', 'det samme, på et emne i listen'],
  'key.open': ['open the course', 'åpne emnet'],
  'key.esc': ['leave the search box; close a dialog, the course or the guide', 'forlat søkefeltet; lukk en dialog, emnet eller veiledningen'],
  'key.help': ['show these shortcuts', 'vis disse hurtigtastene'],
  'key.hit': ['next / previous hit (also the arrow keys)', 'neste / forrige treff (også piltastene)'],
  'key.tag': ['include / exclude / maybe', 'ta med / utelat / kanskje'],
  'key.note': ['write a note', 'skriv et notat'],
  'key.openplan': ['open the plan', 'åpne planen'],
  'key.typing': ['The keys do nothing while you type in a field; Esc leaves it.', 'Tastene gjør ingenting mens du skriver i et felt; Esc forlater feltet.'],
  'key.guide': ['User guide', 'Brukerveiledning'],
  'key.close': ['Close', 'Lukk'],
}
