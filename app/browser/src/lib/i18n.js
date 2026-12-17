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

/** A UI string as [text, bold] parts, the `bold` parameters marked, so that
 *  a component can set the numbers in <strong> wherever each language puts
 *  them. */
export function tParts(key, params, bold = []) {
  return t(key)
    .split(/(\{\w+\})/)
    .filter((p) => p !== '')
    .map((p) => {
      const k = p.match(/^\{(\w+)\}$/)?.[1]
      return k && k in params ? [String(params[k]), bold.includes(k)] : [p, false]
    })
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
  'app.skipPage': ['Skip to the content', 'Hopp til innholdet'],
  // the pages, in the header (2026-12-14)
  'nav.label': ['Pages', 'Sider'],
  'nav.home': ['Front page', 'Forside'],
  'nav.search': ['Search', 'Søk'],
  'nav.homeTitle': ['Go to the front page', 'Gå til forsiden'],
  'nav.searchTitle': ['The courses, with your search and filters', 'Emnene, med søket og filtrene dine'],
  'app.views': ['View', 'Visning'],
  'app.loading': ['Loading the courses…', 'Laster inn emnene…'],
  'x.show': ['Show', 'Vis'],
  'x.list': ['List these courses', 'Vis disse emnene i listen'],
  // all courses with nothing loaded: the study types to choose from, in the middle pane
  'pick.title': ['All courses: pick the study types you want', 'Alle emner: velg studietypene du vil se'],
  'pick.intro': [
    'Click a study type to load its courses and plans, or tick several under Study type on the left. There are {c} courses in {n} study types, {mb} in all.',
    'Klikk på en studietype for å laste inn emnene og planene, eller kryss av for flere under Studietype til venstre. Det er {c} emner i {n} studietyper, {mb} til sammen.',
  ],
  'pick.all': ['Load every study type', 'Last alle studietyper'],
  'pick.allNote': [
    '{mb}. Use a computer, not a phone: it takes about {mem} of memory.',
    '{mb}. Bruk en datamaskin, ikke mobil: det tar omtrent {mem} minne.',
  ],
  'pick.size': ['Download', 'Nedlasting'],
  'pick.loadTitle': ['Load only {name} ({code})', 'Last bare {name} ({code})'],
  'view.list': ['List', 'Liste'],
  'view.trend': ['Trend', 'Trend'],
  'view.institutions': ['Institutions', 'Institusjoner'],
  'view.screen': ['Screening', 'Gjennomgang'],
  'view.compare': ['Compare', 'Sammenlign'],
  'view.terms': ['Term lists', 'Termlister'],

  // header
  'h.search': ['Search', 'Søk'],
  'h.clear': ['Clear the search', 'Tøm søket'],
  'h.placeholder': ['Search the course plans, e.g. fremmedspråk* morsmål*  (key: /)', 'Søk i emneplanene, f.eks. fremmedspråk* morsmål*  (tast: /)'],
  'h.scope': ['all terms in the same', 'alle termer i samme'],
  // the scope of AND and the section searched, folded behind a button that says what is set (2026-12-14)
  'h.options': ['Search options', 'Søkevalg'],
  'h.optionsOn': ['Search options: {o}', 'Søkevalg: {o}'],
  'h.optionsTitle': [
    'How near each other the terms must be, and whether to search the whole plan or only some of its sections',
    'Hvor nær hverandre termene må stå, og om du søker i hele planen eller bare i noen av seksjonene',
  ],
  'h.optSame': ['same {s}', 'samme {s}'],
  'h.optWords': ['within {n} words', 'innenfor {n} ord'],
  'h.scopeAria': ['Scope of AND', 'Rekkevidde for AND'],
  'scope.plan': ['plan', 'plan'],
  'scope.section': ['section', 'seksjon'],
  'scope.paragraph': ['line', 'linje'],
  'scope.sentence': ['sentence', 'setning'],
  'scope.words': ['within N words', 'innenfor N ord'],
  'h.in': ['in', 'i'],
  'h.inAria': ['Search in', 'Søk i'],
  'h.inTitle': [
    'Search the whole plan, what the course is about (content and learning outcomes) or one section. A term with its own section prefix (content:urfolk) keeps it.',
    'Søk i hele planen, i det emnet handler om (innhold og læringsutbytte) eller i én seksjon. En term med eget seksjonsprefiks (content:urfolk) beholder det.',
  ],
  'h.full': ['full plan', 'hele planen'],
  'h.inBoth': ['content and learning outcomes', 'innhold og læringsutbytte'],
  'h.download': ['Download', 'Last ned'],
  'h.downloadTitle': ['Download the selection', 'Last ned utvalget'],
  'h.dlLoading': ['You can download once the plan text has loaded', 'Du kan laste ned når planteksten er lastet inn'],
  'h.dlNothing': ['Load a study type first, then you can download', 'Last inn en studietype først, så kan du laste ned'],
  'h.dlSearching': ['You can download once the search is done', 'Du kan laste ned når søket er ferdig'],
  'h.help': ['Help', 'Hjelp'],
  'h.helpTitle': ['User guide', 'Brukerveiledning'],
  'h.keysTitle': ['Keyboard shortcuts (?)', 'Hurtigtaster (?)'],
  'h.about': ['About the data', 'Om dataene'],
  'h.aboutTitle': [
    'What is in the data, how complete it is and where it comes from',
    'Hva dataene inneholder, hvor komplette de er og hvor de kommer fra',
  ],
  'h.version': ['Data version {v}', 'Dataversjon {v}'],
  'h.versionTitle': ['Data version {v}, built {b}', 'Dataversjon {v}, bygget {b}'],
  'h.lang': ['Norsk', 'English'],
  'h.langTitle': ['Bytt språk til norsk', 'Switch the language to English'],
  'theme.label': ['Colour theme', 'Fargetema'],
  'theme.light': ['Light', 'Lys'],
  'theme.dark': ['Dark', 'Mørk'],
  'c.courses': ['{n} courses', '{n} emner'],
  'c.course': ['{n} course', '{n} emne'],
  'c.coursesMatch': ['{n} courses match', '{n} emner passer'],
  'c.courseMatches': ['{n} course matches', '{n} emne passer'],
  'c.versions': [' with {n} plan versions', ' med {n} planversjoner'],
  'c.versionsMatch': [' ({n} plan versions)', ' ({n} planversjoner)'],
  'c.match': [', in {p} of course-years with a plan ({m} of {w})', ', i {p} av emneårene med plan ({m} av {w})'],
  'c.latest': ['In {y}: {p} match, {c} have a plan.', 'I {y}: {p} treffer, {c} har plan.'],
  'c.latestTitle': [
    'The last year selected: the share of the course-years with a plan whose plan matches, and the share of course-years that have a plan',
    'Det siste valgte året: andelen av emneårene med plan der planen treffer, og andelen av emneårene som har plan',
  ],
  'c.coverage': ['{p} of {n} course-years have a plan.', '{p} av {n} emneår har plan.'],
  'c.covTitle': [
    'A course-year is a course in a year it is taught, as DBH lists it. Every share in the browser counts the course-years with a plan, so read it with this coverage.',
    'Et emneår er et emne i et år det undervises, slik DBH registrerer det. Alle andeler i leseren regnes av emneårene med plan, så les dem sammen med denne dekningen.',
  ],
  'c.waiting': ['Your search runs as soon as the plan text has loaded.', 'Søket ditt kjøres så snart planteksten er lastet inn.'],
  'c.searching': ['Searching…', 'Søker…'],
  'c.loading': ['Loading {f} ({a} of {b}).', 'Laster inn {f} ({a} av {b}).'],
  'c.typeAhead': ['You can type your search meanwhile.', 'Du kan skrive søket ditt imens.'],
  // what each data file holds, for the loading notes
  'c.f.courses': ['the courses', 'emnene'],
  'c.f.course_years': ['the course-years', 'emneårene'],
  'c.f.programmes': ['the programmes', 'studieprogrammene'],
  'c.f.plans': ['the plan text', 'planteksten'],
  'c.f.sections': ['the sections', 'seksjonene'],
  'c.ms': ['The search took {n} ms', 'Søket tok {n} ms'],
  'c.failed': ['The plans could not be loaded or searched.', 'Planene kunne ikke lastes inn eller søkes i.'],
  'c.retry': ['Try again', 'Prøv igjen'],
  'c.retryTitle': [
    "Reload the page. What has already loaded comes from the browser's cache.",
    'Last inn siden på nytt. Det som alt er lastet inn, hentes fra nettleserens hurtigbuffer.',
  ],
  'c.preparing': ['Getting the plan text ready…', 'Gjør klar planteksten…'],
  'c.nothing': ['No study type is loaded yet: pick one to start.', 'Ingen studietype er lastet inn ennå: velg en for å begynne.'],
  'c.sections': ['Loading the sections…', 'Laster inn seksjonene…'],
  // where in the plans the matches are, on request (2026-12-15)
  'mp.show': ['Where are the matches?', 'Hvor er treffene?'],
  'mp.hide': ['Hide where the matches are', 'Skjul hvor treffene er'],
  'mp.title': [
    'See how many of these plans have their matches in what the course is about, and how many only in the rules for assessment and coursework',
    'Se hvor mange av planene som har treffene i det emnet handler om, og hvor mange bare i reglene for vurdering og arbeidskrav',
  ],
  'mp.head': ['The matches in these {n} plan versions are', 'Treffene i disse {n} planversjonene er'],
  'mp.head1': ['The matches in this plan version are', 'Treffene i denne planversjonen er'],
  'mp.both': ['in content or learning outcomes', 'i innhold eller læringsutbytte'],
  'mp.exam': ['not there, but in assessment or coursework requirements', 'ikke der, men i vurdering eller arbeidskrav'],
  'mp.other': ['only in other sections', 'bare i andre seksjoner'],
  'mp.none': ['in no section', 'ikke i noen seksjon'],
  'mp.noneTitle': [
    'Text that was not sorted into a section, such as headings, links and course facts',
    'Tekst som ikke er sortert i en seksjon, for eksempel overskrifter, lenker og fakta om emnet',
  ],
  'mp.searchTitle': ['Search content and learning outcomes only', 'Søk bare i innhold og læringsutbytte'],
  'wf.none': ['no match', 'ingen treff'],
  'wf.title': ['{c} matches in {p} plans', '{c} treff i {p} planer'],
  'wf.line': ['{f} word forms, {c} matches', '{f} ordformer, {c} treff'],
  'wf.line1': ['1 word form, {c} matches', '1 ordform, {c} treff'],
  'wf.off': ['{n} left out', '{n} utelatt'],
  'wf.show': ['Show word forms', 'Vis ordformene'],
  'wf.hide': ['Hide word forms', 'Skjul ordformene'],
  'wf.label': ['Word forms of {t}: untick one to leave it out', 'Ordformer av {t}: fjern krysset for å utelate en'],

  // results
  'r.label': ['Courses', 'Emner'],
  'r.def': ['Years:', 'År:'],
  'r.kMatch': ['the plan matches', 'planen treffer'],
  'r.kPlan': ['has a plan', 'har plan'],
  'r.kNone': ['no plan', 'ingen plan'],
  'r.kNot': ['not taught', 'ikke undervist'],
  'r.defHits': [
    'Hits are counted in the latest matching version; versions are the matching ones.',
    'Treffene telles i den siste versjonen som treffer; versjonene er de som treffer.',
  ],
  'r.none': ['No courses in this selection. Try more years or fewer filters.', 'Ingen emner i dette utvalget. Prøv flere år eller færre filtre.'],
  'r.noneQ': [
    'No courses match “{q}” in these years. Try fewer words, a wildcard (vurder*) or more years.',
    'Ingen emner passer til «{q}» i disse årene. Prøv færre ord, et jokertegn (vurder*) eller flere år.',
  ],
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
  'f.secNote': ['plans with all the ticked', 'planer med alle avkryssede'],
  'f.loading': ['loading…', 'laster…'],
  'f.notGiven': ['(not given)', '(ikke oppgitt)'],
  'f.clear': ['Clear', 'Nullstill'],
  'f.filterValues': ['Filter {n} values', 'Filtrer {n} verdier'],
  'f.filterAria': ['Filter {t}', 'Filtrer {t}'],
  'st.title': ['Study type', 'Studietype'],
  'st.te': ['Five-year teacher education', 'Femårig lærerutdanning'],
  'st.all': ['All study types', 'Alle studietyper'],
  'st.allTitle': ['Search every course. Loads {mb}: use a computer, not a phone.', 'Søk i alle emner. Laster {mb}: bruk en datamaskin, ikke mobil.'],
  'st.filter': ['Filter {n} study types', 'Filtrer {n} studietyper'],
  'st.filterAria': ['Filter study types', 'Filtrer studietyper'],
  'st.collapse': ['Collapse {g}', 'Lukk {g}'],
  'st.expand': ['Expand {g}', 'Åpne {g}'],
  'st.count': [
    '{c} courses match your search and the other filters. {w} of {n} course-years have a plan.',
    '{c} emner passer til søket og de andre filtrene. {w} av {n} emneår har plan.',
  ],
  'st.absent': ['{n} more in All courses', '{n} til i Alle emner'],
  'st.absentTitle': ['{name} ({code}): only in All courses', '{name} ({code}): bare i Alle emner'],
  'st.none': ['No study types match.', 'Ingen studietyper passer.'],
  'st.headCourses': ['Courses', 'Emner'],
  'st.headCov': ['with a plan', 'med plan'],
  'st.headCovSize': ['with a plan, or size', 'med plan, eller størrelse'],
  'st.groupCount': ['{a} of its {b} study types have courses in this data', '{a} av de {b} studietypene har emner i disse dataene'],
  'st.unloaded': ['{c} courses, not loaded yet. Tick it to load {mb}.', '{c} emner, ikke lastet inn ennå. Kryss av for å laste inn {mb}.'],
  'st.big': [
    'This selection downloads {more}. With what is already loaded, the tab will hold {all}, about {mem} of memory ({memSec} after a search in the sections). That can make the tab slow or crash it, especially on a phone.',
    'Dette utvalget laster ned {more}. Med det som alt er lastet inn, holder fanen {all}, omtrent {mem} minne ({memSec} etter et søk i seksjonene). Det kan gjøre fanen treg eller få den til å krasje, særlig på mobil.',
  ],
  'st.bigLoad': ['Load anyway', 'Last likevel'],
  'st.bigUndo': ['Undo', 'Angre'],
  'st.bigFirst': ['Or open Study type below and click one to load only that.', 'Eller åpne Studietype nedenfor og klikk på én for å laste bare den.'],
  'st.bigPick': ['Pick study types yourself', 'Velg studietyper selv'],
  'st.unc': [
    '{n} institutions with courses of these study types in {y} are not harvested.',
    '{n} institusjoner med emner av disse studietypene i {y} er ikke høstet.',
  ],
  'st.unc1': [
    '1 institution with courses of these study types in {y} is not harvested.',
    '1 institusjon med emner av disse studietypene i {y} er ikke høstet.',
  ],
  'st.uncOnlyFormer': [
    'All institutions with courses of these study types in {y} are harvested, but not {n} former ones.',
    'Alle institusjoner med emner av disse studietypene i {y} er høstet, men ikke {n} tidligere.',
  ],
  'st.uncOnlyFormer1': [
    'All institutions with courses of these study types in {y} are harvested, but not 1 former one.',
    'Alle institusjoner med emner av disse studietypene i {y} er høstet, men ikke 1 tidligere.',
  ],
  'st.uncIntro': [
    'DBH lists their courses, but their course plans are not in this data. Courses in {y} by ticked study type:',
    'DBH har registrert emnene deres, men emneplanene er ikke i disse dataene. Emner i {y} etter avkrysset studietype:',
  ],
  'st.uncFormer': ['{n} former, without courses in {y}', '{n} tidligere, uten emner i {y}'],
  'st.uncAll': [
    'Every institution with courses of the ticked study types is harvested.',
    'Alle institusjoner med emner av de avkryssede studietypene er høstet.',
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
  'cv.noPlan': ['This course has no plan in the data.', 'Emnet har ingen plan i dataene.'],
  'cv.loadingText': ['Loading the plan text…', 'Laster inn planteksten…'],
  'cv.loadingSections': ['Loading the sections…', 'Laster inn seksjonene…'],
  'cv.notIn': ['not in this plan', 'ikke i denne planen'],
  'pt.legend': ['Sections in the margin', 'Seksjoner i margen'],
  'pt.toggle': ['sections in the margin', 'seksjoner i margen'],
  'pt.notIn': ['{s}: not in this plan', '{s}: ikke i denne planen'],
  'pt.none': ['in no section', 'i ingen seksjon'],
  'v.one': ['The harvest found one version of this plan.', 'Høstingen fant én versjon av denne planen.'],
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
  'src.noProg': [
    'No programme in the data lists the course in the years of this plan.',
    'Ingen studieprogrammer i dataene har emnet i årene til denne planen.',
  ],

  // coverage
  'cov.title': ['Coverage', 'Dekning'],
  'cov.intro': [
    'How many course-years in your selection have a plan. A course-year is a course in a year it is taught.',
    'Hvor mange av emneårene i utvalget ditt som har plan. Et emneår er et emne i et år det undervises.',
  ],
  'cov.introQ': [
    'How many course-years in your selection have a plan, and how many of those match your search and the ticked sections. Coverage does not depend on the search or the sections.',
    'Hvor mange av emneårene i utvalget ditt som har plan, og hvor mange av dem som treffer søket og de avkryssede seksjonene. Dekningen avhenger ikke av søket eller seksjonene.',
  ],
  'cov.matching': ['Matching', 'Treff'],
  'cov.matchingTitle': ['Course-years with a plan that matches the search and has every ticked section', 'Emneår med en plan som treffer søket og har alle avkryssede seksjoner'],
  'cov.matchShare': ['Match share', 'Treffandel'],
  'cov.matchShareTitle': ['Matching, of the course-years with a plan', 'Treff, av emneårene med plan'],
  'cov.noSearch': ['Your search and the Sections filter do not apply here.', 'Søket og seksjonsfilteret gjelder ikke her.'],
  'cov.reasons': ['reasons for no plan', 'årsaker til manglende plan'],
  'cov.bySection': ['sections in the plans', 'seksjoner i planene'],
  'cov.secDef': [
    'The share of plan versions in your selection that have each section. A search in a section cannot find a plan without it. Shares under half are in bold.',
    'Andelen av planversjonene i utvalget som har hver seksjon. Et søk i en seksjon finner ikke planer uten den. Andeler under halvparten er uthevet.',
  ],
  'cov.inst': ['Institution', 'Institusjon'],
  'cov.cy': ['Course-years', 'Emneår'],
  'cov.withPlan': ['With a plan', 'Med plan'],
  'cov.share': ['Share', 'Andel'],
  'cov.versions': ['Plan versions', 'Planversjoner'],
  'cov.versionsTitle': ['Plan versions in force in your selection, each counted once', 'Planversjoner som gjelder i utvalget, hver talt én gang'],
  'cov.planYears': ['Plan years', 'Planår'],
  'cov.planYearsTitle': ['How the years of a plan were found', 'Hvordan årene til en plan ble funnet'],
  'cov.common': ['Most common reasons for no plan', 'Vanligste årsaker til manglende plan'],
  'cov.cellTitle': ['{k} of {n} plan versions have {s}', '{k} av {n} planversjoner har {s}'],
  'cov.url': ['from the address', 'fra adressen'],
  'cov.urlTitle': ["The year is in the page's web address", 'Året står i sidens nettadresse'],
  'cov.current': ['current plan only', 'bare gjeldende plan'],
  'cov.currentTitle': ['The site shows only the plan in force now', 'Nettstedet viser bare planen som gjelder nå'],
  'cov.all': ['All', 'Alle'],
  'cov.foot': [
    '* The site shows only the current plan, so earlier years come from earlier harvests.',
    '* Nettstedet viser bare gjeldende plan, så tidligere år kommer fra tidligere høstinger.',
  ],

  // the front page (the page of the bare URL, 2026-12-14)
  'home.title': ['What do the course plans say?', 'Hva står det i emneplanene?'],
  'home.lead': [
    'Search the course plans of Norwegian universities and university colleges, follow them year by year, and download what you find.',
    'Søk i emneplanene til norske universiteter og høgskoler, følg dem år for år, og last ned det du finner.',
  ],
  'home.facts': [
    '{d}: {c} courses and {p} plan versions from {i} institutions.',
    '{d}: {c} emner og {p} planversjoner fra {i} institusjoner.',
  ],
  'home.cov': ['{p} of the course-years from {a} to {b} have a plan.', '{p} av emneårene fra {a} til {b} har plan.'],
  'home.covAll': ['{p} of the course-years, all years counted, have a plan.', '{p} av emneårene, alle år regnet med, har plan.'],
  'home.byYear': ['Course-years with a plan, by year', 'Emneår med plan, per år'],
  'home.byYearSr': [
    'Course-years with a plan, by year: {pa} in {a}, {pb} in {b}.',
    'Emneår med plan, per år: {pa} i {a}, {pb} i {b}.',
  ],
  'home.yearTitle': ['{y}: {p} have a plan ({w} of {n} course-years)', '{y}: {p} har plan ({w} av {n} emneår)'],
  'home.placeholder': ['Search the course plans, e.g. fremmedspråk* morsmål*', 'Søk i emneplanene, f.eks. fremmedspråk* morsmål*'],
  'home.more': ['More about the data', 'Mer om dataene'],
  'home.try': ['Examples to try', 'Eksempler du kan prøve'],
  'home.random': ['Random course', 'Tilfeldig emne'],
  'home.randomTitle': [
    'Opens a course with a plan, drawn at random from the courses in your selection (all of them unless you have set filters or a search).',
    'Åpner et emne med plan, trukket tilfeldig blant emnene i utvalget ditt (alle, med mindre du har valgt filtre eller et søk).',
  ],
  'home.views': ['More ways to look', 'Flere måter å se på'],
  'home.about': ['What the data hold, and how they were gathered:', 'Hva dataene inneholder, og hvordan de er samlet inn:'],
  'home.help': ['How to search, with examples and keys:', 'Hvordan du søker, med eksempler og taster:'],
  'home.screen': [
    'A random sample of the hits of your search, each with the words around it, to go through and tag.',
    'Et tilfeldig utvalg av treffene i søket ditt, hvert med ordene rundt, som du går gjennom og merker.',
  ],
  'home.trend': [
    'How the share of plans that match your search changes, year by year, overall or per institution.',
    'Hvordan andelen planer som passer til søket ditt endrer seg, år for år, samlet eller per institusjon.',
  ],
  'home.institutions': [
    'Each institution: how many of its course-years have a plan, and how many match.',
    'Hver institusjon: hvor mange av emneårene som har plan, og hvor mange som passer.',
  ],
  'home.compare': [
    'Two plans side by side, or one year of plans across the institutions.',
    'To planer side om side, eller ett års planer på tvers av institusjonene.',
  ],
  'home.terms': [
    'A list of terms run at once, each term by year as a heatmap.',
    'En liste med termer kjørt samlet, hver term per år som et varmekart.',
  ],

  // About the data
  'ab.intro': [
    "Read and search the course plans (emneplaner) of Norwegian universities and university colleges, year by year. The plans come from the institutions' web pages and are matched to the courses that DBH, the Database for Statistics on Higher Education, lists for each year, so you see each version of a plan with the years it was in force. Staff names, e-mail addresses and phone numbers are removed as far as the program finds them, and so are the pages' menus and other boilerplate. Otherwise the text is as published.",
    'Her kan du lese og søke i emneplanene til norske universiteter og høgskoler, år for år. Planene er hentet fra institusjonenes nettsider og koblet til emnene som DBH, Database for statistikk om høyere utdanning, har registrert hvert år, så du ser hver versjon av en plan med årene den gjaldt. Navn på ansatte, e-postadresser og telefonnumre er fjernet så langt programmet finner dem, og det samme er sidenes menyer og annen standardtekst. Ellers står teksten slik den ble publisert.',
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
    'All courses loads one study type at a time, as you tick them. All of them together take {mb} and need a computer, not a phone.',
    'Alle emner lastes inn én studietype om gangen, etter hvert som du krysser av. Alle sammen tar {mb} og krever en datamaskin, ikke mobil.',
  ],
  'ab.version': ['Data version', 'Dataversjon'],
  'ab.built': ['built {b}', 'bygget {b}'],
  'ab.cite': [
    'Every download records it. When you cite the data, give the version and the link to your view.',
    'Hver nedlasting oppgir den. Når du siterer dataene, oppgir du versjonen og lenken til visningen din.',
  ],
  'ab.covLine': ['{p} of the course-years from {a} to {b} have a plan ({w} of {n}).', '{p} av emneårene fra {a} til {b} har plan ({w} av {n}).'],
  'ab.covLineAll': [
    '{p} of the course-years in the data, all years, have a plan ({w} of {n}).',
    '{p} av emneårene i dataene, alle år, har plan ({w} av {n}).',
  ],
  'ab.covDef': [
    'A course-year is a course in a year in which DBH lists it. Every share in the browser counts the course-years with a plan, so read it with this coverage.',
    'Et emneår er et emne i et år der DBH har det registrert. Alle andeler i leseren regnes av emneårene med plan, så les dem sammen med denne dekningen.',
  ],
  'ab.covFrom': [
    'The years start in {a}, the first year with a plan, as in the browser.',
    'Årene begynner i {a}, det første året med plan, som i leseren.',
  ],
  'ab.covSel': ['For your own selection of courses, see', 'For ditt eget utvalg av emner, se'],
  'ab.covInst': ['coverage by institution', 'dekning per institusjon'],
  'ab.covYear': ['by year', 'per år'],
  'ab.covShards': [
    'For the study types you load, see Trend and Institutions for each year and institution.',
    'For studietypene du laster inn, se Trend og Institusjoner for hvert år og hver institusjon.',
  ],
  'ab.byYear': ['Coverage by year', 'Dekning per år'],
  'ab.harvested': [
    'The data cover {n} institutions. How the years of a plan are found depends on the site:',
    'Dataene dekker {n} institusjoner. Hvordan årene til en plan blir funnet, avhenger av nettstedet:',
  ],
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
    'These institutions have courses of these study types in {y}, as DBH lists them, but are not harvested. Their courses of each type in {y}:',
    'Disse institusjonene har emner av disse studietypene i {y}, slik DBH registrerer dem, men er ikke høstet. Emnene deres av hver type i {y}:',
  ],
  'ab.uncNone': [
    'Every institution that DBH lists with courses of these study types in {y} is harvested.',
    'Alle institusjoner som DBH har registrert med emner av disse studietypene i {y}, er høstet.',
  ],
  'ab.uncTypes': ['Study types (courses in {y})', 'Studietyper (emner i {y})'],
  'ab.uncFormerInst': ['{name} (last {last})', '{name} (sist {last})'],
  'ab.uncTree': [
    'In the browser, the same list is under the study types, for the ones you tick.',
    'I leseren står den samme listen under studietypene, for dem du krysser av.',
  ],
  'ab.reasons': ['Why a course-year has no plan', 'Hvorfor et emneår mangler plan'],
  'ab.reasonsIntro': [
    'You find the reasons in Institutions, and in the list when you hover over a year without a plan. The code is the one in the downloads (no_plan_reason).',
    'Du finner årsakene i Institusjoner, og i listen når du holder musen over et år uten plan. Koden er den samme som i nedlastingene (no_plan_reason).',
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
  'ab.guideNote': [
    'how to search, what the numbers mean, the views (also under Help at the top)',
    'hvordan du søker, hva tallene betyr, visningene (også under Hjelp øverst)',
  ],
  'ab.files': ['What the data files hold', 'Hva datafilene inneholder'],
  'ab.notes': ['Notes per institution', 'Merknader per institusjon'],
  'ab.methods': ['Methods notes', 'Metodenotater'],
  'ab.inEnglish': ['', '(på engelsk)'],

  // trend
  't.lines': ['Lines', 'Linjer'],
  't.all': ['overall', 'samlet'],
  't.inst': ['per institution', 'per institusjon'],
  't.st': ['per study type', 'per studietype'],
  't.allLabel': ['All course-years in your selection', 'Alle emneår i utvalget'],
  't.others': ['others', 'andre'],
  't.othersTitle': ['the course-years of every other group', 'emneårene i alle andre grupper'],
  't.wait': ['The trend appears when the search is done.', 'Trenden vises når søket er ferdig.'],
  't.noYears': [
    'No course-years in this selection. Try more years or fewer filters.',
    'Ingen emneår i dette utvalget. Prøv flere år eller færre filtre.',
  ],
  't.headQ': ['Share of course-years with a plan whose plan matches', 'Andel emneår med plan der planen treffer'],
  't.headSec': ['and has the section(s) {s}', 'og har seksjonen(e) {s}'],
  't.headSecOnly': ['Share of course-years with a plan whose plan has the section(s) {s}', 'Andel emneår med plan der planen har seksjonen(e) {s}'],
  't.headCov': ['Coverage: the share of course-years in your selection that have a plan.', 'Dekning: andelen av emneårene i utvalget som har plan.'],
  't.defMatch': [
    '. A course-year counts if any of its plans matches; the bars show coverage, so a missing plan is not read as no match.',
    '. Et emneår teller hvis en av planene treffer; søylene viser dekningen, så en manglende plan ikke leses som manglende treff.',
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
  't.foot': [
    '* The site shows only the current plan, so earlier years come from earlier harvests.',
    '* Nettstedet viser bare gjeldende plan, så tidligere år kommer fra tidligere høstinger.',
  ],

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
  'sc.needQ': [
    'Type a search first: Screening draws a random sample of its hits (keyword in context).',
    'Skriv et søk først: Gjennomgang trekker et tilfeldig utvalg av treffene (nøkkelord i kontekst).',
  ],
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
  'sc.notStored': [
    'This browser cannot store your tags: export them before you leave.',
    'Denne nettleseren kan ikke lagre merkingene: eksporter dem før du går.',
  ],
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
  'sc.noHits': [
    'No hits in this selection. Try a broader search or more years.',
    'Ingen treff i dette utvalget. Prøv et bredere søk eller flere år.',
  ],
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
  'cmp.scope': [
    'The filters do not apply here; your search only marks its words in the text.',
    'Filtrene gjelder ikke her; søket markerer bare ordene i teksten.',
  ],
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
    "A column shows up to {m} plans, the institution's first in the list. Narrow the filters to see the rest.",
    'En kolonne viser opptil {m} planer, institusjonens første i listen. Snevre inn filtrene for å se resten.',
  ],
  'cmp.ofPlans': ['{m} of {n} plans', '{m} av {n} planer'],
  'cmp.plansN': ['{n} plans.', '{n} planer.'],
  'cmp.noneYear': [
    'None of the courses in the list has a plan in force in {y}. Try another year.',
    'Ingen av emnene i listen har en plan som gjelder i {y}. Prøv et annet år.',
  ],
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
    'Runs the terms in the list instead of your search, with the scope and section from the search bar and your filters.',
    'Kjører termene i listen i stedet for søket ditt, med rekkevidden og seksjonen fra søkefeltet og filtrene dine.',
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
  'tl.stored': ['Your lists are kept in this browser.', 'Listene dine lagres i denne nettleseren.'],
  'tl.none': ['No term lists yet. Make a new one or import a YAML file.', 'Ingen termlister ennå. Lag en ny eller importer en YAML-fil.'],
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
