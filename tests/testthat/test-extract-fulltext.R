# Tests for extract_fulltext_from_raw()

test_that("html rows are their blocks as text, with post_fn; PDF rows keep their text", {
  config <- list(strategy = "html_pdf_discovery", section_strategy = "html",
                 selector = "main", exclude = ".contact", post_fn = toupper)
  df <- tibble::tibble(
    course_id = c("a", "b"),
    html = c("<html><body><nav>x</nav><main><h2>Innhold</h2><p>plan</p><p>mer</p>
              <div class='contact'>Ola</div></main></body></html>", NA),
    extracted_text = c("stale text from harvest time", "text from a PDF")
  )
  expect_equal(extract_fulltext_from_raw(df, config),
               c("INNHOLD\n\nPLAN\n\nMER", "text from a PDF"))
})

test_that("the blocks as text keep lines, paragraphs and split paragraphs", {
  cfg <- list(reader = "html", container = "main", heading = "h2", sub = "p")
  b <- page_blocks("<main><h2>Innhold</h2><div>Linje</div><ul><li>A</li><li>B</li></ul>
    <p><em>Faget i praksis</em>Studentene</p><p>Slutt</p></main>", NA, cfg)
  expect_equal(.blocks_text(b), "Innhold\nLinje\nA\nB\n\nFaget i praksis\nStudentene\n\nSlutt")
})

test_that("a table is one line per row, cells separated by tabs", {
  # hivolda's and inn's exam table: rows in thead/tbody, values in div.item;
  # uit's cells break with <br>, which html_text2() drops inside a <span>
  cfg <- list(reader = "html", container = "main", heading = "h2")
  b <- page_blocks("<main><h2>Vurdering</h2><table>
    <thead><tr><th>Vurderingsform</th><th>Andel</th><th>Kommentar</th></tr></thead>
    <tbody><tr><td><div class='form'><div class='item'>Hjemmeeksamen</div></div></td>
      <td><div class='item'>40</div></td><td></td></tr>
    <tr><td>Oppgave</td><td>60</td><td><span>Karakterregel:<br>A–E, stryk F</span></td></tr></tbody>
    </table></main>", NA, cfg)
  expect_equal(.blocks_text(b), paste0("Vurdering\nVurderingsform\tAndel\tKommentar\n",
                                       "Hjemmeeksamen\t40\t\nOppgave\t60\tKarakterregel: A–E, stryk F"))
})

test_that("a <br> inside an inline element is a space, not glue", {
  # a <br> straight under a block element stays a line break
  cfg <- list(reader = "html", container = "main", heading = "h2")
  b <- page_blocks("<main><h2>Vurdering</h2><p>Varighet: 45 minutter.<br>Neste</p>
    <div><span>45 minutter.<br>Det tas</span></div>
    <p><span>Kunnskapar<br></span>Studenten skal</p>
    <div>løp <a href='x'>Læringssenteret<br>Birkeland</a> og</div></main>", NA, cfg)
  expect_equal(.blocks_text(b), paste0("Vurdering\n\nVarighet: 45 minutter.\nNeste\n\n45 minutter. Det tas",
                                       "\n\nKunnskapar Studenten skal\n\nløp Læringssenteret Birkeland og"))
})

test_that("nhh's <webLink> is its label once, between spaces", {
  # the label, else the URL; no space before "." or after "("
  cfg <- list(reader = "html", container = "main", heading = "h2")
  link <- function(href, label) sprintf("<webLink><href>%s</href><linkName>%s</linkName></webLink>", href, label)
  b <- page_blocks(paste0("<main><h2>Literature</h2><p>Poldrack (2018). ", link("https://s.org/", "https://s.org/"),
    "</p><p>Ch.4 <em>Permitted support material</em>", link("https://n.no/r/", "regulations"), "and ",
    link("https://n.no/e/", ""), "</p><p>See (", link("https://y/", "https://y/"), ").</p></main>"), NA, cfg)
  expect_equal(.blocks_text(b), paste0("Literature\n\nPoldrack (2018). https://s.org/\n\n",
                                       "Ch.4 Permitted support material regulations and https://n.no/e/\n\nSee (https://y/)."))
})

test_that("words around an inline element keep their spaces in an element that holds blocks", {
  # html_text2() trims each piece of a list item with a nested list (nhh)
  cfg <- list(reader = "html", container = "main", heading = "h2")
  b <- page_blocks("<main><h2>Teaching</h2><ul><li>A <strong>3-hour lecture on-campus </strong>which consists of:
    <ul><li>1 hour Q&amp;A.</li><li>2 hours lab.</li></ul></li></ul></main>", NA, cfg)
  expect_equal(.blocks_text(b), "Teaching\nA 3-hour lecture on-campus which consists of:\n1 hour Q&A.\n2 hours lab.")
})

test_that("noop gives NA, pdf_split keeps the harvested text, usn is cleaned", {
  df <- tibble::tibble(html = "  line keyboard_backspace\n\n\n\nnext  ",
                       extracted_text = "harvested")
  expect_equal(extract_fulltext_from_raw(df, list(strategy = "noop")), NA_character_)
  expect_equal(extract_fulltext_from_raw(df, list(strategy = "pdf_split")), "harvested")
  expect_equal(extract_fulltext_from_raw(df, list(strategy = "shadow_dom")), "line\n\nnext")
  # usn: a banner left from the page shown before
  df$html <- paste0("Emneplan for Norsk 1\n\n  MERK:\n  Emneplanen for dette semesteret er ikke klar ennå.\n\n",
                    "For at du skal få et inntrykk av hva emnet inneholder, viser vi derfor ",
                    "emneplanen fra et tidligere semester.\n\nEmnekode:")
  expect_equal(extract_fulltext_from_raw(df, list(strategy = "shadow_dom")),
               "Emneplan for Norsk 1\n\nEmnekode:")
  # the same banner on a page in English
  df$html <- paste0("Course plan for Research Methods\n  Note: The course plan for this semester is not ",
                    "available yet.\n  To give you an idea about the course content, here's the course ",
                    "plan from a previous semester.\n\nCourse code")
  expect_equal(extract_fulltext_from_raw(df, list(strategy = "shadow_dom")),
               "Course plan for Research Methods\nCourse code")
})

test_that("uit: the year picker and the contacts go, the responsible unit stays", {
  txt <- paste("Om emnet", "Tekst om emnet.", "Error rendering component", "Andre år og semester",
               "Kontakt oss",
               "Ansvarlig enhet:Institutt for lærerutdanning og pedagogikkE-post: studie@hjelp.uit.no",
               "Kari Nordmann", "Professor", sep = "\n")
  expect_equal(.pre_uit(txt),
               "Om emnet\nTekst om emnet.\n\nAnsvarlig enhet\nInstitutt for lærerutdanning og pedagogikk")
  # in no section, also when the text is read for the sections
  out <- page_sections(.empty_blocks(), .pre_uit(txt), list(reader = "text"))
  expect_equal(out$raw_text, "Tekst om emnet.")
  # the banner goes also after the title and facts
  expect_equal(.pre_uit("Emnekode: LER-1\nTittel\nOBS! Dette emnet tilhører et tidligere semester / år\nOm emnet\nTekst."),
               "Emnekode: LER-1\nTittel\nOm emnet\nTekst.")
  # a page whose plan did not render stays empty
  expect_equal(.pre_uit("Om emnet\nError rendering component\nKontakt oss\nAnsvarlig enhet: Institutt"), "")
})

test_that("uit: link labels to the exam page go, plan text with such a link stays", {
  html <- "<div id='maincontents'><h2>Eksamen</h2><p>Skoleeksamen, 4 timer.</p>
    <p>Alt du trenger å vite om før, under og etter eksamen, oppmelding, fravær klage og vitnemål:
      <a href='https://uit.no/eksamen'>UiTs samleside om eksamen </a></p>
    <p><a href='https://uit.no/eksamen#modal_717927'>Her finner du mer informasjon om eksamen i nedlagte emner</a></p>
    <p>Ved sykdom, se <a href='https://uit.no/eksamen'>regler for fravær</a>.</p></div>"
  b <- page_blocks(html, NA, .block_cfg(get_institution_config("uit")))
  expect_equal(.blocks_text(b), "Eksamen\n\nSkoleeksamen, 4 timer.\n\nVed sykdom, se regler for fravær.")
})

test_that("steiner: a PDF emne joins the bachelor's DBH name, PEL1.4/1.5 also the 1-7 programme's M-PEL2", {
  key <- function(x) lapply(.steiner_normalize_emne_name(x), .steiner_remap_pel_emne)
  expect_equal(key("Pedagogikk og elevkunnskap1, emne 5. FoU-oppgave, kunnskapsteori og forskningsmetode."),
               list(c("pedagogikk og elevkunnskap1, emne 5", "pedagogikk og elevkunnskap2, emne 2")))
  expect_equal(key(c("Pedagogikk og elevkunnskap 2, emne 1", "Norsk 1, emne 3")),
               list("pedagogikk og elevkunnskap2, emne 1", "norsk1, emne 3"))
  expect_equal(key("Pedagogikk og elevkunnskap 1, emne 4")[[1]][2], "pedagogikk og elevkunnskap2, emne 1")
})

test_that("steiner: PEL1.4 and M-PEL2.1 both get the plan, each PDF is kept once, read from memory", {
  pdfs <- list(charToRaw("%PDF pel"), charToRaw("%PDF nor"))
  rlang::local_bindings(
    robots_allows = function(url, ...) rep(TRUE, length(url)),
    .steiner_get_pdf_url = function(w) if (grepl("pedagogikk|norsk", w)) paste0(w, ".pdf") else NA_character_,
    .steiner_download_pdf = function(u) pdfs[[1 + grepl("norsk", u)]],
    .steiner_extract_emner_from_pdf = function(pdf, subject, wrapper_url) tibble::tibble(
      pdf_emne_name = paste(subject, "1, emne", if (identical(pdf, pdfs[[1]])) 4 else 1:2),
      url = wrapper_url, extracted_text = paste(subject, "plan")),
    .env = globalenv())
  df <- tibble::tibble(url = NA_character_, course_name = c(
    "Matematikk1, emne 1", "Pedagogikk og elevkunnskap 2, emne 1", "Norsk1, emne 2",
    "Pedagogikk og elevkunnskap1, emne 4", "Norsk1, emne 1"))
  out <- suppressMessages(harvest_pdf_split(df, get_institution_config("steiner")))
  expect_equal(out$extracted_text, c(NA, "Pedagogikk og elevkunnskap plan", "Norsk plan",
                                     "Pedagogikk og elevkunnskap plan", "Norsk plan"))
  expect_equal(out$pdf, list(NULL, pdfs[[1]], pdfs[[2]], NULL, NULL))
  # the wrapper's URL in `url` (the builder's NA one does not split it into url.x/url.y)
  expect_false(any(c("url.x", "url.y") %in% names(out)))
  expect_equal(is.na(out$url), is.na(out$extracted_text))
  expect_match(out$url[2], "pedagogikk-og-elevkunnskap")
  expect_false("local_path" %in% names(out))
})

test_that("steiner: no PDF read gives each offering an error, not a crash", {
  rlang::local_bindings(
    robots_allows = function(url, ...) rep(TRUE, length(url)),
    .steiner_get_pdf_url = function(w) paste0(w, ".pdf"),
    .steiner_download_pdf = function(u) NULL,
    .env = globalenv())
  df <- tibble::tibble(url = NA_character_, course_name = c("Norsk1, emne 1", "Matematikk1, emne 1"))
  out <- suppressMessages(harvest_pdf_split(df, get_institution_config("steiner")))
  expect_equal(nrow(out), 2)
  expect_match(out$html_error, "no emne read")
})

test_that("uio: the exam-help block and BinaryValueReference go, a login page has no text", {
  cfg <- .block_cfg(get_institution_config("uio"))
  html <- "<div id='vrtx-content'><div id='vrtx-main-content'><h3>Eksamensspråk</h3><p>Norsk</p>
    <h3>Mer om eksamen ved UiO</h3><ul><li><a href='x'>Kildebruk og referanser</a></li></ul>
    <p>Andre veiledninger og ressurser finner du på <a href='y'>fellessiden</a>.</p></div>
    <div id='vrtx-additional-content'><dl><dt>Credits</dt><dd>10</dd>
    <dt>Teaching</dt><dd>BinaryValueReference{ref = 9354641623}</dd>
    <dt>Examination</dt><dd>Spring</dd></dl></div></div>"
  expect_equal(.blocks_text(page_blocks(html, NA, cfg)),
               "Eksamensspråk\n\nNorsk\n\nCredits\n10\nExamination\nSpring")
  login <- "<html><body><h1>Logg inn på Weblogin</h1><p>Logg inn med din UiO-konto</p></body></html>"
  expect_true(is.na(page_fulltext(page_blocks(login, NA, cfg), get_institution_config("uio"))))
})

test_that("mf: <list><listitem> items are lines; the library-access block and the Leganto button go", {
  cfg <- .block_cfg(get_institution_config("mf"))
  html <- "<article><div class='content-body'><p>Hovedtemaer:</p><list listtype='bulleted'>
    <listitem>Luthersk prestetjeneste i dag</listitem><listitem>Pastoralteologi</listitem></list>
    <div class='wp-block-button'><div><a href='https://x.exlibrisgroup.com/leganto/public/1'>Litteraturlisten</a></div></div>
    <div id='block-emnelegantoinfo'><h4>Tilgang til litteratur</h4><ul><li>Noe er digital</li></ul></div>
    </div></article>"
  expect_equal(.blocks_text(page_blocks(html, NA, cfg)),
               "Hovedtemaer:\n\nLuthersk prestetjeneste i dag\nPastoralteologi")
})

test_that("nmbu: the link label to the AI categories goes, text with a link stays", {
  cfg <- .block_cfg(get_institution_config("nmbu"))
  html <- "<div class='layout'><div class='cke'>Full bruk av KI.<p class='pt-md'><a href='https://nmbu.no/x#kikategori'>
    Her finner du KI-kategoriene beskrevet<!-- -->.</a></p><p>Se <a href='https://nmbu.no/x#kikategori'>reglene</a>.</p></div></div>"
  expect_equal(.blocks_text(page_blocks(html, NA, cfg)), "Full bruk av KI.\n\nSe reglene.")
})

test_that("hiof: the table of contents' heading goes, the plan's headings stay", {
  cfg <- .block_cfg(get_institution_config("hiof"))
  html <- "<div id='vrtx-fs-emne-content'><h1>Emne</h1><h2 class='vrtx-toc-header'>Innholdsfortegnelse</h2>
    <h2>Læringsutbytte</h2><p>Kan ting.</p></div>"
  expect_equal(.blocks_text(page_blocks(html, NA, cfg)), "Emne\nLæringsutbytte\n\nKan ting.")
})

test_that("text kept without blocks is in NFC, without soft hyphens or zero-width characters", {
  config <- list(strategy = "pdf_split", section_strategy = "text")
  df <- tibble::tibble(course_id = "a", html = NA_character_,
                       extracted_text = "Emnet gir ma\u030aling og vur\u00adde\u200bring\u200e")
  expect_equal(extract_fulltext_from_raw(df, config), "Emnet gir m\u00e5ling og vurdering")
})

test_that("C1 control characters are read as Windows-1252", {
  expect_equal(clean_chars("Innlevering av 2\u00963 fagtekster\n\u0095 punkt \u0092sitat\u0094"),
               "Innlevering av 2–3 fagtekster\n• punkt ’sitat”")
  expect_equal(clean_chars("1839&#150;1940 &#X97; \u008a, \u0081"), "1839–1940 — Š, ")
  expect_equal(clean_chars("Book\u0098The\u009c dragon, JuÌ\u0088rgen"), "BookThe dragon, Jürgen")
})
