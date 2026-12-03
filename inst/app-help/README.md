# Help content

This directory is the hand-written half of the stanpumpR help system. The
other half is generated from the code at run time (see `R/help-content.R`,
`R/help-drugs.R` and `R/help-scenarios.R`).

## Layout

| Path | What it is |
|---|---|
| `<page>.md` | A page. Its id is the file name without `.md`; `models/effect-site.md` is the page `models/effect-site`. |
| `drugs/<drug>.md` | The narrative appended to the generated page of that drug. One file per row of `inst/extdata/drugDefaults_global.csv`; the tests require it. It must say where the shaded band (the therapeutic reference range) comes from, with the source and the analyte and sampling time it applies to, or why there is no band (`docs/adding-a-drug.md`, *The therapeutic range*). |
| `scenarios/<id>.md` | The narrative appended to the generated page of that teaching scenario, defined in `R/help-scenarios.R`. The tests require it. A scenario may carry physiology events, written in `helpEvents()` as `list(time, "Physiology", c(cardiac = 0.5))`; its page lists what each sets. A scenario with a ventilator holds the end-tidal carbon dioxide at 35 mmHg or above over the whole run, its events included, so one whose event lowers it sets the ventilator lower from the start. The six gas scenarios of 2026-12-03 each show the Visualizer's three views side by side, `inst/www/help/scenario-<id>-visualizer.png`, made by `data-raw/help-scenario-visualizers.R` and `.mjs` (the first says how to run both). |
| `references.md` | The methods bibliography, appended to the generated list of drug-model citations. |
| `investigators.md` | The investigators whose work the program uses. Every **bold** name on it is an investigator: the name becomes a link, wherever it appears in the help or in the References panel, to a pop-up of what this page says about them (`R/help-investigators.R`). |

## Writing a page

* Register the page in `helpStaticPages()` in `R/help-content.R` (id, title,
  section). The title is added as the `<h1>`, so **files start at `##`**.
* GitHub-flavoured Markdown: tables, fenced code, strikethrough. Rendered with
  `shiny::markdown()` (commonmark); no pandoc, no MathJax. Write equations as
  text or in a code block.
* Link to another page as `[text](help:page-id)`.
* From outside the app, `<app>/?help=page-id` opens the Help tab on a page and
  `<app>/?scenario=id` loads a scenario (`R/deep-links.R`; `sharing.md` lists the forms).
* Add a button that loads a scenario as `[text](scenario:scenario-id)`.
* External links open in a new tab automatically.
* Investigators need no markup: a name on `investigators.md` is linked
  wherever it is written with its given names or initials ("Douglas J.
  Eleveld", "Eleveld DJ", "Jim Philip"), and by surname alone when nobody
  else on that page shares the surname. Two people with one surname are told
  apart by their first initial, so a bare "Kim" links to no one. Shafer is
  linked only in citations. "GasMan" links to the GasMan website.
* To add an investigator, write their name in **bold** on
  `investigators.md`, in a paragraph, list item or table row that says what
  of theirs is used; that text is their pop-up.
* A page with three or more `##` headings gets a table of contents.
* A fact the code owns can be built from the code instead of copied: a line
  that is nothing but `<!-- generated: NAME -->` is replaced, when the page
  renders, by the Markdown that block builds (`R/help-generated.R`). The route
  table on `models/absorption.md` is one (`route-table`). Write the prose
  around the marker by hand. The search reads only the written prose, never
  the block (building the physiology page's blocks took most of a 36-second
  first search), so a word a reader should be able to search for belongs in
  the prose too.
* The `##` and `###` headings are searched before anything else, and a
  result found by a heading opens the page at it, so name a section by the
  words a reader would search for. A heading's link is made from its words,
  so a heading the code builds earlier on the same page with the same words
  (a drug page's "Active metabolite") takes the link instead.
* A page can carry a calculator that runs in the browser, as
  `models/pk-converter` does: its markup is a generated block
  (`R/help-converter.R`) and its script a file in `inst/www/` loaded by
  `app_ui()` (`pk-convert.js`), which answers the fields through delegated
  handlers on the document, so it needs no setup when the page is rendered
  and sends nothing to the server. Shiny binds any text input that has an id
  or a name, so give the fields neither and add `data-shiny-no-bind-input`.
* Screenshots live in `inst/www/help/` and are referenced as
  `stanpumpr-assets/help/<file>.png` (the app serves `inst/www` at that path).
  Wrap them in `<figure class="help-figure">` with an `<img>` and an optional
  `<figcaption>`; add `help-figure-medium` or `help-figure-narrow` to limit the
  width. Capture at 2x device scale so they stay crisp. The tests fail if a
  referenced image is missing.

## Tests

`tests/testthat/test-help-content.R` renders every page and resolves every
`help:` and `scenario:` link; `test-help-drugs.R` requires a narrative for
every drug; `test-help-scenarios.R` checks each scenario against the drug
library and runs it through the engine; `test-help-investigators.R` checks
that every bold name on `investigators.md` parses, has an entry, and links.
