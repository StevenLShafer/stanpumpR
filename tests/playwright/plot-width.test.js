// The plot is laid out for the width it is drawn at.  The page sends the
// server the plot's width (input$plotWidth, watchPlotWidth() in
// inst/www/app.js) and the server lays the plot out for it: the panels'
// shape, and the size of the text beside them.  Until 2027-01-02 the page
// measured the plot's CARD, which is wider than the image Shiny draws by the
// card's padding, 32 px, so on a narrow plot the panels came out shorter
// than the layout reckoned and the ends of the longest name beside them
// were cut off ("lexmedetomidin" on stanpumpR.io in a window 1280 px wide;
// Devin's browser check of pull request 1512).  It measures the plot's own
// element now, the one Shiny sizes the image by, which is what this holds,
// at the window's first width and after a change of it.
//
//   node tests/playwright/run.js plot-width.test.js

'use strict';

const { test, before, after } = require('node:test');
const assert = require('node:assert/strict');
const playwright = require('playwright');
const H = require('./harness');

const URL = process.env.STANPUMPR_URL;
if (!URL) throw new Error('STANPUMPR_URL is not set: run the suite through run.js');
const adapter = require('./adapters/native');

// STANPUMPR_BROWSER: chromium (the default), firefox or webkit
const BROWSER = process.env.STANPUMPR_BROWSER || 'chromium';

let browser;
before(async () => { browser = await playwright[BROWSER].launch(); });
after(async () => { await browser.close(); });

// Every width the page sends from now on
const watch = page => page.evaluate(() => {
  window.plotWidths = [];
  const send = window.Shiny.setInputValue;
  window.Shiny.setInputValue = function (name, value) {
    if (name === 'plotWidth') window.plotWidths.push(value);
    return send.apply(this, arguments);
  };
});

// The plot as the page shows it: the image's width on the page and in its
// own pixels, and the width of the card around it
const shown = page => page.evaluate(() => {
  const img = document.querySelector('#PlotSimulation img');
  return {
    sent: window.plotWidths.slice(),
    image: img.getBoundingClientRect().width,
    natural: img.naturalWidth / window.devicePixelRatio,
    output: document.querySelector('#PlotSimulation').getBoundingClientRect().width,
    card: document.querySelector('#plotContainer').getBoundingClientRect().width
  };
});

test('the width the page sends is the width the plot is drawn at', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 841 } });
  try {
    const page = await H.openSession(context, URL, adapter, ['dexmedetomidine']);
    await page.waitForSelector('#PlotSimulation img', { timeout: 60000 });
    await H.settle(page, 1000);
    await watch(page);
    const first = await shown(page);

    // A change of the window's width: the page measures again and sends it
    await page.setViewportSize({ width: 1440, height: 841 });
    await page.waitForFunction(() => window.plotWidths.length > 0, null, { timeout: 30000 });
    // and the plot is drawn again at the new width
    await page.waitForFunction(was => {
      const img = document.querySelector('#PlotSimulation img');
      return img && Math.abs(img.naturalWidth / window.devicePixelRatio - was) > 8;
    }, first.natural, { timeout: 60000 });
    await H.settle(page, 1000);
    const wide = await shown(page);

    // The premise: the card is wider than the plot, so its width is not the plot's
    assert.ok(wide.card - wide.image > 8,
              `the card (${wide.card}) is no wider than the plot (${wide.image}): this test proves nothing`);
    const sent = wide.sent[wide.sent.length - 1];
    // What was sent is the plot's own width, not its card's
    assert.ok(Math.abs(sent - wide.output) < 1, `sent ${sent}, the plot's element is ${wide.output}`);
    assert.ok(Math.abs(sent - wide.image) < 1, `sent ${sent}, the image is shown ${wide.image} wide`);
    // and the image was drawn at that width, pixel for pixel
    assert.ok(Math.abs(sent - wide.natural) <= 1, `sent ${sent}, the image was drawn ${wide.natural} wide`);
    assert.ok(Math.abs(sent - wide.card) > 8, `sent ${sent}, which is the card's ${wide.card}`);
    // The first drawing, before anything was watched, was at its own width too
    assert.ok(Math.abs(first.natural - first.output) <= 1,
              `first drawn ${first.natural} wide in an element of ${first.output}`);
    assert.deepEqual(page.pageErrors, []);
  } finally {
    await context.close();
  }
});
