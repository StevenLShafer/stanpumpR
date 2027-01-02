#!/usr/bin/env node
// Run the browser suite: the dose grid (dose-grid.test.js), the dialogs'
// grids (table-grid.test.js), Back into the app (back-navigation.test.js),
// the Help tab and back (help-return.test.js), the plot's width
// (plot-width.test.js), Suggest a schedule opened
// twice (schedule-reopen.test.js) and the phone suite (phone.test.js),
// against one app; and TDMEngineR's drug link (tdm-drug-link.test.js), which
// starts that app for itself, on port 7401.
//
//   node tests/playwright/run.js                       # all of it
//   node tests/playwright/run.js dose-grid.test.js     # one of its files
//   node tests/playwright/run.js phone.test.js         # the phone suite, as an iPhone
//
// With no file named the phone suite runs as an Android phone, in the
// Chromium the other files already need; named, it runs as an iPhone, which
// needs WebKit, unless STANPUMPR_PHONE says otherwise.  It was asked for by
// name only until 2026-12-29, and so was not run when the page changed under
// it: for three weeks seven of its eight cases failed unseen.
//
// The app runs in Shiny's test mode on port 7400.  Set STANPUMPR_URL to test
// an app that is already running instead.  See README.md.

'use strict';

const { spawn } = require('child_process');
const path = require('path');
const { startApp } = require('./harness');

(async () => {
  const defaults = ['dose-grid.test.js', 'table-grid.test.js', 'back-navigation.test.js',
                    'help-return.test.js', 'plot-width.test.js', 'schedule-reopen.test.js',
                    'tdm-drug-link.test.js',
                    'phone.test.js'];
  const named = process.argv.slice(2);
  const files = (named.length ? named : defaults).map(f => path.join(__dirname, f));
  const env = Object.assign({}, process.env);
  // the whole suite needs one browser: the phone is then the Android one
  if (!named.length && !env.STANPUMPR_PHONE) env.STANPUMPR_PHONE = 'android';
  let app = null;
  let url = process.env.STANPUMPR_URL;
  if (!url) {
    process.stdout.write('Starting the app...\n');
    app = await startApp(7400);
    url = app.url;
  }
  // spawned, not spawnSync: this process must stay free to run.  The app is
  // closed whatever happens, a test process that cannot start included
  // (CodeRabbit, PR #693)
  let status = 1;
  try {
    status = await new Promise((resolve, reject) => {
      const t = spawn(process.execPath, ['--test', '--test-concurrency=1', '--test-reporter=spec', ...files], {
        stdio: 'inherit',
        env: Object.assign(env, { STANPUMPR_URL: url, STANPUMPR_GRID: 'native' })
      });
      t.on('error', reject);
      t.on('exit', code => resolve(code));
    });
  } finally {
    if (app) {
      if (status !== 0) process.stdout.write(`The app's log: ${app.logFile}\n`);
      app.stop();
    }
  }
  process.exit(status === 0 ? 0 : 1);
})().catch(e => { console.error(e); process.exit(1); });
