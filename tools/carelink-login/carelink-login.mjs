#!/usr/bin/env node
/*
 * Trndi — Medtronic CareLink (Care Partner) login helper
 *
 * Copyright (c) Björn Lindh — https://github.com/slicke/trndi
 * Distributed under the GNU General Public License, Version 3.
 *
 * Medtronic gates the CareLink login behind a CAPTCHA and only allows a
 * mobile-app custom-scheme redirect (com.medtronic.carepartner:/sso), so the
 * authorization code can never be seen by a plain browser or a headless
 * request. This helper opens a real browser window for you to sign in, catches
 * the redirect the moment it happens, exchanges the code for tokens, and prints
 * the resulting token data (the same JSON Trndi stores as its credential).
 *
 * It replaces the older Python + Selenium + OpenSSL helper: the current
 * (Auth0) login needs none of that — just Node and Puppeteer.
 *
 * The browser is one you already have — your default one if it is Firefox,
 * Chrome, Edge, Chromium or Brave, otherwise whichever of those is installed
 * (on macOS Firefox is only used when it is the only one) — started with a throwaway profile so your own is never touched. Only when
 * none of them is installed does the helper download a browser of its own.
 *
 * Usage:
 *   npm install          # once, pulls in puppeteer-core (no browser download)
 *   node carelink-login.mjs           # EU / rest-of-world (default)
 *   node carelink-login.mjs --us      # USA region
 *
 * The JSON blob is printed to stdout; all progress/log text goes to stderr, so
 * you can also capture just the token with:  node carelink-login.mjs > token.json
 *
 * Paste the printed JSON into Trndi's CareLink credential field. Treat it like
 * a password.
 */

import puppeteer, { PUPPETEER_REVISIONS } from 'puppeteer-core';
import { Browser, detectBrowserPlatform, getInstalledBrowsers, install } from '@puppeteer/browsers';
import { execFileSync } from 'node:child_process';
import { existsSync } from 'node:fs';
import { homedir } from 'node:os';
import { delimiter, join } from 'node:path';

// One discovery URL serves every region; the app uses this exact Android UA.
const DISCOVERY_URL = 'https://clcloud.minimed.eu/connect/carepartner/v13/discover/android/3.6';
const ANDROID_UA = 'Dalvik/2.1.0 (Linux; U; Android 10; Nexus 5X Build/QQ3A.200805.001)';
const LOGIN_TIMEOUT_MS = 5 * 60 * 1000; // 5 minutes to complete the browser login
// Browser download (~150 MB), only when no installed browser is usable. Trndi
// allows the whole helper run 7 minutes, so a download this slow leaves less
// than the full login timeout — the price of the rare fallback.
const BROWSER_INSTALL_TIMEOUT_MS = 3 * 60 * 1000;
const BROWSER_CLOSE_WAIT_MS = 3000;
// Where Puppeteer keeps downloaded browsers; shared so a browser fetched by an
// earlier version of this helper is found again.
const BROWSER_CACHE_DIR = join(homedir(), '.cache', 'puppeteer');

const region = process.argv.includes('--us') ? 'US' : 'EU';

const log = (...a) => console.error('[carelink-login]', ...a);

async function getJson(url) {
  const r = await fetch(url, { headers: { 'User-Agent': ANDROID_UA, Accept: 'application/json' } });
  if (!r.ok) throw new Error(`GET ${url} -> HTTP ${r.status}`);
  return r.json();
}

/** Query parameters of any URL, including non-http custom schemes. */
function queryParams(url) {
  const i = url.indexOf('?');
  const q = i >= 0 ? url.slice(i + 1) : '';
  return new URLSearchParams(q.split('#')[0]);
}

/** Resolve the region's Auth0 login configuration from discovery + SSO config. */
async function resolveConfig() {
  const disc = await getJson(DISCOVERY_URL);
  const cp = (disc.CP || []).find((c) => String(c.region || '').toUpperCase() === region);
  if (!cp) throw new Error(`No CP entry for region ${region} in the discovery document`);

  const ssoKey = cp.UseSSOConfiguration;
  const ssoUrl = cp[ssoKey];
  if (!ssoUrl) throw new Error('Could not find the SSO configuration URL');

  const sso = await getJson(ssoUrl);
  const server = sso.server || {};
  let base = `https://${server.hostname}:${server.port || 443}`;
  if (server.prefix && server.prefix !== '/') base += '/' + server.prefix;

  const client = sso.client;
  const ep = sso.system_endpoints;
  if (!client || !ep) {
    throw new Error(
      'This region is not on the Auth0 login (no client/system_endpoints in the SSO config). ' +
      'Only the Auth0 flow is supported.'
    );
  }

  return {
    authorizeUrl: base + ep.authorization_endpoint_path,
    tokenUrl: base + ep.token_endpoint_path,
    clientId: client.client_id,
    redirectUri: client.redirect_uri,
    scope: client.scope,
    audience: client.audience,
  };
}

function buildAuthorizeUrl(cfg, state) {
  const p = new URLSearchParams({
    client_id: cfg.clientId,
    response_type: 'code',
    scope: cfg.scope,
    redirect_uri: cfg.redirectUri,
    audience: cfg.audience,
    state,
  });
  return `${cfg.authorizeUrl}?${p.toString()}`;
}

/**
 * Name of the user's default browser as systemBrowsers() spells it, or '' when
 * it cannot be determined or is one Puppeteer cannot drive (Safari, …).
 * Best effort: any failure just leaves the built-in order in place.
 */
function defaultBrowserName() {
  const run = (cmd, args) => execFileSync(cmd, args, { encoding: 'utf8', timeout: 5000, stdio: ['ignore', 'pipe', 'ignore'] });
  let id = '';
  try {
    if (process.platform === 'win32') {
      id = run('reg', ['query',
        'HKCU\\Software\\Microsoft\\Windows\\Shell\\Associations\\UrlAssociations\\https\\UserChoice',
        '/v', 'ProgId']);
    } else if (process.platform === 'darwin') {
      // The handler list is an array of dictionaries; keep the one for https.
      const out = run('defaults', ['read', 'com.apple.LaunchServices/com.apple.launchservices.secure', 'LSHandlers']);
      id = out.split('}').find((entry) => /LSHandlerURLScheme\s*=\s*https;/.test(entry)) || '';
    } else {
      id = run('xdg-settings', ['get', 'default-web-browser']);
    }
  } catch {
    return '';
  }
  id = id.toLowerCase();
  if (id.includes('firefox')) return 'Firefox';
  if (id.includes('edge')) return 'Microsoft Edge';
  if (id.includes('brave')) return 'Brave';
  if (id.includes('chromium')) return 'Chromium';
  if (id.includes('chrome')) return 'Google Chrome';
  return '';
}

/**
 * Browsers already installed on this machine that Puppeteer can drive, as
 * { name, path }: the user's default browser first, then most common first.
 * Safari is not among them — it cannot be automated this way.
 */
function systemBrowsers() {
  const found = [];
  const add = (name, path) => {
    if (path && existsSync(path) && !found.some((b) => b.path === path)) found.push({ name, path });
  };

  if (process.platform === 'win32') {
    const roots = [process.env.PROGRAMFILES, process.env['PROGRAMFILES(X86)'], process.env.LOCALAPPDATA];
    const apps = [
      ['Google Chrome', 'Google\\Chrome\\Application\\chrome.exe'],
      ['Microsoft Edge', 'Microsoft\\Edge\\Application\\msedge.exe'],
      ['Brave', 'BraveSoftware\\Brave-Browser\\Application\\brave.exe'],
      ['Chromium', 'Chromium\\Application\\chrome.exe'],
      ['Firefox', 'Mozilla Firefox\\firefox.exe'],
    ];
    for (const [name, rel] of apps) {
      for (const root of roots) if (root) add(name, join(root, rel));
    }
  } else if (process.platform === 'darwin') {
    const apps = [
      ['Google Chrome', 'Google Chrome.app/Contents/MacOS/Google Chrome'],
      ['Microsoft Edge', 'Microsoft Edge.app/Contents/MacOS/Microsoft Edge'],
      ['Brave', 'Brave Browser.app/Contents/MacOS/Brave Browser'],
      ['Chromium', 'Chromium.app/Contents/MacOS/Chromium'],
      ['Firefox', 'Firefox.app/Contents/MacOS/firefox'],
    ];
    for (const [name, rel] of apps) {
      for (const root of ['/Applications', join(homedir(), 'Applications')]) add(name, join(root, rel));
    }
  } else {
    // Linux/BSD: the launchers live on PATH under distribution-specific names.
    const cmds = [
      ['Google Chrome', 'google-chrome-stable'],
      ['Google Chrome', 'google-chrome'],
      ['Microsoft Edge', 'microsoft-edge-stable'],
      ['Microsoft Edge', 'microsoft-edge'],
      ['Chromium', 'chromium'],
      ['Chromium', 'chromium-browser'],
      ['Brave', 'brave-browser'],
      ['Firefox', 'firefox'],
      ['Firefox', 'firefox-esr'],
    ];
    const dirs = (process.env.PATH || '').split(delimiter).filter(Boolean);
    for (const [name, cmd] of cmds) {
      for (const dir of dirs) add(name, join(dir, cmd));
    }
  }

  // Stable sort: the default browser's entries move to the front, the rest
  // keep their order.
  // Not Firefox on macOS: a Firefox started from Trndi reads its own shared
  // data folder, which macOS reports as "Trndi tried to access your data from
  // other apps". The login still works, so Firefox stays as the last resort.
  let preferred = defaultBrowserName();
  if (process.platform === 'darwin' && preferred === 'Firefox') preferred = '';
  return found.sort((a, b) => (b.name === preferred) - (a.name === preferred));
}

/**
 * Path to a browser in Puppeteer's cache, downloading one if the cache is
 * empty. Only reached when no installed browser could be used. Progress goes
 * to stderr so stdout stays reserved for the token JSON.
 */
async function downloadedBrowser() {
  // A cache carried over from another machine can hold a build for a different
  // platform (an Intel Chrome on Apple Silicon without Rosetta); only one for
  // this platform counts.
  const platform = detectBrowserPlatform();
  const cached = (await getInstalledBrowsers({ cacheDir: BROWSER_CACHE_DIR }).catch(() => []))
    .filter((b) => b.browser === Browser.CHROME && (!platform || b.platform === platform)
      && existsSync(b.executablePath));
  if (cached.length) return cached[cached.length - 1].executablePath;

  if (!platform) throw new Error('No Chromium-based browser is installed, and none can be downloaded for this platform.');

  log('no installed Firefox, Chrome, Edge, Chromium or Brave could be used — downloading a browser (about 150 MB)…');
  let lastStep = -1;
  let timer;
  const timeout = new Promise((_, reject) => {
    timer = setTimeout(() => reject(new Error(
      `The browser download did not finish within ${BROWSER_INSTALL_TIMEOUT_MS / 60000} minutes. ` +
      'Check the connection and try again, or install Firefox, Chrome or Edge.'
    )), BROWSER_INSTALL_TIMEOUT_MS);
  });
  try {
    const installed = await Promise.race([
      install({
        cacheDir: BROWSER_CACHE_DIR,
        browser: Browser.CHROME,
        buildId: PUPPETEER_REVISIONS.chrome,
        platform,
        downloadProgressCallback: (done, total) => {
          const step = total ? Math.floor((done / total) * 10) : 0;
          if (step > lastStep) { lastStep = step; log(`downloading browser… ${step * 10}%`); }
        },
      }),
      timeout,
    ]);
    return installed.executablePath;
  } finally {
    clearTimeout(timer);
  }
}

/**
 * Start a visible browser: the first installed one that launches, else a
 * downloaded one. Puppeteer gives it a temporary profile, so the user's own
 * profile, extensions and open windows are left alone.
 */
async function launchBrowser() {
  const args = ['--disable-blink-features=AutomationControlled'];
  // Chrome on macOS runs from a temporary copy of its own app bundle and
  // deletes it on exit. Started from Trndi, macOS blocks that deletion
  // ("Trndi was prevented from modifying apps") and Chrome is slow to quit.
  if (process.platform === 'darwin') args.push('--disable-features=MacAppCodeSignClone');
  for (const b of systemBrowsers()) {
    try {
      const browser = await puppeteer.launch(b.name === 'Firefox'
        ? { browser: 'firefox', executablePath: b.path, headless: false, defaultViewport: null }
        : { executablePath: b.path, headless: false, defaultViewport: null, args });
      log(`using ${b.name}`);
      return browser;
    } catch (e) {
      log(`could not start ${b.name} (${String(e.message || e).split('\n')[0]}); trying the next browser`);
    }
  }
  // The downloaded build has no system-installed sandbox helper, which stops it
  // from starting on some Linux setups; installed browsers keep their sandbox.
  return puppeteer.launch({
    executablePath: await downloadedBrowser(),
    headless: false,
    defaultViewport: null,
    args: ['--no-sandbox', ...args],
  });
}

/**
 * Open a browser to the authorize URL and resolve with the authorization code.
 * The final step is a 302 to the custom-scheme redirect_uri; we catch it from
 * either the response headers or the (blocked) navigation request before the
 * browser gives up on the unknown scheme.
 */
async function captureCode(cfg, authorizeUrl) {
  const browser = await launchBrowser();

  try {
    const page = (await browser.pages())[0] || (await browser.newPage());

    return await new Promise((resolve, reject) => {
      let done = false;
      const timer = setTimeout(() => finish(new Error('Timed out waiting for login (5 minutes).')), LOGIN_TIMEOUT_MS);

      function finish(err, value) {
        if (done) return;
        done = true;
        clearTimeout(timer);
        page.off('response', onResponse);
        page.off('request', onRequest);
        if (err) reject(err); else resolve(value);
      }

      function tryUrl(u) {
        if (!u || !u.startsWith(cfg.redirectUri)) return false;
        const params = queryParams(u);
        const code = params.get('code');
        if (params.get('error')) {
          finish(new Error(`Login failed: ${params.get('error_description') || params.get('error')}`));
          return true;
        }
        if (code) {
          finish(null, { code, state: params.get('state') });
          return true;
        }
        return false;
      }

      const onResponse = (resp) => {
        const s = resp.status();
        if (s >= 300 && s < 400) tryUrl(resp.headers().location || '');
      };
      const onRequest = (req) => { tryUrl(req.url()); };

      page.on('response', onResponse);
      page.on('request', onRequest);

      // Chrome often aborts a plain GET that redirects to an unknown scheme
      // before Puppeteer reports either event above; the raw response headers
      // still arrive on the DevTools channel. Firefox has no such channel and
      // does not need it (it always reports the redirect response).
      page.createCDPSession().then(async (cdp) => {
        cdp.on('Network.responseReceivedExtraInfo', (e) => {
          const h = e.headers || {};
          tryUrl(h.location || h.Location || '');
        });
        await cdp.send('Network.enable');
      }).catch(() => {});

      log('opening browser — sign in with your Care Partner account and solve the CAPTCHA…');
      // Navigation to the custom scheme rejects; that's expected and handled above.
      page.goto(authorizeUrl, { waitUntil: 'domcontentloaded' }).catch(() => {});
    });
  } finally {
    // Don't let a browser that is slow to quit hold up the token: give it a
    // moment, then move on. Puppeteer kills what is left when this process
    // exits.
    await Promise.race([
      browser.close().catch(() => {}),
      new Promise((r) => setTimeout(r, BROWSER_CLOSE_WAIT_MS)),
    ]);
  }
}

async function exchangeCode(cfg, code) {
  const body = new URLSearchParams({
    grant_type: 'authorization_code',
    client_id: cfg.clientId,
    code,
    redirect_uri: cfg.redirectUri,
  });
  const r = await fetch(cfg.tokenUrl, {
    method: 'POST',
    headers: { 'Content-Type': 'application/x-www-form-urlencoded', 'User-Agent': ANDROID_UA },
    body: body.toString(),
  });
  const text = await r.text();
  if (!r.ok) throw new Error(`Token exchange failed: HTTP ${r.status} ${text}`);
  return JSON.parse(text);
}

function randomState() {
  return [...crypto.getRandomValues(new Uint8Array(16))].map((b) => b.toString(16).padStart(2, '0')).join('');
}

async function main() {
  log(`region: ${region}${region === 'EU' ? ' (use --us for the USA region)' : ''}`);

  const cfg = await resolveConfig();
  const state = randomState();
  const authorizeUrl = buildAuthorizeUrl(cfg, state);

  const { code, state: returnedState } = await captureCode(cfg, authorizeUrl);
  if (returnedState && returnedState !== state) log('warning: login state did not match (continuing anyway)');

  log('got the login code, exchanging it for tokens…');
  const tok = await exchangeCode(cfg, code);

  if (!tok.access_token || !tok.refresh_token) {
    throw new Error('The token response did not contain access_token/refresh_token');
  }

  // The same shape as logindata.json / what Trndi stores as its credential.
  const blob = {
    access_token: tok.access_token,
    refresh_token: tok.refresh_token,
    ...(tok.id_token ? { id_token: tok.id_token } : {}),
    ...(tok.scope ? { scope: tok.scope } : {}),
    client_id: cfg.clientId,
  };

  // Only the JSON goes to stdout, so it can be piped or copied cleanly.
  // Compact (single-line): the credential is stored in single-line settings
  // stores (ini on Linux) and pasted into single-line edit fields, so it must
  // never contain line breaks.
  console.log(JSON.stringify(blob));
  log('success — copy the JSON above into Trndi\'s CareLink credential field. Treat it like a password.');
}

// Exit explicitly once stdout is flushed: Trndi waits for this process to end,
// and a browser that has not finished quitting would otherwise keep it alive.
main().then(() => {
  process.stdout.write('', () => process.exit(0));
}).catch((e) => {
  log('ERROR:', e.message || e);
  process.exit(1);
});
