// The key, read from a file nobody opens.
//
// voice.mjs needs ELEVENLABS_API_KEY in the process environment.  The
// ElevenLabs CLI writes that key into a gitignored .env at the repository
// root, and an env file is only a file: nothing reads it unless something
// loads it, which is the one way this setup silently fails.  Node has no
// built-in dotenv and this pipeline deliberately carries a single dependency
// (playwright, for the capture), so the loader is here rather than in a
// package.
//
// A variable already in the environment always wins, so CI and the Unix boxes
// can export the key and never consult a file.  Values are never logged:
// loadEnvFile() returns the NAMES it filled and never what they hold, and
// nothing in this pipeline prints the key.

import { existsSync, readFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';

// How far up to look.  The repository root first; then its parents, because a
// git worktree lives inside the main checkout, so one .env in C:\dev\stanpumpR
// serves every worktree under it.  Bounded, so it cannot wander off into the
// drive root picking up somebody else's file.
const PARENTS = 3;

export function envFilePath(start) {
  if (process.env.VIDEO_ENV_FILE) return resolve(process.env.VIDEO_ENV_FILE);
  let dir = start ? resolve(start) : resolve(import.meta.dirname, '..', '..');
  for (let up = 0; up <= PARENTS; up += 1) {
    const candidate = join(dir, '.env');
    if (existsSync(candidate)) return candidate;
    const parent = dirname(dir);
    if (parent === dir) break;
    dir = parent;
  }
  return null;
}

// NAME=value, one per line.  Blank lines and # comments are skipped, a leading
// "export " is tolerated, and one pair of matching quotes is stripped.  That
// is the whole of the format these files use; anything more elaborate belongs
// in the environment, not here.
export function parseEnvFile(text) {
  const out = new Map();
  for (const raw of String(text).split(/\r?\n/)) {
    const line = raw.trim();
    if (!line || line.startsWith('#')) continue;
    const eq = line.indexOf('=');
    if (eq < 1) continue;
    let name = line.slice(0, eq).trim();
    if (name.startsWith('export ')) name = name.slice('export '.length).trim();
    if (!/^[A-Za-z_][A-Za-z0-9_]*$/.test(name)) continue;
    let value = line.slice(eq + 1).trim();
    const quote = value[0];
    if (value.length > 1 && (quote === '"' || quote === "'") && value.endsWith(quote)) {
      value = value.slice(1, -1);
    }
    out.set(name, value);
  }
  return out;
}

let alreadyLoaded = false;

export function loadEnvFile({ force = false, start = undefined } = {}) {
  if (alreadyLoaded && !force) return [];
  alreadyLoaded = true;
  const path = envFilePath(start);
  if (!path) return [];
  let text;
  try {
    text = readFileSync(path, 'utf8');
  } catch {
    return [];
  }
  const filled = [];
  for (const [name, value] of parseEnvFile(text)) {
    const have = process.env[name];
    if (have === undefined || have === '') {
      process.env[name] = value;
      filled.push(name);
    }
  }
  return filled;
}
