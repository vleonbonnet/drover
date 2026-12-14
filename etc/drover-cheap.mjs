#!/usr/bin/env node
// drover-cheap - have this host's cheap model answer a prompt, as drover
// chooses and asks it.
//
// Usage: node drover-cheap.mjs [OPTIONS] < PROMPT
//
// It asks the running Emacs, through emacsclient, for drover's cheap
// model of this host (see drover-cheap.el): the prompt on its standard
// input, the answer on its standard output.  Emacs never waits: the
// request goes in a directory of this program's own, which Emacs reads
// and empties at once, and the answer comes back there as a file once
// the model answered (`drover-cheap-external-generate').
//
//   --system TEXT       instructions, which come before the prompt
//   --quick             someone waits for the answer: the quickest
//                       models first, at the least effort they offer
//   --model PROVIDER/ID the one model to ask, instead of the host's chain
//   --variant NAME      the variant to run it at; given again, the first
//                       the model offers; empty, its default
//   --timeout SECONDS   how long to wait, 30 by default, 300 at most
//   --json              print the answer as a JSON object: text, model
//                       and name, or failure, and none when no cheap
//                       model resolves on this host
//   --emacsclient FILE  the client program: $EMACSCLIENT, else emacsclient
//   -s, --socket-name NAME, -f, --server-file FILE
//                       which Emacs, as emacsclient takes them
//
// It exits 0 with the answer, 1 when there is none, with why on its
// standard error (and in the JSON object), and 2 for a usage error.
// A Node.js program may import it instead, sparing a process: ask(PROMPT,
// ARGV) resolves to the object --json prints.
// It needs Node.js and emacsclient alone.

import { execFile } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';

const USAGE = 'Usage: node drover-cheap.mjs [--system TEXT] [--quick] [--model PROVIDER/ID] [--variant NAME] '
  + '[--timeout SECONDS] [--json] [--emacsclient FILE] [-s NAME | -f FILE] < PROMPT';

// Seconds a request waits by default, and at most, as Emacs bounds it.
const DEFAULT_TIMEOUT = 30;
const MOST_TIMEOUT = 300;

// Milliseconds between two looks for the answer.
const POLL = 20;

// Milliseconds the answer Emacs writes as the time runs out may take.
const GRACE = 250;

// Characters at most of a line telling why there is no answer.
const LINE = 500;

class Usage extends Error {}

function parseArguments(argv, env = process.env) {
  const options = {
    quick: false, json: false, timeout: DEFAULT_TIMEOUT, variants: undefined,
    emacsclient: env.EMACSCLIENT || 'emacsclient', client: [],
  };
  const value = (index, name) => {
    if (index + 1 >= argv.length) throw new Usage(`${name} needs a value`);
    return argv[index + 1];
  };
  for (let i = 0; i < argv.length; i++) {
    const argument = argv[i];
    switch (argument) {
      case '--system': options.system = value(i++, argument); break;
      case '--quick': options.quick = true; break;
      case '--json': options.json = true; break;
      case '--model': {
        options.model = value(i++, argument);
        if (!/^[^/]+\/.+$/.test(options.model)) throw new Usage(`--model takes PROVIDER/ID, not ${options.model}`);
        break;
      }
      case '--variant': {
        const name = value(i++, argument);
        if (name === '') options.variants = null;
        else if (options.variants !== null) options.variants = [...(options.variants ?? []), name];
        break;
      }
      case '--timeout': {
        const text = value(i++, argument);
        const seconds = Number(text);
        if (!(seconds > 0) || !Number.isFinite(seconds)) throw new Usage(`--timeout takes seconds, not ${text}`);
        options.timeout = Math.min(seconds, MOST_TIMEOUT);
        break;
      }
      case '--emacsclient': options.emacsclient = value(i++, argument); break;
      case '-s': case '--socket-name': options.client.push('--socket-name', value(i++, argument)); break;
      case '-f': case '--server-file': options.client.push('--server-file', value(i++, argument)); break;
      case '-h': case '--help': throw new Usage(USAGE);
      default: throw new Usage(`Unknown argument ${argument}\n${USAGE}`);
    }
  }
  return options;
}

// Return TEXT as an Emacs Lisp string, in ASCII alone, whatever the
// code page emacsclient passes its arguments in.
function lispString(text) {
  let out = '"';
  for (const character of text) {
    const code = character.codePointAt(0);
    if (character === '"' || character === '\\') out += `\\${character}`;
    else if (code >= 0x20 && code < 0x7f) out += character;
    else if (code <= 0xffff) out += `\\u${code.toString(16).padStart(4, '0')}`;
    else out += `\\U${code.toString(16).padStart(8, '0')}`;
  }
  return `${out}"`;
}

function line(text) {
  const flat = String(text ?? '').replace(/\s+/g, ' ').trim();
  return flat.length > LINE ? `${flat.slice(0, LINE - 1)}…` : flat;
}

const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

// Run emacsclient with ARGUMENTS for EXPRESSION, waiting MS at most.
// Resolve to { ok, output }, output what it printed, or why it failed.
function emacs(options, expression, ms) {
  const seconds = Math.max(1, Math.ceil(ms / 1000));
  return new Promise((resolve) => {
    execFile(options.emacsclient, [...options.client, `--timeout=${seconds}`, '--eval', expression],
      { timeout: ms + 1000, windowsHide: true, encoding: 'utf8' },
      (error, stdout, stderr) => {
        if (!error) return resolve({ ok: true, output: stdout.trim() });
        const told = line(`${stderr} ${stdout}`.replace(/\*ERROR\*:\s*/g, ''));
        if (error.code === 'ENOENT') return resolve({ ok: false, output: `cannot run ${options.emacsclient}` });
        if (error.killed) return resolve({ ok: false, output: `Emacs did not answer within ${seconds} s` });
        resolve({ ok: false, output: told || `emacsclient failed (${error.code ?? error.signal})` });
      });
  });
}

function readAnswer(file) {
  try {
    return JSON.parse(fs.readFileSync(file, 'utf8'));
  } catch (error) {
    if (error.code === 'ENOENT') return undefined;
    // Renamed into place whole: anything else is a broken answer.
    return { failure: `the answer does not read: ${line(error.message)}` };
  }
}

// Ask Emacs for PROMPT with OPTIONS; resolve to the answer object.
// STARTED, if any, is called once Emacs took the request, with a
// function cancelling it and removing its directory.
async function request(prompt, options, started = () => {}) {
  const start = Date.now();
  const deadline = start + options.timeout * 1000;
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'drover-cheap-'));
  const answerFile = path.join(directory, 'answer.json');
  const cancel = () => emacs(options, `(if (fboundp 'drover-cheap-external-cancel) (drover-cheap-external-cancel ${lispString(directory)}) "none")`, 2000);
  try {
    const body = { prompt, quick: options.quick, timeout: options.timeout };
    if (options.system !== undefined) body.system = options.system;
    if (options.model !== undefined) body.model = options.model;
    if (options.variants !== undefined) body.variant = options.variants;
    fs.writeFileSync(path.join(directory, 'request.json'), JSON.stringify(body), { mode: 0o600, flag: 'wx' });
    const expression = `(progn (require 'drover-cheap nil t) (if (fboundp 'drover-cheap-external-generate) (drover-cheap-external-generate ${lispString(directory)}) (error "This Emacs's drover answers no programs: update drover")))`;
    const taken = await emacs(options, expression, Math.max(1, deadline - Date.now()));
    if (!taken.ok) return { failure: `Emacs did not take the request: ${taken.output}` };
    started(async () => {
      await cancel();
      fs.rmSync(directory, { recursive: true, force: true });
    });
    while (Date.now() < deadline + GRACE) {
      const answer = readAnswer(answerFile);
      if (answer) return answer;
      await sleep(POLL);
    }
    await cancel();
    return { failure: `no answer within ${options.timeout} s` };
  } finally {
    fs.rmSync(directory, { recursive: true, force: true });
  }
}

// Return ANSWER, of Emacs or of this program, as the program prints it:
// text, model and name, or failure, a line, and none when no cheap
// model resolves.
function answerOf(answer) {
  if (typeof answer?.text === 'string') return answer;
  return { failure: line(answer?.failure) || 'no answer', ...(answer?.none ? { none: true } : {}) };
}

// Ask this host's cheap model PROMPT, as the program does, from a
// Node.js program that imports this file rather than run it: ARGV are
// the program's options, the answer the object --json prints.  A
// usage error rejects.
export async function ask(prompt, argv = []) {
  const options = parseArguments(argv);
  if (typeof prompt !== 'string' || !prompt.trim()) throw new Usage('No prompt');
  return answerOf(await request(prompt, options));
}

async function main() {
  let options;
  try {
    options = parseArguments(process.argv.slice(2));
  } catch (error) {
    if (!(error instanceof Usage)) throw error;
    process.stderr.write(`${error.message}\n`);
    return 2;
  }
  const prompt = fs.readFileSync(0, 'utf8');
  if (!prompt.trim()) {
    process.stderr.write(`No prompt on the standard input\n${USAGE}\n`);
    return 2;
  }
  let abort;
  const stop = async (signal) => {
    await abort?.();
    process.exit(signal === 'SIGINT' ? 130 : 143);
  };
  process.once('SIGINT', stop);
  process.once('SIGTERM', stop);
  const answer = answerOf(await request(prompt, options, (cancel) => { abort = cancel; }));
  const text = answer.text;
  if (options.json) {
    process.stdout.write(`${JSON.stringify(answer)}\n`);
  } else if (text !== undefined) {
    process.stdout.write(text.endsWith('\n') ? text : `${text}\n`);
  } else {
    process.stderr.write(`drover-cheap: ${answer.failure}\n`);
  }
  return text === undefined ? 1 : 0;
}

if (import.meta.main) process.exitCode = await main();
