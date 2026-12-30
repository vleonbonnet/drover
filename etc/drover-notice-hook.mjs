#!/usr/bin/env node
// drover's notice hook for Claude Code.
//
// Drover writes the notices pending for a conversation of Claude Code
// to DIRECTORY/SESSION_ID.json (see drover-claude-code.el).  This
// program, installed for the events UserPromptSubmit and PostToolBatch,
// takes that file away and returns its notices as additional context:
// with the prompt the user sends, or between two steps of a turn.
//
// Usage, in Claude Code's settings, for both events:
//
//   node /path/to/drover-notice-hook.mjs DIRECTORY
//
// DIRECTORY is drover's, as `drover-claude-code-notices-directory'
// tells it; the environment variable DROVER_NOTICES_DIRECTORY names it
// otherwise.  It reads the hook's JSON on standard input.  A call for
// a subagent, whose input holds agent_id, returns nothing: the notice
// is the conversation's.
//
// On UserPromptSubmit, a prompt whose first line may approve drafts of
// messages or plans of Terraform (send #3, post #3 and #4, send, go
// ahead, send #3, and tell me once it went, apply #3) is written down,
// with its time, as a line of DIRECTORY/prompts/SESSION_ID.jsonl:
// drover, which never sees what is typed in a terminal, reads it before
// acting on a draft, and decides what it approves (see
// drover-drafts.el).
//
// It never fails the session: whatever goes wrong, it prints nothing
// and exits 0.  It needs Node.js alone.

import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';

// The events whose output Claude Code adds to what the model reads.
const EVENTS = new Set(['UserPromptSubmit', 'PostToolBatch']);

// Characters at most of one additional context.
const LIMIT = 10000;

// What the identifier of a conversation looks like: it names a file.
const SESSION = /^[A-Za-z0-9][A-Za-z0-9_-]{0,127}$/;

// Return NAME as PLATFORM names a directory, this platform by default.
// On Windows, a path of MSYS2 or Cygwin, /c/Users/… or
// /cygdrive/c/Users/…, is the drive's, as C:\Users\…, and a native one
// stays; a leading ~ is the user's home.
function nativeDirectory(name, platform = process.platform) {
  if (typeof name !== 'string' || name === '') return null;
  let directory = name;
  if (directory === '~' || directory.startsWith('~/') || directory.startsWith('~\\')) {
    directory = os.homedir() + directory.slice(1);
  }
  if (platform === 'win32') {
    const drive = /^\/(?:cygdrive\/)?([A-Za-z])(?:\/(.*))?$/.exec(directory);
    if (drive) directory = `${drive[1].toUpperCase()}:\\${(drive[2] || '').replaceAll('/', '\\')}`;
  }
  return directory;
}

// What begins the first line of a prompt that may approve drafts, as
// `drover-drafts--approval-regexp' begins: drover reads the rest.
const APPROVAL = /^[ \t]*(?:send|post|apply|go[ \t]+ahead)(?![A-Za-z])/i;

// Write PROMPT down for drover when its first line may approve drafts.
function noteApproval(directory, session, prompt) {
  if (typeof prompt !== 'string') return;
  const line = prompt.split(/\r?\n/)[0];
  if (!APPROVAL.test(line)) return;
  try {
    const prompts = path.join(directory, 'prompts');
    fs.mkdirSync(prompts, { recursive: true });
    const entry = JSON.stringify({ prompt: line, at: Date.now() / 1000 });
    fs.appendFileSync(path.join(prompts, `${session}.jsonl`), `${entry}\n`);
  } catch {
    // Drover then sees no approval: the agent asks again.
  }
}

function readInput() {
  try {
    const input = JSON.parse(fs.readFileSync(0, 'utf8'));
    return input && typeof input === 'object' ? input : null;
  } catch {
    return null;
  }
}

// Return the texts of the notices FILE holds, taking FILE away first,
// so that no other call returns them; null when there is no file,
// another call took it, or it does not read, which sets it aside as
// FILE.bad for drover to find.
function takeNotices(file) {
  const taken = `${file}.${process.pid}.${Date.now().toString(36)}.taken`;
  try {
    fs.renameSync(file, taken);
  } catch {
    return null;
  }
  let texts;
  try {
    const data = JSON.parse(fs.readFileSync(taken, 'utf8'));
    if (!data || !Array.isArray(data.notices)) throw new Error('no notices');
    texts = data.notices
      .map((notice) => (notice && typeof notice.text === 'string' ? notice.text.trim() : ''))
      .filter((text) => text !== '');
  } catch {
    try {
      fs.renameSync(taken, `${file}.bad`);
    } catch {
      // Nothing more to do: drover sweeps what stays.
    }
    return null;
  }
  try {
    fs.unlinkSync(taken);
  } catch {
    // Drover sweeps it.
  }
  return texts;
}

function main() {
  const input = readInput();
  if (!input) return;
  // A subagent's hook: the notice is its parent's.
  if (input.agent_id !== undefined && input.agent_id !== null && input.agent_id !== '') return;
  const event = input.hook_event_name;
  if (!EVENTS.has(event)) return;
  const session = input.session_id;
  if (typeof session !== 'string' || !SESSION.test(session)) return;
  const directory = nativeDirectory(process.argv[2] || process.env.DROVER_NOTICES_DIRECTORY);
  if (!directory) return;
  if (event === 'UserPromptSubmit') noteApproval(directory, session, input.prompt);
  const texts = takeNotices(path.join(directory, `${session}.json`));
  if (!texts || texts.length === 0) return;
  const text = texts.join('\n\n').slice(0, LIMIT);
  process.stdout.write(
    `${JSON.stringify({ hookSpecificOutput: { hookEventName: event, additionalContext: text } })}\n`,
  );
}

try {
  if (process.argv[2] === '--native-directory') {
    // For the tests: how PLATFORM names the directory NAME.
    process.stdout.write(`${nativeDirectory(process.argv[3], process.argv[4])}\n`);
  } else {
    main();
  }
} catch {
  // Never the session's failure.
}
process.exitCode = 0;
