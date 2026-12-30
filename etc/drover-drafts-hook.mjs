#!/usr/bin/env node
// drover's drafts hook for Claude Code.
//
// A session's agent writes a draft of a message with the tools
// drover-draft-create and drover-draft-update, or has Terraform plan
// with drover-plan-create, and writes nothing of its text after: drover
// shows the draft.  A terminal of Claude Code
// shows only what Claude Code prints, so this program, installed for
// the event PostToolUse of those tools, takes the draft out of the
// tool's response and returns it as the hook's systemMessage, which
// Claude Code shows the user and does not give the model, with how to
// edit, approve or send it in Emacs.
//
// Usage, in Claude Code's settings, for PostToolUse, with the matcher
// mcp__anvil-tools__drover-draft-create|mcp__anvil-tools__drover-draft-update|mcp__anvil-tools__drover-plan-create:
//
//   node /path/to/drover-drafts-hook.mjs
//
// It reads the hook's JSON on standard input.  It returns nothing for
// a call of a subagent, whose input holds agent_id, and for a response
// without a draft, as a refusal.
//
// It never fails the session: whatever goes wrong, it prints nothing
// and exits 0.  It needs Node.js alone.

import fs from 'node:fs';

// The tools whose response holds a draft, whatever their MCP server is named.
const TOOL = /(?:^|__|[._-])drover-(?:draft-(?:create|update)|plan-create)$/;

// Characters at most of the message: Claude Code shows it whole.
const LIMIT = 20000;

function readInput() {
  try {
    const input = JSON.parse(fs.readFileSync(0, 'utf8'));
    return input && typeof input === 'object' ? input : null;
  } catch {
    return null;
  }
}

// Return the answer of the tool held in VALUE, the object with a
// draft's number and text, or null.  Claude Code gives the response of
// an MCP tool as its content: text holding JSON, alone, in a list of
// content blocks or in an object.
export function findDraft(value, depth = 0) {
  if (depth > 6 || value === null || value === undefined) return null;
  if (typeof value === 'string') {
    const text = value.trim();
    if (!text.startsWith('{') && !text.startsWith('[')) return null;
    try {
      return findDraft(JSON.parse(text), depth + 1);
    } catch {
      return null;
    }
  }
  if (Array.isArray(value)) {
    for (const item of value) {
      const found = findDraft(item, depth + 1);
      if (found) return found;
    }
    return null;
  }
  if (typeof value === 'object') {
    if (Number.isInteger(value.number) && typeof value.text === 'string') return value;
    for (const item of Object.values(value)) {
      const found = findDraft(item, depth + 1);
      if (found) return found;
    }
  }
  return null;
}

// Return VALUE when it is an array, of its strings, else none.
function list(value) {
  return Array.isArray(value) ? value.filter((each) => typeof each === 'string') : [];
}

// Return where DRAFT goes, a line.
function where(draft) {
  const to = draft.to && typeof draft.to === 'object' ? draft.to : {};
  if (draft.kind === 'slack') return `Slack, ${to.link || to.channel || '?'}${to.thread_ts && !to.link ? ' (thread)' : ''}`;
  if (draft.kind === 'terraform') return `Terraform, ${to.host ? `${to.host}:` : ''}${to.directory || '?'}${list(to.arguments).map((each) => ` ${each}`).join('')}`;
  const parts = [];
  if (to.reply_to) parts.push('reply to all');
  if (to.to) parts.push(`to ${to.to}`);
  if (to.cc) parts.push(`cc ${to.cc}`);
  if (to.subject) parts.push(`“${to.subject}”`);
  return `email, ${parts.join(', ')}`;
}

// Return SIZE, in bytes, as the user reads it, as drover tells sizes.
function sizeText(size) {
  const units = ['B', 'KiB', 'MiB', 'GiB'];
  let value = Number(size) || 0;
  let unit = 0;
  while (value >= 1024 && unit < units.length - 1) {
    value /= 1024;
    unit++;
  }
  return unit === 0 ? `${value} B` : `${value < 10 ? value.toFixed(1).replace(/\.0$/, '') : Math.round(value)} ${units[unit]}`;
}

// Return the lines naming the files DRAFT carries.
function fileLines(draft) {
  const files = Array.isArray(draft.files) ? draft.files : [];
  return files
    .filter((file) => file && typeof file.name === 'string')
    .map((file) => `  + ${file.name} (${sizeText(file.size)})${typeof file.path === 'string' ? `, ${file.path}` : ''}`);
}

// Return the message showing DRAFT, a plan of Terraform.  Cut, it says
// so: the user approves a plan read whole.
function planMessage(draft) {
  const to = draft.to && typeof draft.to === 'object' ? draft.to : {};
  const variables = [...list(to.environment), ...list(to.secrets).map((each) => each.replace('=', ' from pass '))];
  const head = [
    `drover keeps plan #${draft.number} · ${where(draft)}:`,
    ...(variables.length > 0 ? [`With ${variables.join(', ')}`] : []),
    `In Emacs, * shows it in drover's side list: RET shows it whole, C-c C-c applies it, C-c C-a approves it, C-c C-k discards it; the phone shows it too; or begin a prompt with apply #${draft.number}.`,
    '',
  ].join('\n');
  const text = draft.text.split(/\r?\n/).map((line) => `  ${line}`).join('\n');
  const room = LIMIT - head.length;
  if (text.length <= room && draft.text_cut === undefined) return `${head}\n${text}`;
  return `${head}\nThis is not the whole plan: read it in Emacs or on the phone before you approve it.\n\n${text.slice(0, room - 100)}…`;
}

// Return the message showing DRAFT.
export function message(draft) {
  if (draft.kind === 'terraform') return planMessage(draft);
  const lines = [`drover keeps draft #${draft.number} · ${where(draft)}:`, ''];
  for (const line of draft.text.split(/\r?\n/)) lines.push(`  ${line}`);
  const files = fileLines(draft);
  if (files.length > 0) {
    lines.push('');
    lines.push(files.length === 1 ? 'With the file:' : `With ${files.length} files:`);
    lines.push(...files);
  }
  lines.push('');
  lines.push(
    `In Emacs, * shows it in drover's side list: RET edits it, C-c C-c sends it, C-c C-a approves it, C-c C-t changes where it goes${files.length > 0 ? ', C-c C-d removes a file' : ''}; the phone shows it too; or begin a prompt with send #${draft.number}.`,
  );
  const text = lines.join('\n');
  return text.length > LIMIT ? `${text.slice(0, LIMIT)}…` : text;
}

function main() {
  const input = readInput();
  if (!input) return;
  if (input.agent_id !== undefined && input.agent_id !== null && input.agent_id !== '') return;
  if (input.hook_event_name !== 'PostToolUse') return;
  if (typeof input.tool_name !== 'string' || !TOOL.test(input.tool_name)) return;
  const draft = findDraft(input.tool_response);
  if (!draft) return;
  process.stdout.write(`${JSON.stringify({ systemMessage: message(draft) })}\n`);
}

try {
  main();
} catch {
  // Never the session's failure.
}
process.exitCode = 0;
