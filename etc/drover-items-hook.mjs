#!/usr/bin/env node
// drover's items hook for Claude Code.
//
// A session's agent gives drover its list of items with the tool
// drover-session-items-set, and writes nothing after it: drover shows
// the list.  A terminal of Claude Code shows only what Claude Code
// prints, so this program, installed for the event PostToolUse of that
// tool, takes the table drover rendered out of the tool's response and
// returns it as the hook's systemMessage, which Claude Code shows the
// user and does not give the model.
//
// Usage, in Claude Code's settings, for PostToolUse, with the matcher
// mcp__anvil-tools__drover-session-items-set (the tool as the MCP
// server's name in the settings names it):
//
//   node /path/to/drover-items-hook.mjs
//
// It reads the hook's JSON on standard input.  The response's table is
// Markdown, which a terminal does not render in such a message: it is
// laid out as plain text, its columns aligned.  It returns nothing for
// a call whose answer tells not to show the list (show false: the call
// updated some items of a longer list outside a turn of a command that
// lists them, such as /threads, or gave another session's), for a call
// of a subagent, whose input holds agent_id, and for a response without
// a table, as a refusal.
//
// It never fails the session: whatever goes wrong, it prints nothing
// and exits 0.  It needs Node.js alone.

import fs from 'node:fs';

// The tool whose response holds the list, whatever its MCP server is named.
const TOOL = /(?:^|__|[._-])drover-session-items-set$/;

// Characters at most of the message: Claude Code shows it whole.
const LIMIT = 20000;

// Columns at most a column other than the last is padded to: a longer
// cell overflows its column alone, rather than widen every row.
const PAD = 48;

function readInput() {
  try {
    const input = JSON.parse(fs.readFileSync(0, 'utf8'));
    return input && typeof input === 'object' ? input : null;
  } catch {
    return null;
  }
}

// Return the answer of the tool held in VALUE, the object whose table
// is a Markdown table, or null.  Claude Code gives the response of an
// MCP tool as the tool's content: text holding JSON, alone, in a list
// of content blocks or in an object, as its versions did.
function findAnswer(value, depth = 0) {
  if (depth > 6 || value === null || value === undefined) return null;
  if (typeof value === 'string') {
    const text = value.trim();
    if (!(text.startsWith('{') || text.startsWith('['))) return null;
    try {
      return findAnswer(JSON.parse(text), depth + 1);
    } catch {
      return null;
    }
  }
  if (Array.isArray(value)) {
    for (const item of value) {
      const found = findAnswer(item, depth + 1);
      if (found) return found;
    }
    return null;
  }
  if (typeof value === 'object') {
    if (typeof value.table === 'string' && value.table.trimStart().startsWith('|')) return value;
    for (const item of Object.values(value)) {
      const found = findAnswer(item, depth + 1);
      if (found) return found;
    }
  }
  return null;
}

// Return the cells of LINE, a row of a Markdown table, or null for a
// line that is none.  A bar written \| is a cell's own.
function cells(line) {
  const text = line.trim();
  if (!text.startsWith('|')) return null;
  const parts = [];
  let cell = '';
  for (let index = 1; index < text.length; index += 1) {
    const char = text[index];
    if (char === '\\' && text[index + 1] === '|') {
      cell += '|';
      index += 1;
    } else if (char === '|') {
      parts.push(cell.trim());
      cell = '';
    } else {
      cell += char;
    }
  }
  if (cell.trim() !== '') parts.push(cell.trim());
  return parts;
}

// Return how many columns TEXT takes in a terminal: two for a wide
// character of East Asian scripts, none for a combining mark.
function width(text) {
  let columns = 0;
  for (const char of text) {
    const code = char.codePointAt(0);
    if (
      (code >= 0x0300 && code <= 0x036f) ||
      (code >= 0x200b && code <= 0x200f) ||
      (code >= 0xfe00 && code <= 0xfe0f)
    ) {
      continue;
    }
    const wide =
      (code >= 0x1100 && code <= 0x115f) ||
      (code >= 0x2e80 && code <= 0xa4cf) ||
      (code >= 0xac00 && code <= 0xd7a3) ||
      (code >= 0xf900 && code <= 0xfaff) ||
      (code >= 0xfe30 && code <= 0xfe4f) ||
      (code >= 0xff00 && code <= 0xff60) ||
      (code >= 0xffe0 && code <= 0xffe6) ||
      (code >= 0x1f300 && code <= 0x1faff) ||
      (code >= 0x20000 && code <= 0x3fffd);
    columns += wide ? 2 : 1;
  }
  return columns;
}

// Return TEXT with each Org link in it, [[TARGET][DESCRIPTION]], as its
// description, or its target without one.
function descriptions(text) {
    return text.replace(/\[\[([^\]]+)\](?:\[([^\]]*)\])?\]/g, (_, target, description) => description || target);
}

// Return TABLE, a Markdown table, as lines of plain text, its columns
// aligned: its header, a rule, then its rows.  Null when TABLE is no
// table.  The status of an item another session took ends with an icon
// linking to that session, which the Next column names as a link too: a
// terminal follows no link, and the status shows its icon alone, so
// that its column stays narrow.
function layOut(table) {
  const rows = [];
  for (const line of table.split(/\r?\n/)) {
    const row = cells(line);
    if (!row) continue;
    // The delimiter row says nothing.
    if (row.length > 0 && row.every((cell) => /^:?-+:?$/.test(cell))) continue;
    rows.push(row);
  }
  if (rows.length < 2) return null;
    const status = rows[0].indexOf('Status');
    if (status >= 0) {
        for (const row of rows.slice(1)) {
            if (row[status] !== undefined) row[status] = descriptions(row[status]);
        }
    }
  const count = Math.max(...rows.map((row) => row.length));
  const widths = [];
  for (let column = 0; column < count; column += 1) {
    widths.push(Math.min(PAD, Math.max(...rows.map((row) => width(row[column] || '')))));
  }
  const lines = rows.map((row) => {
    let line = '';
    for (let column = 0; column < count; column += 1) {
      const cell = row[column] || '';
      const last = column === count - 1;
      line += last ? cell : cell + ' '.repeat(Math.max(0, widths[column] - width(cell)) + 2);
    }
    return line.trimEnd();
  });
  // The last column is as wide as its header: its cells are not padded.
  const rule = widths
    .map((columns, column) => '-'.repeat(Math.max(1, column === count - 1 ? width(rows[0][column] || '') : columns)))
    .join('  ');
  return [lines[0], rule, ...lines.slice(1)];
}

function main() {
  const input = readInput();
  if (!input) return;
  // A subagent's call: its list is not this conversation's to show.
  if (input.agent_id !== undefined && input.agent_id !== null && input.agent_id !== '') return;
  if (input.hook_event_name !== 'PostToolUse') return;
  if (typeof input.tool_name !== 'string' || !TOOL.test(input.tool_name)) return;
  const answer = findAnswer(input.tool_response);
  if (!answer) return;
  // Drover tells whether the list shows: not after a call that updated
    // some items of a longer list, unless in a turn of /threads.  An
    // answer that tells nothing shows.
  if (answer.show === false) return;
  const lines = layOut(answer.table);
  if (!lines) return;
  const title = typeof answer.title === 'string' && answer.title.trim() !== '' ? answer.title.trim() : null;
  const items = Number.isInteger(answer.count) ? answer.count : lines.length - 2;
  const heading = `drover keeps ${items} item${items === 1 ? '' : 's'}${title ? ` for ${title.slice(0, 160)}` : ''}:`;
  const kept = [heading, ''];
  let size = heading.length + 1;
  let left = 0;
  for (const line of lines) {
    if (left > 0 || size + line.length + 1 > LIMIT) {
      left += 1;
    } else {
      kept.push(line);
      size += line.length + 1;
    }
  }
  if (left > 0) kept.push(`… ${left} more line${left === 1 ? '' : 's'}, left out of this message`);
  process.stdout.write(`${JSON.stringify({ systemMessage: kept.join('\n') })}\n`);
}

try {
  main();
} catch {
  // Never the session's failure.
}
process.exitCode = 0;
