import assert from 'node:assert/strict';
import { readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { basename, join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

export function pinHostTools(script, tools) {
  let embedded = false;
  return script.split('\n').map(line => {
    if (line === 'AGENT_GIT_BODY') {
      embedded = false;
      return line;
    }
    if (embedded) return line;
    const result = line.replace(/\bcommand -p ([a-z][a-z0-9-]*)\b/g, (_, name) => {
      if (!tools[name]) throw Error(`Unpinned host Git installer tool: ${name}`);
      return tools[name];
    });
    if (line.includes("<<'AGENT_GIT_BODY'")) embedded = true;
    return result;
  }).join('\n');
}

if (process.argv[1] && pathToFileURL(resolve(process.argv[1])).href === import.meta.url) {
  const [directory, shell, coreutils, sed] = process.argv.slice(2);
  const root = resolve(directory);
  const require = createRequire(join(root, 'package.json'));
  const { parse } = require('acorn');
  const candidates = readdirSync(join(root, 'dist'))
    .filter(name => /^openclaw-cli-shim-.*\.mjs$/.test(name));
  assert.equal(candidates.length, 1);
  const file = join(root, 'dist', candidates[0]);
  const source = readFileSync(file, 'utf8');
  assert.ok(source.includes('//!src/infra/openclaw-cli-shim.ts'));
  const ast = parse(source, { ecmaVersion: 'latest', sourceType: 'module' });
  const matches = [];
  function visit(node) {
    if (!node || typeof node !== 'object') return;
    if (node.type === 'CallExpression' && node.callee.name === 'runExec') {
      const value = node.arguments[0];
      const command = value?.type === 'TemplateLiteral' && value.expressions.length === 0
        ? value.quasis[0].value.cooked : value?.value;
      if (command === '/bin/sh') matches.push(node);
    }
    for (const value of Object.values(node)) {
      if (Array.isArray(value)) value.forEach(visit);
      else if (value && typeof value === 'object') visit(value);
    }
  }
  visit(ast);
  assert.equal(matches.length, 1);
  const call = matches[0];
  const args = call.arguments[1];
  assert.equal(args.type, 'ArrayExpression');
  const command = args.elements[1];
  assert.equal(command.type, 'CallExpression');
  assert.equal(command.callee.name, 'buildAgentGitShimInstallCommand');
  const tools = Object.fromEntries(
    ['realpath', 'od', 'mkdir', 'mktemp', 'rm', 'tail', 'cat', 'chmod', 'mv']
      .map(name => [name, join(coreutils, name)]));
  tools.sed = sed;
  let patched = source;
  const edits = [
    { start: call.arguments[0].start, end: call.arguments[0].end, text: JSON.stringify(shell) },
    { start: command.start, end: command.end,
      text: `pinHostTools(${source.slice(command.start, command.end)}, guixHostToolPaths)` },
  ];
  for (const edit of edits.sort((a, b) => b.start - a.start)) {
    patched = patched.slice(0, edit.start) + edit.text + patched.slice(edit.end);
  }
  // The shared generator remains portable for container and remote consumers.
  patched = `const guixHostToolPaths = ${JSON.stringify(tools)};\n${pinHostTools.toString()}\n${patched}`;
  parse(patched, { ecmaVersion: 'latest', sourceType: 'module' });
  writeFileSync(file, patched);
  console.log(`Pinned host Git installer shell and utilities in ${basename(file)}`);
}
