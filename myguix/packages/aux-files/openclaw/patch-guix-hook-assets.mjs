import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import {createRequire} from 'node:module';
import {fileURLToPath as guixFileURLToPath, pathToFileURL} from 'node:url';

export function isImmutableGuixBundledHookAsset(filename, boundary, moduleUrl) {
  try {
    const dist = path.dirname(guixFileURLToPath(moduleUrl));
    const packageRoot = path.dirname(dist);
    const match = packageRoot.match(/^(\/gnu\/store\/[0-9abcdfghijklmnpqrsvwxyz]{32}-node-openclaw-[^/]+)\/lib\/node_modules\/openclaw$/);
    if (!match || path.basename(dist) !== 'dist') return false;
    const bundled = path.join(dist, 'bundled');
    const root = path.resolve(boundary);
    const file = path.resolve(filename);
    const relativeRoot = path.relative(bundled, root);
    if (relativeRoot === '..' || relativeRoot.startsWith(`..${path.sep}`) || path.isAbsolute(relativeRoot)) return false;
    if (path.dirname(file) !== root) return false;
    if (!['HOOK.md', 'handler.js', 'handler.ts', 'index.js', 'index.ts', 'package.json'].includes(path.basename(file))) return false;
    for (const directory of ['/gnu', '/gnu/store']) {
      const stat = fs.lstatSync(directory);
      if (!stat.isDirectory() || stat.uid !== 0 || (stat.mode & 0o002) !== 0) return false;
    }
    if (fs.realpathSync.native(file) !== file || fs.realpathSync.native(root) !== root) return false;
    // Validate every component beneath the store entry.  Neither user-owned
    // aliases nor writable roots can opt user files out of fs-safe's checks.
    let current = match[1];
    const components = path.relative(current, file).split(path.sep);
    for (let index = -1; index < components.length; index++) {
      if (index >= 0) current = path.join(current, components[index]);
      const stat = fs.lstatSync(current);
      if (stat.uid !== 0 || (stat.mode & 0o222) !== 0 || stat.isSymbolicLink()) return false;
      if (current === file ? !stat.isFile() : !stat.isDirectory()) return false;
    }
    return true;
  } catch {
    return false;
  }
}

if (process.argv[1] && pathToFileURL(path.resolve(process.argv[1])).href === import.meta.url) {
  const root = path.resolve(process.argv[2]);
  const require = createRequire(path.join(root, 'package.json'));
  const {parse} = require('acorn');
  const candidates = fs.readdirSync(path.join(root, 'dist'))
    .filter(name => /^discovery-.*\.mjs$/.test(name))
    .filter(name => fs.readFileSync(path.join(root, 'dist', name), 'utf8').includes('//!src/hooks/discovery.ts'));
  assert.equal(candidates.length, 1);
  const file = path.join(root, 'dist', candidates[0]);
  const source = fs.readFileSync(file, 'utf8');
  const ast = parse(source, {ecmaVersion: 'latest', sourceType: 'module'});
  function collect(node, predicate, result = []) {
    if (!node || typeof node !== 'object') return result;
    if (predicate(node)) result.push(node);
    for (const value of Object.values(node)) {
      if (Array.isArray(value)) value.forEach(child => collect(child, predicate, result));
      else if (value && typeof value === 'object') collect(value, predicate, result);
    }
    return result;
  }
  for (const name of ['fs', 'path']) {
    assert.ok(ast.body.some(node => node.type === 'ImportDeclaration' && node.source.value === `node:${name}` &&
      node.specifiers.some(specifier => specifier.type === 'ImportDefaultSpecifier' && specifier.local.name === name)));
  }
  const wrappers = collect(ast, node => node.type === 'FunctionDeclaration' && node.id?.name === 'withOpenedRootFileSync');
  assert.equal(wrappers.length, 1);
  const calls = collect(wrappers[0], node => node.type === 'CallExpression' && node.callee.name === 'openRootFileSync');
  assert.equal(calls.length, 1);
  const options = calls[0].arguments[0];
  assert.equal(options.type, 'ObjectExpression');
  assert.ok(!options.properties.some(property => property.key.name === 'rejectHardlinks'));
  const parameter = wrappers[0].params[0];
  assert.equal(parameter.type, 'Identifier');
  const position = options.properties.at(-1).end;
  const insertion = `,rejectHardlinks:!isImmutableGuixBundledHookAsset(${parameter.name}.absolutePath,${parameter.name}.rootPath,import.meta.url)`;
  const patched = `import {fileURLToPath as guixFileURLToPath} from "node:url";\n${isImmutableGuixBundledHookAsset.toString()}\n` +
    source.slice(0, position) + insertion + source.slice(position);
  parse(patched, {ecmaVersion: 'latest', sourceType: 'module'});
  fs.writeFileSync(file, patched);
  console.log(`Scoped immutable Guix bundled-hook hardlinks in ${candidates[0]}`);
}
