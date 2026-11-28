import { existsSync, mkdirSync, readFileSync, readdirSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';

const [directory, ...inputs] = process.argv.slice(2);
const index = new Map();
for (const input of inputs) {
  // Node's bundled npm is a build tool, not OpenClaw's pinned npm dependency.
  if (existsSync(join(input, 'bin/node'))) continue;
  const modules = join(input, 'lib/node_modules');
  if (!existsSync(modules)) continue;
  for (const entry of readdirSync(modules)) {
    const paths = entry.startsWith('@')
      ? readdirSync(join(modules, entry)).map(child => join(modules, entry, child))
      : [join(modules, entry)];
    for (const path of paths) {
      const metadata = join(path, 'package.json');
      if (existsSync(metadata)) index.set(JSON.parse(readFileSync(metadata)).name, path);
    }
  }
}
const file = join(directory, 'package.json');
const metadata = JSON.parse(readFileSync(file));
const dependencies = { ...metadata.dependencies };
for (const name of Object.keys(metadata.optionalDependencies || {})) {
  if (index.has(name)) dependencies[name] = metadata.optionalDependencies[name];
}
for (const name of Object.keys(dependencies)) {
  const target = index.get(name);
  if (!target) throw Error(`Missing packaged dependency: ${name}`);
  const link = join(directory, 'node_modules', name);
  mkdirSync(dirname(link), { recursive: true });
  rmSync(link, { force: true, recursive: true });
  symlinkSync(target, link);
  dependencies[name] = `file:${target}`;
}
metadata.dependencies = dependencies;
delete metadata.devDependencies;
delete metadata.peerDependencies;
metadata.optionalDependencies = Object.fromEntries(
  Object.entries(metadata.optionalDependencies || {}).filter(([name]) => index.has(name)));
delete metadata.scripts;
writeFileSync(file, `${JSON.stringify(metadata, null, 2)}\n`);
console.log(`Linked ${Object.keys(dependencies).length} dependencies for ${metadata.name}`);
