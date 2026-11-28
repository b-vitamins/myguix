import assert from 'node:assert/strict';
import { existsSync, readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

const packageRoot = resolve(process.argv[2]);
const inventory = JSON.parse(readFileSync(join(packageRoot, 'dist/postinstall-inventory.json')));
assert.ok(Array.isArray(inventory) && inventory.every(entry => typeof entry === 'string'));
const lifecycle = await import(pathToFileURL(join(packageRoot, 'scripts/postinstall-bundled-plugins.mjs')));
// Guix supplies fs-safe's pinned native addon; the npm download repair is not used.
lifecycle.pruneInstalledPackageDist({ packageRoot });
assert.equal(lifecycle.completePackageLifecycle({ packageRoot }), true);
assert.equal(existsSync(join(packageRoot, '.openclaw-lifecycle-pending')), false);
assert.equal(existsSync(join(packageRoot, 'dist/openclaw-install-guard')), false);
console.log('Completed package lifecycle before injecting the Guix backend');
