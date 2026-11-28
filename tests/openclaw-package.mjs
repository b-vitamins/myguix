// Run with: node tests/openclaw-package.mjs OUTPUT
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import {createRequire} from "node:module";
import {spawnSync} from "node:child_process";
import {fileURLToPath, pathToFileURL} from "node:url";

const repository = path.dirname(path.dirname(fileURLToPath(import.meta.url)));
const fixtureParent = path.join(repository, ".temp", "openclaw-package-tests");
const output = process.argv[2] && fs.realpathSync(path.resolve(process.argv[2]));
if (!output) {
  console.error("Usage: node tests/openclaw-package.mjs OUTPUT");
  process.exit(2);
}
const directory = path.join(output, "lib/node_modules/openclaw");
const helper = name => path.join(repository, "myguix/packages/aux-files/openclaw", name);
const json = file => JSON.parse(fs.readFileSync(file, "utf8"));
const isolated = process.argv[3] === "--isolated" &&
  process.env.HOME === process.env.OPENCLAW_PACKAGE_TEST_HOME &&
  path.dirname(process.env.HOME || "") === fixtureParent;

if (!isolated) {
  const shebang = fs.readFileSync(path.join(directory, "openclaw.mjs"), "utf8").split("\n")[0];
  const node = shebang.match(/^#!(\/\S+)$/)?.[1];
  assert.ok(node, "The packaged launcher must identify an absolute Node executable");
  fs.accessSync(node, fs.constants.X_OK);
  fs.mkdirSync(fixtureParent, {recursive: true});
  const home = fs.mkdtempSync(path.join(fixtureParent, "fixture-"));
  const env = {HOME: home, OPENCLAW_PACKAGE_TEST_HOME: home, LANG: "C.UTF-8",
    PATH: path.dirname(node), TMPDIR: path.join(home, "tmp"),
    PROC_SAFE_NATIVE: "require", FS_SAFE_NATIVE_MODE: "require"};
  for (const kind of ["CACHE", "CONFIG", "DATA", "STATE", "RUNTIME"]) {
    env[`XDG_${kind}_${kind === "RUNTIME" ? "DIR" : "HOME"}`] = path.join(home, kind.toLowerCase());
  }
  for (const value of Object.entries(env)
    .filter(([key]) => key === "TMPDIR" || key.startsWith("XDG_")).map(([, value]) => value)) {
    fs.mkdirSync(value, {recursive: true, mode: 0o700});
  }
  console.log(`Package: ${output}\nPrivate fixture: ${home}\nNode: ${node}`);
  const result = spawnSync(node, [fileURLToPath(import.meta.url), output, "--isolated"],
    {env, cwd: home, stdio: "inherit", timeout: 120000});
  assert.ifError(result.error);
  process.exit(result.status ?? 1);
}

assert.equal(process.cwd(), process.env.HOME);
for (const name of ["LD_LIBRARY_PATH", "LD_PRELOAD", "GUIX_PACKAGE_PATH",
  "GUILE_LOAD_PATH", "GUILE_LOAD_COMPILED_PATH", "NODE_OPTIONS", "OPENAI_API_KEY"]) {
  assert.equal(process.env[name], undefined);
}
const {default: test} = await import("node:test");
const require = createRequire(path.join(directory, "package.json"));
const {resolve} = require("import-meta-resolve");
const resolveModule = name => resolve(name, pathToFileURL(path.join(directory, "package.json")).href);
const load = name => import(resolveModule(name));
const fixture = name => fs.mkdtempSync(path.join(process.env.HOME, `${name}-`));
function metadata(root, value) {
  fs.mkdirSync(root, {recursive: true});
  fs.writeFileSync(path.join(root, "package.json"), JSON.stringify(value));
}
function runHelper(name, args) {
  return spawnSync(process.execPath, [helper(name), ...args],
    {cwd: process.env.HOME, env: process.env, encoding: "utf8", timeout: 30000});
}
function successful(result) {
  assert.ifError(result.error);
  assert.equal(result.status, 0, result.stdout + result.stderr);
}

await test("packaged dependency links, lifecycle markers, and bundled hook assets", () => {
  const manifest = json(path.join(directory, "package.json"));
  assert.equal(manifest.name, "openclaw");
  for (const [name, specifier] of Object.entries(manifest.dependencies)) {
    assert.ok(specifier.startsWith("file:"), `${name} must be a packaged dependency`);
    const dependency = path.join(directory, "node_modules", name);
    assert.equal(fs.realpathSync(dependency), fs.realpathSync(fileURLToPath(specifier)));
    assert.equal(json(path.join(dependency, "package.json")).name, name);
  }
  assert.equal(fs.existsSync(path.join(directory, ".openclaw-lifecycle-pending")), false);
  assert.equal(fs.existsSync(path.join(directory, "dist/openclaw-install-guard")), false);
  assert.ok(fs.existsSync(path.join(directory, "dist/guix-home-shepherd.mjs")));
  const inventory = json(path.join(directory, "dist/postinstall-inventory.json"));
  for (const leaf of ["handler.js", "HOOK.md"]) {
    const asset = `dist/bundled/session-memory/${leaf}`;
    assert.ok(inventory.includes(asset));
    assert.ok(fs.readFileSync(path.join(directory, asset)).length > 0);
  }
});

await test("the package's npm CLI runs under the package's Node", () => {
  const npm = path.join(directory, "node_modules/npm");
  const result = spawnSync(process.execPath, [path.join(npm, "bin/npm-cli.js"), "--version"],
    {cwd: process.env.HOME, env: process.env, encoding: "utf8", timeout: 30000});
  successful(result);
  assert.equal(result.stdout.trim(), json(path.join(npm, "package.json")).version);
});

await test("installer retains native metadata and prefers pinned npm over Node's bundled npm", () => {
  const root = fixture("installer");
  const target = path.join(root, "target");
  const pinned = path.join(root, "pinned");
  const toolchain = path.join(root, "node-toolchain");
  metadata(target, {name: "fixture", dependencies: {npm: "2.0.0", "@scope/library": "1.0.0"},
    optionalDependencies: {"@scope/native": "3.0.0", absent: "1.0.0"},
    devDependencies: {unused: "1.0.0"}, peerDependencies: {unused: "1.0.0"},
    scripts: {postinstall: "exit 1"}});
  metadata(path.join(target, "node_modules/@scope/library"), {name: "obsolete-bundled-copy"});
  for (const [name, version] of [["npm", "2.0.0"], ["@scope/library", "1.0.0"], ["@scope/native", "3.0.0"]]) {
    metadata(path.join(pinned, "lib/node_modules", name), {name, version});
  }
  metadata(path.join(toolchain, "lib/node_modules/npm"), {name: "npm", version: "1.0.0"});
  fs.mkdirSync(path.join(toolchain, "bin"));
  fs.writeFileSync(path.join(toolchain, "bin/node"), "fixture");
  successful(runHelper("install-dependencies.mjs", [target, pinned, toolchain]));
  for (const name of ["npm", "@scope/library", "@scope/native"]) {
    assert.equal(fs.realpathSync(path.join(target, "node_modules", name)),
      path.join(pinned, "lib/node_modules", name));
  }
  const result = json(path.join(target, "package.json"));
  assert.deepEqual(result.optionalDependencies, {"@scope/native": "3.0.0"});
  assert.equal(result.scripts, undefined);
  assert.equal(result.devDependencies, undefined);
  assert.equal(result.peerDependencies, undefined);
  assert.equal(fs.existsSync(path.join(target, "node_modules/absent")), false);
});

await test("installer rejects an unprovided required dependency without consulting npm", () => {
  const target = fixture("missing-input");
  metadata(target, {name: "fixture", dependencies: {missing: "1.0.0"}});
  const result = runHelper("install-dependencies.mjs", [target]);
  assert.ifError(result.error);
  assert.notEqual(result.status, 0);
  assert.match(result.stderr, /Missing packaged dependency: missing/);
});

await test("lifecycle completion prunes only stale fixture assets and retires its marker", () => {
  const root = fixture("lifecycle");
  fs.mkdirSync(path.join(root, "scripts"));
  fs.mkdirSync(path.join(root, "dist"));
  const upstream = pathToFileURL(path.join(directory, "scripts/postinstall-bundled-plugins.mjs"));
  fs.writeFileSync(path.join(root, "scripts/postinstall-bundled-plugins.mjs"),
    `export {pruneInstalledPackageDist, completePackageLifecycle} from ${JSON.stringify(upstream.href)};\n`);
  fs.writeFileSync(path.join(root, "dist/postinstall-inventory.json"), '["dist/retained.js"]\n');
  fs.writeFileSync(path.join(root, "dist/retained.js"), "retained");
  fs.writeFileSync(path.join(root, "dist/stale.js"), "stale");
  fs.writeFileSync(path.join(root, ".openclaw-lifecycle-pending"), "pending\n");
  successful(runHelper("complete-package-lifecycle.mjs", [root]));
  assert.equal(fs.existsSync(path.join(root, ".openclaw-lifecycle-pending")), false);
  assert.equal(fs.existsSync(path.join(root, "dist/stale.js")), false);
  assert.equal(fs.readFileSync(path.join(root, "dist/retained.js"), "utf8"), "retained");
});

await test("host tool pinning preserves the portable container Git heredoc", async () => {
  const {pinHostTools} = await import(pathToFileURL(helper("patch-guix-host-tools.mjs")));
  const tools = {mkdir: path.join(process.env.HOME, "mkdir"), cat: path.join(process.env.HOME, "cat")};
  const portable = "command -p realpath portable\n";
  const result = pinHostTools(`command -p mkdir target\ncommand -p cat <<'AGENT_GIT_BODY'\n${portable}AGENT_GIT_BODY\n`, tools);
  assert.ok(result.startsWith(`${tools.mkdir} target\n${tools.cat} <<`));
  assert.ok(result.includes(`\n${portable}AGENT_GIT_BODY\n`));
  assert.throws(() => pinHostTools("command -p unknown", tools), /Unpinned/);
});

await test("fs-safe native mode guards writes, reads, and path traversal", async () => {
  const api = await load("@openclaw/fs-safe");
  api.configureFsSafeNative({mode: "require"});
  const status = await api.getFsSafeNativeStatus({probe: true});
  assert.equal(status.loaded, true, JSON.stringify(status));
  const root = await api.root(fixture("fs-safe"), {mkdir: true});
  await root.write("nested/native.txt", "native binding works\n");
  assert.equal(await root.readText("nested/native.txt"), "native binding works\n");
  await assert.rejects(root.write("../escape.txt", "blocked"));
});

await test("proc-safe loads its native addon and reads only this process's identity", async () => {
  const api = await load("@openclaw/proc-safe");
  const status = await api.getProcSafeNativeStatus({probe: true});
  assert.equal(status.loaded, true, JSON.stringify(status));
  const {readProcessIdentity} = await load("@openclaw/proc-safe/identity");
  assert.equal(readProcessIdentity(process.pid).pid, process.pid);
});

await test("JavaScript PostgreSQL pool works without libpq or a database connection", async () => {
  const {Pool} = require("pg");
  const pool = new Pool();
  assert.equal(pool.totalCount, 0);
  await pool.end();
});

await test("node-pty spawns the packaged Node in a PTY", async () => {
  const pty = require("@lydell/node-pty");
  await new Promise((resolve, reject) => {
    const child = pty.spawn(process.execPath, ["-e", 'process.stdout.write("native-pty-ok")'],
      {name: "xterm", cols: 80, rows: 24, cwd: process.env.HOME, env: process.env});
    let output = "";
    const timer = setTimeout(() => { child.kill(); reject(Error("PTY timeout")); }, 10000);
    child.onData(data => { output += data; });
    child.onExit(({exitCode}) => {
      clearTimeout(timer);
      try { assert.equal(exitCode, 0); assert.match(output, /native-pty-ok/); resolve(); }
      catch (error) { reject(error); }
    });
  });
});

await test("Pi TUI loads its source-built clipboard addon without accessing a display", () => {
  const clipboard = require(fileURLToPath(new URL(
    `../native/linux/prebuilds/linux-${process.arch}/linux-platform-x11.node`,
    resolveModule("@earendil-works/pi-tui"))));
  assert.equal(typeof clipboard.getText, "function");
  assert.equal(typeof clipboard.getImage, "function");
});

await test("resvg and canvas render PNGs through their native bindings", () => {
  const {Resvg} = require("@resvg/resvg-js");
  const png = new Resvg('<svg xmlns="http://www.w3.org/2000/svg" width="2" height="2"><rect width="2" height="2" fill="red"/></svg>').render().asPng();
  assert.equal(png.subarray(1, 4).toString(), "PNG");
  const {createCanvas} = createRequire(resolveModule("linkedom"))("canvas");
  const canvas = createCanvas(2, 2);
  canvas.getContext("2d").fillRect(0, 0, 2, 2);
  assert.equal(canvas.toBuffer("image/png").subarray(1, 4).toString(), "PNG");
});

await test("esbuild's native service transforms TypeScript", async () => {
  const esbuild = require("esbuild");
  try {
    const result = await esbuild.transform("const value: number = 42;", {loader: "ts"});
    assert.match(result.code, /42/);
  } finally { esbuild.stop(); }
});

await test("Tree-sitter WASM parses Bash using the shipped grammar", async () => {
  const {Parser, Language} = await load("web-tree-sitter");
  await Parser.init();
  const parser = new Parser();
  const language = await Language.load(path.join(directory, "dist/tree-sitter-bash.wasm"));
  let tree;
  try {
    parser.setLanguage(language);
    tree = parser.parse("if true; then echo native-wasm; fi");
    assert.equal(tree.rootNode.type, "program");
    assert.equal(tree.rootNode.hasError, false);
  } finally { tree?.delete(); parser.delete(); language.delete?.(); }
});

await test("sqlite-vec loads into the packaged Node SQLite", async () => {
  const {DatabaseSync} = await import("node:sqlite");
  const database = new DatabaseSync(":memory:", {allowExtension: true});
  try {
    require("sqlite-vec").load(database);
    const version = json(path.join(path.dirname(require.resolve("sqlite-vec")), "package.json")).version;
    assert.equal(database.prepare("select vec_version() as version").get().version, `v${version}`);
  } finally { database.close(); }
});

await test("Cua and both UniFFI N-API runtimes load without a display", async () => {
  const cua = await load("@trycua/cua-driver");
  assert.equal(typeof cua.CuaDriver, "function");
  const runtime = createRequire(resolveModule("@trycua/cua-driver"))("@ubjs/node");
  assert.equal(typeof runtime.UniffiNativeModule, "function");
});

await test("Photon and PDFium WASM load without external downloads", async () => {
  assert.equal(typeof require("@silvia-odwyer/photon-node").PhotonImage, "function");
  const engine = await (await load("clawpdf")).createEngine();
  await engine.destroy();
});

await test("bundled store hooks are readable while workspace/config/secret hardlinks remain rejected", async () => {
  const dist = path.join(directory, "dist");
  const source = fs.readdirSync(dist).filter(name => /^discovery-.*\.mjs$/.test(name))
    .find(name => fs.readFileSync(path.join(dist, name), "utf8").includes("//!src/hooks/discovery.ts"));
  assert.ok(source);
  const {t: loadHookEntriesFromDir} = await import(pathToFileURL(path.join(dist, source)));
  const warnings = [];
  const entries = loadHookEntriesFromDir({dir: path.join(dist, "bundled"), source: "openclaw-bundled"},
    message => warnings.push(message));
  const memory = entries.find(entry => entry.hook.name === "session-memory");
  assert.ok(memory?.hook.handlerPath, warnings.join("\n"));
  assert.equal(fs.realpathSync(memory.hook.handlerPath), path.join(dist, "bundled/session-memory/handler.js"));
  const advanced = await load("@openclaw/fs-safe/advanced");
  for (const name of ["workspace", "config", "secrets"]) {
    const root = fixture(name);
    const file = path.join(root, "file.txt");
    fs.writeFileSync(file, "private fixture");
    fs.linkSync(file, path.join(root, "alias.txt"));
    const result = advanced.openRootFileSync({absolutePath: file, rootPath: root,
      boundaryLabel: name, rejectSymlinks: false});
    if (result.ok) fs.closeSync(result.fd);
    assert.equal(result.ok, false, `${name} hardlink must remain forbidden`);
    assert.equal(result.error.code, "hardlink");
  }
  const hooks = fixture("workspace-hooks");
  fs.writeFileSync(path.join(hooks, "HOOK.md"), "---\nname: private-fixture\ndescription: fixture\n---\n");
  fs.writeFileSync(path.join(hooks, "handler.js"), "export default () => {};\n");
  fs.linkSync(path.join(hooks, "handler.js"), path.join(hooks, "alias.js"));
  const privateEntries = loadHookEntriesFromDir({dir: hooks, source: "openclaw-workspace", includeRoot: true});
  const privateHook = privateEntries.find(entry => entry.hook.name === "private-fixture");
  assert.ok(privateHook);
  assert.equal(privateHook.hook.handlerPath, undefined);
});

await test("the store-hook exception fails closed for writable or non-root-owned assets", async (context) => {
  const {isImmutableGuixBundledHookAsset} = await import(pathToFileURL(helper("patch-guix-hook-assets.mjs")));
  const root = path.join(directory, "dist/bundled/session-memory");
  const file = path.join(root, "handler.js");
  const moduleUrl = pathToFileURL(path.join(directory, "dist/discovery-fixture.mjs")).href;
  assert.equal(isImmutableGuixBundledHookAsset(file, root, moduleUrl), true);
  assert.equal(isImmutableGuixBundledHookAsset(file, process.env.HOME, moduleUrl), false);
  assert.equal(isImmutableGuixBundledHookAsset(file, root, import.meta.url), false);
  const original = fs.lstatSync;
  for (const [target, change] of [[file, {mode: original(file).mode | 0o020}],
    [file, {uid: 12345}], [root, {mode: original(root).mode | 0o020}], [root, {uid: 12345}]]) {
    context.mock.method(fs, "lstatSync", (filename, ...args) => {
      const stat = original(filename, ...args);
      return filename === target ? Object.assign(Object.create(Object.getPrototypeOf(stat)), stat, change) : stat;
    });
    try { assert.equal(isImmutableGuixBundledHookAsset(file, root, moduleUrl), false); }
    finally { context.mock.restoreAll(); }
  }
});
