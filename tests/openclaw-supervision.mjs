// SPDX-License-Identifier: GPL-3.0-or-later
// Run with: node tests/openclaw-supervision.mjs PRISTINE_SOURCE
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import vm from "node:vm";
import {createRequire} from "node:module";
import {spawnSync} from "node:child_process";
import {fileURLToPath} from "node:url";

const repository = path.dirname(path.dirname(fileURLToPath(import.meta.url)));
const parent = path.join(repository, ".temp/openclaw-supervision-tests");
const source = process.argv[2] && fs.realpathSync(process.argv[2]);
if (!source) throw new Error("Usage: node tests/openclaw-supervision.mjs PRISTINE_SOURCE");
const isolated = process.argv[3] === "--isolated" && process.env.HOME
  && process.env.HOME === process.env.OPENCLAW_SUPERVISION_TEST_HOME
  && path.dirname(process.env.HOME) === parent;
if (!isolated) {
  fs.mkdirSync(parent, {recursive: true});
  const home = fs.mkdtempSync(path.join(parent, "fixture-"));
  const env = {HOME: home, OPENCLAW_SUPERVISION_TEST_HOME: home,
    PATH: path.dirname(process.execPath), LANG: "C.UTF-8", TMPDIR: path.join(home, "tmp")};
  for (const kind of ["CONFIG", "CACHE", "DATA", "STATE", "RUNTIME"]) {
    env[`XDG_${kind}_${kind === "RUNTIME" ? "DIR" : "HOME"}`] = path.join(home, kind.toLowerCase());
  }
  for (const [key, value] of Object.entries(env)) {
    if (key === "TMPDIR" || key.startsWith("XDG_")) fs.mkdirSync(value, {mode: 0o700});
  }
  console.log(`Pristine source: ${source}\nPrivate fixture: ${home}`);
  const result = spawnSync(process.execPath, [fileURLToPath(import.meta.url), source, "--isolated"],
    {env, cwd: home, stdio: "inherit", timeout: 120000});
  assert.ifError(result.error);
  process.exit(result.status ?? 1);
}
assert.equal(process.cwd(), process.env.HOME);
for (const key of ["LD_LIBRARY_PATH", "LD_PRELOAD", "GUIX_PACKAGE_PATH", "GUILE_LOAD_PATH",
  "GUILE_LOAD_COMPILED_PATH", "NODE_OPTIONS", "OPENAI_API_KEY"]) assert.equal(process.env[key], undefined);
const {default: test} = await import("node:test");
const helpers = path.join(repository, "myguix/packages/aux-files/openclaw");
const {guixHomeShepherdIdentity, useGuixHomeShepherd} = await import(path.join(helpers, "shepherd-service.mjs"));
const require = createRequire(path.join(source, "package.json"));
const {parse} = require("acorn");
const parseModule = text => parse(text, {ecmaVersion: "latest", sourceType: "module"});
const error = "Gateway owner lease supervisor could not be verified";
const select = /function (?:resolveGatewayService|detectRespawnSupervisor|createServiceRestartIntent)\(|Gateway owner lease supervisor could not be verified|\/run\/current-system\/sw\/bin/;
const corpus = new Map();
function scan(directory) {
  for (const entry of fs.readdirSync(directory, {withFileTypes: true})) {
    const file = path.join(directory, entry.name);
    if (entry.isDirectory()) scan(file);
    else if (entry.isFile() && /\.(m?js)$/.test(file)) {
      const text = fs.readFileSync(file, "utf8");
      if (select.test(text)) corpus.set(path.relative(source, file), text);
    }
  }
}
scan(path.join(source, "dist"));
assert.equal(corpus.size, 23, "The pinned upstream integration corpus must remain exact");
assert.ok([...corpus.values()].every(text => !text.includes("__guixHomeShepherd")), "Use pristine source");
const supervisorFile = [...corpus.keys()].find(file => corpus.get(file).includes("function detectRespawnSupervisor("));
const restartFile = [...corpus.keys()].find(file => corpus.get(file).includes("function createServiceRestartIntent("));
const decoderFiles = [...corpus.keys()].filter(file => corpus.get(file).includes(error));
assert.equal(decoderFiles.length, 12);

function fixture() {
  const root = fs.mkdtempSync(path.join(process.env.HOME, "source-"));
  fs.writeFileSync(path.join(root, "package.json"), '{"type":"module"}');
  fs.symlinkSync(path.join(source, "node_modules"), path.join(root, "node_modules"));
  for (const [name, text] of corpus) {
    const file = path.join(root, name);
    fs.mkdirSync(path.dirname(file), {recursive: true});
    fs.writeFileSync(file, text);
  }
  return root;
}
function patch(root, backend = path.join(helpers, "shepherd-service.mjs")) {
  return spawnSync(process.execPath, [path.join(helpers, "patch-guix-runtime.mjs"), root, backend],
    {env: process.env, cwd: process.env.HOME, encoding: "utf8", timeout: 30000});
}
function successful(result) {
  assert.ifError(result.error);
  assert.equal(result.status, 0, result.stdout + result.stderr);
}
function declarations(text) {
  return parseModule(text).body.filter(node => node.type !== "ImportDeclaration"
    && !node.type.startsWith("Export")).map(node => text.slice(node.start, node.end)).join("\n");
}
function functionText(text, name) {
  const node = parseModule(text).body.find(node => node.type === "FunctionDeclaration" && node.id.name === name);
  assert.ok(node, name);
  return text.slice(node.start, node.end);
}
const environment = {OPENCLAW_GATEWAY_SERVICE_MANAGER: "guix-home-shepherd",
  OPENCLAW_GATEWAY_SHEPHERD_SERVICE: " private-gateway ",
  OPENCLAW_SERVICE_MARKER: "openclaw", OPENCLAW_SERVICE_KIND: "gateway"};
let patched;
await test("the actual upstream corpus patches exactly, preserving backend and native branches", () => {
  patched = fixture();
  const result = patch(patched);
  successful(result);
  assert.match(result.stdout, /"leaseDecoders":12,"restartIdentities":1/);
  assert.equal(fs.readFileSync(path.join(patched, "dist/guix-home-shepherd.mjs"), "utf8"),
    fs.readFileSync(path.join(helpers, "shepherd-service.mjs"), "utf8"));
  for (const name of [supervisorFile, restartFile]) {
    const original = corpus.get(name);
    const modified = fs.readFileSync(path.join(patched, name), "utf8");
    if (name === restartFile) {
      const start = original.indexOf("process.platform===`linux`?{kind:`systemd`");
      const end = original.indexOf(";o=await", start);
      assert.ok(start >= 0 && end > start);
      assert.ok(modified.includes(original.slice(start, end)), "Native restart target remains unchanged");
    }
  }
});

function supervision(env, platform = "linux") {
  const text = fs.readFileSync(path.join(patched, supervisorFile), "utf8");
  const context = {process: {env, platform}, __guixShepherdIdentity: guixHomeShepherdIdentity,
    __guixHomeShepherd: useGuixHomeShepherd,
    isGatewayExternallySupervised: env => env.OPENCLAW_SUPERVISOR_MODE === "external",
    isCurrentGatewayLaunchdJob: () => false};
  return vm.runInNewContext(declarations(text)
    + ";({detectRespawnSupervisor,detectGatewayRespawnSupervisorIdentity})", context);
}
await test("only a fully marked Guix gateway registers its exact supervised identity", () => {
  const result = supervision(environment);
  assert.equal(result.detectRespawnSupervisor(environment), "shepherd");
  assert.deepEqual({...result.detectGatewayRespawnSupervisorIdentity()}, {kind: "shepherd", name: "private-gateway"});
  for (const [key, invalid] of Object.entries({OPENCLAW_GATEWAY_SERVICE_MANAGER: "unsupported",
    OPENCLAW_GATEWAY_SHEPHERD_SERVICE: " ", OPENCLAW_SERVICE_MARKER: "other", OPENCLAW_SERVICE_KIND: "agent"})) {
    const env = {...environment, [key]: invalid};
    assert.notEqual(supervision(env).detectGatewayRespawnSupervisorIdentity()?.kind, "shepherd", key);
  }
});
await test("foreground selection and incomplete Guix markers cannot become systemd ownership", () => {
  for (const key of ["OPENCLAW_GATEWAY_SHEPHERD_SERVICE", "OPENCLAW_SERVICE_MARKER", "OPENCLAW_SERVICE_KIND"]) {
    const env = {...environment};
    delete env[key];
    assert.equal(supervision(env).detectGatewayRespawnSupervisorIdentity(), null, key);
  }
  const env = {OPENCLAW_GATEWAY_SERVICE_MANAGER: "guix-home-shepherd",
    OPENCLAW_GATEWAY_SHEPHERD_SERVICE: "private-gateway"};
  assert.equal(supervision(env).detectGatewayRespawnSupervisorIdentity(), null);
});
await test("external precedence and native supervisor detection stay intact", () => {
  const external = {...environment, OPENCLAW_SUPERVISOR_MODE: "external"};
  assert.equal(supervision(external).detectGatewayRespawnSupervisorIdentity().kind, "external");
  for (const [platform, env, kind, name] of [
    ["linux", {OPENCLAW_SYSTEMD_UNIT: "native.service"}, "systemd", "native.service"],
    ["darwin", {OPENCLAW_LAUNCHD_LABEL: "native.launchd"}, "launchd", "native.launchd"],
    ["win32", {OPENCLAW_WINDOWS_TASK_NAME: "Native Task"}, "schtasks", "Native Task"]]) {
    assert.deepEqual({...supervision(env, platform).detectGatewayRespawnSupervisorIdentity()}, {kind, name});
  }
});

await test("all twelve actual decoder variants accept Shepherd without weakening validation", () => {
  for (const file of decoderFiles) {
    const text = fs.readFileSync(path.join(patched, file), "utf8");
    const fn = functionText(text, "parseSupervisor");
    const record = /!([\w$]+)\(/.exec(fn)[1];
    const decode = vm.runInNewContext(`(${fn})`, {[record]: value =>
      value !== null && typeof value === "object" && !Array.isArray(value)});
    for (const kind of ["shepherd", "launchd", "systemd", "schtasks", "external"]) {
      assert.deepEqual({...decode({kind, name: "private-gateway"})}, {kind, name: "private-gateway"}, file);
    }
    assert.equal(decode(null), null);
    for (const value of [{kind: "unknown", name: "gateway"}, {kind: "shepherd", name: " "},
      {kind: "shepherd", name: 7}, {kind: "shepherd"}, [], "shepherd", undefined]) {
      assert.throws(() => decode(value), /supervisor could not be verified/, file);
    }
  }
});

function restart(command, options = {}) {
  const text = fs.readFileSync(path.join(patched, restartFile), "utf8");
  const calls = {effective: [], current: 0, legacy: 0, write: [], clear: 0, identities: []};
  const service = {readRuntime: async () => ({status: "running", pid: 42,
    systemd: {unit: "native.service"}}), readCommand: async (_env, options) => {
    calls.effective.push(options.requireEffective);
    return command;
  }};
  const context = {process: {env: {...environment, OPENCLAW_GATEWAY_SHEPHERD_SERVICE: "untrusted-caller"},
    platform: options.platform || "linux"}, __guixShepherdIdentity: env => {
    calls.identities.push(env);
    return guixHomeShepherdIdentity(env === undefined ? context.process.env : env);
  },
  assertGatewayServiceUpdateCurrent: () => {
    if (++calls.current === options.failCustodyAt) throw new Error("State custody changed");
  },
  mergeGatewayServiceEnv: (_caller, command) => command.environment,
  resolveSystemdServiceName: () => "fallback.service", resolveLaunchAgentLabel: () => "native.launchd",
  GatewayRestartPreparationError: class extends Error {},
  prepareGatewayRestartIntentLegacyProcess: async () => { calls.legacy++; },
  writeGatewayServiceRestartIntentSync: value => {
    if (options.refuseOwner) throw new Error("serving-owner");
    calls.write.push(value);
    return true;
  },
  writeGatewayRestartIntentSync: () => { throw new Error("Unsafe unmanaged fallback"); },
  clearGatewayRestartIntentSync: () => { calls.clear++; }};
  const factory = vm.runInNewContext(`(${functionText(text, "createServiceRestartIntent")})`, context);
  return {calls, intent: factory({serviceNoun: "Gateway", service})};
}
await test("restart authorization uses validated command metadata, not the caller's service selector", async () => {
  const {intent, calls} = restart({environment});
  await intent.prepare();
  assert.deepEqual({...calls.write[0].service}, {kind: "shepherd", name: "private-gateway"});
  assert.equal(calls.write[0].env, environment);
  assert.equal(calls.identities[0], environment);
  assert.deepEqual(calls.effective, [true]);
  assert.equal(calls.legacy, 1);
  assert.ok(calls.current >= 3);
  await intent.prepare();
  assert.equal(calls.write.length, 1);
  intent.clear();
  assert.equal(calls.clear, 1);
});
await test("missing effective command fails before recording any restart authorization", async () => {
  const {intent, calls} = restart(null);
  await assert.rejects(intent.prepare(), /service-command/);
  assert.equal(calls.write.length, 0);
  assert.equal(calls.legacy, 0);
});
await test("native restart targets survive missing command environment and ambient Guix selectors", async () => {
  for (const platform of ["linux", "darwin"]) {
    for (const environment of [undefined, null, {}]) {
      const {intent, calls} = restart({environment}, {platform});
      await intent.prepare();
      assert.deepEqual({...calls.write[0].service}, platform === "linux"
        ? {kind: "systemd", name: "native.service"} : {kind: "launchd", name: "native.launchd"});
      assert.deepEqual({...calls.identities[0]}, {});
    }
  }
});
await test("changed state custody and serving-owner refusal cannot record or clear authorization", async () => {
  for (const options of [{failCustodyAt: 1}, {failCustodyAt: 2}, {refuseOwner: true}]) {
    const {intent, calls} = restart({environment}, options);
    await assert.rejects(intent.prepare());
    assert.equal(calls.write.length, 0);
    intent.clear();
    assert.equal(calls.clear, 0);
  }
});

async function rejectsWithoutWrites(change, pattern) {
  const root = fixture();
  const backend = change(root) || path.join(helpers, "shepherd-service.mjs");
  const before = new Map([...corpus.keys()].filter(name => fs.existsSync(path.join(root, name)))
    .map(name => [name, fs.readFileSync(path.join(root, name), "utf8")]));
  const result = patch(root, backend);
  assert.ifError(result.error);
  assert.notEqual(result.status, 0);
  assert.match(result.stderr, pattern);
  for (const [name, text] of before) assert.equal(fs.readFileSync(path.join(root, name), "utf8"), text, name);
  assert.equal(fs.existsSync(path.join(root, "dist/guix-home-shepherd.mjs")), false);
}
await test("a missing worker decoder fails the exact count before modifying source", () =>
  rejectsWithoutWrites(root => { fs.unlinkSync(path.join(root, decoderFiles[0])); }, /expected 12 leaseDecoders, found 11/));
await test("an additional decoder fails the exact count before modifying source", () =>
  rejectsWithoutWrites(root => { fs.writeFileSync(path.join(root, "dist/extra.mjs"),
    functionText(corpus.get(decoderFiles[0]), "parseSupervisor")); }, /expected 12 leaseDecoders, found 13/));
await test("a missing trusted-directory lookup fails the exact count before modifying source", () =>
  rejectsWithoutWrites(root => {
    const name = [...corpus.keys()].find(file => file.startsWith("dist/resolve-system-bin-"));
    fs.unlinkSync(path.join(root, name));
  }, /expected 9 trustedPaths, found 8/));
await test("an unexpected decoder enum fails closed", () =>
  rejectsWithoutWrites(root => {
    const file = path.join(root, decoderFiles[0]);
    fs.writeFileSync(file, fs.readFileSync(file, "utf8").replace("`schtasks`", "`unexpected`"));
  }, /Unexpected supervisor kind enum/));
await test("an effective-command API change fails closed", () =>
  rejectsWithoutWrites(root => {
    fs.writeFileSync(path.join(root, restartFile), corpus.get(restartFile).replace("requireEffective:true", "requireEffective:false"));
  }, /Unexpected effective service command guard/));
await test("a backend missing the pure identity export is rejected before patching", () =>
  rejectsWithoutWrites(root => {
    const file = path.join(root, "backend.mjs");
    fs.writeFileSync(file, "export const guixHomeShepherdIdentity = () => null;");
    return file;
  }, /exported Shepherd identity helper/));
await test("already-patched source is rejected without a second modification", () => {
  const file = path.join(patched, supervisorFile);
  const before = fs.readFileSync(file, "utf8");
  assert.notEqual(patch(patched).status, 0);
  assert.equal(fs.readFileSync(file, "utf8"), before);
});
