// SPDX-License-Identifier: GPL-3.0-or-later
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import test from "node:test";
import {guixHomeShepherdService as service, parseShepherdRuntime, useGuixHomeShepherd,
  guixHomeShepherdIdentity}
  from "../myguix/packages/aux-files/openclaw/shepherd-service.mjs";

function fixture(context, state = "running", status = 0) {
  const parent = path.resolve(".temp/openclaw-shepherd-tests");
  fs.mkdirSync(parent, {recursive: true});
  const root = fs.mkdtempSync(path.join(parent, "test-"));
  context.after(() => fs.rmSync(root, {recursive: true, force: true}));
  const herd = path.join(root, "herd");
  const calls = path.join(root, "calls.jsonl");
  fs.writeFileSync(herd, `#!${process.execPath}
const fs = require('node:fs');
const args = process.argv.slice(2);
fs.appendFileSync(process.env.FIXTURE_CALLS, JSON.stringify({args, locale: process.env.LC_ALL}) + '\\n');
if (args.at(-2) === 'status') {
  console.log(process.env.FIXTURE_STATE === 'running'
    ? '  It is running since now.\\n  Main PID: 42'
    : process.env.FIXTURE_STATE === 'invalid-pid'
      ? '  It is running.\\n  Main PID: 0'
      : '  It is stopped.');
  process.exit(Number(process.env.FIXTURE_STATUS));
}
if (process.env.FIXTURE_ACTION_ERROR) {
  console.error('fixture action refused');
  process.exit(1);
}
`, {mode: 0o700});
  const env = {PATH: process.env.PATH, HOME: root, OPENCLAW_HERD: herd,
    OPENCLAW_GATEWAY_SHEPHERD_SERVICE: "gateway fixture",
    XDG_RUNTIME_DIR: path.join(root, "runtime with spaces"),
    FIXTURE_CALLS: calls, FIXTURE_STATE: state, FIXTURE_STATUS: String(status)};
  return {env, root, calls: () => fs.readFileSync(calls, "utf8").trim().split("\n").map(JSON.parse)};
}

test("explicit Guix backend selection", () => {
  assert.equal(useGuixHomeShepherd({OPENCLAW_GATEWAY_SERVICE_MANAGER: " Guix-Home-Shepherd "}), true);
  assert.equal(useGuixHomeShepherd({OPENCLAW_GATEWAY_SERVICE_MANAGER: "shepherd"}), true);
  assert.equal(useGuixHomeShepherd({}), false);
});

test("foreground CLI selection alone does not claim supervised ownership", () => {
  const env = {OPENCLAW_GATEWAY_SERVICE_MANAGER: "guix-home-shepherd",
    OPENCLAW_GATEWAY_SHEPHERD_SERVICE: "private-gateway"};
  assert.equal(guixHomeShepherdIdentity(env), null);
  env.OPENCLAW_SERVICE_MARKER = "openclaw";
  env.OPENCLAW_SERVICE_KIND = "gateway";
  assert.deepEqual(guixHomeShepherdIdentity(env), {kind: "shepherd", name: "private-gateway"});
  env.OPENCLAW_GATEWAY_SHEPHERD_SERVICE = "";
  assert.equal(guixHomeShepherdIdentity(env), null);
});

test("runtime parser only exposes a valid running PID", () => {
  assert.deepEqual(parseShepherdRuntime("It is running.\nMain PID: 42"),
    {status: "running", state: "running", pid: 42});
  assert.deepEqual(parseShepherdRuntime("It is running.\nMain PID: 0"),
    {status: "running", state: "running"});
  assert.equal(parseShepherdRuntime("It is stopped (failing).").status, "stopped");
  assert.equal(parseShepherdRuntime("Unknown service").status, "unknown");
});

test("status uses the Home socket, literal arguments, and an English locale", async (context) => {
  const sample = fixture(context);
  assert.equal((await service.readRuntime(sample.env)).pid, 42);
  assert.deepEqual(sample.calls()[0], {args: ["-s",
    path.join(sample.env.XDG_RUNTIME_DIR, "shepherd/socket"), "status", "gateway fixture"], locale: "C"});
});

test("explicit socket overrides the runtime directory", async (context) => {
  const sample = fixture(context);
  sample.env.OPENCLAW_GATEWAY_SHEPHERD_SOCKET = path.join(sample.root, "custom socket");
  assert.equal(await service.isEnabled({env: sample.env}), true);
  assert.equal(sample.calls()[0].args[1], sample.env.OPENCLAW_GATEWAY_SHEPHERD_SOCKET);
});

test("fractional inspection budgets are accepted", async (context) => {
  const sample = fixture(context);
  assert.equal(await service.isLoaded({env: sample.env, timeoutMs: 9999.01243}), true);
});

test("failed status is unknown and not registered", async (context) => {
  const sample = fixture(context, "stopped", 1);
  assert.equal((await service.readRuntime(sample.env)).status, "unknown");
  assert.equal(await service.isLoaded({env: sample.env}), false);
  assert.equal(await service.hasInstalledDefinition({env: sample.env}), false);
  assert.equal(await service.isAbsent({env: sample.env}), true);
});

test("a missing herd executable is reported without claiming a running service", async (context) => {
  const sample = fixture(context);
  sample.env.OPENCLAW_HERD = path.join(sample.root, "missing-herd");
  assert.equal((await service.readRuntime(sample.env)).status, "unknown");
  await assert.rejects(service.start({env: sample.env}), /herd start failed/);
});

test("start and stop dispatch to herd", async (context) => {
  const sample = fixture(context);
  await service.start({env: sample.env});
  await service.stop({env: sample.env});
  assert.deepEqual(sample.calls().map((entry) => entry.args.at(-2)), ["start", "status", "stop"]);
});

test("failed lifecycle commands preserve the herd error", async (context) => {
  const sample = fixture(context);
  sample.env.FIXTURE_ACTION_ERROR = "1";
  await assert.rejects(service.start({env: sample.env}), /fixture action refused/);
  await assert.rejects(service.stop({env: sample.env}), /fixture action refused/);
});

test("stopped gateway is not stopped again", async (context) => {
  const sample = fixture(context, "stopped");
  await service.stop({env: sample.env});
  assert.equal(sample.calls().length, 1);
});

test("running restart signals only the reported gateway PID", async (context) => {
  const sample = fixture(context);
  const signals = [];
  context.mock.method(process, "kill", (pid, signal) => signals.push([pid, signal]));
  assert.deepEqual(await service.restart({env: sample.env}), {outcome: "completed"});
  assert.deepEqual(signals, [[42, "SIGUSR2"]]);
  assert.equal(sample.calls().length, 1);
});

test("a running gateway without a valid PID is never signaled", async (context) => {
  const sample = fixture(context, "invalid-pid");
  const signals = [];
  context.mock.method(process, "kill", (...args) => signals.push(args));
  await assert.rejects(service.restart({env: sample.env}), /did not expose its PID/);
  assert.deepEqual(signals, []);
});

test("expired operation authority prevents a Shepherd command or restart signal", async context => {
  const sample = fixture(context);
  const signals = [];
  context.mock.method(process, "kill", (...args) => signals.push(args));
  const args = {env: sample.env, assertCurrent: () => {throw Error("authority expired");}};
  await assert.rejects(service.start(args), /authority expired/);
  assert.equal(fs.existsSync(path.join(sample.root, "calls.jsonl")), false);
  await assert.rejects(service.restart(args), /authority expired/);
  assert.deepEqual(signals, []);
  assert.equal(sample.calls().length, 1);
});

test("stopped restart starts the gateway", async (context) => {
  const sample = fixture(context, "stopped");
  assert.deepEqual(await service.restart({env: sample.env}), {outcome: "completed"});
  assert.deepEqual(sample.calls().map((entry) => entry.args.at(-2)), ["status", "start"]);
});

test("Guix owns the service definition", async () => {
  for (const operation of ["stage", "install", "uninstall"]) {
    await assert.rejects(service[operation](), /Guix Home manages/);
  }
});

function launchFixture(context) {
  const sample = fixture(context);
  const file = `/gnu/store/${"a".repeat(32)}-openclaw-shepherd-launch.json`;
  const spec = {version: 1, serviceName: "gateway fixture",
    programArguments: [`/gnu/store/${"b".repeat(32)}-openclaw/bin/openclaw`,
      "gateway", "run", "--port", "18789", "--bind", "loopback", "--auth", "password",
      "--tailscale", "off", "--ws-log", "auto", "--password-file", "$HOME/password",
      "--literal", "$HOME/not-expanded"],
    pathArgumentIndexes: [14],
    environment: {OPENCLAW_STATE_DIR: "$HOME/.openclaw",
      OPENCLAW_CONFIG_PATH: "${XDG_CONFIG_HOME}/openclaw.json",
      OPENCLAW_WORKSPACE_DIR: "~/.openclaw/workspace", OPENCLAW_GATEWAY_PORT: "18789",
      OPENCLAW_GATEWAY_SERVICE_MANAGER: "guix-home-shepherd",
      OPENCLAW_GATEWAY_SHEPHERD_SERVICE: "gateway fixture",
      OPENCLAW_SERVICE_MARKER: "openclaw", OPENCLAW_SERVICE_KIND: "gateway"}};
  const content = path.join(sample.root, "launch.json");
  const original = Object.fromEntries(["realpathSync", "openSync", "fstatSync"].map(key => [key, fs[key]]));
  const stat = {uid: 0, mode: 0o100444};
  const descriptors = new Set();
  context.mock.method(fs, "realpathSync", name => name === file ? file : original.realpathSync(name));
  context.mock.method(fs, "openSync", (name, ...args) => {
    const descriptor = original.openSync(name === file ? content : name, ...args);
    if (name === file) descriptors.add(descriptor);
    return descriptor;
  });
  context.mock.method(fs, "fstatSync", descriptor => {
    const actual = original.fstatSync(descriptor);
    return descriptors.has(descriptor) ? {...actual, ...stat, isFile: () => true} : actual;
  });
  sample.env.OPENCLAW_GATEWAY_SHEPHERD_LAUNCH_FILE = file;
  return {...sample, spec, stat, write: () => fs.writeFileSync(content, JSON.stringify(spec))};
}

test("immutable launch metadata expands only path fields, not literal extra arguments", async context => {
  const sample = launchFixture(context);
  sample.write();
  const command = await service.readCommand(sample.env);
  assert.equal(command.sourcePath, sample.env.OPENCLAW_GATEWAY_SHEPHERD_LAUNCH_FILE);
  assert.equal(command.workingDirectory, sample.root);
  assert.equal(command.programArguments[14], path.join(sample.root, "password"));
  assert.equal(command.programArguments.at(-1), "$HOME/not-expanded");
  assert.equal(command.environment.OPENCLAW_CONFIG_PATH, path.join(sample.root, ".config/openclaw.json"));
  assert.equal(command.environment.OPENCLAW_STATE_DIR, path.join(sample.root, ".openclaw"));
  assert.equal(command.environment.FIXTURE_CALLS, undefined);
});

test("missing or user-writable launch metadata is not authoritative", async context => {
  const sample = launchFixture(context);
  sample.write();
  assert.equal(await service.readCommand({...sample.env, OPENCLAW_GATEWAY_SHEPHERD_LAUNCH_FILE: ""}), null);
  assert.equal(await service.readCommand({...sample.env, OPENCLAW_GATEWAY_SHEPHERD_LAUNCH_FILE: path.join(sample.root, "launch.json")}), null);
  sample.stat.uid = 1000;
  assert.equal(await service.readCommand(sample.env), null);
  sample.stat.uid = 0;
  sample.stat.mode = 0o100644;
  assert.equal(await service.readCommand(sample.env), null);
});

test("another service, malformed launch arguments, or secret environment entries are rejected", async context => {
  const sample = launchFixture(context);
  sample.spec.serviceName = "another-gateway";
  sample.write();
  assert.equal(await service.readCommand(sample.env), null);
  sample.spec.serviceName = "gateway fixture";
  sample.spec.pathArgumentIndexes = [16];
  sample.write();
  assert.equal(await service.readCommand(sample.env), null);
  sample.spec.pathArgumentIndexes = [14];
  sample.spec.environment.OPENAI_API_KEY = "not-a-real-secret";
  sample.write();
  assert.equal(await service.readCommand(sample.env), null);
});
