// SPDX-License-Identifier: GPL-3.0-or-later
import {execFile} from "node:child_process";
import fs from "node:fs";
import path from "node:path";

const defaultService = "openclaw-gateway";
const value = (input) => typeof input === "string" ? input.trim() : "";
const serviceName = (env) => value(env.OPENCLAW_GATEWAY_SHEPHERD_SERVICE) || defaultService;

export function useGuixHomeShepherd(env = process.env) {
  const manager = value(env.OPENCLAW_GATEWAY_SERVICE_MANAGER).toLowerCase();
  return process.platform === "linux" && ["guix-home-shepherd", "shepherd"].includes(manager);
}

export function guixHomeShepherdIdentity(env = process.env) {
  const name = value(env.OPENCLAW_GATEWAY_SHEPHERD_SERVICE);
  return useGuixHomeShepherd(env) && name && env.OPENCLAW_SERVICE_MARKER === "openclaw"
    && env.OPENCLAW_SERVICE_KIND === "gateway" ? {kind: "shepherd", name} : null;
}

function herdArguments(env, action) {
  const socket = value(env.OPENCLAW_GATEWAY_SHEPHERD_SOCKET)
    || (value(env.XDG_RUNTIME_DIR) ? path.join(env.XDG_RUNTIME_DIR, "shepherd/socket") : "");
  return [...(socket ? ["-s", socket] : []), action, serviceName(env)];
}

function runHerd(env, action, timeoutMs = 10000) {
  return new Promise((resolve) => {
    execFile(value(env.OPENCLAW_HERD) || "herd", herdArguments(env, action), {
      env: {...env, LC_ALL: "C"},
      encoding: "utf8",
      timeout: Math.min(2147483647, Math.max(1, Math.ceil(timeoutMs))),
      maxBuffer: 1024 * 1024,
    }, (error, stdout, stderr) => resolve({
      code: error ? error.code : 0,
      stdout: stdout || "",
      stderr: stderr || error?.message || "",
    }));
  });
}

function detail(result) {
  return (result.stderr || result.stdout || "").trim();
}

export function parseShepherdRuntime(output) {
  const pid = Number(output.match(/Main PID:\s+([0-9]+)/)?.[1]);
  if (output.includes("It is running")) {
    return {status: "running", state: "running",
      ...(Number.isSafeInteger(pid) && pid > 0 ? {pid} : {})};
  }
  if (output.includes("It is stopped")) return {status: "stopped", state: "stopped"};
  return {status: "unknown", detail: output.trim().slice(0, 500)};
}

async function readRuntime(env = process.env) {
  const result = await runHerd(env, "status");
  return result.code === 0 ? parseShepherdRuntime(result.stdout || result.stderr)
    : {status: "unknown", detail: detail(result) || "herd status failed"};
}

async function isRegistered({env = process.env, timeoutMs} = {}) {
  return (await runHerd(env, "status", timeoutMs)).code === 0;
}

async function serviceAction({env = process.env, stdout, assertCurrent, onMutation} = {}, action, label) {
  assertCurrent?.();
  const result = await runHerd(env, action, action === "stop" ? 360000 : 30000);
  if (result.code !== 0) throw new Error(`herd ${action} failed: ${detail(result)}`);
  onMutation?.(`herd-${action}`);
  stdout?.write(`${label}: ${serviceName(env)}\n`);
}

async function start(args) {
  await serviceAction(args, "start", "Started Shepherd service");
}

async function stop(args = {}) {
  if ((await readRuntime(args.env)).status === "stopped") return;
  await serviceAction(args, "stop", "Stopped Shepherd service");
}

async function restart(args = {}) {
  const runtime = await readRuntime(args.env);
  if (runtime.status === "running") {
    if (!Number.isSafeInteger(runtime.pid) || runtime.pid <= 0) {
      throw new Error("Shepherd reports a running gateway but did not expose its PID.");
    }
    args.assertCurrent?.();
    process.kill(runtime.pid, "SIGUSR2");
    args.onMutation?.("shepherd-signal-restart");
    args.stdout?.write(`Signaled Shepherd service restart: ${serviceName(args.env || process.env)}\n`);
  } else {
    await start(args);
  }
  return {outcome: "completed"};
}

async function managedDefinition() {
  throw new Error("Guix Home manages the OpenClaw Shepherd service; edit your home configuration and run `guix home reconfigure`.");
}

function expandPath(input, environment) {
  const match = /^(~|\$(?:\{(HOME|XDG_STATE_HOME|XDG_CONFIG_HOME|XDG_CACHE_HOME)\}|(HOME|XDG_STATE_HOME|XDG_CONFIG_HOME|XDG_CACHE_HOME)))(?=\/|$)/.exec(input);
  return match ? environment[match[2] || match[3] || "HOME"] + input.slice(match[0].length) : input;
}

async function readCommand(env = process.env) {
  const file = value(env.OPENCLAW_GATEWAY_SHEPHERD_LAUNCH_FILE);
  // Only the immutable Home definition is authoritative, never a mutable
  // user-supplied command description or a copy of the caller's environment.
  if (!/^\/gnu\/store\/[a-z0-9]{32}-[^/]+$/.test(file)) return null;
  let descriptor;
  try {
    if (fs.realpathSync(file) !== file) return null;
    descriptor = fs.openSync(file, fs.constants.O_RDONLY | fs.constants.O_NOFOLLOW);
    const stat = fs.fstatSync(descriptor);
    if (!stat.isFile() || stat.uid !== 0 || (stat.mode & 0o222) || stat.size > 131072) return null;
    const spec = JSON.parse(fs.readFileSync(descriptor, "utf8"));
    const strings = input => Array.isArray(input) && input.every(item => typeof item === "string");
    const selectors = ["OPENCLAW_STATE_DIR", "OPENCLAW_CONFIG_PATH", "OPENCLAW_WORKSPACE_DIR",
      "OPENCLAW_GATEWAY_PORT", "OPENCLAW_GATEWAY_SERVICE_MANAGER", "OPENCLAW_GATEWAY_SHEPHERD_SERVICE",
      "OPENCLAW_SERVICE_MARKER", "OPENCLAW_SERVICE_KIND"];
    if (spec.version !== 1 || spec.serviceName !== serviceName(env)
        || !strings(spec.programArguments) || spec.programArguments.length < 13
        || !/^\/gnu\/store\/[^/]+\/bin\/openclaw$/.test(spec.programArguments[0])
        || spec.programArguments[1] !== "gateway" || spec.programArguments[2] !== "run"
        || !Array.isArray(spec.pathArgumentIndexes)
        || !spec.pathArgumentIndexes.every(index => index === 14
          && spec.programArguments[13] === "--password-file" && spec.programArguments[14] !== undefined)
        || !spec.environment || typeof spec.environment !== "object" || Array.isArray(spec.environment)
        || Object.keys(spec.environment).length !== selectors.length
        || !selectors.every(key => typeof spec.environment[key] === "string")
        || spec.environment.OPENCLAW_GATEWAY_SHEPHERD_SERVICE !== spec.serviceName
        || spec.environment.OPENCLAW_GATEWAY_SERVICE_MANAGER !== "guix-home-shepherd") return null;
    if (!path.isAbsolute(env.HOME || "")) return null;
    const environment = {HOME: env.HOME,
      XDG_STATE_HOME: env.XDG_STATE_HOME ?? path.join(env.HOME, ".local/state"),
      XDG_CONFIG_HOME: env.XDG_CONFIG_HOME ?? path.join(env.HOME, ".config"),
      XDG_CACHE_HOME: env.XDG_CACHE_HOME ?? path.join(env.HOME, ".cache")};
    for (const [key, entry] of Object.entries(spec.environment)) {
      environment[key] = expandPath(entry, environment);
    }
    return {programArguments: spec.programArguments.map((entry, index) =>
      spec.pathArgumentIndexes.includes(index) ? expandPath(entry, environment) : entry),
    workingDirectory: env.HOME, environment, sourcePath: file};
  } catch {
    return null;
  } finally {
    if (descriptor !== undefined) fs.closeSync(descriptor);
  }
}

export const guixHomeShepherdService = {
  label: "Guix Home Shepherd",
  loadedText: "registered",
  notLoadedText: "missing",
  stage: managedDefinition,
  install: managedDefinition,
  uninstall: managedDefinition,
  start, stop, restart,
  isLoaded: isRegistered,
  isEnabled: isRegistered,
  hasInstalledDefinition: isRegistered,
  isAbsent: async (options) => !(await isRegistered(options)),
  readCommand,
  readRuntime,
};
