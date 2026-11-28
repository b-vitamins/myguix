// SPDX-License-Identifier: GPL-3.0-or-later
import {execFile} from "node:child_process";
import path from "node:path";

const defaultService = "openclaw-gateway";
const value = (input) => typeof input === "string" ? input.trim() : "";
const serviceName = (env) => value(env.OPENCLAW_GATEWAY_SHEPHERD_SERVICE) || defaultService;

export function useGuixHomeShepherd(env = process.env) {
  const manager = value(env.OPENCLAW_GATEWAY_SERVICE_MANAGER).toLowerCase();
  return process.platform === "linux" && ["guix-home-shepherd", "shepherd"].includes(manager);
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

async function serviceAction({env = process.env, stdout} = {}, action, label) {
  const result = await runHerd(env, action, 30000);
  if (result.code !== 0) throw new Error(`herd ${action} failed: ${detail(result)}`);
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
    process.kill(runtime.pid, "SIGUSR1");
    args.stdout?.write(`Signaled Shepherd service restart: ${serviceName(args.env || process.env)}\n`);
  } else {
    await start(args);
  }
  return {outcome: "completed"};
}

async function managedDefinition() {
  throw new Error("Guix Home manages the OpenClaw Shepherd service; edit your home configuration and run `guix home reconfigure`.");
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
  readCommand: async () => null,
  readRuntime,
};
