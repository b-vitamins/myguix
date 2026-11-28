// SPDX-License-Identifier: GPL-3.0-or-later
// Run with packaged Node and the output of `guix build node-openclaw` as argv[2].
import assert from 'node:assert/strict';
import fs from 'node:fs';
import net from 'node:net';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {spawn, spawnSync} from 'node:child_process';
import {setTimeout as delay} from 'node:timers/promises';

const directory = fileURLToPath(new URL('../.temp/openclaw-home-tests/', import.meta.url));
fs.mkdirSync(directory, {recursive: true});
const output = process.argv[2];
assert.ok(output?.startsWith('/gnu/store/'), 'Pass the installed OpenClaw store output');
const home = fs.mkdtempSync(path.join(directory, 'test-'));
const executable = path.join(output, 'bin/openclaw');
const env = {
  HOME: home, LANG: 'C.UTF-8',
  PATH: `${output}/bin:${path.dirname(process.execPath)}:/run/current-system/profile/bin`,
  SSL_CERT_DIR: '/etc/ssl/certs', SSL_CERT_FILE: '/etc/ssl/certs/ca-certificates.crt',
  OPENCLAW_STATE_DIR: path.join(home, 'state'),
  OPENCLAW_CONFIG_PATH: path.join(home, 'config/openclaw.json'),
  OPENCLAW_WORKSPACE_DIR: path.join(home, 'workspace'),
  OPENCLAW_GATEWAY_SERVICE_MANAGER: 'guix-home-shepherd',
  OPENCLAW_GATEWAY_SHEPHERD_SERVICE: 'openclaw-integration-fixture',
  OPENCLAW_HERD: path.join(home, 'fake-herd'),
  OPENCLAW_GATEWAY_TOKEN: 'guix-private-integration-test-only-token',
  OPENCLAW_DISABLE_BONJOUR: '1',
};
for (const kind of ['CACHE', 'CONFIG', 'DATA', 'STATE', 'RUNTIME']) {
  env[`XDG_${kind}_${kind === 'RUNTIME' ? 'DIR' : 'HOME'}`] = path.join(home, kind.toLowerCase());
}
for (const entry of [home, env.OPENCLAW_STATE_DIR, env.OPENCLAW_WORKSPACE_DIR,
                     ...Object.entries(env).filter(([key]) => key.startsWith('XDG_')).map(([, value]) => value)]) {
  fs.mkdirSync(entry, {recursive: true, mode: 0o700});
}
const reserve = net.createServer();
await new Promise(resolve => reserve.listen(0, '127.0.0.1', resolve));
const port = reserve.address().port;
await new Promise(resolve => reserve.close(resolve));
env.OPENCLAW_GATEWAY_PORT = String(port);

function invoke(label, args, timeout = 90000) {
  const result = spawnSync(executable, args, {env, cwd: home, encoding: 'utf8', timeout});
  fs.writeFileSync(path.join(home, `${label}.log`), (result.stdout || '') + (result.stderr || ''));
  assert.ifError(result.error);
  assert.equal(result.status, 0, `${label}: ${result.stdout}\n${result.stderr}`);
  return result.stdout;
}

console.log(`Private OpenClaw Home fixture: ${home}`);
invoke('onboard', ['onboard', '--non-interactive', '--accept-risk', '--mode', 'local',
  '--auth-choice', 'skip', '--skip-channels', '--skip-health', '--skip-search',
  '--skip-skills', '--skip-ui', '--skip-daemon', '--no-install-daemon',
  '--gateway-port', String(port), '--gateway-bind', 'loopback', '--gateway-auth', 'token',
  '--tailscale', 'off', '--workspace', env.OPENCLAW_WORKSPACE_DIR,
  '--gateway-token', env.OPENCLAW_GATEWAY_TOKEN, '--suppress-gateway-token-output']);
const config = JSON.parse(fs.readFileSync(env.OPENCLAW_CONFIG_PATH));
assert.equal(config.gateway.bind, 'loopback');
assert.equal(config.gateway.auth.mode, 'token');
assert.equal(config.gateway.port, port);
console.log('PASS Home onboarding options and loopback/token configuration');

const gatewayLog = fs.openSync(path.join(home, 'gateway.log'), 'w', 0o600);
let gateway;
let ended;
let exited = false;
try {
  gateway = spawn(executable, ['gateway', 'run', '--port', String(port), '--bind', 'loopback',
    '--auth', 'token', '--tailscale', 'off', '--ws-log', 'auto'],
  {env, cwd: home, stdio: ['ignore', gatewayLog, gatewayLog], detached: true});
  ended = new Promise(resolve => gateway.once('exit', () => {exited = true; resolve();}));
  await new Promise((resolve, reject) => {gateway.once('spawn', resolve); gateway.once('error', reject);});
  env.FIXTURE_GATEWAY_PID = String(gateway.pid);
  fs.writeFileSync(env.OPENCLAW_HERD, `#!${process.execPath}
const fs = require('node:fs');
const args = process.argv.slice(2);
fs.appendFileSync(process.env.HOME + '/herd-calls.jsonl', JSON.stringify(args) + '\\n');
if (args.at(-2) !== 'status' || args.at(-1) !== 'openclaw-integration-fixture') process.exit(2);
console.log('It is running.\\nMain PID: ' + process.env.FIXTURE_GATEWAY_PID);
`, {mode: 0o700});
  let ready = false;
  for (let attempt = 0; attempt < 45; attempt++) {
    assert.equal(exited, false, fs.readFileSync(path.join(home, 'gateway.log'), 'utf8'));
    try {
      const response = await fetch(`http://127.0.0.1:${port}/readyz`, {signal: AbortSignal.timeout(2000)});
      if (response.ok) {ready = true; break;}
    } catch {}
    await delay(2000);
  }
  assert.ok(ready, fs.readFileSync(path.join(home, 'gateway.log'), 'utf8'));
  console.log('PASS foreground gateway readiness');
  const health = JSON.parse(invoke('health', ['health', '--json', '--timeout', '15000']));
  assert.equal(health.ok, true);
  console.log('PASS authenticated local gateway health RPC');
  const status = JSON.parse(invoke('service-status', ['gateway', 'status', '--json', '--no-probe']));
  fs.writeFileSync(path.join(home, 'service-status.json'), JSON.stringify(status, null, 2));
  assert.equal(status.service.label, 'Guix Home Shepherd');
  assert.equal(status.service.loaded, true, JSON.stringify(status.service));
  assert.equal(status.service.loadState.status, 'loaded');
  assert.equal(status.service.runtime.status, 'running');
  const calls = fs.readFileSync(path.join(home, 'herd-calls.jsonl'), 'utf8').trim().split('\n').map(JSON.parse);
  assert.ok(calls.length > 0);
  assert.ok(calls.every(args => args.at(-2) === 'status'));
  console.log('PASS published CLI selects the Guix Home Shepherd backend');
} finally {
  if (gateway?.pid) {
    try {process.kill(-gateway.pid, 'SIGTERM');} catch (error) {if (error.code !== 'ESRCH') throw error;}
    await Promise.race([ended, delay(20000, undefined, {ref: false})]);
    if (!exited) {
      process.kill(-gateway.pid, 'SIGKILL');
      await ended;
    }
  }
  fs.closeSync(gatewayLog);
}
assert.equal(exited, true);
console.log('PASS private gateway stopped and reaped');
