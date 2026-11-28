// SPDX-License-Identifier: GPL-3.0-or-later
// Run with: node tests/openclaw-home-shepherd.mjs OUTPUT GUIX
import assert from 'node:assert/strict';
import fs from 'node:fs';
import net from 'node:net';
import path from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {execFile, spawn} from 'node:child_process';
import {promisify} from 'node:util';
import {setTimeout as delay} from 'node:timers/promises';

const execute = promisify(execFile);
const repository = path.dirname(path.dirname(fileURLToPath(import.meta.url)));
const directory = path.join(repository, '.temp');
fs.mkdirSync(directory, {recursive: true});
const home = fs.mkdtempSync(path.join(directory, 'oc-shepherd-'));
if (!process.argv[2] || !process.argv[3]) throw Error('Expected a package output and Guix executable');
const output = fs.realpathSync(path.resolve(process.argv[2]));
const guix = fs.realpathSync(path.resolve(process.argv[3]));
assert.ok(output?.startsWith('/gnu/store/'));
const executable = path.join(output, 'bin/openclaw');
const herd = '/run/current-system/profile/bin/herd';
const shepherd = '/run/current-system/profile/bin/shepherd';
const service = 'openclaw-private-test';
const socket = path.join(home, 'socket');
assert.ok(Buffer.byteLength(socket) < 100);
const env = {
  HOME: home, LANG: 'C.UTF-8', LC_ALL: 'C',
  PATH: `${output}/bin:${path.dirname(process.execPath)}:/run/current-system/profile/bin`,
  SSL_CERT_DIR: '/etc/ssl/certs', SSL_CERT_FILE: '/etc/ssl/certs/ca-certificates.crt',
  OPENCLAW_STATE_DIR: path.join(home, '.openclaw'),
  OPENCLAW_CONFIG_PATH: path.join(home, '.openclaw/openclaw.json'),
  OPENCLAW_WORKSPACE_DIR: path.join(home, '.openclaw/workspace'),
  OPENCLAW_GATEWAY_SERVICE_MANAGER: 'guix-home-shepherd',
  OPENCLAW_GATEWAY_SHEPHERD_SERVICE: service,
  OPENCLAW_GATEWAY_SHEPHERD_SOCKET: socket,
  OPENCLAW_HERD: herd,
  OPENCLAW_GATEWAY_TOKEN: 'guix-private-shepherd-integration-only-token',
  OPENCLAW_DISABLE_BONJOUR: '1',
};
for (const kind of ['CACHE', 'CONFIG', 'DATA', 'STATE', 'RUNTIME']) {
  env[`XDG_${kind}_${kind === 'RUNTIME' ? 'DIR' : 'HOME'}`] = path.join(home, kind.toLowerCase());
}
for (const entry of [home, env.OPENCLAW_STATE_DIR, env.OPENCLAW_WORKSPACE_DIR,
                     ...Object.entries(env).filter(([key]) => key.startsWith('XDG_')).map(([, value]) => value)]) {
  fs.mkdirSync(entry, {recursive: true, mode: 0o700});
}
// Only these private Node children see a synthetic account home. The real
// account and production identity guard remain unchanged.
const preload = path.join(home, 'test-account.mjs');
fs.writeFileSync(preload, `
import os from 'node:os';
import {syncBuiltinESMExports} from 'node:module';
const userInfo = os.userInfo;
os.userInfo = (...args) => {
  const info = userInfo(...args);
  return {...info, homedir: Buffer.isBuffer(info.homedir)
    ? Buffer.from(process.env.OPENCLAW_TEST_ACCOUNT_HOME)
    : process.env.OPENCLAW_TEST_ACCOUNT_HOME};
};
syncBuiltinESMExports();
`);
env.OPENCLAW_TEST_ACCOUNT_HOME = home;
env.NODE_OPTIONS = `--import=${pathToFileURL(preload).href}`;
const reserve = net.createServer();
await new Promise(resolve => reserve.listen(0, '127.0.0.1', resolve));
const port = reserve.address().port;
await new Promise(resolve => reserve.close(resolve));
env.OPENCLAW_GATEWAY_PORT = String(port);

async function run(label, command, args, timeout = 90000) {
  try {
    const result = await execute(command, args, {env, cwd: home, timeout, maxBuffer: 8 * 1024 * 1024});
    fs.writeFileSync(path.join(home, `${label}.log`), result.stdout + result.stderr);
    return result.stdout;
  } catch (error) {
    fs.writeFileSync(path.join(home, `${label}.log`), (error.stdout || '') + (error.stderr || ''));
    throw error;
  }
}

console.log(`Private real Shepherd fixture: ${home}`);
const metadataBuilder = path.join(home, 'launch-metadata.scm');
fs.writeFileSync(metadataBuilder, `
(use-modules (myguix home services openclaw) (gnu services shepherd)
             (guix store) (guix monads) (guix gexp) (guix derivations))
(unless (= 330 (openclaw-gateway-configuration-stop-grace-period
                 (openclaw-gateway-configuration)))
  (error "The default stop grace must cover the upstream shutdown budget"))
(with-store store
  (let* ((config (openclaw-gateway-configuration
                 (provision '(openclaw-private-test)) (port ${port})
                 (log-file ${JSON.stringify(path.join(home, 'gateway.log'))})
                 (stop-grace-period 20)))
         (file ((@@ (myguix home services openclaw) openclaw-launch-file) config))
         (service (car ((@@ (myguix home services openclaw) openclaw-shepherd-service) config)))
         (drv (run-with-store store (lower-object file)))
         (service-drv (run-with-store store (lower-object (shepherd-service-file service)))))
    (build-derivations store (list drv service-drv))
    (display (derivation->output-path drv)) (newline)
    (display (derivation->output-path service-drv)) (newline)))
`);
const [launchFile, serviceFile] = (await run('launch-metadata', guix,
  ['repl', '-L', repository, metadataBuilder], 180000)).trim().split('\n');
assert.ok(/^\/gnu\/store\/[a-z0-9]{32}-openclaw-shepherd-launch.json$/.test(launchFile), launchFile);
assert.ok(/^\/gnu\/store\/[a-z0-9]{32}-shepherd-openclaw-private-test.scm$/.test(serviceFile), serviceFile);
env.OPENCLAW_GATEWAY_SHEPHERD_LAUNCH_FILE = launchFile;
assert.equal(JSON.parse(fs.readFileSync(launchFile, 'utf8')).programArguments[0], executable);
await run('onboard', executable, ['onboard', '--non-interactive', '--accept-risk', '--mode', 'local',
  '--auth-choice', 'skip', '--skip-channels', '--skip-health', '--skip-search', '--skip-skills',
  '--skip-ui', '--skip-daemon', '--no-install-daemon', '--gateway-port', String(port),
  '--gateway-bind', 'loopback', '--gateway-auth', 'token', '--tailscale', 'off',
  '--workspace', env.OPENCLAW_WORKSPACE_DIR, '--gateway-token', env.OPENCLAW_GATEWAY_TOKEN,
  '--suppress-gateway-token-output']);
const configFile = path.join(home, 'shepherd.scm');
fs.writeFileSync(configFile, `
(use-modules (shepherd service))
(register-services (list (primitive-load ${JSON.stringify(serviceFile)})))
(start-service (lookup-service 'openclaw-private-test))
`);

const outputLog = fs.openSync(path.join(home, 'shepherd.log'), 'w', 0o600);
let manager;
let managerEnded;
let managerExited = false;
async function ready(label) {
  for (let attempt = 0; attempt < 60; attempt++) {
    assert.equal(managerExited, false, fs.readFileSync(path.join(home, 'shepherd.log'), 'utf8'));
    const managerLog = fs.readFileSync(path.join(home, 'shepherd.log'), 'utf8');
    assert.ok(!managerLog.includes('exception thrown while loading configuration file'), managerLog);
    try {
      const response = await fetch(`http://127.0.0.1:${port}/readyz`, {signal: AbortSignal.timeout(2000)});
      if (response.ok) {
        const health = JSON.parse(await run(label, executable, ['health', '--json', '--timeout', '15000']));
        assert.equal(health.ok, true);
        return;
      }
    } catch {}
    await delay(1000);
  }
  throw Error(`Gateway did not become ready; see ${home}/gateway.log`);
}

try {
  manager = spawn(shepherd, ['--socket', socket, '--config', configFile,
    `--pid=${path.join(home, 'shepherd.pid')}`, '--logfile', path.join(home, 'shepherd-internal.log')],
  {env, cwd: home, stdio: ['ignore', outputLog, outputLog], detached: true});
  managerEnded = new Promise(resolve => manager.once('exit', () => {managerExited = true; resolve();}));
  await new Promise((resolve, reject) => {manager.once('spawn', resolve); manager.once('error', reject);});
  await ready('initial-health');
  const status = JSON.parse(await run('status', executable, ['gateway', 'status', '--json', '--no-probe']));
  assert.equal(status.service.loaded, true, JSON.stringify(status.service));
  assert.equal(status.service.runtime.status, 'running', JSON.stringify(status.service));
  console.log('PASS actual Shepherd status and authenticated gateway health');

  const {NODE_OPTIONS: _testPreload, ...noncanonical} = env;
  let refusal;
  try {
    await execute(executable, ['gateway', 'restart', '--json'],
      {env: noncanonical, cwd: home, timeout: 90000, maxBuffer: 8 * 1024 * 1024});
  } catch (error) {
    fs.writeFileSync(path.join(home, 'noncanonical-restart.log'), (error.stdout || '') + (error.stderr || ''));
    refusal = JSON.parse(error.stdout);
  }
  assert.equal(refusal?.ok, false);
  assert.match(refusal.error?.message ?? refusal.error,
    /service management skipped: non-default state dir or config path/);
  const unchanged = JSON.parse(await run('guarded-status', executable, ['gateway', 'status', '--json', '--no-probe']));
  assert.equal(unchanged.service.runtime.pid, status.service.runtime.pid);
  console.log('PASS noncanonical account-home guard refuses restart without signaling');

  const restarted = JSON.parse(await run('restart', executable, ['gateway', 'restart', '--json']));
  assert.equal(restarted.ok, true, JSON.stringify(restarted));
  await delay(2000);
  await ready('restart-health');
  console.log('PASS CLI restart under private real Shepherd and recovered health');

  const stop = JSON.parse(await run('stop', executable, ['gateway', 'stop', '--json', '--force']));
  assert.equal(stop.ok, true, JSON.stringify(stop));
  const stopped = JSON.parse(await run('stopped-status', executable, ['gateway', 'status', '--json', '--no-probe']));
  assert.equal(stopped.service.runtime.status, 'stopped', JSON.stringify(stopped.service));
  console.log('PASS CLI stop under private real Shepherd');

  const start = JSON.parse(await run('start', executable, ['gateway', 'start', '--json']));
  assert.equal(start.ok, true, JSON.stringify(start));
  await ready('start-health');
  console.log('PASS CLI cold start under private real Shepherd and recovered health');
} finally {
  if (fs.existsSync(socket)) {
    try {await run('cleanup-stop', herd, ['-s', socket, 'stop', service], 30000);} catch {}
  }
  if (manager?.pid && !managerExited) {
    try {process.kill(-manager.pid, 'SIGTERM');} catch (error) {if (error.code !== 'ESRCH') throw error;}
    await Promise.race([managerEnded, delay(10000, undefined, {ref: false})]);
    if (!managerExited) {process.kill(-manager.pid, 'SIGKILL'); await managerEnded;}
  }
  fs.closeSync(outputLog);
}
console.log('PASS private Shepherd stopped and reaped');
