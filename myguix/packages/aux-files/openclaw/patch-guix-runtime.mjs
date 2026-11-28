// SPDX-License-Identifier: GPL-3.0-or-later
import fs from "node:fs";
import path from "node:path";
import {createRequire} from "node:module";

const [root, backend] = process.argv.slice(2);
if (!root || !backend) throw new Error("Expected the OpenClaw source root and Shepherd backend");
const require = createRequire(path.resolve(root, "package.json"));
const {parse} = require("acorn");
const parseModule = (text) => parse(text, {ecmaVersion: "latest", sourceType: "module"});

function walk(node, visit) {
  if (!node || typeof node.type !== "string") return;
  visit(node);
  for (const child of Object.values(node)) {
    if (Array.isArray(child)) child.forEach((item) => walk(item, visit));
    else if (child && typeof child === "object") walk(child, visit);
  }
}

function literal(node) {
  if (!node) return;
  if (node.type === "Literal") return node.value;
  if (node.type === "TemplateLiteral" && node.expressions.length === 0) {
    return node.quasis[0].value.cooked;
  }
}

function* files(directory) {
  for (const entry of fs.readdirSync(directory, {withFileTypes: true})) {
    const file = path.join(directory, entry.name);
    if (entry.isDirectory()) yield* files(file);
    else if (entry.isFile() && /\.(m?js)$/.test(entry.name)) yield file;
  }
}

function matches(node, predicate) {
  const result = [];
  walk(node, (child) => { if (predicate(child)) result.push(child); });
  return result;
}

function identifier(node, name) {
  return node?.type === "Identifier" && (name === undefined || node.name === name);
}

function member(node, object, property) {
  return node?.type === "MemberExpression" && !node.computed
    && identifier(node.object, object) && identifier(node.property, property);
}

function one(nodes, description, file) {
  if (nodes.length !== 1) throw new Error(`Expected one ${description} in ${file}, found ${nodes.length}`);
  return nodes[0];
}

function property(node, name) {
  return node?.type === "ObjectExpression" && node.properties.find((entry) =>
    entry.type === "Property" && identifier(entry.key, name))?.value;
}

const identityImport = "import {guixHomeShepherdIdentity as __guixShepherdIdentity, useGuixHomeShepherd as __guixHomeShepherd} from './guix-home-shepherd.mjs';\n";
const counts = {resolvers: 0, trustedPaths: 0, respawnDetectors: 0,
  supervisorIdentities: 0, leaseDecoders: 0, restartIdentities: 0};
const expected = {resolvers: 1, trustedPaths: 9, respawnDetectors: 1,
  supervisorIdentities: 1, leaseDecoders: 12, restartIdentities: 1};
const pending = [];
const backendText = fs.readFileSync(backend, "utf8");
one(parseModule(backendText).body.filter((node) => node.type === "ExportNamedDeclaration"
  && node.declaration?.type === "FunctionDeclaration"
  && node.declaration.id.name === "guixHomeShepherdIdentity"), "exported Shepherd identity helper", backend);

for (const file of files(path.join(root, "dist"))) {
  const text = fs.readFileSync(file, "utf8");
  const service = text.includes("function resolveGatewayService(");
  const trusted = text.includes("/run/current-system/sw/bin");
  const supervisor = text.includes("function detectRespawnSupervisor(");
  const decoder = text.includes("Gateway owner lease supervisor could not be verified");
  const restart = text.includes("function createServiceRestartIntent(");
  if (!service && !trusted && !supervisor && !decoder && !restart) continue;
  if (text.includes("__guixHomeShepherd") || text.includes("__guixShepherdIdentity")) {
    throw new Error(`Already patched: ${file}`);
  }
  const ast = parseModule(text);
  const edits = [];
  if (service) {
    const resolver = ast.body.find((node) => node.type === "FunctionDeclaration"
      && node.id.name === "resolveGatewayService");
    const argument = resolver?.params[0];
    if (!resolver || resolver.params.length !== 1 || argument.type !== "AssignmentPattern"
        || argument.left.type !== "Identifier"
        || !text.includes("withGatewayServiceMutationGuards(")) {
      throw new Error(`Unexpected gateway service API in ${file}`);
    }
    const name = argument.left.name;
    edits.push({start: 0, text: "import {useGuixHomeShepherd as __guixHomeShepherd, guixHomeShepherdService as __guixShepherdService} from './guix-home-shepherd.mjs';\n"});
    edits.push({start: resolver.body.start + 1,
      text: `if (${name} === 'gateway' && __guixHomeShepherd()) return withGatewayServiceMutationGuards(__guixShepherdService, ${name});`});
    counts.resolvers++;
  }
  if (trusted) {
    walk(ast, (node) => {
      if (node.type !== "FunctionDeclaration" || node.id?.name !== "buildUnixTrustedDirs") return;
      walk(node.body, (call) => {
        if (call.type === "CallExpression" && call.callee.type === "MemberExpression"
            && call.callee.property.name === "push"
            && call.arguments.some((arg) => literal(arg) === "/run/current-system/sw/bin")) {
          edits.push({start: call.arguments[0].start,
            text: "'/run/current-system/profile/bin', '/run/current-system/profile/sbin', "});
          counts.trustedPaths++;
        }
      });
    });
  }
  if (supervisor) {
    const detector = one(ast.body.filter((node) => node.type === "FunctionDeclaration"
      && node.id.name === "detectRespawnSupervisor"), "respawn detector", file);
    const [environment, platform] = detector.params;
    if (detector.params.length !== 3 || environment.type !== "AssignmentPattern"
        || !member(environment.right, "process", "env") || !identifier(environment.left)
        || platform.type !== "AssignmentPattern" || !member(platform.right, "process", "platform")
        || !identifier(platform.left)) throw new Error(`Unexpected supervisor detector API in ${file}`);
    edits.push({start: 0, text: identityImport});
    edits.push({start: detector.body.start + 1,
      text: `if (${platform.left.name} === 'linux' && __guixHomeShepherd(${environment.left.name})) return __guixShepherdIdentity(${environment.left.name})?.kind ?? null;`});
    counts.respawnDetectors++;

    const identity = one(ast.body.filter((node) => node.type === "FunctionDeclaration"
      && node.id.name === "detectGatewayRespawnSupervisorIdentity"), "supervisor identity resolver", file);
    const call = one(matches(identity, (node) => node.type === "VariableDeclarator"
      && identifier(node.init?.callee, "detectGatewayRespawnSupervisor")), "supervisor identity detection", file);
    const result = one(identity.body.body.filter((node) => node.type === "ReturnStatement"
      && node.argument?.type === "ObjectExpression"), "supervisor identity return", file);
    if (identity.params.length !== 0 || !identifier(call.id) || !identifier(call.init.arguments[0])
        || !identifier(property(result.argument, "kind"), call.id.name)) {
      throw new Error(`Unexpected supervisor identity API in ${file}`);
    }
    // Retain the existing external-supervisor precedence and all native identities.
    edits.push({start: result.start,
      text: `if (${call.id.name} === 'shepherd') return __guixShepherdIdentity(${call.init.arguments[0].name});`});
    counts.supervisorIdentities++;
  }
  if (decoder) {
    const parser = one(matches(ast, (node) => node.type === "FunctionDeclaration"
      && node.id?.name === "parseSupervisor"
      && matches(node, (child) => literal(child)
        === "Gateway owner lease supervisor could not be verified").length > 0), "owner supervisor parser", file);
    const argument = parser.params[0];
    if (parser.params.length !== 1 || !identifier(argument)) {
      throw new Error(`Unexpected supervisor parser API in ${file}`);
    }
    const kinds = matches(parser, (node) => node.type === "BinaryExpression"
      && member(node.left, argument.name, "kind"));
    const allowed = ["launchd", "systemd", "schtasks", "external"];
    if (kinds.length !== allowed.length || kinds.some((node, index) =>
      node.operator !== "!==" || literal(node.right) !== allowed[index])) {
      throw new Error(`Unexpected supervisor kind enum in ${file}`);
    }
    const conjunction = one(matches(parser, (node) => node.type === "LogicalExpression"
      && node.operator === "&&" && node.start === kinds[0].start
      && node.end === kinds.at(-1).end), "supervisor kind whitelist", file);
    edits.push({start: conjunction.start, end: conjunction.end,
      text: `(${text.slice(conjunction.start, conjunction.end)} && ${argument.name}.kind !== 'shepherd')`});
    counts.leaseDecoders++;
  }
  if (restart) {
    const prepare = one(ast.body.filter((node) => node.type === "FunctionDeclaration"
      && node.id.name === "createServiceRestartIntent"), "service restart intent factory", file);
    const command = one(matches(prepare, (node) => node.type === "VariableDeclarator"
      && node.init?.type === "AwaitExpression" && node.init.argument.type === "CallExpression"
      && identifier(node.init.argument.callee.property, "readCommand")), "effective service command read", file);
    const read = command.init.argument;
    if (!identifier(command.id) || read.arguments.length !== 2
        || !member(read.arguments[0], "process", "env")
        || literal(property(read.arguments[1], "requireEffective")) !== true
        || matches(prepare, (node) => node.type === "IfStatement"
          && node.test.type === "UnaryExpression" && node.test.operator === "!"
          && identifier(node.test.argument, command.id.name)
          && node.consequent.type === "ThrowStatement"
          && identifier(node.consequent.argument.callee, "GatewayRestartPreparationError")
          && literal(node.consequent.argument.arguments[0]) === "service-command").length !== 1) {
      throw new Error(`Unexpected effective service command guard in ${file}`);
    }
    const assignment = one(matches(prepare, (node) => node.type === "AssignmentExpression"
      && node.operator === "=" && node.right.type === "ConditionalExpression"
      && literal(property(node.right.consequent, "kind")) === "systemd"
      && literal(property(node.right.alternate, "kind")) === "launchd"), "native restart identity", file);
    const native = assignment.right;
    if (native.test.type !== "BinaryExpression" || native.test.operator !== "==="
        || !member(native.test.left, "process", "platform") || literal(native.test.right) !== "linux") {
      throw new Error(`Unexpected native restart platform selection in ${file}`);
    }
    edits.push({start: 0, text: identityImport});
    edits.push({start: native.start, end: native.end,
      text: `(__guixShepherdIdentity(${command.id.name}.environment ?? {}) ?? (${text.slice(native.start, native.end)}))`});
    counts.restartIdentities++;
  }
  if (edits.length) {
    let patched = text;
    for (const edit of edits.sort((a, b) => b.start - a.start)) {
      patched = patched.slice(0, edit.start) + edit.text + patched.slice(edit.end ?? edit.start);
    }
    parseModule(patched);
    pending.push({file, patched});
  }
}
for (const [name, count] of Object.entries(expected)) {
  if (counts[name] !== count) {
    throw new Error(`Incomplete Guix integration: expected ${count} ${name}, found ${counts[name]}`);
  }
}
for (const {file, patched} of pending) fs.writeFileSync(file, patched);
fs.copyFileSync(backend, path.join(root, "dist/guix-home-shepherd.mjs"));
console.log(`Patched Guix integration: ${JSON.stringify(counts)}`);
