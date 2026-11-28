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

let resolvers = 0;
let trustedPaths = 0;
for (const file of files(path.join(root, "dist"))) {
  const text = fs.readFileSync(file, "utf8");
  const service = text.includes("function resolveGatewayService(");
  const trusted = text.includes("/run/current-system/sw/bin");
  if (!service && !trusted) continue;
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
    if (text.includes("__guixHomeShepherd")) throw new Error(`Already patched: ${file}`);
    const name = argument.left.name;
    edits.push({start: 0, text: "import {useGuixHomeShepherd as __guixHomeShepherd, guixHomeShepherdService as __guixShepherdService} from './guix-home-shepherd.mjs';\n"});
    edits.push({start: resolver.body.start + 1,
      text: `if (${name} === 'gateway' && __guixHomeShepherd()) return withGatewayServiceMutationGuards(__guixShepherdService, ${name});`});
    resolvers++;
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
          trustedPaths++;
        }
      });
    });
  }
  if (edits.length) {
    let patched = text;
    for (const edit of edits.sort((a, b) => b.start - a.start)) {
      patched = patched.slice(0, edit.start) + edit.text + patched.slice(edit.start);
    }
    parseModule(patched);
    fs.writeFileSync(file, patched);
  }
}
if (resolvers !== 1 || trustedPaths < 1) {
  throw new Error(`Incomplete Guix integration: ${resolvers} service resolvers, ${trustedPaths} trusted paths`);
}
fs.copyFileSync(backend, path.join(root, "dist/guix-home-shepherd.mjs"));
console.log(`Patched ${resolvers} gateway resolver and ${trustedPaths} trusted system directory lookups`);
