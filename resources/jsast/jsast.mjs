// jsast: JavaScript / TypeScript source -> the TypeScript compiler API's
// syntax tree, as JSON.
//
//   node jsast.mjs parse  ['{"lang":"ts"}']   source on stdin -> declarations + diagnostics
//   node jsast.mjs version                    the pinned compiler's version
//   node jsast.mjs vocab                      the DECLARATION universe, reflected
//   node jsast.mjs index  <root>              every js/ts source under <root>
//   node jsast.mjs refs   <root> <file> <name> <line>:<col>
//
// Every answer is ONE JSON object on stdout: {"ok": ...} or {"error": "..."}.
// A parse failure is a value, never a crash.
//
// Kind names are the compiler's own `ts.SyntaxKind` names, read off the node,
// so a node kind a newer compiler adds reaches the tier as a new kind name
// instead of being dropped by a table written here.

import fs from 'node:fs';
import path from 'node:path';
import { createRequire } from 'node:module';

// The write callback is load-bearing. stdout to a pipe is ASYNCHRONOUS in
// node, so `console.log(big); process.exit(0)` truncates the tail: a helper
// whose JSON comes back cut mid-string fails silently, and only for large
// files. Exiting only once the write has drained is the whole fix.
function emit(obj) {
  process.stdout.write(JSON.stringify(obj) + '\n', () => process.exit(0));
}

const require = createRequire(import.meta.url);
let ts;
try {
  ts = require('typescript');
} catch (e) {
  emit({ error: 'typescript is not installed beside jsast.mjs: ' + e.message });
  process.exit(0);
}

// ------------------------------------------------------------------- kinds

// `ts.SyntaxKind[244]` answers the ALIAS `FirstStatement`, not
// `VariableStatement`: the enum's reverse map is keyed by the numeric index
// and the numeric index of a value is its LAST name. Measured on 5.9.3, a
// `const` at top level arrives as `FirstStatement` and a table that trusted
// the reverse map sees an undeclared statement. So the name is read from the
// KEY side, skipping numeric keys and the First*/Last* alias members, and the
// first key wins.
let KIND_NAME = null;
function kindName(kind) {
  if (KIND_NAME === null) {
    KIND_NAME = new Map();
    for (const k of Object.keys(ts.SyntaxKind)) {
      if (/^[0-9]+$/.test(k) || /^(First|Last)/.test(k)) continue;
      const v = ts.SyntaxKind[k];
      if (typeof v !== 'number') continue;
      if (!KIND_NAME.has(v)) KIND_NAME.set(v, k);
    }
  }
  return KIND_NAME.get(kind) || ts.SyntaxKind[kind] || String(kind);
}

// The DECLARATION universe, reflected off the compiler rather than typed out
// here. The five category predicates are the compiler's own tests for what a
// declaration is: a top-level declaration statement, a variable statement
// (which is the `const`/`let`/`var` a file's reader thinks is a declaration),
// a class member, a type member, an enum member. A new declaration form in a
// later compiler is a new name in this table, not an edit to a list.
const DECLARATION_PREDICATES = [
  'isDeclarationStatement',
  'isVariableStatement',
  'isClassElement',
  'isTypeElement',
  'isEnumMember',
];

// One probe node per kind. Every category predicate is a pure test on
// `node.kind` in 5.9.3 (measured: all five answer the same on `{kind}` and on
// a saturated node), and a predicate that needs more than the kind is skipped
// and reported rather than trusted.
const PROBE_NODE = (v) => ({
  kind: v,
  name: { kind: ts.SyntaxKind.Identifier },
  modifiers: [],
  parent: { kind: ts.SyntaxKind.SourceFile },
  declarationList: { declarations: [] },
});

let DECLARATION_TABLE = null;
function declarationTable() {
  if (DECLARATION_TABLE) return DECLARATION_TABLE;
  const names = [];
  for (const k of Object.keys(ts.SyntaxKind)) {
    if (/^[0-9]+$/.test(k) || /^(First|Last)/.test(k)) continue;
    if (typeof ts.SyntaxKind[k] !== 'number') continue;
    names.push(k);
  }
  const categories = {};
  const byTag = new Map();
  for (const p of DECLARATION_PREDICATES) {
    const f = ts[p];
    if (typeof f !== 'function') continue;
    const hits = [];
    for (const name of names) {
      const v = ts.SyntaxKind[name];
      let a = null, b = null;
      try {
        a = f({ kind: v });
        b = f(PROBE_NODE(v));
      } catch (e) {
        continue;
      }
      if (a !== true || b !== true) continue;
      hits.push(name);
      if (!byTag.has(name)) byTag.set(name, []);
      byTag.get(name).push(p);
    }
    hits.sort();
    categories[p] = hits;
  }
  const declarationKinds = [...byTag.keys()].sort();
  DECLARATION_TABLE = { names, categories, byTag, declarationKinds };
  return DECLARATION_TABLE;
}

const declarationKindSet = () => {
  if (!DECLARATION_SET) DECLARATION_SET = new Set(declarationTable().declarationKinds);
  return DECLARATION_SET;
};
let DECLARATION_SET = null;

const scriptKindOf = (name) => {
  switch (String(name || '').toLowerCase()) {
    case 'js': case 'javascript': case 'mjs': case 'cjs': return ts.ScriptKind.JS;
    case 'jsx': return ts.ScriptKind.JSX;
    case 'ts': case 'typescript': case 'mts': case 'cts': return ts.ScriptKind.TS;
    case 'tsx': return ts.ScriptKind.TSX;
    case 'json': return ts.ScriptKind.JSON;
    default: return ts.ScriptKind.TS;
  }
};

const langOf = (sk) => (sk === ts.ScriptKind.JS || sk === ts.ScriptKind.JSX ? 'js' : 'ts');

const scriptKindForPath = (p) => scriptKindOf(path.extname(p).slice(1).toLowerCase());

const DECLARATION_KINDS = declarationKindSet();

const lineStarts = (text) => {
  const arr = [0];
  for (let i = 0; i < text.length; i++) {
    if (text.charCodeAt(i) === 10) arr.push(i + 1);
  }
  return arr;
};

const linesOf = (sf) => (sf.__lines || (sf.__lines = lineStarts(sf.text)));

// Binary search the line table: 1-based line, 1-based column.
const posOf = (ls, offset) => {
  let lo = 0, hi = ls.length - 1;
  while (lo < hi) {
    const mid = (lo + hi + 1) >> 1;
    if (ls[mid] <= offset) lo = mid; else hi = mid - 1;
  }
  return { line: lo + 1, col: offset - ls[lo] + 1 };
};

// The declaration's own span, GROWN over its leading JSDoc and its
// decorators, so an edit that replaces it replaces what documents it too.
const spanOf = (node, sf) => {
  let start = node.getStart(sf, false);
  if (Array.isArray(node.jsDoc)) {
    for (const d of node.jsDoc) {
      if (!d) continue;
      const s = typeof d.getStart === 'function' ? d.getStart(sf, false) : d.pos;
      if (typeof s === 'number' && s >= 0 && s < start) start = s;
    }
  }
  if (Array.isArray(node.modifiers)) {
    for (const m of node.modifiers) {
      const s = m.getStart(sf, false);
      if (s < start) start = s;
    }
  }
  return { start, end: node.getEnd() };
};

const nameNodeOf = (node) => {
  if (node.name && typeof node.name.getStart === 'function') return node.name;
  const dl = node.declarationList;
  if (dl && Array.isArray(dl.declarations) && dl.declarations[0]) {
    const n = dl.declarations[0].name;
    if (n && typeof n.getStart === 'function') return n;
  }
  return null;
};

const nameTextOf = (node) => {
  const n = nameNodeOf(node);
  if (n && typeof n.getText === 'function') return n.getText();
  if (node.moduleSpecifier && typeof node.moduleSpecifier.getText === 'function') {
    return node.moduleSpecifier.getText();
  }
  if (node.expression && typeof node.expression.getText === 'function') {
    return node.expression.getText();
  }
  return '';
};

const exportedOf = (node) => {
  for (const m of node.modifiers || []) {
    const k = kindName(m.kind);
    if (k === 'ExportKeyword' || k === 'DefaultKeyword') return true;
  }
  const k = kindName(node.kind);
  return k === 'ExportDeclaration' || k === 'ExportAssignment' ||
         k === 'NamespaceExportDeclaration';
};

const childDeclarations = (node, sf) => {
  const out = [];
  const push = (k) => {
    if (!k || typeof k.kind !== 'number') return;
    if (!DECLARATION_KINDS.has(kindName(k.kind))) return;
    out.push(declOf(k, sf));
  };
  for (const key of ['members', 'statements', 'properties', 'elements']) {
    const v = node[key];
    if (Array.isArray(v)) v.forEach(push);
  }
  if (node.declarationList && Array.isArray(node.declarationList.declarations)) {
    node.declarationList.declarations.forEach(push);
  }
  return out;
};

const declOf = (node, sf) => {
  const ls = linesOf(sf);
  const { start, end } = spanOf(node, sf);
  const nn = nameNodeOf(node);
  let namePos = null;
  if (nn) {
    const s = nn.getStart(sf, false);
    const p = posOf(ls, s);
    namePos = { line: p.line, col: p.col, start: s, end: nn.getEnd() };
  }
  const row = {
    kind: kindName(node.kind),
    name: nameTextOf(node),
    'start-line': posOf(ls, start).line,
    'end-line': posOf(ls, end > start ? end - 1 : start).line,
    start,
    end,
    'name-pos': namePos,
    exported: exportedOf(node),
  };
  const members = childDeclarations(node, sf);
  if (members.length) row.members = members;
  return row;
};

const declarationsOf = (sf) => {
  const out = [];
  for (const st of sf.statements) {
    if (!DECLARATION_KINDS.has(kindName(st.kind))) continue;
    out.push(declOf(st, sf));
  }
  return out;
};

const fileNameFor = (kindNameStr, opts) => {
  if (opts && opts.path) return opts.path;
  switch (kindNameStr) {
    case 'js': return 'probe.js';
    case 'jsx': return 'probe.jsx';
    case 'tsx': return 'probe.tsx';
    case 'json': return 'probe.json';
    default: return 'probe.ts';
  }
};

const parseSource = (source, opts) => {
  const sk = scriptKindOf(opts.scriptKind || opts.lang || 'ts');
  const sf = ts.createSourceFile(fileNameFor((opts.scriptKind || opts.lang || 'ts'), opts),
                                 source, ts.ScriptTarget.Latest, true, sk);
  const ls = linesOf(sf);
  const diagnostics = [];
  for (const d of sf.parseDiagnostics || []) {
    const p = posOf(ls, d.start || 0);
    diagnostics.push({
      code: d.code || 0,
      message: ts.flattenDiagnosticMessageText(d.messageText || '', ' '),
      line: p.line,
      col: p.col,
    });
  }
  return { declarations: declarationsOf(sf), diagnostics, language: langOf(sk) };
};

// ------------------------------------------------------------------ walking

const SKIP_DIRS = new Set(['node_modules', 'dist', 'build', 'coverage', '.git']);
const SOURCE_EXTS = new Set(['.js', '.mjs', '.cjs', '.jsx', '.ts', '.mts', '.cts', '.tsx']);

const walk = (root) => {
  const out = [];
  const stack = [root];
  while (stack.length) {
    const dir = stack.pop();
    let entries;
    try { entries = fs.readdirSync(dir, { withFileTypes: true }); } catch (e) { continue; }
    for (const ent of entries) {
      const full = path.join(dir, ent.name);
      if (ent.isDirectory()) {
        if (SKIP_DIRS.has(ent.name) || ent.name.startsWith('.')) continue;
        stack.push(full);
      } else if (ent.isFile() && SOURCE_EXTS.has(path.extname(ent.name).toLowerCase())) {
        out.push(full);
      }
    }
  }
  return out.sort();
};

// The project's compiler options: the defaults a plain JS/TS tree needs,
// overlaid by root/tsconfig.json when there is one, so `paths`, `baseUrl`
// and `moduleResolution` resolve imports the way the project's own build does.
const projectOptions = (absRoot) => {
  let options = {
    allowJs: true, checkJs: false, target: ts.ScriptTarget.ES2022,
    module: ts.ModuleKind.ESNext, moduleResolution: ts.ModuleResolutionKind.Node10,
    jsx: ts.JsxEmit.Preserve, skipLibCheck: true, noEmit: true, strict: false,
  };
  const errors = [];
  const tsconfigPath = path.join(absRoot, 'tsconfig.json');
  if (fs.existsSync(tsconfigPath)) {
    const cfg = ts.readConfigFile(tsconfigPath, ts.sys.readFile);
    if (cfg.error) {
      errors.push('tsconfig.json: ' + ts.flattenDiagnosticMessageText(cfg.error.messageText, ' '));
    } else {
      const parsed = ts.parseJsonConfigFileContent(cfg.config, ts.sys, absRoot);
      options = Object.assign(options, parsed.options, { noEmit: true, allowJs: true });
    }
  }
  return { options, errors, tsconfig: fs.existsSync(tsconfigPath) };
};

const relIn = (absRoot, f) => {
  const r = path.relative(absRoot, path.resolve(f));
  return (r.startsWith('..') || path.isAbsolute(r)) ? null : r.split(path.sep).join('/');
};

// Every module specifier a file names: ES import / export-from, `import x =
// require()`, a CommonJS `require('x')` and a dynamic `import('x')`, each
// RESOLVED through the compiler's own module resolution against `options`.
const importsOf = (sf, absRoot, options) => {
  const out = [];
  const ls = linesOf(sf);
  const add = (lit, form) => {
    if (!lit || !ts.isStringLiteralLike(lit)) return;
    const spec = lit.text;
    let resolved = null;
    try {
      const r = ts.resolveModuleName(spec, sf.fileName, options, ts.sys);
      const rf = r && r.resolvedModule && r.resolvedModule.resolvedFileName;
      if (rf && !(r.resolvedModule.isExternalLibraryImport)) resolved = relIn(absRoot, rf);
    } catch (e) { /* unresolved stays null */ }
    out.push({ specifier: spec, resolved, form, line: posOf(ls, lit.getStart(sf, false)).line });
  };
  const visit = (n) => {
    if (ts.isImportDeclaration(n) || ts.isExportDeclaration(n)) {
      add(n.moduleSpecifier, ts.isImportDeclaration(n) ? 'import' : 'export-from');
    } else if (ts.isImportEqualsDeclaration(n) && ts.isExternalModuleReference(n.moduleReference)) {
      add(n.moduleReference.expression, 'import-equals');
    } else if (ts.isCallExpression(n) && n.arguments.length === 1) {
      const callee = n.expression;
      if (ts.isIdentifier(callee) && callee.text === 'require') add(n.arguments[0], 'require');
      else if (callee.kind === ts.SyntaxKind.ImportKeyword) add(n.arguments[0], 'dynamic-import');
    }
    ts.forEachChild(n, visit);
  };
  visit(sf);
  return out;
};

// Every extends / implements clause of a class or interface, the owner named
// by its span start (the same offset the declaration row carries) and the
// target RESOLVED through the type checker, aliases followed, to the
// declaration it names: its file under root and its span start, or null when
// it lives outside the root (a lib type, a package).
const heritageOf = (sf, absRoot, checker) => {
  const out = [];
  const ls = linesOf(sf);
  const target = (expr) => {
    let sym = null;
    try { sym = checker.getSymbolAtLocation(expr); } catch (e) { sym = null; }
    if (sym && (sym.flags & ts.SymbolFlags.Alias)) {
      try { sym = checker.getAliasedSymbol(sym); } catch (e) { /* keep */ }
    }
    const d = sym && sym.declarations && sym.declarations[0];
    if (!d) return null;
    const dsf = d.getSourceFile();
    const rel = relIn(absRoot, dsf.fileName);
    if (!rel || rel.startsWith('node_modules')) return null;
    let node = d;
    if (ts.isVariableDeclaration(node) && node.parent && node.parent.parent &&
        ts.isVariableStatement(node.parent.parent)) node = node.parent.parent;
    return { file: rel, start: spanOf(node, dsf).start };
  };
  const visit = (n) => {
    if ((ts.isClassDeclaration(n) || ts.isInterfaceDeclaration(n)) && n.heritageClauses) {
      const owner = spanOf(n, sf).start;
      for (const hc of n.heritageClauses) {
        const kind = hc.token === ts.SyntaxKind.ImplementsKeyword ? 'implements' : 'extends';
        for (const t of hc.types) {
          out.push({
            owner, kind,
            name: t.expression.getText(sf),
            line: posOf(ls, t.getStart(sf, false)).line,
            target: target(t.expression),
          });
        }
      }
    }
    ts.forEachChild(n, visit);
  };
  visit(sf);
  return out;
};

const indexRoot = (root) => {
  const absRoot = path.resolve(root);
  const files = [];
  const errors = [];
  const sources = walk(absRoot);
  const proj = projectOptions(absRoot);
  errors.push(...proj.errors);
  let program = null, checker = null;
  try {
    program = ts.createProgram({ rootNames: sources, options: proj.options });
    checker = program.getTypeChecker();
  } catch (e) {
    errors.push('the compiler built no program: ' + e.message);
  }
  for (const f of sources) {
    const rel = path.relative(absRoot, f).split(path.sep).join('/');
    try {
      const src = fs.readFileSync(f, 'utf8');
      const sk = scriptKindForPath(f);
      const sf = ts.createSourceFile(f, src, ts.ScriptTarget.Latest, true, sk);
      const psf = program && program.getSourceFile(f);
      files.push({
        file: rel,
        language: langOf(sk),
        declarations: declarationsOf(sf),
        imports: importsOf(psf || sf, absRoot, proj.options),
        heritage: (psf && checker) ? heritageOf(psf, absRoot, checker) : [],
      });
    } catch (e) {
      errors.push(rel + ': ' + e.message);
    }
  }
  return { files, errors, tsconfig: proj.tsconfig };
};

// --------------------------------------------------------------------- refs

// Every reference site of the declaration named at 1-based `line:col` of
// `file` under `root`, through the compiler's own LanguageService so a name
// in a string or a comment is never a site. `end-col` is END-EXCLUSIVE.
const refsOf = (root, file, name, pos) => {
  const absRoot = path.resolve(root);
  const target = path.resolve(absRoot, file);
  let options = {
    allowJs: true, checkJs: false, target: ts.ScriptTarget.ES2022,
    module: ts.ModuleKind.ESNext, moduleResolution: ts.ModuleResolutionKind.Node10,
    jsx: ts.JsxEmit.Preserve, skipLibCheck: true, noEmit: true, strict: false,
  };
  const tsconfigPath = path.join(absRoot, 'tsconfig.json');
  if (fs.existsSync(tsconfigPath)) {
    try {
      const cfg = ts.readConfigFile(tsconfigPath, ts.sys.readFile);
      if (cfg.config) {
        const parsed = ts.parseJsonConfigFileContent(cfg.config, ts.sys, absRoot);
        options = Object.assign(options, parsed.options, { noEmit: true });
      }
    } catch (e) { /* the defaults above still answer */ }
  }
  const host = {
    getScriptFileNames: () => walk(absRoot),
    getScriptVersion: () => '1',
    getScriptSnapshot: (f) =>
      (fs.existsSync(f) ? ts.ScriptSnapshot.fromString(fs.readFileSync(f, 'utf8')) : undefined),
    getCurrentDirectory: () => absRoot,
    getCompilationSettings: () => options,
    getDefaultLibFileName: (o) => ts.getDefaultLibFilePath(o),
    fileExists: ts.sys.fileExists,
    readFile: ts.sys.readFile,
    readDirectory: ts.sys.readDirectory,
    directoryExists: ts.sys.directoryExists,
    getDirectories: ts.sys.getDirectories,
  };
  const svc = ts.createLanguageService(host, ts.createDocumentRegistry());
  const program = svc.getProgram();
  if (!program) return { name, sites: [], errors: ['the compiler built no program for ' + root] };
  const sf = program.getSourceFile(target);
  if (!sf) return { name, sites: [], errors: ['the program has no source file for ' + file] };
  const offset = ts.getPositionOfLineAndCharacter(sf, pos.line - 1, pos.col - 1);
  const info = svc.getQuickInfoAtPosition(target, offset);
  if (!info) {
    return { name, sites: [], errors: ['no symbol at ' + file + ':' + pos.line + ':' + pos.col] };
  }
  const entries = svc.findReferences(target, offset) || [];
  const sites = [];
  const errors = [];
  const texts = new Map();
  const textOf = (f) => {
    if (!texts.has(f)) {
      try { texts.set(f, fs.readFileSync(f, 'utf8')); } catch (e) {
        errors.push('could not read ' + f);
        texts.set(f, '');
      }
    }
    return texts.get(f);
  };
  // An IMPORT ALIAS is a definition to the compiler too, so the def at the
  // import line is reported as a second `:def`. A rename must not treat the
  // import binding as the declaration, so a definition inside an
  // Import/Export declaration is reported as a USE.
  const insideImport = (f, offset) => {
    const fsf = program.getSourceFile(f);
    if (!fsf) return false;
    for (const st of fsf.statements) {
      const k = kindName(st.kind);
      if (k !== 'ImportDeclaration' && k !== 'ExportDeclaration' &&
          k !== 'ImportEqualsDeclaration') continue;
      const s = st.getStart(fsf, false);
      if (offset >= s && offset < st.getEnd()) return true;
    }
    return false;
  };
  const seen = new Set();
  for (const group of entries) {
    const def = group.definition || {};
    for (const ref of group.references) {
      const key = ref.fileName + ':' + ref.textSpan.start;
      if (seen.has(key)) continue;
      seen.add(key);
      const t = textOf(ref.fileName);
      const sfx = program.getSourceFile(ref.fileName);
      const ls = sfx ? linesOf(sfx) : lineStarts(t);
      const p = posOf(ls, ref.textSpan.start);
      const isDef = def.fileName === ref.fileName && def.textSpan &&
                    def.textSpan.start === ref.textSpan.start &&
                    !insideImport(ref.fileName, ref.textSpan.start);
      sites.push({
        file: path.relative(absRoot, ref.fileName),
        line: p.line,
        col: p.col,
        'end-col': p.col + ref.textSpan.length,
        text: t.substr(ref.textSpan.start, ref.textSpan.length),
        kind: isDef ? 'def' : 'use',
        confidence: 0.9,
      });
    }
  }
  return { name, sites, errors };
};

// --------------------------------------------------------------------- main

const parsePos = (args) => {
  if (args.length >= 6) return { line: Number(args[4]), col: Number(args[5]) };
  const s = String(args[4] || '1:1');
  const [l, c] = s.split(/[:,]/);
  return { line: Number(l), col: Number(c || 1) };
};

const main = () => {
  const args = process.argv.slice(2);
  switch (args[0] || '') {
    case 'version':
      return { typescript: ts.version, node: process.version, typescriptPath: require.resolve('typescript') };
    case 'vocab': {
      const t = declarationTable();
      return {
        typescript: ts.version,
        categories: t.categories,
        'declaration-kinds': t.declarationKinds,
        'probed-kinds': t.names.length,
      };
    }
    case 'parse': {
      let opts = {};
      const raw = args[1];
      if (raw) {
        if (raw.trim().startsWith('{')) {
          try { opts = JSON.parse(raw); } catch (e) {
            return { error: 'parse opts must be JSON: ' + e.message };
          }
        } else {
          opts = { lang: raw };
        }
      }
      return parseSource(fs.readFileSync(0, 'utf8'), opts);
    }
    case 'index':
      if (!args[1]) return { error: 'usage: node jsast.mjs index <root>' };
      return indexRoot(args[1]);
    case 'refs':
      if (args.length < 5) {
        return { error: 'usage: node jsast.mjs refs <root> <file> <name> <line>:<col>' };
      }
      return refsOf(args[1], args[2], args[3], parsePos(args));
    // JS-6: `check <root>` is the module's type gate (tsc --noEmit -p root
    // through this same pinned compiler); `fnshape` reads one function's
    // signature and body for the evidence entry. Both are defined below main.
    case 'check':
      if (!args[1]) return { error: 'usage: node jsast.mjs check <root>' };
      return checkRoot(args[1]);
    case 'fnshape': {
      let o = {};
      if (args[1]) {
        try { o = JSON.parse(args[1]); } catch (e) {
          return { error: 'fnshape opts must be JSON: ' + e.message };
        }
      }
      return fnShape(fs.readFileSync(0, 'utf8'), o);
    }
    default:
      return { error: 'usage: node jsast.mjs parse [json-opts] | version | vocab | index <root> | refs <root> <file> <name> <line>:<col> | check <root> | fnshape [json-opts]' };
  }
};

try {
  const answer = main();
  emit(answer && answer.error ? { error: answer.error } : { ok: answer });
} catch (e) {
  emit({ error: 'jsast failed: ' + (e && e.message ? e.message : String(e)) });
}

// ------------------------------------------------------------- check (JS-6)

// The module's TYPE gate: `tsc --noEmit -p <root>` through the pinned
// compiler, as data. Without a tsconfig.json there is no project to check
// (checkJs is off for plain JS), so the answer says it was SKIPPED rather
// than claiming a pass. Declarations hoist, so `main` above can call these.
function checkRoot(root) {
  const absRoot = path.resolve(root);
  const cfgPath = path.join(absRoot, 'tsconfig.json');
  if (!fs.existsSync(cfgPath)) {
    return { skipped: true,
             reason: 'no tsconfig.json under ' + absRoot + ': no project to type-check, and checkJs is off for plain JS' };
  }
  const diag = (d) => {
    const row = { code: d.code || 0, category: ts.DiagnosticCategory[d.category] || String(d.category),
                  message: ts.flattenDiagnosticMessageText(d.messageText || '', ' ') };
    if (d.file && typeof d.start === 'number') {
      const p = d.file.getLineAndCharacterOfPosition(d.start);
      row.file = path.relative(absRoot, d.file.fileName);
      row.line = p.line + 1;
      row.col = p.character + 1;
    }
    return row;
  };
  const host = Object.assign({}, ts.sys, { onUnRecoverableConfigFileDiagnostic: () => {} });
  const parsed = ts.getParsedCommandLineOfConfigFile(cfgPath, { noEmit: true }, host);
  if (!parsed) return { error: 'tsconfig.json could not be read: ' + cfgPath };
  const options = Object.assign({}, parsed.options, { noEmit: true });
  const program = ts.createProgram({ rootNames: parsed.fileNames, options,
                                     projectReferences: parsed.projectReferences });
  const diagnostics = parsed.errors.concat(ts.getPreEmitDiagnostics(program))
    .filter((d) => d.category === ts.DiagnosticCategory.Error)
    .map(diag);
  return { config: 'tsconfig.json', files: parsed.fileNames.length, diagnostics };
}

// One function's signature and body, as data, for the evidence entry.
// The body is an expression tree in a small closed vocabulary; anything
// outside it is {t:'unsupported', what:<SyntaxKind>} so Clojure can refuse
// it BY NAME rather than guess.
function fnShape(source, opts) {
  const sk = scriptKindOf(opts.lang || 'ts');
  const sf = ts.createSourceFile(fileNameFor(opts.lang || 'ts', {}), source,
                                 ts.ScriptTarget.Latest, true, sk);
  const text = (n) => (n ? n.getText(sf) : null);
  const expr = (e) => {
    if (!e) return { t: 'unsupported', what: 'missing' };
    const k = kindName(e.kind);
    switch (k) {
      case 'NumericLiteral': return { t: 'num', v: e.text };
      case 'BigIntLiteral': return { t: 'num', v: e.text.replace(/n$/, ''), big: true };
      case 'TrueKeyword': return { t: 'bool', v: true };
      case 'FalseKeyword': return { t: 'bool', v: false };
      case 'Identifier': return { t: 'id', name: e.text };
      case 'ParenthesizedExpression': return { t: 'paren', e: expr(e.expression) };
      case 'BinaryExpression':
        return { t: 'binary', op: ts.tokenToString(e.operatorToken.kind) || kindName(e.operatorToken.kind),
                 l: expr(e.left), r: expr(e.right) };
      case 'ConditionalExpression':
        return { t: 'cond', c: expr(e.condition), a: expr(e.whenTrue), b: expr(e.whenFalse) };
      case 'PrefixUnaryExpression':
        return { t: 'prefix', op: ts.tokenToString(e.operator), e: expr(e.operand) };
      case 'CallExpression':
        return { t: 'call', fn: kindName(e.expression.kind) === 'Identifier' ? e.expression.text : text(e.expression),
                 args: e.arguments.map(expr) };
      default: return { t: 'unsupported', what: k };
    }
  };
  const stmt = (s) => {
    const k = kindName(s.kind);
    if (k === 'ReturnStatement') return { s: 'return', e: s.expression ? expr(s.expression) : null };
    if (k === 'IfStatement') {
      const block = (b) => (b ? (kindName(b.kind) === 'Block' ? b.statements.map(stmt) : [stmt(b)]) : null);
      return { s: 'if', c: expr(s.expression), then: block(s.thenStatement), else: block(s.elseStatement) };
    }
    return { s: 'unsupported', what: k };
  };
  const shapeOf = (name, fn) => {
    const mods = (fn.modifiers || []).map((m) => kindName(m.kind));
    const body = fn.body
      ? (kindName(fn.body.kind) === 'Block' ? { block: fn.body.statements.map(stmt) } : { expr: expr(fn.body) })
      : null;
    return {
      name,
      kind: kindName(fn.kind),
      async: mods.includes('AsyncKeyword'),
      generator: !!fn.asteriskToken,
      typeParams: (fn.typeParameters || []).length,
      returnType: text(fn.type),
      params: fn.parameters.map((p) => ({
        name: kindName(p.name.kind) === 'Identifier' ? p.name.text : null,
        pattern: kindName(p.name.kind) !== 'Identifier' ? text(p.name) : null,
        type: text(p.type),
        optional: !!p.questionToken,
        rest: !!p.dotDotDotToken,
        default: !!p.initializer,
      })),
      body,
    };
  };
  const found = [];
  const visit = (n) => {
    const k = kindName(n.kind);
    if ((k === 'FunctionDeclaration' || k === 'MethodDeclaration') && n.name) {
      found.push(shapeOf(n.name.getText(sf), n));
    } else if (k === 'VariableStatement') {
      for (const d of n.declarationList.declarations) {
        const ik = d.initializer && kindName(d.initializer.kind);
        if ((ik === 'ArrowFunction' || ik === 'FunctionExpression') && kindName(d.name.kind) === 'Identifier') {
          found.push(shapeOf(d.name.text, d.initializer));
        }
      }
    } else if (k === 'ClassDeclaration') {
      n.members.forEach(visit);
    }
  };
  sf.statements.forEach(visit);
  const want = opts.name ? found.filter((f) => f.name === opts.name) : found;
  return { fn: want[0] || null, diagnostics: (sf.parseDiagnostics || []).length };
}
