# hive-shape-js

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-js.svg)](https://clojars.org/io.github.hive-agi/hive-shape-js)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-js)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-js/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-js/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-js/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The JavaScript and TypeScript half of the shape substrate: **JS and TS as
data**.

Two `LangTier`s for [hive-shape](https://github.com/hive-agi/hive-shape),
`:javascript` (js, mjs, cjs, jsx) and `:typescript` (ts, mts, cts, tsx), from
one library. Mount it and hive-carto can read, address, edit, index and find
the references of JS/TS the way it already does Clojure.

    hive.shape.js  ->  hive.shape  ->  (hive.carto)

Leaf lib: depends DOWN on hive-shape, never on hive-carto. Carto reaches these
tiers through hive-shape's registry, so adding JS and TS needed **no edit to
hive-carto at all**; `dev/carto_probe.clj` measures exactly that.

## Install

```clojure
io.github.hive-agi/hive-shape-js {:mvn/version "0.2.1"}
```

## Status

`:experimental`. Measured with node v22.22.1 and TypeScript 5.9.3, the
helper's pinned compiler:

| | |
|---|---|
| TCK, both tiers | descriptor 6/6, behaviour 19/19, module 10/10, **0 skipped**, `:ok true` |
| Suite | 105 tests, 762 assertions, 0 failures |
| Index, `test/golden/tsmod` | 23 nodes, 13 edges (imports, inherits, defines-method), 0 errors |
| Refs, `src.shapes.shape/Base` | 9 sites, 1 def, none in a string or comment |
| Round trip | 36 lib `.d.ts` files (514 declarations) plus 9 hand fixtures, byte-exact |
| Carto e2e (`dev/carto_probe.clj`) | read-form, write-form, insert-form land on a `.ts` file, `verified? true` |

hive-shape's TCK defines no `:pattern/*` law, so `rewrite/pattern` is measured
by its own PatternAnswer tests only.

## Four ways JS/TS is not Go or Python

**One compiler, two languages, script kind as data.** The TypeScript compiler
API parses both. A `.jsx` and a `.ts` file differ by the script kind handed to
the parser (the extension, or `opts :lang`), never by a second code path. Each
tier still names its own `:index` entry, because an index answer states its
language and a shared entry cannot tell which tier asked.

**There is no canonical formatter, so the oracle is the parser.** Unlike Go
(`gofmt`), `:formatter` is nil, as in Python. An edit verifies when the result
has zero SYNTACTIC diagnostics; a replacement may change the declaration's
kind. prettier, biome and `deno fmt` get their say in `:check`, named when
they refuse and never reported as passing when absent, and `deno fmt` only
on a root with a `deno.json`. An edit called without a script kind (the
contract arity) is parsed as TypeScript, and as TSX when TypeScript rejects
it, so a `.jsx` or `.tsx` buffer edits through carto too.

**Extents come from the AST, and members are declarations.** `getStart` /
`getEnd`, grown over the leading JSDoc and decorators, so an extent is
measured like Python's and not inferred like Go's. Unlike both, a class,
interface, enum or namespace MEMBER is an addressable declaration of its own,
and each overload signature is its own declaration.

**References come from the LanguageService, not from text.** Go and Python
refs are lexical; here `refs` asks `ts.LanguageService` for the symbol's
references, so a name in a string or a comment is never a site, an aliased
import binding whose text differs is not one, and every site states a
`:confidence`. Imports resolve through `tsconfig` paths, index files and
relative specifiers, ESM and CommonJS alike.

## The analyzer helper

`resources/jsast/jsast.mjs` runs on node against a PINNED TypeScript
(`resources/jsast/package-lock.json`). On first use the library stages the
helper into `~/.cache/hive-shape-js/<key>` and runs `npm ci` there (offline
first), so the compiler is the locked one and never whatever happens to be
global. Every later call reuses the staged copy. Without node, every entry
answers a named refusal and every `^:toolchain` test passes UNMEASURED and
says so; CI therefore installs node (`.github/workflows`).

## Use

    clojure -M:test                # the suite (needs node for the toolchain tests)

    (require '[hive-shape.lang.registry :as tiers]
             '[hive-shape-js.descriptor :as d])
    (run! tiers/register! (vals d/descriptors))

Or mount the `hive.shape.js` IAddon and let the host do it: its
`initialize!` registers both tiers all-or-nothing, its `shutdown!` retracts
only what it registered, and its health names the node and TypeScript it
found.

The end-to-end probe against a real hive-carto, in a throwaway JVM that opens
no port and edits only a temp copy of `test/golden/tsmod`:

    clojure -Sdeps '{:deps {io.github.hive-agi/hive-carto {:local/root "../hive-carto"}
                            io.github.hive-agi/hive-shape {:local/root "../hive-shape"}}}' \
            -M:dev -m carto-probe

## Mount

Add this one line to the `:deps` of `hive-mcp/local.deps.edn` (the operator's
gitignored runtime config) and restart the runtime:

    ;; JavaScript + TypeScript tiers (hive.shape.js addon); needs node on PATH
    io.github.hive-agi/hive-shape-js {:local/root "../hive-shape-js"}

The addon manifest (`resources/META-INF/hive-addons/hive-shape-js.edn`) is
found on the classpath; nothing else is configured.

## Stated limits

- **Verify is syntactic.** The compiler parses TS annotations in a `.js` file
  and reports them only as program diagnostics (TS8010), which `check` owns.
- **`number` is a double.** The evidence contract of a `number` function is
  `:double`, never a natural; only `bigint` reaches the kernel's integers.
  JavaScript states no types, so a `.js` function has no contract (its body
  still lowers).
- **Carto addresses MEMBERS by qn only.** Carto's bare-name route sees the
  top-level declarations `:parse` answers, and its positional route proves a
  line by parsing the extent's text alone, which a class member is not. So
  `write-form :file x.ts :target-line <member line>` is refused by carto
  (the probe shows it), while the tier itself edits members (the edit tests
  and the tck run them). Whether an INDEXED member qn such as
  `src.shapes.shape/Base.describe` reaches it through a live carto index is
  not yet measured: the probe binds no index.
- **Single-file re-index.** After a carto write only the written file's rows
  are refreshed; a sibling whose edges changed waits for the next `auto`.
- **Imports are ES imports.** CommonJS `require` is refused by name, never
  half-edited. A declaration with a comment inside its braces or with import
  attributes (`with { type: 'json' }`) is left alone by binding edits; a
  bare-module removal still drops it. `export ... from` is not an import.
- **One node process per call.** Each parse, index, refs and edit starts the
  helper afresh (about 0.3 s to 2 s); nothing is cached across calls, and a
  refs call indexes the root again to resolve its id.

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
