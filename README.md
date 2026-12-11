# bleh

Haskell and TypeScript definitions recorded as **metadata only**. An LLM
implements them on demand; the code is stored in SQLite, keyed by each
definition's input hash. TypeScript definitions can be React apps, built into a
self-contained HTML page.

## Setup

    direnv allow          # or: nix develop
    cabal build
    nix build             # wrapped binary, with a ghc that has QuickCheck, and deno

The dev shell sets `BLEH_GHC` and `BLEH_DENO`. Deno fetches npm packages
(react, fast-check) into its cache on first use and pins them in
`output/deno.lock`.

## File format (`bleh.defs`)

Blocks separated by `---`, each made of `key: value` lines. Keys may repeat.
A line that starts with whitespace continues the previous value. Lines that
start with `#` are comments.

| key                  | meaning                                                         |
|----------------------|-----------------------------------------------------------------|
| `system-uuid`        | identity; filled in automatically if blank                      |
| `system-input-hash`  | sha256 of all metadata + uuid/output hash of each dependency    |
| `system-output-hash` | sha256 of the generated module source (blank = not implemented) |
| `system-lang`        | `haskell` (default) or `typescript`; repeat it for a polyglot   |
| `system-main`        | `true`: this definition is the program's `Main`                 |
| `system-dep`         | explicit dependency uuid (added automatically from code refs)   |
| `hs-type`            | type of `it`                                                    |
| `hs-property-check`  | QuickCheck property; a function that takes `it` first           |
| `ts-type`            | TypeScript type of `it`; `it` is checked against it             |
| `ts-property-check`  | TypeScript function taking `it` (see below)                     |
| `ts-target`          | TypeScript main: `web` (default, a React component) or `cli`    |
| `meta-title`, `meta-desc` | searchable text                                            |

Dependencies are explicit `system-dep` entries, plus any `M_<uuid>`
reference in the metadata or the code. They form a Merkle DAG, and cycles are
rejected. A dependency must support every language of the definition that
uses it.
When metadata or a dependency's output hash changes, the input hash
changes too, so the stored implementation no longer matches and the
definition (and everything that depends on it) shows as unimplemented. To
re-approve, implement it again; with no code given, the last implementation is
re-used.

## Checked implementations

An implementation is only stored if it passes its checks. In each of the
definition's languages, `implement` type checks it with its dependencies, then
runs its property checks (if it has any). If any check fails, the
implementation is rejected and nothing changes: no output hash is assigned, a
previous implementation stays in place, and the error carries the compiler or
property output. The dependencies must already be implemented, so a definition
can't be implemented on top of a dirty one. Re-approving (no code) runs the
checks again.

Each definition should be small: one function or value with a narrow job, so
its checks finish in seconds. Running a definition's property checks is
limited to `--check-timeout` seconds (default 30); building the harness and
type checking are not, so a heavy dependency or deno's first package download
doesn't count. Checks that take longer fail, in `implement` and in
`hs-property-check`/`ts-property-check` alike, with a message to make the
properties cheaper or split the definition. `implement` reports how long each
check took.

When an accepted implementation changes a definition's output hash, all of its
dependents, direct and transitive, lose their output hashes in `bleh.defs`.
They are now dirty. `implement` lists them (MCP: `dirty_dependents`) so they
can be re-implemented or re-approved, dependencies first.

## Generated code

Each definition becomes `output/<uuid>/<output-hash>.hs`, containing
`module M_<uuid_with_underscores> (it)`. Dependencies are imported qualified,
so code refers to them as `M_<uuid>.it`. The stored implementation is a module
body that defines `it`. `import` lines and LANGUAGE pragmas in it are moved to
the right place. If there is no `it ::` line, the signature comes from
`hs-type`.

## TypeScript

A definition with `system-lang: typescript` becomes
`output/<uuid>/<output-hash>.ts`. Its code is a module body that defines `it`
(`const it = ...`, `function it(...)`); bleh exports it, and checks it against
`ts-type` if given. Dependencies are imported as `M_<uuid>`, so code refers to
them as `M_<uuid>.it`, as in Haskell. Code is plain `.ts`: React is written with
`React.createElement`, never JSX.

`output/deno.json` maps bare imports: `react`, `react-dom/client`,
`react-dom/server` and `fast-check`. Other `npm:` and `jsr:` specifiers work
too. TypeScript is strict.

A `ts-property-check` is a function taking `it`. It may return a fast-check
property (run 100 times), a boolean, or nothing (it passes unless it throws),
or a promise of one of those. `fc`, `React` and `renderToStaticMarkup` are in
scope, as are the definition's dependencies:

    ts-property-check: (f) => fc.property(fc.array(fc.integer()), (xs) => f(f(xs)).length === f(xs).length)
    ts-property-check: (App) => renderToStaticMarkup(React.createElement(App)).includes("0 items")

Main definitions:

- `ts-target: web` (the default): `it` is a React component with no props.
  `ts-compile` bundles it, with React, into `output/web/<uuid>/index.html`, a
  single page that opens from disk.
- `ts-target: cli`: `it` is `(args: string[]) => void | Promise<void>`, run by
  `ts-run` with the inputs as arguments.

`ts-run` on any other definition applies `it` to the inputs, which are
TypeScript expressions, and prints the result; a React element is rendered to
HTML. Code runs under deno with no permissions except reading `NODE_ENV`.

## Polyglot definitions

A block with several `system-lang` entries is polyglot. Its implementation is a
single self-contained expression that must be valid in every one of its
languages: literals, arithmetic, references to other polyglot definitions
(`M_<uuid>.it` means the same in both). Nothing is translated: bleh wraps the
expression for each language and each compiler checks it.

    system-lang: haskell
    system-lang: typescript
    hs-type: Int
    ts-type: number
    hs-property-check: \n -> n > 0
    ts-property-check: (n) => n > 0

with the implementation `4 * 1024` becomes `it :: Int; it = 4 * 1024` in
`<output-hash>.hs` and `export const it: number = (4 * 1024);` in
`<output-hash>.ts`. Definitions in either language can depend on it, so one
value is shared by a Haskell program and a TypeScript one. A polyglot
definition can't be a `system-main`. With `add`, give the languages as
`--lang haskell,typescript` and the per-language types and properties as
`--field` (MCP: `extra`).

## Example: the viewer

`viewer/` is a bleh store holding an app built from both languages: a viewer
for its own `bleh.defs`. The Haskell server (warp, sqlite-simple) serves the
page, the file, and each definition's implementation read from `bleh.db`. The
React front end highlights the file; clicking an output hash shows that
definition's code. A polyglot definition, `preview limit` (`4 * 1024`), is
shared by both: the server refuses to send an implementation longer than it,
and the front end shows the limit and reports a refused preview.

![The bleh viewer showing viewer/bleh.defs](viewer/screenshot.png)

    cd viewer
    bleh ts-compile                          # build the front end
    bleh hs-compile                          # build the server
    ./output/bin/ccf65beb-6bed-4ca4-98ef-9eb7887d3008 8089   # open http://localhost:8089/

## Example: the graph

`graph/` is another bleh store with the same stack: a dependency graph of all
the blocks of a store, drawn with React Flow and laid out with dagre. Each
block shows its languages, full title, and 10-character uuid and hashes; its
description expands, and clicking its output hash opens the implementation in
a pop-up dialog. The Haskell server reads everything from `bleh.db`, so it can
show any store. The header names the store's directory.

![The bleh graph showing graph/'s own dependency graph](graph/screenshot.png)

    cd graph
    bleh ts-compile && bleh hs-compile
    ./output/bin/ce4d79f1-0963-43cf-aecf-e77382f75762 8090                  # this store
    ./output/bin/ce4d79f1-0963-43cf-aecf-e77382f75762 8091 ../viewer/bleh.db # the viewer's

## CLI

    bleh refresh                         # assign uuids, rehash, sync db
    bleh add -t TITLE -d DESC [--lang typescript] --type T -p PROP [--main] [--target web|cli] [--dep UUID] [--field k=v]
    bleh implement UUID [FILE]           # code from FILE or stdin; checked before it is stored
    bleh search PATTERN | show UUID
    bleh hs-type-check [UUID]
    bleh hs-property-check [UUID]
    bleh hs-compile [-v] [UUID]          # main -> output/bin/<uuid>
    bleh hs-run UUID [INPUT...]
    bleh ts-type-check [UUID]
    bleh ts-property-check [UUID]
    bleh ts-compile [-v] [UUID]          # web main -> output/web/<uuid>/index.html
    bleh ts-run UUID [INPUT...]
    bleh mcp                             # MCP server on stdio

`-v` (`--verbose`) echoes each ghc or deno command line to stderr, then its
output. GHC also gets `-ddump-timings` (time and allocation per phase and
module) instead of `-v0`; deno runs without `--quiet`.

Global options: `--file bleh.defs --db bleh.db --output output --ghc PATH --deno PATH --check-timeout 30`.
`BLEH_GHC` and `BLEH_DENO` also set them. Uuids can be given as unique prefixes.

## MCP

    claude mcp add bleh -- /path/to/bleh --file /abs/path/bleh.defs --db /abs/path/bleh.db --output /abs/path/output mcp

Tools: `add-definition`, `update-definition`, `implement-definition`,
`search`, `lookup-uuid`, `lookup-hash`, `show-definition`, `hs-type-check`, `hs-property-check`,
`hs-compile`, `hs-run`, `ts-type-check`, `ts-property-check`, `ts-compile`,
`ts-run`. `add-definition` and `update-definition` take `language` and `target`;
`type` and `property_checks` go to the keys of the definition's language.
