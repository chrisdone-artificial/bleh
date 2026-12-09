# bleh

Haskell definitions recorded as **metadata only**. An LLM implements them on
demand; the code is stored in SQLite, keyed by each definition's input hash.

## Setup

    direnv allow          # or: nix develop
    cabal build
    nix build             # wrapped binary, with a ghc that has QuickCheck

## File format (`bleh.defs`)

Blocks separated by `---`, each made of `key: value` lines. Keys may repeat.
A line that starts with whitespace continues the previous value. Lines that
start with `#` are comments.

| key                  | meaning                                                         |
|----------------------|-----------------------------------------------------------------|
| `system-uuid`        | identity; filled in automatically if blank                      |
| `system-input-hash`  | sha256 of all metadata + uuid/output hash of each dependency    |
| `system-output-hash` | sha256 of the generated module source (blank = not implemented) |
| `system-main`        | `true`: this definition is the program's `Main`                 |
| `system-dep`         | explicit dependency uuid (added automatically from code refs)   |
| `hs-type`            | type of `it`                                                    |
| `hs-property-check`  | QuickCheck property; a function that takes `it` first           |
| `meta-title`, `meta-desc` | searchable text                                            |

Dependencies are explicit `system-dep` entries, plus any `M_<uuid>`
reference in the metadata or the code. They form a Merkle DAG, and cycles are
rejected. When metadata or a dependency's output hash changes, the input hash
changes too, so the stored implementation no longer matches and the
definition (and everything that depends on it) shows as unimplemented. To
re-approve, implement it again; with no code given, the last implementation is
re-used.

## Generated code

Each definition becomes `output/<uuid>/<output-hash>.hs`, containing
`module M_<uuid_with_underscores> (it)`. Dependencies are imported qualified,
so code refers to them as `M_<uuid>.it`. The stored implementation is a module
body that defines `it`. `import` lines and LANGUAGE pragmas in it are moved to
the right place. If there is no `it ::` line, the signature comes from
`hs-type`.

## CLI

    bleh refresh                         # assign uuids, rehash, sync db
    bleh add -t TITLE -d DESC --type T -p PROP [--main] [--dep UUID] [--field k=v]
    bleh implement UUID [FILE]           # code from FILE or stdin
    bleh search PATTERN | show UUID
    bleh hs-type-check [UUID]
    bleh hs-property-check [UUID]
    bleh hs-compile [UUID]               # main -> output/bin/<uuid>
    bleh hs-run UUID [INPUT...]
    bleh mcp                             # MCP server on stdio

Global options: `--file bleh.defs --db bleh.db --output output --ghc PATH`.
`BLEH_GHC` also sets the ghc. Uuids can be given as unique prefixes.

## MCP

    claude mcp add bleh -- /path/to/bleh --file /abs/path/bleh.defs --db /abs/path/bleh.db --output /abs/path/output mcp

Tools: `add-definition`, `update-definition`, `implement-definition`,
`search`, `lookup-uuid`, `lookup-hash`, `show-definition`, `hs-type-check`, `hs-property-check`,
`hs-compile`, `hs-run`.
