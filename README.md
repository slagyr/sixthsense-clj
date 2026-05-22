# sixthsense-clj

`sixthsense-clj` is a Clojure dead-code finder.

The goal is to report:
- unused private vars and functions
- unused public vars across the repo
- unused namespaces and `:require` entries
- unreachable branches and expressions
- production code exercised by tests but not referenced from production code

## Status

This initial commit sets up the project structure, CLI entrypoints, and tests.
The analysis engine is the next step.

## Usage

```bash
clj -M:sense --help
bb sense --help
```

## Development

```bash
clj -M:spec
bb spec
```
