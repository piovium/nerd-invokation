# Nerd Invokation

OCaml rewrite of [Genius Invokation TCG Simulator](https://github.com/piovium/genius-invokation) (`@gi-tcg/*`).

## License

This project is licensed under the **GNU Affero General Public License v3.0 (AGPL-3.0-or-later)** — see [LICENSE](LICENSE).
Upstream TypeScript implementation: <https://github.com/piovium/genius-invokation>.

## Quickstart

```sh
mise install
dune pkg lock
dune build
dune runtest
```

## Status

- **M0**: Repository, `mise` + Dune package management toolchain, OCaml compiler & LSP/formatter setup
- **M1**: `typings` (Protobuf), `utils`, `core/base`, `core/query`
- **M2**: `core/engine`, `core/runtime`, `core/game` (OCaml 5 Effects), sample cards, Wasm & C FFI prototypes
