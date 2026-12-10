# Nerd Invokation

OCaml rewrite of [Genius Invokation TCG Simulator](https://github.com/piovium/genius-invokation) (`@gi-tcg/*`).

## License

This project is licensed under the **GNU Affero General Public License v3.0 (AGPL-3.0-or-later)** — see [LICENSE](LICENSE).
Upstream TypeScript implementation: <https://github.com/piovium/genius-invokation>.

## Packages

- `packages/typings` (`nerd_invokation.typings`): Protobuf schemas (`ocaml-protoc-plugin`), common enums, dice requirements, decks
- `packages/utils` (`nerd_invokation.utils`): Dice solver and shared utilities
- `packages/core` (`nerd_invokation.core`): Base types, S-expr query AST/evaluator, registry, Protobuf IO, OCaml 5 effect-based engine (`Game`, `Step_runner`, `Skill_resolver`, `Event_batch`, `Action_previewer`), card DSL (`Card_dsl`), and sample characters/cards (`Sample_cards`)
- `packages/wasm`: `wasm_of_ocaml` target exporting `nerdInvokation` JS API (`Protobuf` bytes + JSON summary)
- `packages/ffi`: C FFI (`include/gitcg/gitcg.h`, C shim, native test executable)
- `packages/test`: Alcotest, QCheck, and `ppx_expect` test suites

## Quickstart

```sh
mise install
mise exec -- dune build
mise exec -- dune build packages/wasm/nerd_wasm.bc.wasm.js
mise exec -- dune runtest
mise exec -- dune fmt
```

## Status

- **M0 (Done)**: Repository, `mise` + Dune package management toolchain (`OCaml 5.5.2`), `ocamllsp`, and `ocamlformat`
- **M1 (Done)**: `typings` (Protobuf), `utils`, `core` base/query/registry/IO modules and tests
- **M2 (Done)**: Complete `core` game engine & effects loop, `Card_dsl` + `Sample_cards`, `wasm_of_ocaml` JS/Protobuf bridge, C FFI + C test, and M2 Alcotest/QCheck/`ppx_expect` verification
