# AGENTS.md

## Overview

A VHDL language server and analysis toolchain in a Rust workspace.
There are two independent stacks.

- **Legacy stack:** `vhdl_lang` → `vhdl_ls`. `vhdl_lang` has its own tokenizer, parser and AST (`vhdl_lang/src/syntax/`, `vhdl_lang/src/ast/`) plus semantic analysis (`vhdl_lang/src/analysis/`, `named_entity/`). `vhdl_ls` is the LSP server built on it. `vhdl_lang` does not use `vhdl_syntax`. This is the stack that is currently live.
- **New stack:** `vhdl_syntax` → `vhdl-lint`, `vhdl-dump-ast`. `vhdl_syntax` is a lossless green/red concrete syntax tree library (tokenize, parse, inspect, rewrite, build). `vhdl-lint` is a linter on top of it. It is published on crates.io but not yet ready for production use.
- Build-time only crates (not in `default-members`): `vhdl_lang_macros`, `vhdl_lint_macros` (derive for lint rule docs), `vhdl-lint-docs`, `xtask`.
- `vhdl_libraries/` holds the standard VHDL libraries (`std`, `ieee`, …) that `vhdl_ls`/`vhdl_lang` load at runtime; release binaries ship it alongside the executable.

## Commands

```sh
cargo build                                   # default members
cargo test -p vhdl_syntax                     # tests for one crate
cargo test -p vhdl_lang analysis::tests::visibility   # filter by test path
cargo fmt --all -- --check
cargo clippy --all-targets --all-features -- -D warnings   # CI runs this per crate
```

Snapshot tests (`vhdl_syntax` parser, `vhdl-lint`, xtask generators) use `insta`; accept changed snapshots with `INSTA_UPDATE=always cargo test -p <crate>` (or `cargo insta review`).

`xtask` (alias in `.cargo/config.toml`):

- `cargo xtask codegen [--check]` — regenerate `vhdl_syntax/src/syntax/generated/` from the grammar. CI fails if generated code is stale.
- `cargo xtask lint-docs [--check]` — regenerate the vhdl-lint book rule pages (`vhdl-lint/book/src/rules/`) from rule doc comments. CI fails if stale.
- `cargo xtask diff-grammar [--production X] [--exact]` — compare the modelled grammar against the unmodified LRM grammar.

Fuzzing lives in `fuzz/` (separate manifest, `cargo fuzz run parser ...`).

## vhdl_syntax architecture

- **Grammar is the source of truth.** `xtask/doc/vhdl-08-modified.ungram` (ungrammar format) describes the syntax as modelled; `xtask/doc/vhdl-08.ungram` is the unmodified LRM grammar for comparison. `xtask/src/model/` reads it; `xtask/src/generate/` emits node kinds, typed syntax node accessors, builders, metadata and validation tables into `vhdl_syntax/src/syntax/generated/`. Never hand-edit generated files — change the `.ungram` (and xtask if needed) and run `cargo xtask codegen`. Labels (`label:X`) in the grammar rename generated accessors; labelled groups become their own nodes.
- **Parser** (`vhdl_syntax/src/parser/`): hand-written recursive descent, one file per LRM area in `productions/`, emitting events into a green-tree builder via `start_node`/`expect_token`/`end_node`. Error recovery is in `error_recovery.rs`. Parser output must match the generated grammar: `parser/test_utils.rs::to_test_text` runs `validate()` on the produced tree and panics on missing/extraneous children, so parser changes and grammar changes go together.
- **Trees** (`syntax/`): `green.rs` immutable storage, `node.rs` red nodes, `rewrite.rs` rewriting API, `builder.rs` programmatic construction, `validate/` structural validation against the grammar. Whitespace/comments are trivia attached to tokens.
- `tokens/` lexer, `text/` + `latin_1.rs` handle Latin-1 source text; `standard.rs` selects the VHDL standard.
- Usage examples in `vhdl_syntax/examples/`; benchmarks in `vhdl_syntax/benches/`.

## vhdl-lint architecture

- Rules live in `vhdl-lint/src/rule/` (one file per rule, registered in `registry.rs`). Every rule must derive the docs trait from `vhdl_lint_macros`; its doc comment becomes the book page and `--explain <CODE>` output. ```vhdl``` blocks in rule docs must carry tags `vhdl,<construct>,<compliant|non-compliant>`. Rule names are the kebab-case of the type name and must be unique.
- After adding/changing a rule's docs, run `cargo xtask lint-docs`.
- Config (`config.rs`) supports per-file overrides; output via `diagnostic.rs`/`sarif.rs`; autofixes in `fix/`.

## vhdl_lang / vhdl_ls architecture

- `vhdl_lang`: `syntax/` (parser) → `ast/` → `analysis/` (name resolution, type checking, overload resolution; one file per construct) with results recorded in `named_entity/`. `project.rs` drives multi-library analysis configured from `vhdl_ls.toml`; `config.rs` parses that file. Diagnostics and error codes live in `data/`. Additional lints (dead code, sensitivity lists) in `lint/`.
- Semantic tests are in `vhdl_lang/src/analysis/tests/` and use helpers from `util.rs` (build a small project from VHDL snippets and assert diagnostics).
- `vhdl_ls`: LSP server; request handlers are split by feature in `src/vhdl_server/`.

## Conventions

- Every source file starts with the MPL-2.0 license header (copy it from a neighbouring file).
- Commit messages use Conventional Commits with crate scope, e.g. `fix(vhdl_syntax): ...`, `feat(vhdl_ls,vhdl_lang): ...`. Releases are driven by `release-plz`.
- Keep one commit per logical change: amend follow-up fixes (typos, review feedback) into the commit they belong to instead of adding commits like `fix(vhdl_syntax): typo` on top of `feat(vhdl_syntax): foo`. A PR may still contain several commits if it contains several logical changes.
- Keep code comments concise. Don't overexplain.

## Pull requests

- PRs with more than 750 changed lines must be split into smaller, logically self-contained PRs; otherwise they risk being closed.
- Don't meet the limit by cutting tests, compressing code in hacky ways or similar tricks. Split the work instead.
- Follow [AI_POLICY.md](AI_POLICY.md). Remind the user to disclose AI usage in the PR description when the policy requires it.
