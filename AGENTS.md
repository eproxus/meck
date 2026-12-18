# AGENTS.md

Meck is a mocking library for Erlang.

## Commands

Run checks and tests through `mise`:

- `mise run test`: Run the EUnit test suite.
- `mise run format`: Format Erlang files and `mise.toml`.
- `mise run verify`: Run compilation, formatting, Xref, Dialyzer, ELP,
  eqWAlizer, and linters.
- `mise run lint`: Run Markdown, YAML, GitHub Actions, and `mise.toml` checks.

## Conventions

- Follow [CONTRIBUTING.md](CONTRIBUTING.md) for code style and commit messages.
- Update [CHANGELOG.md](CHANGELOG.md) under `## [Unreleased]` in the same commit
  as code changes such as features or fixes.
- Run `mise run verify` and `mise run test` before finishing changes.
