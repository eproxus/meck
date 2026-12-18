# Contributing to Meck

1. [License](#license)
2. [Code of Conduct](#code-of-conduct)
3. [Reporting a bug](#reporting-a-bug)
4. [Requesting or implementing a feature](#requesting-or-implementing-a-feature)
5. [Submitting your changes](#submitting-your-changes)
    1. [Code style](#code-style)
    2. [Committing your changes](#committing-your-changes)
    3. [Pull requests and branching](#pull-requests-and-branching)
    4. [Credits](#credits)

## License

Meck is licensed under the [Apache License 2.0](LICENSE).

## Code of Conduct

This project adheres to the Contributor Covenant
[code of conduct](CODE_OF_CONDUCT.md). Report unacceptable behavior to
`meck at alind dot io`.

## Reporting a bug

Search existing [issues](https://github.com/eproxus/meck/issues) first. If a
similar issue exists, add to the discussion there instead.

Open a new report using the
[bug report template](https://github.com/eproxus/meck/issues/new?template=bug_report.yml).
Include Erlang/OTP and Meck versions and steps to reproduce the problem.

If a contribution fixes a bug, include tests that demonstrate the issue and
prevent regressions.

## Requesting or implementing a feature

Before requesting or implementing a new feature:

- Search open and closed [issues](https://github.com/eproxus/meck/issues) to
  check if it is already in progress or rejected.
- Verify the behavior on the latest release or `main`.

Open a
[feature request](https://github.com/eproxus/meck/issues/new?template=feature_request.yml)
with the motivation, an example use case, and why the feature belongs in Meck.

Include tests covering any new feature.

## Submitting your changes

### Code style

- Format Erlang files and `mise.toml` with `mise run format` (`erlfmt` with an
  80-character line limit and `mise fmt`).
- Export functions one by one in separate `-export` attributes.
- Document added or changed external API functions with `-doc` attributes in
  Markdown.
- Add type specifications where appropriate.
- Run `mise run verify` and `mise run test` before submitting.

### Committing your changes

Merging to `main` is usually preceded by a squash.

Commit messages and pull request titles must follow
[Conventional Commits](https://www.conventionalcommits.org) (for example
`feat:`, `fix:`, `docs:`, `test:`, `chore:`). Keep the subject line within 50
characters, in imperative mood, without a trailing period.

Wrap body lines at 72 characters and explain why the change was made.

Update [CHANGELOG.md](CHANGELOG.md) under `## [Unreleased]` in the same commit
as code changes such as features or fixes.

### Pull requests and branching

Keep pull requests small and focused on one change.

During review, send edits as individual commits to allow incremental review
before the final squash or rebase.

### Credits

Meck has been improved by
[many contributors](https://github.com/eproxus/meck/graphs/contributors).
