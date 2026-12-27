# Contributing to the Arizona website

1. [Setup](#setup)
1. [Workflow](#workflow)
1. [License](#license)
1. [Reporting a bug](#reporting-a-bug)
1. [Requesting or implementing a feature](#requesting-or-implementing-a-feature)
1. [Submitting your changes](#submitting-your-changes)
   1. [Code Style](#code-style)
   1. [Committing your changes](#committing-your-changes)
   1. [Pull requests and branching](#pull-requests-and-branching)
   1. [Credits](#credits)

## Setup

See `.tool-versions` for the required Erlang/OTP, rebar3 and Node.js versions
(install via [mise](https://mise.jdx.dev/) or
[asdf](https://asdf-vm.com/)).

`make preview` also needs Python 3.

```bash
git clone https://github.com/arizona-framework/arizona_website.git
cd arizona_website
make dist
```

## Workflow

- **`make dist`** -- builds the CSS and the pages into `dist/`.
- **`make preview`** -- serves `dist/` at <http://localhost:8000>.

Commit the rebuilt `dist/` and `priv/static/assets/app.css` with your change:
`dist/` is what gets deployed, and CI does not notice a forgotten rebuild.
How to write a docs page is in the [README](README.md#writing-docs).

## License

The Arizona website is licensed under the [Apache License Version 2.0](LICENSE.md), for all code.

## Reporting a bug

No software is perfect, and this has bugs.

Bugs can be reported via
[GitHub issues: bug report](https://github.com/arizona-framework/arizona_website/issues/new?template=bug_report.md).

Some contributors and maintainers may be unpaid developers working on the Arizona website, in their own time,
with limited resources. We ask for respect and understanding, and will provide the same back.

## Requesting or implementing a feature

Before requesting or implementing a new feature, do the following:

- search, in existing [issues](https://github.com/arizona-framework/arizona_website/issues) (open or closed),
whether the feature might already be in the works, or has already been rejected,
- make sure you're using the latest code.

If this is done, open up a
[GitHub issues: feature request](https://github.com/arizona-framework/arizona_website/issues/new?template=feature_request.md).

We may discuss details with you regarding the implementation, and its inclusion within the project.

## Submitting your changes

### Code Style

- run `rebar3 fmt` (CI checks it): `erlfmt` enforces no trailing whitespace, 4-space
  indentation, and a 100-character soft line limit
- write small functions whenever possible, and use descriptive names for functions and variables
- comment tricky or non-obvious decisions made to explain their rationale
- prefer modern OTP idioms — sigils for binary literals (`~"..."`),
  triple-quoted multi-line strings (`"""..."""`), `maybe` expressions
  for nested case chains, body recursion (cons on the way out) over
  `lists:reverse(Acc)`, binary keys for wire-derived data (no
  `binary_to_atom` on parsed names)

### Committing your changes

Pull requests are squash-merged into `main`.

Commit messages use a plain imperative subject line — no
`feat:`/`fix:`/`chore:` semantic prefixes. Subject only, no body
unless the change genuinely needs explanation (a one-line subject
beats a paragraph of preamble).

While it's OK (and expected) for your commit messages to relate the
*why* of a given change, be aware that the final commit (the merge
one) will be the PR title — so make it specific. This also helps
automated changelog generation.

### Pull requests and branching

Work on a branch of your fork, and open the pull request against `main`.

All fixes to the Arizona website end up requiring a +1 from one or more of the project's maintainers.

During the review process, you may be asked to correct or edit a few things before it is
merged. Do send edits as individual commits to allow for gradual and partial reviews to be
done by reviewers.

### Credits

The Arizona website has been improved by
[many contributors](https://github.com/arizona-framework/arizona_website/graphs/contributors)!
