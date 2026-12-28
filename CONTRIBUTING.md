# Contributing to the Arizona website

How to report a bug, request a feature and submit your changes is in the
[contributing guide of arizona-framework](https://github.com/arizona-framework/.github/blob/main/CONTRIBUTING.md).
This page has what is special here.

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
