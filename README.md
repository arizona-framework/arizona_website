# Arizona Website

[![Netlify Status](https://api.netlify.com/api/v1/badges/f52c6501-93d0-4298-91b9-4d8297b48823/deploy-status)](https://app.netlify.com/projects/arizona-framework/deploys)

The official website for the Arizona Framework - a modern Erlang web framework
for building real-time web applications.

## Overview

A static site generated with Arizona itself: the views in `src/` are rendered once, at build time,
by `arizona_static`, into `dist/`, which Netlify serves. The counter shown on the home page is
`examples/counter.erl`, compiled with the site, so the sample always builds.

The pages have no server, but they are interactive: the theme switch, tabs, dialog, copy buttons and
the example guide's Picture-in-Picture window are ordinary Arizona event attributes, run in the
browser by Arizona's static client (`arizona-static.min.js`, copied from the `arizona`
dependency). `priv/static/assets/main.js` starts it.

## Development

Requires Erlang/OTP 29+, rebar3, Node.js (for the Tailwind CSS build) and Python 3 (for
`make preview`).

```bash
make dist      # build the CSS and the page into dist/
make preview   # serve dist/ at http://localhost:8000
```

Commit the rebuilt `dist/` with your change: it is what gets deployed.

## Writing docs

Each markdown file under `priv/pages/docs` is a page: `docs/getting-started.md` is served at
`/docs/getting-started/`. Its front matter, read by
[`arizona_markdown`](https://github.com/arizona-framework/arizona_markdown), needs all three keys:

```markdown
---
title: Getting started
description: One sentence, shown under the title and to search engines.
order: 1
---
```

`order` is the page's place in the sidebar. The page and the sitemap pick up a new file on the next
`make dist`.

## Project structure

```
src/
├── arizona_website.hrl             # what more than one page writes
├── arizona_website.erl             # build/0: generates dist/
├── arizona_website_chrome.erl      # the header and footer every page shares
├── arizona_website_home_page.erl   # the home page
├── arizona_website_docs_page.erl   # a docs page, from a markdown file
├── arizona_website_not_found_page.erl  # 404.html
├── arizona_website_guide.erl       # the example guide (popped out with PiP)
└── arizona_website_layout.erl      # the HTML shell
examples/
└── counter.erl                     # the sample shown on the page
priv/pages/                         # the docs, in markdown
priv/static/                        # assets, images and icons, copied into dist/
```

## License

Copyright (c) 2025 [William Fank Thomé](https://github.com/williamthome)

Arizona is 100% open-source and community-driven. All components are
available under the Apache 2 License on [GitHub](https://github.com/arizona-framework/arizona).

See [LICENSE.md](LICENSE.md) for more information.
