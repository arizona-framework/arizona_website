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

`order` is the page's place in the sidebar and in the links to the previous and next page. The page
and the sitemap pick up a new file on the next `make dist`.

## Colors

The brand palette, taken from the desert of the logo:

| Name              | Color     | Use                                          | Readable text on it |
|-------------------|-----------|----------------------------------------------|---------------------|
| Canyon Terracotta | `#D2691E` | The main brand color, from the canyon walls  | Obsidian            |
| Desert Teal       | `#4A9B9B` | Accent, from the robot                       | Obsidian            |
| Sunset Gold       | `#F4A460` | Warm accent, from the sun                    | Obsidian            |
| Mesa Red          | `#B8460E` | Deeper canyon; the accent of the light theme | White               |
| Sage Green        | `#87A96B` | Desert plants                                | Obsidian            |
| Desert Rose       | `#D2B48C` | Soft highlights                              | Obsidian            |
| Obsidian          | `#1A1A1A` | Darkest neutral                              | White               |
| Charcoal          | `#2A2A2A` | Dark neutral                                 | White               |
| Slate             | `#4A4A4A` | Middle neutral                               | White               |
| Silver            | `#B8B8B8` | Light neutral                                | Obsidian            |
| Pearl             | `#E8E8E8` | Lightest neutral                             | Obsidian            |
| Desert Spring     | `#5C8A3A` | Success                                      | Large text only     |
| Desert Marigold   | `#E6A532` | Warning                                      | Obsidian            |
| Canyon Fire       | `#C5533B` | Error                                        | Large text only     |
| Desert Sky        | `#5B9BD5` | Information                                  | Obsidian            |

"Readable text on it" is the text color with a contrast of at least 4.5:1, what WCAG AA asks of
normal text. The colors the site uses, for its light and dark themes, are the tokens at the top of
`assets/css/app.css`.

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

## Contributing

See [CONTRIBUTING.md](CONTRIBUTING.md).

## License

Copyright (c) 2025 [William Fank Thomé](https://github.com/williamthome)

Arizona is open source, available under the Apache 2 License on
[GitHub](https://github.com/arizona-framework/arizona).

See [LICENSE.md](LICENSE.md) for more information.
