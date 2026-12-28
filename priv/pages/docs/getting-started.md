---
title: Getting started
description: Build a live counter with Arizona, from an empty project to a page that updates over a WebSocket.
order: 1
---

In this guide you build one page: a counter that lives on the server. Clicking a button sends an
event over a WebSocket, and only the number that changed comes back.

You need [Erlang/OTP](https://www.erlang.org/downloads) 28 or newer and
[rebar3](https://rebar3.org).

## Create the project

```bash
rebar3 new app my_app
cd my_app
```

Add Arizona and a server to `rebar.config`, and tell the shell which config to load:

```erlang
%% rebar.config
{erl_opts, [debug_info]}.

{deps, [
    {arizona, "0.5.0"},
    {arizona_roadrunner, "0.4.0"}
]}.

{shell, [
    {config, "config/sys.config"},
    {apps, [my_app]}
]}.
```

Arizona has no HTTP server of its own. `arizona_roadrunner` brings one, and
[`arizona_cowboy`](https://github.com/arizona-framework/arizona_cowboy) is there if you prefer
Cowboy.

Then list both in `src/my_app.app.src`, the server first:

```erlang
{applications, [
    kernel,
    stdlib,
    arizona_roadrunner,
    arizona
]},
```

## Write the view

A view is a module, here with three functions. Create `src/my_counter.erl`:

```erlang
%% src/my_counter.erl
-module(my_counter).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(_Bindings) ->
    {#{id => ~"counter", title => ~"Counter", count => 0}, #{}}.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {button, [{az_click, arizona_js:push_event(~"dec")}], [~"-"]},
            {span, [], [?get(count)]},
            {button, [{az_click, arizona_js:push_event(~"inc")}], [~"+"]}
        ]}
    ).

handle_event(~"inc", _Payload, #{count := Count} = Bindings) ->
    {Bindings#{count => Count + 1}, #{}, []};
handle_event(~"dec", _Payload, #{count := Count} = Bindings) ->
    {Bindings#{count => Count - 1}, #{}, []}.
```

- `mount/1` returns the **bindings**, the state of the page. It must include an `id`, and the
  root element must carry it.
- `render/1` turns them into HTML. Elements are plain Erlang terms, `{Tag, Attributes, Children}`,
  and `?get(count)` reads a binding.
- `handle_event/3` receives what `arizona_js:push_event/1` sent and returns the new bindings.

## Add a layout

The layout is the HTML around the view. It renders once, and loads the client that keeps the page
connected. Create `src/my_layout.erl`:

```erlang
%% src/my_layout.erl
-module(my_layout).
-include_lib("arizona/include/arizona_stateless.hrl").
-export([render/1]).

render(Bindings) ->
    ?html([
        ~"<!DOCTYPE html>",
        {html, [{lang, ~"en"}], [
            {head, [], [
                {meta, [{charset, ~"utf-8"}]},
                {title, [], [?get(title)]}
            ]},
            {body, [], [
                ?inner_content,
                {script, [{type, ~"module"}], [
                    ~"""
                    import { connect } from '/assets/arizona.min.js';
                    connect('/ws');
                    """
                ]}
            ]}
        ]}
    ]).
```

`?inner_content` is where the view goes.

## Route it

Create `config/sys.config`:

```erlang
%% config/sys.config
[{arizona, [
    {server, #{
        adapter => arizona_roadrunner_server,
        transport_opts => [{port, 8080}],
        routes => [
            {live, ~"/", my_counter, #{layouts => [{my_layout, render}]}},
            {ws, ~"/ws", #{}},
            {asset, ~"/assets", {priv_dir, arizona, "static/assets/js"}}
        ]
    }}
]}].
```

The three routes are the page, the WebSocket it connects to, and the client's JavaScript, which
ships with Arizona.

## Run it

```bash
rebar3 shell
```

Open <http://localhost:8080> and click the buttons.

## What just happened

1. The first request rendered the whole page as HTML, so it shows before any JavaScript runs.
2. The client opened the WebSocket, and the server started a process that holds this page's
   bindings.
3. A click sent `inc`. `handle_event/3` returned a new `count`, and Arizona re-rendered only the
   parts of the template that read it: the text inside the `span`.

The only JavaScript is the two lines in the layout. Each open tab has its own process, so each has
its own count.

## Where to go next

- The [module documentation](https://hexdocs.pm/arizona) describes the functions and callbacks.
- The [architecture guide](https://hexdocs.pm/arizona/architecture.html) explains templates,
  diffing and navigation in depth.
- Questions are welcome on the [Erlang Forums](https://erlangforums.com).
