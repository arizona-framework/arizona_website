---
title: "Tutorial 1: A list"
description: Show a to-do list, tick items off and delete them, while the server sends only what changed.
order: 2
---

Over this tutorial you build one app, a shared to-do list. This page starts it: a list you can
tick off and delete from.

It continues from [Getting started](/docs/getting-started/). Use the same project, with its layout
and config.

## Show the items

Create `src/todo_page.erl`:

```erlang
%% src/todo_page.erl
-module(todo_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1]).

mount(_Bindings) ->
    Items = [
        #{id => 1, text => ~"Buy milk", done => false},
        #{id => 2, text => ~"Water the plants", done => true},
        #{id => 3, text => ~"Call Ana", done => false}
    ],
    {
        #{
            id => ~"todo",
            title => ~"To-do",
            items => arizona_stream:new(fun(#{id := Id}) -> Id end, Items)
        },
        #{}
    }.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {ul, [], [?each(fun item/2, ?get(items))]}
        ]}
    ).

item(Item, Key) ->
    {li, [{az_key, Key}], [arizona_template:get(text, Item)]}.
```

`items` is a **stream**: a list whose items each have a key. The function passed to
`arizona_stream:new/2` says what the key is, here the item's `id`.

`?each` renders `item/2` once per item. The `az_key` attribute puts the key on the element, so
Arizona can later change or remove that one `li` and leave the others alone.

Now route it. In `config/sys.config`, point `/` at the new page:

```erlang
{live, ~"/", todo_page, #{layouts => [{my_layout, render}]}},
```

Restart `rebar3 shell` and open <http://localhost:8080>. You should see the three items.

Restart the shell after each of the next steps too, so it runs the new code.

## Tick an item

Give each item a checkbox that sends an event, and strike through the text of a finished one.
Replace `item/2`:

```erlang
item(Item, Key) ->
    {li, [{az_key, Key}], [
        {label, [], [
            {input, [
                {type, ~"checkbox"},
                {checked, arizona_template:get(done, Item)},
                {az_change, arizona_js:push_event(~"toggle", #{~"id" => Key})}
            ]},
            {span, [{style, style(arizona_template:get(done, Item))}], [
                arizona_template:get(text, Item)
            ]}
        ]}
    ]}.

style(true) -> ~"text-decoration: line-through";
style(false) -> ~"".
```

The second argument of `push_event` is sent along with the event, so the server knows which item
was ticked. Handle it: add `handle_event/3` to the exports, and this function:

```erlang
handle_event(~"toggle", #{~"id" := Id}, #{items := Items} = Bindings) ->
    #{done := Done} = Item = arizona_stream:get(Items, Id),
    {Bindings#{items => arizona_stream:update(Items, Id, Item#{done => not Done})}, #{}, []}.
```

`arizona_stream:get/2` finds the item and `arizona_stream:update/3` replaces it. You never say
what to change on the page: Arizona compares the item with what it rendered before, and sends the
`checked` and `style` of that one `li`.

## Delete an item

Add a button after the `label` in `item/2`:

```erlang
{button, [{az_click, arizona_js:push_event(~"delete", #{~"id" => Key})}], [~"Delete"]}
```

and a clause to `handle_event/3`:

```erlang
handle_event(~"delete", #{~"id" := Id}, #{items := Items} = Bindings) ->
    {Bindings#{items => arizona_stream:delete(Items, Id)}, #{}, []}.
```

## Count what is left

Show how many items are still open, above the list in `render/1`:

```erlang
{p, [], [open_count(?get(items)), ~" left"]},
```

with a plain function that counts them:

```erlang
open_count(Items) ->
    length([I || #{done := false} = I <- arizona_stream:to_list(Items)]).
```

You store no count and update none. `?get(items)` inside the `p` is enough: whenever `items`
changes, Arizona works that text out again, and sends it only if it is different.

## The whole module

```erlang
%% src/todo_page.erl
-module(todo_page).
-include_lib("arizona/include/arizona_stateful.hrl").
-export([mount/1, render/1, handle_event/3]).

mount(_Bindings) ->
    Items = [
        #{id => 1, text => ~"Buy milk", done => false},
        #{id => 2, text => ~"Water the plants", done => true},
        #{id => 3, text => ~"Call Ana", done => false}
    ],
    {
        #{
            id => ~"todo",
            title => ~"To-do",
            items => arizona_stream:new(fun(#{id := Id}) -> Id end, Items)
        },
        #{}
    }.

render(Bindings) ->
    ?html(
        {main, [{id, ?get(id)}], [
            {h1, [], [?get(title)]},
            {p, [], [open_count(?get(items)), ~" left"]},
            {ul, [], [?each(fun item/2, ?get(items))]}
        ]}
    ).

item(Item, Key) ->
    {li, [{az_key, Key}], [
        {label, [], [
            {input, [
                {type, ~"checkbox"},
                {checked, arizona_template:get(done, Item)},
                {az_change, arizona_js:push_event(~"toggle", #{~"id" => Key})}
            ]},
            {span, [{style, style(arizona_template:get(done, Item))}], [
                arizona_template:get(text, Item)
            ]}
        ]},
        {button, [{az_click, arizona_js:push_event(~"delete", #{~"id" => Key})}], [~"Delete"]}
    ]}.

style(true) -> ~"text-decoration: line-through";
style(false) -> ~"".

open_count(Items) ->
    length([I || #{done := false} = I <- arizona_stream:to_list(Items)]).

handle_event(~"toggle", #{~"id" := Id}, #{items := Items} = Bindings) ->
    #{done := Done} = Item = arizona_stream:get(Items, Id),
    {Bindings#{items => arizona_stream:update(Items, Id, Item#{done => not Done})}, #{}, []};
handle_event(~"delete", #{~"id" := Id}, #{items := Items} = Bindings) ->
    {Bindings#{items => arizona_stream:delete(Items, Id)}, #{}, []}.
```

## What you have

A list where each change sends only the difference. To see it, open the **Network** tab of your
browser's developer tools, pick the `ws` request, and tick an item: the message holds one item's
change and the new count, not the list.

Two things are missing. You cannot add an item, and reloading the page brings the first three back,
because the list lives in the page's own process. The next page adds a form, and a later one gives
the list a home that every visitor shares.
