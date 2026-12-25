-module(arizona_website_docs_page).
-moduledoc """
One page of the docs, from a markdown file under `priv/pages/docs`
(`arizona_website:build/0`). The sidebar lists every page of the collection by the
`order` in its front matter, and the links at the end lead to the ones before and after.
""".
-include_lib("arizona/include/arizona_stateful.hrl").
-include("arizona_website.hrl").

-export([mount/1]).
-export([render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(#{
    title := Title, description := Description, content := Content, path := Path, pages := Pages
}) ->
    Sorted = lists:sort(fun(#{order := A}, #{order := B}) -> A =< B end, Pages),
    {Before, [_This | After]} = lists:splitwith(fun(#{path := P}) -> P =/= Path end, Sorted),
    {
        #{
            id => ~"page",
            title => Title,
            description => Description,
            content => Content,
            path => Path,
            pages => Sorted,
            previous => first(lists:reverse(Before)),
            next => first(After)
        },
        #{}
    }.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div',
            [
                %% Rendered once, at build time: no diff markers in the output.
                'az-nodiff',
                {id, ?get(id)},
                {az_hook, ~"Page"},
                {'data-theme', ?local(~"theme", ~"system")},
                {class, ~"min-h-screen font-sans antialiased"}
            ],
            [
                ?stateless(arizona_website_chrome, header, #{}),
                {'div',
                    [
                        {class,
                            ~"mx-auto grid max-w-5xl grid-cols-[minmax(0,1fr)] gap-10 px-6 py-12 md:grid-cols-[12rem_minmax(0,1fr)]"}
                    ],
                    [
                        sidebar(?get(pages), ?get(path)),
                        {main, [], [
                            {h1,
                                [
                                    {class, ?TITLE}
                                ],
                                [?get(title)]},
                            {p, [{class, ?LEAD}], [
                                ?get(description)
                            ]},
                            {article, [{class, ~"prose mt-10"}], [?get(content)]},
                            {nav,
                                [
                                    {'aria-label', ~"Previous and next page"},
                                    {class,
                                        ~"mt-16 grid gap-4 border-t border-line pt-8 sm:grid-cols-2"}
                                ],
                                [
                                    case ?get(previous) of
                                        none ->
                                            <<>>;
                                        Previous ->
                                            neighbor(
                                                ~"prev",
                                                [
                                                    {span, [{'aria-hidden', ~"true"}], [~"← "]},
                                                    ~"Previous"
                                                ],
                                                ~"",
                                                Previous
                                            )
                                    end,
                                    case ?get(next) of
                                        none ->
                                            <<>>;
                                        Next ->
                                            neighbor(
                                                ~"next",
                                                [
                                                    ~"Next",
                                                    {span, [{'aria-hidden', ~"true"}], [~" →"]}
                                                ],
                                                ~" sm:col-start-2 sm:text-right",
                                                Next
                                            )
                                    end
                                ]}
                        ]}
                    ]},
                ?stateless(arizona_website_chrome, footer, #{})
            ]}
    ).

%% --------------------------------------------------------------------
%% Sections
%% --------------------------------------------------------------------

%% The page before or after this one, in the sidebar's order.
neighbor(Rel, Label, Side, Page) ->
    {a,
        [
            {href, maps:get(path, Page)},
            {rel, Rel},
            az_navigate,
            az_transition,
            {class, [
                ~"block rounded-xl border border-line bg-surface px-5 py-4 transition-colors hover:border-accent",
                Side
            ]}
        ],
        [
            {span, [{class, ~"block text-sm text-muted"}], Label},
            {span, [{class, ~"mt-1 block font-medium text-accent"}], [maps:get(title, Page)]}
        ]}.

sidebar(Pages, Current) ->
    {nav, [{'aria-label', ~"Docs"}, {class, ~"text-sm md:sticky md:top-28 md:self-start"}], [
        {p, [{class, ~"mb-3 font-semibold text-ink"}], [~"Guides"]},
        {ul, [{class, ~"space-y-1 border-l border-line"}], [
            ?each(
                fun(#{title := Title, path := Path}) ->
                    {li, [], [
                        {a,
                            [
                                {href, Path},
                                az_navigate,
                                az_transition,
                                {'aria-current',
                                    case Path of
                                        Current -> ~"page";
                                        _Other -> false
                                    end},
                                {class,
                                    ~"-ml-px block border-l border-transparent py-1 pl-4 text-muted transition-colors hover:text-ink aria-[current=page]:border-accent aria-[current=page]:font-medium aria-[current=page]:text-ink"}
                            ],
                            [Title]}
                    ]}
                end,
                Pages
            )
        ]},
        {p, [{class, ~"mt-8 mb-3 font-semibold text-ink"}], [~"Reference"]},
        {a,
            [
                {href, ~"https://hexdocs.pm/arizona"},
                {class, ~"block border-l border-line pl-4 text-muted hover:text-ink"}
            ],
            [~"Modules on HexDocs"]}
    ]}.

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

first([Page | _]) -> Page;
first([]) -> none.
