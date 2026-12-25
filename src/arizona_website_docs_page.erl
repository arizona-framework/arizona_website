-module(arizona_website_docs_page).
-moduledoc """
One page of the docs, from a markdown file under `priv/pages/docs`
(`arizona_website:build/0`). The sidebar lists every page of the collection by the
`order` in its front matter.
""".
-include_lib("arizona/include/arizona_stateful.hrl").

-export([mount/1]).
-export([render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(#{
    title := Title, description := Description, content := Content, path := Path, pages := Pages
}) ->
    {
        #{
            id => ~"page",
            title => Title,
            description => Description,
            content => Content,
            path => Path,
            pages => lists:sort(fun(#{order := A}, #{order := B}) -> A =< B end, Pages)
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
                                    {class,
                                        ~"text-3xl font-semibold tracking-tight text-ink sm:text-4xl"}
                                ],
                                [?get(title)]},
                            {p, [{class, ~"mt-4 text-lg leading-relaxed text-muted"}], [
                                ?get(description)
                            ]},
                            {article, [{class, ~"prose mt-10"}], [?get(content)]}
                        ]}
                    ]},
                ?stateless(arizona_website_chrome, footer, #{})
            ]}
    ).

%% --------------------------------------------------------------------
%% Sections
%% --------------------------------------------------------------------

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
