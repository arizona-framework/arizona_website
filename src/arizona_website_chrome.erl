-module(arizona_website_chrome).
-moduledoc "The header and footer every page of the site shares.".
-include_lib("arizona/include/arizona_stateless.hrl").
-include("arizona_website.hrl").

-export([header/1]).
-export([footer/1]).

-define(GITHUB, ~"https://github.com/arizona-framework/arizona").
-define(NAV_LINK, ~"text-sm text-muted transition-colors hover:text-ink").

-spec header(az:bindings()) -> az:template().
header(_Bindings) ->
    ?html(
        {header,
            [
                'az-nodiff',
                {class, ~"sticky top-0 z-10 border-b border-line bg-canvas/85 backdrop-blur"}
            ],
            [
                {nav,
                    [
                        {class, [
                            ?CONTAINER, ~" flex h-16 items-center justify-between gap-3 md:gap-6"
                        ]}
                    ],
                    [
                        {a,
                            [
                                {href, ~"/"},
                                az_navigate,
                                az_transition,
                                {class, ~"flex shrink-0 items-center gap-2.5"}
                            ],
                            [
                                {img, [
                                    {src, ~"/images/arizona_256x256.jpeg"},
                                    {alt, <<>>},
                                    {class, ~"h-8 w-8 rounded-md"},
                                    {width, ~"32"},
                                    {height, ~"32"}
                                ]},
                                {span, [{class, ~"font-semibold text-ink max-[22rem]:sr-only"}], [
                                    ~"Arizona"
                                ]}
                            ]},
                        {'div', [{class, ~"flex items-center gap-3 md:gap-6"}], [
                            %% On a small screen only the docs link stays.
                            {'div',
                                [
                                    {class,
                                        ~"flex items-center gap-6 *:hidden md:*:inline *:data-[small]:inline"}
                                ],
                                [
                                    {a,
                                        [
                                            {href, ~"/#example"},
                                            az_navigate,
                                            az_transition,
                                            {class, ?NAV_LINK}
                                        ],
                                        [
                                            ~"Example"
                                        ]},
                                    {a,
                                        [
                                            {href, ~"/#this-page"},
                                            az_navigate,
                                            az_transition,
                                            {class, ?NAV_LINK}
                                        ],
                                        [
                                            ~"This page"
                                        ]},
                                    {a,
                                        [
                                            {href, ~"/#features"},
                                            az_navigate,
                                            az_transition,
                                            {class, ?NAV_LINK}
                                        ],
                                        [
                                            ~"Features"
                                        ]},
                                    {a,
                                        [
                                            {href, ?DOCS},
                                            az_navigate,
                                            az_transition,
                                            'data-small',
                                            {class, ?NAV_LINK}
                                        ],
                                        [~"Docs"]},
                                    {a, [{href, ?GITHUB}, {class, ?NAV_LINK}], [~"GitHub"]}
                                ]},
                            theme_switch()
                        ]}
                    ]}
            ]}
    ).

-spec footer(az:bindings()) -> az:template().
footer(_Bindings) ->
    ?html(
        {footer, ['az-nodiff', {class, ~"border-t border-line"}], [
            {'div',
                [
                    {class, [
                        ?CONTAINER,
                        ~" flex flex-col gap-4 py-10 text-sm text-muted sm:flex-row sm:items-center sm:justify-between"
                    ]}
                ],
                [
                    {p, [], [~"Arizona Framework. Built with Arizona."]},
                    {'div', [{class, ~"flex gap-6"}], [
                        {a, [{href, ?GITHUB}, {class, ?NAV_LINK}], [~"GitHub"]},
                        {a,
                            [
                                {href, ?DOCS},
                                az_navigate,
                                az_transition,
                                {class, ?NAV_LINK}
                            ],
                            [
                                ~"Documentation"
                            ]},
                        {a, [{href, ~"https://erlangforums.com"}, {class, ?NAV_LINK}], [
                            ~"Erlang Forums"
                        ]}
                    ]}
                ]}
        ]}
    ).

%% --------------------------------------------------------------------
%% Internal functions
%% --------------------------------------------------------------------

theme_switch() ->
    {'div',
        [
            {role, ~"group"},
            {'aria-label', ~"Color theme"},
            {class, ~"flex rounded-lg border border-line bg-sunken p-0.5 text-xs text-muted"}
        ],
        [
            theme_button(~"system", ~"Auto"),
            theme_button(~"light", ~"Light"),
            theme_button(~"dark", ~"Dark")
        ]}.

theme_button(Theme, Label) ->
    {button,
        [
            {type, ~"button"},
            {'data-theme-choice', Theme},
            {class, [~"theme-", Theme, ~" rounded-md px-2.5 py-1 font-medium transition-colors"]},
            %% Every view holding a `theme` slot follows (the example guide has its
            %% own); the page script remembers the choice.
            {az_click, [
                arizona_js:set_all(~"theme", Theme),
                arizona_js:dispatch_event(~"arizona:theme", #{theme => Theme})
            ]}
        ],
        [Label]}.
