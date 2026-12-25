-module(arizona_website_not_found_page).
-moduledoc "The page Netlify serves, as `404.html`, for a URL the site does not have.".
-include_lib("arizona/include/arizona_stateful.hrl").
-include("arizona_website.hrl").

-export([mount/1]).
-export([render/1]).

-spec mount(az:bindings()) -> az:mount_ret().
mount(_Bindings) ->
    {#{id => ~"page", title => ~"Page not found", missing => true}, #{}}.

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html(
        {'div',
            [
                'az-nodiff',
                {id, ?get(id)},
                {az_hook, ~"Page"},
                {'data-theme', ?local(~"theme", ~"system")},
                {class, ~"flex min-h-screen flex-col font-sans antialiased"}
            ],
            [
                ?stateless(arizona_website_chrome, header, #{}),
                {main, [{class, [?CONTAINER, ~" w-full grow py-20"]}], [
                    {h1,
                        [
                            {class, ?TITLE}
                        ],
                        [?get(title)]},
                    {p, [{class, ?LEAD}], [
                        ~"There is nothing at this address. Try the ",
                        {a, [{href, ~"/"}, {class, ~"text-accent underline"}], [~"home page"]},
                        ~" or the ",
                        {a,
                            [
                                {href, ?DOCS},
                                {class, ~"text-accent underline"}
                            ],
                            [~"docs"]},
                        ~"."
                    ]}
                ]},
                ?stateless(arizona_website_chrome, footer, #{})
            ]}
    ).
