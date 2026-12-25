-module(arizona_website).
-moduledoc """
Builds the site into `dist/`: the home page and a page per markdown file under
`priv/pages` through `arizona_static`, their sitemap, the files under
`priv/static` copied beside them, and Arizona's static client from the `arizona`
dependency. Run with `make dist`.
""".

-export([build/0]).

-define(OUT, ~"dist").

-spec build() -> ok.
build() ->
    ok = clean(?OUT),
    {Written, []} = arizona_static:generate(
        ?OUT,
        [
            {arizona_website_home_page, ~"index.html"},
            {arizona_website_not_found_page, ~"404.html"},
            {arizona_website_docs_page, #{
                dir => {priv_dir, arizona_website, ~"pages"},
                match => ~"**/*.md",
                load => fun load/1
            }}
        ],
        #{layouts => [{arizona_website_layout, render}]}
    ),
    ok = file:write_file(filename:join(?OUT, ~"sitemap.xml"), sitemap(Written)),
    Static = filename:join(code:priv_dir(arizona_website), "static"),
    ok = copy_tree(Static, ?OUT),
    %% Arizona's static client, which the page script starts.
    Client = filename:join(code:priv_dir(arizona), "static/assets/js/arizona-static.min.js"),
    {ok, _Bytes} = file:copy(Client, filename:join(?OUT, "assets/arizona-static.min.js")),
    ok.

%% A link in the text to another page of the site navigates as the header's links do.
load(File) ->
    arizona_markdown:load(File, #{link_attrs => [az_navigate, az_transition]}).

%% Every page is the `index.html` of the directory its URL names, but `404.html`, which
%% has no URL.
sitemap(Written) ->
    [
        ~"""
        <?xml version="1.0" encoding="UTF-8"?>
        <urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">

        """,
        [
            [~"  <url><loc>https://arizona-framework.org/", url_path(File), ~"</loc></url>\n"]
         || File <- Written, filename:basename(File) =:= ~"index.html"
        ],
        ~"</urlset>\n"
    ].

url_path(File) ->
    [?OUT | Segments] = filename:split(filename:dirname(File)),
    [[uri_string:quote(Segment), $/] || Segment <- Segments].

clean(Dir) ->
    case file:del_dir_r(Dir) of
        ok -> ok;
        {error, enoent} -> ok
    end.

copy_tree(From, To) ->
    lists:foreach(
        fun(File) ->
            Target = filename:join(To, File),
            ok = filelib:ensure_dir(Target),
            {ok, _Bytes} = file:copy(filename:join(From, File), Target)
        end,
        [F || F <- filelib:wildcard("**", From), not filelib:is_dir(filename:join(From, F))]
    ).
