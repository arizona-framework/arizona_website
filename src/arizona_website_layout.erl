-module(arizona_website_layout).
-moduledoc "The page shell: head metadata, styles and scripts around the page.".
-include_lib("arizona/include/arizona_stateless.hrl").

-export([render/1]).

-define(SITE, ~"https://arizona-framework.org").
-define(DESCRIPTION,
    ~"Arizona is a real-time web framework for Erlang/OTP: views render on the server, and only the parts that changed go over the wire."
).
-define(IMAGE,
    ~"https://github.com/arizona-framework/arizona_website/raw/main/priv/static/images/arizona_512x512.jpeg"
).

-spec render(az:bindings()) -> az:template().
render(Bindings) ->
    ?html([
        ~"<!DOCTYPE html>",
        {html, [{class, ~"motion-safe:scroll-smooth"}, {lang, ~"en"}], [
            {head, [], [
                {meta, [{charset, ~"UTF-8"}]},
                {meta, [{name, ~"viewport"}, {content, ~"width=device-width, initial-scale=1.0"}]},
                {title, [], [title(Bindings)]},
                {meta, [{name, ~"description"}, {content, ?get(description, ?DESCRIPTION)}]},
                {meta, [
                    {name, ~"keywords"},
                    {content,
                        ~"erlang, otp, beam, web framework, real-time, websocket, server-side rendering"}
                ]},
                {link, [
                    {rel, ~"icon"},
                    {type, ~"image/png"},
                    {href, ~"/favicon-96x96.png"},
                    {sizes, ~"96x96"}
                ]},
                {link, [{rel, ~"icon"}, {type, ~"image/svg+xml"}, {href, ~"/favicon.svg"}]},
                {link, [{rel, ~"shortcut icon"}, {href, ~"/favicon.ico"}]},
                {link, [
                    {rel, ~"apple-touch-icon"},
                    {sizes, ~"180x180"},
                    {href, ~"/apple-touch-icon.png"}
                ]},
                {meta, [{name, ~"apple-mobile-web-app-title"}, {content, ~"Arizona"}]},
                %% The site answers on Netlify's own domain too. The page for a missing URL
                %% has no address of its own.
                case ?get(missing, false) of
                    true ->
                        {meta, [{name, ~"robots"}, {content, ~"noindex"}]};
                    false ->
                        {link, [{rel, ~"canonical"}, {href, [?SITE, ?get(path, ~"/")]}]}
                end,
                {link, [{rel, ~"manifest"}, {href, ~"/site.webmanifest"}]},
                {meta, [{name, ~"theme-color"}, {content, ~"#b8460e"}]},
                {meta, [{property, ~"og:type"}, {content, ~"website"}]},
                {meta, [
                    {property, ~"og:url"},
                    {content, [?SITE, ?get(path, ~"/")]}
                ]},
                {meta, [{property, ~"og:title"}, {content, title(Bindings)}]},
                {meta, [{property, ~"og:description"}, {content, ?get(description, ?DESCRIPTION)}]},
                {meta, [{property, ~"og:image"}, {content, ?IMAGE}]},
                {meta, [{name, ~"twitter:card"}, {content, ~"summary_large_image"}]},
                {meta, [{name, ~"twitter:title"}, {content, title(Bindings)}]},
                {meta, [{name, ~"twitter:description"}, {content, ?get(description, ?DESCRIPTION)}]},
                {meta, [{name, ~"twitter:image"}, {content, ?IMAGE}]},
                {link, [{rel, ~"preconnect"}, {href, ~"https://fonts.googleapis.com"}]},
                {link, [{rel, ~"preconnect"}, {href, ~"https://fonts.gstatic.com"}, crossorigin]},
                {link, [
                    {rel, ~"stylesheet"},
                    {href,
                        ~"https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600&family=JetBrains+Mono:wght@400&display=swap"}
                ]},
                {link, [{rel, ~"stylesheet"}, {href, ~"/assets/app.css"}]},
                %% The saved theme, on each view as the parser adds it: the page script
                %% runs after the first paint, which would show the other theme.
                {script, [], [
                    ~"""
                    try {
                        const theme = localStorage.getItem('arizona-theme');
                        if (theme) {
                            const apply = () => {
                                for (const el of document.querySelectorAll('[data-theme="system"]'))
                                    el.dataset.theme = theme;
                            };
                            const observer = new MutationObserver(apply);
                            observer.observe(document, { childList: true, subtree: true });
                            document.addEventListener('DOMContentLoaded', () => {
                                apply();
                                observer.disconnect();
                            });
                        }
                    } catch {}
                    """
                ]},
                %% Fetches a page of the site when its link is about to be clicked.
                {script, [{type, ~"speculationrules"}], [
                    ~"""
                    {"prefetch": [{"where": {"href_matches": "/*"}, "eagerness": "moderate"}]}
                    """
                ]},
                {script, [{src, ~"/assets/prism.js"}, defer], []},
                %% Arizona's static client: runs the page's event attributes
                %% in the browser, with no server.
                {script, [{type, ~"module"}, {src, ~"/assets/main.js"}], []}
            ]},
            {body, [], [?inner_content]}
        ]}
    ]).

%% A page with a title of its own names it before the site's.
title(#{title := Title}) -> <<Title/binary, " | Arizona Framework">>;
title(_Bindings) -> ~"Arizona Framework".
