%% @author Marc Worrell <marc@worrell.nl>
%% @copyright (c) 2009-2025 Marc Worrell
%% @doc Support for the {% lib filename ... %} tag in the templates.
%% Generates the &lt;link /&gt; or %lt;script /%gt; tag for css or js files.  Also
%% adds the greatest modification date so that updates are loaded by
%% the browser.
%% @end

%% Copyright 2009-2025 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(z_lib_include).
-moduledoc("
Library tags and dependency metadata for page and fragment rendering.

The template runtime defers lib tags to z_render, which deduplicates files in
output order. lib_url remains a URL-only operation. Materializing fragments as
iodata resolves their tags immediately; retain the render tree when composing
or caching fragments that need page-wide deduplication.

Page tags carry data-z-assets metadata for the browser registry. Dynamic
updates use individual asset URLs so they can load only the missing members of
a bundle. CSS identity includes media, rel and title; JavaScript identity is
the normalized library filename. Files are executed once per browser page.

Use `{% lib \"js/component.js\" collect %}` to queue a declaration until the
next ordinary lib tag of the same type, or the next script tag. The options
stay with the declaration; only adjacent compatible groups are combined.
`collect` cannot be combined with enabled async or defer options.

`{% lib flush %}` flushes both types; `flush=\"css\"` and `flush=\"javascript\"`
(or `flush=\"js\"`) flush one type. Flush accepts no filenames or other options.
A normal async/defer tag flushes pending synchronous files before its own tag.
Includes, caches and spaceless blocks do not flush their surrounding queue.
Materializing an iolist flushes remaining files at its end. Final page output
also flushes leftovers and logs a warning: use an explicit flush or script tag
to place assets inside the intended HTML element. Dynamic updates always return
all dependencies for loading before initialization, irrespective of collect.

").

-author("Marc Worrell <marc@worrell.nl>").

-include_lib("zotonic.hrl").

-export([
    tag/2, tag/3,
    url/2, url/3,
    uncollapse/1,
    has_checksum/1,
    filter/4,
    assets/3,
    operation/2,
    split_css_js/1,
    options_key/3
]).

-define(SEP, $~).
-define(TAG_CACHE_TIME, 60). % Cache generated link and script tags for 1 minute.

-type option() :: collect
                | {collect, boolean()}
                | flush
                | {flush, true | binary()}
                | nocache
                | {nocache, boolean()}
                | minify
                | {minify, boolean()}
                | async
                | {async, boolean()}
                | defer
                | {defer, boolean()}
                | absolute_url
                | {absolute_url, boolean()}
                | {media, binary()}
                | {rel, binary()}
                | {title, binary()}.

-type options() :: [ option() ].

-export_type([option/0, options/0]).


%% @doc Validate the rendering controls separately from asset options.
-spec operation(Files, Args) -> Operation when
    Files :: list(),
    Args :: list(),
    Operation :: {flush, all | css | js} | {include, boolean(), list()}.
operation(Files, Args) ->
    case proplists:is_defined(flush, Args) of
        true ->
            case {Files, proplists:delete(flush, Args)} of
                {[], []} -> {flush, flush_type(proplists:get_value(flush, Args))};
                _ -> error({invalid_lib_options, flush_with_files_or_options})
            end;
        false ->
            Collect = z_convert:to_bool(proplists:get_value(collect, Args, false)),
            Async = z_convert:to_bool(proplists:get_value(async, Args, false)),
            Defer = z_convert:to_bool(proplists:get_value(defer, Args, false)),
            case {Files, Collect andalso (Async orelse Defer)} of
                {[], _} -> error({invalid_lib_options, missing_files});
                {_, true} -> error({invalid_lib_options, collect_with_async_or_defer});
                _ -> {include, Collect, proplists:delete(collect, Args)}
            end
    end.

flush_type(true) -> all;
flush_type(<<"css">>) -> css;
flush_type(<<"js">>) -> js;
flush_type(<<"javascript">>) -> js;
flush_type(Value) -> error({invalid_lib_options, {flush, Value}}).

%% @doc Compare effective options when combining adjacent pending groups.
%% Unknown options remain part of the key so extensions cannot merge silently.
-spec options_key(Type, Args, Context) -> term() when
    Type :: css | js,
    Args :: options(),
    Context :: z:context().
options_key(Type, Args, Context) ->
    Known = [minify, nocache, absolute_url, async, defer, media, rel, title],
    Extra = lists:sort([A || A <- Args, not lists:member(option_name(A), Known)]),
    Common = {lib(Args, Context),
        z_convert:to_bool(proplists:get_value(absolute_url, Args, false)),
        z_convert:to_bool(proplists:get_value(async, Args, false)),
        z_convert:to_bool(proplists:get_value(defer, Args, false)), Extra},
    case Type of
        js -> Common;
        css -> {Common,
            proplists:get_value(media, Args, <<"all">>),
            proplists:get_value(rel, Args, <<"stylesheet">>),
            proplists:get_value(title, Args)}
    end.

option_name({Name, _}) -> Name;
option_name(Name) -> Name.

%% @doc Remove previously included assets, preserving declaration order. CSS
%% variants have separate identities; the first JavaScript loading options win.
-spec filter(list(), options(), map(), z:context()) -> {list(binary()), map()}.
filter(Files, Args, Seen, Context) ->
    {Css, Js} = split_css_js(Files),
    {Keep, Seen1} = lists:foldl(
        fun(File0, {Acc, S}) ->
            File = canonical_file(File0, Context),
            Key = asset_key(File, Args),
            case maps:is_key(Key, S) of
                true -> {Acc, S};
                false -> {[File | Acc], S#{ Key => true }}
            end
        end,
        {[], Seen},
        Css ++ Js),
    {lists:reverse(Keep), Seen1}.

canonical_file(<<"lib/", File/binary>> = Original, Context) ->
    case z_module_indexer:find(lib, Original, Context) of
        {ok, _} -> Original;
        {error, enoent} -> File
    end;
canonical_file(File, _Context) -> File.

asset_key(File, Args) ->
    case filename:extension(File) of
        <<".css">> ->
            z_json:encode([File,
                proplists:get_value(media, Args, <<"all">>),
                proplists:get_value(rel, Args, <<"stylesheet">>),
                proplists:get_value(title, Args, <<>>)]);
        <<".js">> -> File
    end.

%% @doc Browser dependencies use individual URLs so partially loaded bundles
%% never cause an already executed JavaScript file to execute again.
-spec assets(list(binary()), options(), z:context()) -> list(map()).
assets(Files, Args, Context) ->
    [#{ key => asset_key(File, Args),
        url => url_for([File], filename:extension(File), Args, Context),
        type => case filename:extension(File) of <<".css">> -> css; _ -> js end,
        media => proplists:get_value(media, Args, <<"all">>),
        rel => proplists:get_value(rel, Args, <<"stylesheet">>),
        title => proplists:get_value(title, Args, <<>>)
    } || File <- Files].

asset_attribute(Files, Args) ->
    [<<" data-z-assets=\"">>,
     z_html:escape(z_json:encode([asset_key(F, Args) || F <- Files])), $"].

%% @doc Generate the link and/or script tags for the given files.
-spec tag( [ binary() ], z:context() ) -> [ [ binary() ] ].
tag(Files, Context) ->
    tag(Files, [], Context).

%% @doc Generate the link and/or script tags for the given files.
-spec tag( [ binary() ], options(), z:context() ) -> [ [ binary() ] ].
tag(Files, Args, Context) ->
    case m_config:get_boolean(mod_development, libsep, Context) of
        false ->
            tag1(Files, Args, Context);
        true ->
            lists:foldr(fun(F, [Css,Js]) ->
                            [C,J] = tag1([F], Args, Context),
                            [[C|Css], [J|Js]]
                         end,
                         [[],[]],
                         Files)
    end.

%% @doc Generate urls for the given files, js and css files are separated.
-spec url( [ binary() ], z:context() ) -> [ binary() ].
url(Files, Context) ->
    url(Files, [], Context).

%% @doc Generate urls for the given files, js and css files are separated.
-spec url( [ binary() ], options(), z:context() ) -> [ binary() ].
url(Files, Args, Context) ->
    case split_css_js(Files) of
        {[], []} ->
            [];
        {CssFiles, []} ->
            [ url_for(CssFiles, <<".css">>, Args, Context) ];
        {[], JsFiles} ->
            [ url_for(JsFiles, <<".js">>, Args, Context) ];
        {CssFiles, JsFiles} ->
            [ url_for(CssFiles, <<".css">>, Args, Context)
            , url_for(JsFiles, <<".js">>, Args, Context)
            ]
    end.

-spec url_for( list( binary() ), binary(), options(), z:context() ) -> binary().
url_for([], _Ext, _Args, _Context) ->
    <<>>;
url_for(P, Ext, Args, Context) ->
    z_convert:to_binary(z_dispatcher:url_for(lib(Args, Context), url_for_args(P, Ext, Args, Context), Context)).

lib(Args, Context) ->
    MinifyRequested = z_convert:to_bool( proplists:get_value(minify, Args, false))
               orelse m_config:get_boolean(site, minification_enabled, Context),
    IsLiveReload = m_config:get_boolean(mod_development, livereload, Context),
    IsNoCache = z_convert:to_bool( proplists:get_value(nocache, Args, false) ),
    IsMinify = MinifyRequested and not IsLiveReload,
    case IsNoCache of
        true when IsMinify ->
            lib_min_nocache;
        true ->
            lib_nocache;
        false ->
            case IsMinify of
                true -> lib_min;
                false -> lib
            end
    end.

tag1(Files, Args, Context) ->
    F = fun() ->
            {CssFiles, JsFiles} = split_css_js(Files),
            NoLangContext = z_context:set_language(undefined, Context),
            [link_element(CssFiles, Args, NoLangContext),
             script_element(JsFiles, Args, NoLangContext)]
    end,
    case z_module_manager:active(mod_development, Context) of
        false ->
            z_depcache:memo(F, {tag, Files, Args, z_context:csp_nonce(Context)}, ?TAG_CACHE_TIME, Context);
        true ->
            F()
    end.


link_element([], _Args, _Context) ->
    [];
link_element(CssFiles, Args, Context) ->
    TitleAttr = case proplists:get_value(title, Args, undefined) of
           undefined -> [];
           TitleValue -> [<<" title=\"">>, TitleValue, $"]
           end,
    Media = proplists:get_value(media, Args, <<"all">>),
    Rel = proplists:get_value(rel, Args, <<"stylesheet">>),
    CssUrl = z_dispatcher:url_for(
        lib(Args, Context),
        url_for_args(CssFiles, <<".css">>, Args, Context),
        Context),
    case z_convert:to_bool( proplists:get_value(async, Args, false)) of
        true ->
            iolist_to_binary([
                <<"<link href=\"">>, CssUrl, <<"\" type=\"text/css\"">>,
                   TitleAttr, asset_attribute(CssFiles, Args),
                   <<" media=\"none\"">>,
                   <<" media-onload=\"">>, Media ,<<"\"">>,
                   <<" rel=\"">>, Rel, $",
                <<">">>,
                <<"<noscript>">>,
                    <<"<link href=\"">>, CssUrl, <<"\" type=\"text/css\"">>,
                       TitleAttr, asset_attribute(CssFiles, Args),
                       <<" media=\"">>, Media, $",
                       <<" rel=\"">>, Rel, $",
                    <<">">>,
                <<"</noscript>">>

            ]);
        false ->
            iolist_to_binary([
                <<"<link href=\"">>, CssUrl, <<"\" type=\"text/css\"">>,
                   TitleAttr, asset_attribute(CssFiles, Args),
                   <<" media=\"">>, Media, $",
                   <<" rel=\"">>, Rel, $",
                <<">">>
            ])
    end.

script_element([], _Args, _Context) ->
    [];
script_element(JsFiles, Args, Context) ->
    JsUrl = z_dispatcher:url_for(
        lib(Args, Context),
        url_for_args(JsFiles, <<".js">>, Args, Context),
        Context),
    AsyncDeferAttr = case z_convert:to_bool( proplists:get_value(async, Args, false)) of
        true -> <<" async defer ">>;
        false ->
            case z_convert:to_bool( proplists:get_value(defer, Args, false)) of
                true -> <<" defer ">>;
                false -> <<>>
            end
    end,
    iolist_to_binary([
            <<"<script src=\"">>, JsUrl, <<"\"">>,
                AsyncDeferAttr, asset_attribute(JsFiles, Args),
                <<" type=\"text/javascript\"">>,
                <<" nonce=\"">>, z_context:csp_nonce(Context), "\"",
            <<">">>,
            <<"</script>">>
        ]).

url_for_args(Files, Extension, Args, Context) ->
    AbsUrlArg = case proplists:get_value(absolute_url, Args, false) of
        false -> [];
        true -> [ absolute_url ]
    end,
    {Checksum, FoundFiles} = checksum(Files, Context),
    Sort = collapse_dirs(FoundFiles),
    Joined = lists:join(?SEP, Sort),
    <<$/,Path/binary>> = iolist_to_binary(Joined),
    [{star, iolist_to_binary([Path, ?SEP, integer_to_binary(Checksum), Extension])} | AbsUrlArg].


%% @doc Given the filepath of the request, return all files collapsed in the path.
-spec uncollapse( string() | binary() ) -> [ binary() ].
uncollapse(<<>>) ->
    [];
uncollapse(Path) when is_binary(Path) ->
    Parts = binary:split(Path, <<?SEP>>, [global]),
    Parts1 = case Parts of
        [_] -> Parts;
        _ ->
            case has_checksum(Path) of
                true -> Parts;
                false ->
                    % Supply the extension separately, keeping the final file.
                    Ext = filename:extension(Path),
                    binary:split(filename:rootname(Path, Ext), <<?SEP>>, [global]) ++ [<<"0", Ext/binary>>]
            end
    end,
    add_extension(uncollapse_dirs(Parts1));
uncollapse(Path) ->
    uncollapse( z_convert:to_binary(Path) ).

%% @doc A generated lib URL ends in a tilde-separated decimal checksum and extension.
-spec has_checksum(Path) -> boolean() when Path :: binary() | string().
has_checksum(Path) when is_list(Path) ->
    has_checksum(unicode:characters_to_binary(Path));
has_checksum(Path) when is_binary(Path) ->
    case binary:split(Path, <<?SEP>>, [global]) of
        [_] -> false;
        Parts ->
            Last = lists:last(Parts),
            filename:extension(Last) =/= <<>>
                andalso is_checksum(filename:rootname(Last))
    end.

is_checksum(<<>>) -> false;
is_checksum(Bin) -> is_checksum_digits(Bin).

is_checksum_digits(<<>>) -> true;
is_checksum_digits(<<C, Rest/binary>>) when C >= $0, C =< $9 ->
    is_checksum_digits(Rest);
is_checksum_digits(_) -> false.

add_extension([]) ->
    [];
add_extension([ File ]) ->
    [ File ];
add_extension([ TimestampExt | Files ]) ->
    Extension = filename:extension(TimestampExt),
    lists:foldl(
        fun(F, Acc) ->
            [ add_extension_1(F,Extension) | Acc ]
        end,
        [],
        Files).

add_extension_1(F, Ext) when is_binary(F) ->
    Ext1 = z_convert:to_binary(Ext),
    <<F/binary, Ext1/binary>>.

uncollapse_dirs([]) ->
    [];
uncollapse_dirs([ File | Rest ]) ->
    case filename:dirname(File) of
        <<X>> when X =:= $. orelse X =:= $/ ->
            uncollapse_dirs(Rest, <<>>, [File]);
        N ->
            uncollapse_dirs(Rest, N, [File])
    end.

uncollapse_dirs([], _Dirname, Acc) ->
    Acc;
uncollapse_dirs([ <<>> | Rest ], Dirname, Acc) ->
    uncollapse_dirs(Rest, Dirname, Acc);
uncollapse_dirs([ Rest ], _Dirname, Acc) ->
    [ Rest | Acc ];
uncollapse_dirs([ <<$/,_/binary>> = File | Rest ], _Dirname, Acc) ->
    uncollapse_dirs(Rest, filename:dirname(File), [ File | Acc ]);
uncollapse_dirs([ File | Rest ], Dirname, Acc) ->
    File1 = <<Dirname/binary, $/, File/binary>>,
    uncollapse_dirs(Rest, filename:dirname(File1), [ File1 | Acc ]).


%% @doc Try to remove directory names that are the same as the directory of the previous file in the list.
collapse_dirs([]) ->
    [];
collapse_dirs([ File | Files ]) ->
    collapse_dirs(
        Files,
        binary:split( dirname( z_convert:to_binary(File)), <<"/">>, [global] ),
        [ ensure_abspath(filename:rootname(File)) ]).

collapse_dirs([], _PrevTk, Acc) ->
    lists:reverse(Acc);
collapse_dirs([ File | Files ], PrevTk, Acc) ->
    FileTk = binary:split( dirname(File), <<"/">>, [global] ),
    case drop_prefix(PrevTk, FileTk) of
        {[], []} ->
            % File is in the same directory
            collapse_dirs(Files, FileTk, [filename:rootname(filename:basename(File)) | Acc ]);
        {[], B} ->
            % File is in a subdirectory from A
            RelFile = [ lists:join($/, B), $/, filename:rootname(filename:basename(File))],
            collapse_dirs(Files, FileTk, [RelFile | Acc]);
        {_A, _B} ->
            % File is in a (sub-)directory higher from the previous one, reset to top level
            collapse_dirs(Files, FileTk, [ensure_abspath(filename:rootname(File)) | Acc ])
    end.

drop_prefix([A|RestA], [A|RestB]) ->
    drop_prefix(RestA, RestB);
drop_prefix(A, B) ->
    {A, B}.

dirname(F) ->
    case filename:dirname(F) of
        <<".">> -> <<>>;
        Dirname -> Dirname
    end.

ensure_abspath(<<$/, _/binary>> = File) ->
    File;
ensure_abspath(File) ->
    <<$/, File/binary>>.


%% @doc Calculate a checksum of the mod times of the list of files.
checksum(Files, Context) ->
    checksum(Files, [], {0, 0}, Context).

checksum([], FoundFiles, State, _Context) ->
    {fletcher_final(State), lists:reverse(FoundFiles)};
checksum([File|Files], FoundFiles, State, Context) ->
    case z_module_indexer:find(lib, File, Context) of
        {ok, #module_index{filepath=FilePath}} ->
            State1 = dt_checksum(last_modified(FilePath), State),
            checksum(Files, [ File | FoundFiles ], State1, Context);
        {error, enoent} ->
            case File of
                <<"lib/", File1/binary>> ->
                    case z_module_indexer:find(lib, File1, Context) of
                        {ok, #module_index{filepath=FilePath}} ->
                            State1 = dt_checksum(last_modified(FilePath), State),
                            checksum(Files, [ File1 | FoundFiles ], State1, Context);
                        {error, enoent} ->
                            %% Not found, skip the file
                            ?LOG_WARNING(#{
                                text => <<"Lib file not found">>,
                                file => File
                            }),
                            checksum(Files, [ File | FoundFiles ], State, Context)
                    end;
                _ ->
                    %% Not found, skip the file
                    ?LOG_WARNING(#{
                        text => <<"Lib file not found">>,
                        file => File
                    }),
                    checksum(Files, [ File | FoundFiles ], State, Context)
            end
    end.

last_modified(FilePath) ->
    case z_file_mtime:mtime(FilePath) of
        {ok, MTime} -> MTime;
        {error, notfound} -> {{0,0,0},{0,0,0}}
    end.

dt_checksum({{Year, Month, Day}, {Hour, Minute, Second}}, State) ->
    fletcher_sum(Year, fletcher_sum(Month, fletcher_sum(Day,
        fletcher_sum(Hour, fletcher_sum(Minute, fletcher_sum(Second, State)))))).

%% Calculation of Fletcher32 checksum
fletcher_final({Sum1, Sum2}) ->
    (Sum2 bsl 16) bor Sum1.

fletcher_sum(Val, {Sum1, Sum2}) ->
    Sum1_1 = (Sum1 + Val) rem 16#FFFF,
    {Sum1_1, (Sum2 + Sum1_1) rem 16#FFFF}.

%% @doc Split the list of files in js and css files, remove leading '/'
split_css_js(Files) ->
    split_css_js(Files, [], []).

split_css_js([], CssAcc, JsAcc) ->
    {lists:reverse(CssAcc), lists:reverse(JsAcc)};
split_css_js([<<$/,File/binary>>|Rest], CssAcc, JsAcc) ->
    split_css_js([File|Rest], CssAcc, JsAcc);
split_css_js([File|Rest], CssAcc, JsAcc) when is_binary(File) ->
    case filename:extension(File) of
        <<".css">> -> split_css_js(Rest, [File|CssAcc], JsAcc);
        <<".js">>  -> split_css_js(Rest, CssAcc, [File|JsAcc]);
        _ -> split_css_js(Rest, CssAcc, JsAcc)
    end;
split_css_js([File|Rest], CssAcc, JsAcc) ->
    FileB = z_convert:to_binary(File),
    split_css_js([FileB|Rest], CssAcc, JsAcc).
