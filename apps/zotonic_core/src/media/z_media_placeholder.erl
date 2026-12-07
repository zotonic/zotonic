%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Generate and store a small source placeholder for each medium.
%% @end

%% Copyright 2026 Marc Worrell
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

-module(z_media_placeholder).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "frontend_developer",
        "media_management", "image_management", "media_resource"
    ]
}).
-moduledoc("
Generate one small GIF placeholder per medium to display while its full image loads.
The GIF is at most 8 pixels on its longest side, with at most 8 palette entries
including a single transparent color. Partial alpha is thresholded at 50% after
resizing. Colors and source orientation are preserved.

Use the image tag's `placeholder` option:

```django
{% image id placeholder loading=\"lazy\" style=\"border-radius: 4px;\" %}
```

The image tag merges the background into its existing style, with caller styles
last, and checks resource visibility before including the inline image. The CSS
bundles in `base.tpl`, `base_simple.tpl` and `admin_base.tpl` include the supporting
stylesheet. Custom base templates must add `css/z.image-placeholder.css` to their
head CSS bundle, preferably before site styles. The shared `_html_head.tpl` and
`_html_head_admin.tpl` includes do not load it. If using `lib collect`, follow it
with an ordinary CSS lib tag or `lib flush=\"css\"` before closing the head.
CSP must permit inline styles and `data:` images.
No JavaScript is needed. The placeholder is source-specific: mediaclass crops,
image edits and other transformations are not reproduced. Its background remains
behind the loaded image, including transparent areas.

Generation and backfilling
-------------------------

`mod_base` queues generation on medium updates. An extracted `preview_filename`
is preferred, including document previews and video posters; otherwise an image
medium's `filename` is used. Non-image media without a preview are skipped.
Rendering never starts conversion or queues work. A missing placeholder simply
leaves the normal image tag unchanged.

For existing media, queue a resumable backfill:

```erlang
z_media_placeholder:backfill(Context).
```

`backfill/1` requires `use mod_admin_config`, returning `ok` or `{error, eacces}`.
Rerunning it also queues older generator versions. `queue/2`, `generate/4` and
`backfill/3` are trusted internal task APIs without ACL checks. This utility module has no
template, HTTP or MQTT model routes.

Representative color
--------------------

`placeholder_color` is the arithmetic mean of the quantized placeholder's visible
RGB pixels, rounded to an uppercase `#RRGGBB` value. Transparent pixels are ignored;
a fully transparent placeholder has no color (`undefined`). This approximates the
source's average color, not its most frequent color or a mediaclass crop.
The same ImageMagick invocation writes the GIF and returns at most 256 RGBA bytes
for averaging in Erlang. No extra conversion or source read is needed.

Read it with `m_media:get/2` from Erlang or `m.media[id].placeholder_color` in a
template, subject to normal media access checks. Like the GIF, use it only when
`placeholder_source` matches `source(Medium)`. It may be absent until generation
finishes. Backfill regenerates older placeholders to add the color.
Use `{% image id placeholder_color %}` to apply the color as an inline background.
Caller style declarations come last and take precedence. This option needs no
placeholder stylesheet. It can be combined with `placeholder` to set both color
and GIF backgrounds. A solid background fills transparent areas of the loaded
image, so it is only applied when explicitly requested. Rendering checks visibility,
source identity and the hex format; missing or invalid colors add no style.

Storage and lifecycle
---------------------

The medium properties `placeholder_data_url`, `placeholder_color`, `placeholder_source` and
`placeholder_version` hold the completed result. Jobs are deduplicated by medium,
source filename and generator version. Conversion uses the media preview job
queue and sandboxed ImageMagick, with bounded retries on conversion errors.

Before saving, the worker locks the medium row and rechecks the source filename.
Completion invalidates the medium and depicting-resource caches. Source changes
make older placeholders ineligible for rendering; deleting the medium removes
its properties. Resized-preview cleanup does not affect these source placeholders.
").

-export([queue/2, generate/4, backfill/1, backfill/3, source/1, data_url/2, color/2]).

-include_lib("zotonic.hrl").

-define(VERSION, 3).

%% Trusted internal task API; callers are responsible for authorization.
-spec queue(Id, Context) -> ok when Id :: integer(), Context :: z:context().
queue(Id, Context) ->
    Medium = m_media:get(Id, Context),
    case source(Medium) of
        undefined -> ok;
        Filename ->
            case Medium of
                #{<<"placeholder_source">> := Filename, <<"placeholder_version">> := ?VERSION} -> ok;
                _ ->
                    Key = z_crypto:hex_sha2(term_to_binary({Id, Filename, ?VERSION})),
                    {ok, _} = z_pivot_rsc:insert_task_after_transaction(
                        0, ?MODULE, generate, Key, [Id, Filename, 0], Context),
                    ok
            end
    end.

-spec source(Medium) -> binary() | undefined when Medium :: map() | undefined.
source(#{<<"preview_filename">> := F}) when is_binary(F), F =/= <<>> -> F;
source(#{<<"mime">> := <<"image/", _/binary>>, <<"filename">> := F})
    when is_binary(F), F =/= <<>> -> F;
source(_) -> undefined.

%% Reject stale and untrusted imported values before including them in CSS.
-spec data_url(Medium, Filename) -> binary() | undefined
    when Medium :: term(), Filename :: binary().
data_url(#{<<"placeholder_source">> := Filename, <<"placeholder_version">> := Version,
        <<"placeholder_data_url">> := <<"data:image/gif;base64,", Encoded/binary>> = Url}, Filename)
    when (Version =:= 1 orelse Version =:= 2 orelse Version =:= ?VERSION), byte_size(Url) =< 1024 ->
    case re:run(Encoded, <<"^[A-Za-z0-9+/]+={0,2}$">>, [{capture, none}]) of
        match -> Url;
        nomatch -> undefined
    end;
data_url(_, _) -> undefined.

%% Reject stale and untrusted imported values before including them in CSS.
-spec color(Medium, Filename) -> binary() | undefined
    when Medium :: term(), Filename :: binary().
color(#{<<"placeholder_source">> := Filename, <<"placeholder_version">> := ?VERSION,
        <<"placeholder_color">> := <<"#", Hex:6/binary>> = Color}, Filename) ->
    case re:run(Hex, <<"^[0-9A-Fa-f]{6}$">>, [{capture, none}]) of
        match -> Color;
        nomatch -> undefined
    end;
color(_, _) -> undefined.

-spec generate(Id, Filename, Attempt, Context) -> ok | {delay, integer(), list()}
    when Id :: integer(), Filename :: binary(), Attempt :: non_neg_integer(), Context :: z:context().
generate(Id, Filename, Attempt, Context) ->
    case source(m_media:get(Id, Context)) of
        Filename ->
            Result = case m_cafs:lookup(Filename, Context) of
                {ok, Hash} ->
                    m_cafs:with_local_file(Hash, fun(File) -> convert(File, Context) end, Context);
                {error, enoent} ->
                    convert_legacy(Filename, Context)
            end,
            case Result of
                {ok, Url, Color} -> save(Id, Filename, Url, Color, Context);
                {error, Reason} when Attempt < 3 ->
                    ?LOG_WARNING(#{text => <<"Retrying image placeholder generation">>,
                        in => zotonic_core, rsc_id => Id, result => error, reason => Reason}),
                    {delay, 60 * (Attempt + 1), [Id, Filename, Attempt + 1]};
                {error, Reason} ->
                    ?LOG_WARNING(#{text => <<"Image placeholder generation failed">>,
                        in => zotonic_core, rsc_id => Id, result => error, reason => Reason}),
                    ok
            end;
        _ -> ok
    end.

convert_legacy(Filename, Context) ->
    case z_file_request:lookup_file(Filename, Context) of
        {ok, Info} ->
            case z_file_request:content_file(Info, Context) of
                {ok, File} -> convert(File, Context);
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error
    end.

convert(File, Context) ->
    Out = z_tempfile:new(".gif"),
    Guard = z_media_temp:guard(Out, file),
    try
        jobs:run(media_preview_jobs, fun() -> convert(File, Out, z_media_imagemagick:selected(), Context) end)
    after
        file:delete(Out),
        z_media_temp:release(Guard)
    end.

convert(_File, _Out, #{cmd := false}, _Context) -> {error, imagemagick_missing};
convert(File, Out, Installation, Context) ->
    %% GIF has one transparent palette entry. Threshold alpha after resizing,
    %% before quantization, so transparency is included in the eight-color limit.
    %% Read only the first frame; preserve aspect ratio and never upscale.
    Cmd = unicode:characters_to_binary([
        maps:get(cmd, Installation), " ",
        z_filelib:os_filename(z_convert:to_list(File) ++ "[0]"),
        " -auto-orient -resize '8x8>' -channel A -threshold 50% +channel",
        " +dither -colors 8 -strip -write ", z_filelib:os_filename(z_convert:to_list(Out)),
        " -depth 8 rgba:-"
    ]),
    Options = #{read => [File], write => [Out], max_size => 1024,
        media_runner_imagemagick => maps:with([major, tool], Installation)},
    case z_exec:run(imagemagick, Cmd, Options, Context) of
        {ok, Pixels} when byte_size(Pixels) > 0, byte_size(Pixels) =< 256,
                byte_size(Pixels) rem 4 =:= 0 ->
            read_placeholder(Out, average_color(Pixels, 0, 0, 0, 0));
        {ok, _} -> {error, invalid_placeholder_pixels};
        {error, _} = Error -> Error
    end.

%% Average the quantized RGB channels, counting only visible pixels. The alpha
%% threshold above makes every pixel either fully transparent or fully opaque.
average_color(<<_, _, _, 0, Rest/binary>>, R, G, B, N) ->
    average_color(Rest, R, G, B, N);
average_color(<<R0, G0, B0, _, Rest/binary>>, R, G, B, N) ->
    average_color(Rest, R + R0, G + G0, B + B0, N + 1);
average_color(<<>>, _, _, _, 0) -> undefined;
average_color(<<>>, R, G, B, N) ->
    Hex = binary:encode_hex(<<(round(R / N)), (round(G / N)), (round(B / N))>>),
    <<"#", Hex/binary>>.

read_placeholder(File, Color) ->
    case file:read_file(File) of
        {ok, <<"GIF", _/binary>> = Data} when byte_size(Data) =< 512 ->
            {ok, <<"data:image/gif;base64,", (base64:encode(Data))/binary>>, Color};
        {ok, _} -> {error, invalid_placeholder};
        {error, _} = Error -> Error
    end.

save(Id, Filename, Url, Color, Context) ->
    Result = z_db:transaction(fun(Ctx) ->
        case z_db:qmap_props_row("select * from medium where id=$1 for update", [Id], Ctx) of
            {ok, Medium} ->
                case source(Medium) of
                    Filename ->
                        {ok, 1} = z_db:update(medium, Id, #{
                            <<"placeholder_source">> => Filename,
                            <<"placeholder_version">> => ?VERSION,
                            <<"placeholder_data_url">> => Url,
                            <<"placeholder_color">> => Color
                        }, Ctx),
                        saved;
                    _ -> stale
                end;
            {error, enoent} -> stale
        end
    end, Context),
    case Result of
        saved ->
            z_depcache:flush(Id, Context),
            z_depcache:flush({medium, Id}, Context),
            z_depcache:flush({medium, Filename}, Context),
            lists:foreach(fun(RscId) -> z_depcache:flush(RscId, Context) end,
                m_edge:subjects(Id, depiction, Context)),
            ok;
        stale -> ok;
        {rollback, Reason} -> error(Reason)
    end.

%% @doc Explicit administrator backfill; ordinary page rendering never queues work.
-spec backfill(Context) -> ok | {error, term()} when Context :: z:context().
backfill(Context) ->
    case z_acl:is_allowed(use, mod_admin_config, Context) of
        false -> {error, eacces};
        true ->
            Last = z_db:q1("select coalesce(max(id), 0) from medium", Context),
            {ok, _} = z_pivot_rsc:insert_task_after(0, ?MODULE, backfill,
                <<"medium">>, [0, Last], Context),
            ok
    end.

-spec backfill(After, Last, Context) -> ok | {delay, integer(), list()}
    when After :: integer(), Last :: integer(), Context :: z:context().
backfill(After, Last, Context) ->
    case z_db:q("select id from medium where id>$1 and id<=$2 order by id limit 100", [After, Last], Context) of
        [] -> ok;
        Rows ->
            lists:foreach(fun({Id}) -> queue(Id, Context) end, Rows),
            {Next} = lists:last(Rows),
            {delay, 1, [Next, Last]}
    end.
