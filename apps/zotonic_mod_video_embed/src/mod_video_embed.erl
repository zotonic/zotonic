%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2026 Marc Worrell
%% @doc Store and render embedded videos and fetch provider thumbnails.
%% The resource's medium holds embed information in place of an uploaded video.
%% @end

%% Copyright 2009-2026 Marc Worrell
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

-module(mod_video_embed).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "integrator", "module", "video_management", "media_management", "api_and_integration", "oembed"
    ]
}).
-moduledoc("
This module, if activated, checks the pasted URLs in the *create media / page* dialog of the admin. It will show an
embed option for Youtube and Vimeo URLs. It will also cleanup pasted embed code for these and other services.

When used in the Zotonic site, the {% media %} tag then displays the embed code.

This module accompanies `module#mod_oembed` and can be used for integrating with services that
do not have oEmbed support but do provide HTML embed-code functionality.
Video embed helper module for normalizing and rendering embeddable media URLs/code.


Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_media_import`: Recognize youtube and vimeo URLs, generate the correct embed code using `z_url_metadata:p`.
- `observe_media_import_medium`: Import a embedded medium for a rsc_import using `z_sanitize:html`.
- `observe_media_preview_recreate`: Fetch a new thumbnail from YouTube or Vimeo.
- `observe_media_stillimage`: Return the stored preview or a service-specific fallback image.
- `observe_media_viewer`: Return the media viewer for the embedded video (that is, when it is an embedded media) using `z_template:render_to_iolist`.
- `observe_rsc_update`: Check if the update contains video embed information using `z_acl:is_allowed`.

Delegate callbacks:

- `event/2` with `submit` messages: `add_video_embed`.
").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Video embed").
-mod_description("Embed youtube, vimeo and other movies as media pages.").
-mod_prio(600).
-mod_depends([admin]).
-mod_provides([video_embed]).

%% interface functions
-export([
    observe_rsc_update/3,
    observe_media_viewer/2,
    observe_media_preview_recreate/2,
    observe_media_stillimage/2,
    observe_media_import/2,
    observe_media_import_medium/2,
    event/2,

    spawn_preview_create/3
]).

-export([
    test/0,
    videoid_to_image/2
    ]).

-include_lib("zotonic_core/include/zotonic.hrl").

%% Fantasy mime type to distinguish embeddable html fragments.
-define(EMBED_MIME, <<"text/html-video-embed">>).

%% @doc Check if the update contains video embed information.  If so then update the attached medium item.
-spec observe_rsc_update(#rsc_update{}, {ok, m_rsc:props()} | {error, term()}, z:context()) ->
          {ok, m_rsc:props()}
        | {error, term()}.
observe_rsc_update(#rsc_update{action=insert, id=Id}, {ok, Props}, Context) ->
    case maps:get(<<"video_embed_code">>, Props, undefined) of
        undefined ->
            {ok, Props};
        "" ->
            {ok, maps:remove(<<"video_embed_code">>, Props)};
        <<>> ->
            {ok, maps:remove(<<"video_embed_code">>, Props)};
        EmbedCodeRaw ->
            case z_acl:is_allowed(insert, #acl_media{ mime = ?EMBED_MIME }, Context) of
                true ->
                    EmbedCode = z_sanitize:html(z_html:unescape(EmbedCodeRaw), Context),
                    EmbedService = z_convert:to_binary(
                                        maps:get(<<"video_embed_service">>, Props, <<>>)),
                    {EmbedService1, EmbedId} = fetch_videoid_from_embed(EmbedService, EmbedCode),
                    MediaProps = #{
                        <<"mime">> => ?EMBED_MIME,
                        <<"video_embed_code">> => EmbedCode,
                        <<"video_embed_service">> => EmbedService1,
                        <<"video_embed_id">> => EmbedId
                    },
                    ok = m_media:replace(Id, MediaProps, Context),
                    spawn_preview_create(Id, MediaProps, Context);
                false ->
                    ?LOG_NOTICE(#{
                        text => <<"User not allowed to insert ", ?EMBED_MIME/binary>>,
                        in => zotonic_mod_video_embed,
                        result => error,
                        reason => eacces,
                        user_id => z_acl:user(Context),
                        mime => ?EMBED_MIME,
                        embed_code => EmbedCodeRaw
                    }),
                    ok
            end,
            Props1 = maps:remove(<<"video_embed_code">>,
                        maps:remove(<<"video_embed_service">>, Props)),
            {ok, Props1}
    end;
observe_rsc_update(#rsc_update{action=update, id=Id}, {ok, #{ <<"video_embed_code">> := EmbedCodeRaw } = Props}, Context) ->
    OldMediaProps = m_media:get(Id, Context),
    case EmbedCodeRaw of
        Empty when Empty =:= undefined; Empty =:= <<>>; Empty =:= "" ->
            % Delete the media record iff the media mime type is our mime type
            case OldMediaProps of
                #{ <<"mime">> := ?EMBED_MIME } ->
                    m_media:delete(Id, Context);
                _ ->
                    ok
            end;
        _ ->
            EmbedCode = z_sanitize:html(z_html:unescape(EmbedCodeRaw), Context),
            EmbedService = maps:get(<<"video_embed_service">>, Props, <<>>),
            {EmbedService1, EmbedId} = fetch_videoid_from_embed(EmbedService, EmbedCode),
            MediaProps = #{
                <<"mime">> => ?EMBED_MIME,
                <<"video_embed_code">> => EmbedCode,
                <<"video_embed_service">> => EmbedService1,
                <<"video_embed_id">> => EmbedId
            },
            case OldMediaProps of
                #{ <<"mime">> := ?EMBED_MIME } ->
                    case        z_utils:are_equal(maps:get(<<"video_embed_code">>, OldMediaProps, undefined), EmbedCode)
                        andalso z_utils:are_equal(maps:get(<<"video_embed_service">>, OldMediaProps, undefined), EmbedService)
                    of
                        true ->
                            ok;
                        false ->
                            ok = m_media:replace(Id, MediaProps, Context),
                            spawn_preview_create(Id, MediaProps, Context)
                    end;
                _ ->
                    ok = m_media:replace(Id, MediaProps, Context),
                    spawn_preview_create(Id, MediaProps, Context)
            end
    end,
    Props1 = maps:remove(<<"video_embed_code">>,
                maps:remove(<<"video_embed_service">>, Props)),
    {ok, Props1};
observe_rsc_update(#rsc_update{}, {ok, Props}, _Context) ->
    {ok, Props};
observe_rsc_update(#rsc_update{}, {error, _} = Error, _Context) ->
    Error.


%% @doc Return the media viewer for the embedded video (that is, when it is an embedded media).
-spec observe_media_viewer(#media_viewer{}, z:context()) -> undefined | {ok, template_compiler:render_result()}.
observe_media_viewer(#media_viewer{
        id = Id,
        props = #{ <<"mime">> := ?EMBED_MIME } = Props,
        options = Options
    }, Context) ->
    case maps:get(<<"video_embed_code">>, Props, undefined) of
        EmbedCode when is_binary(EmbedCode) ->
            EmbedCode1 = binary:replace(EmbedCode, <<"http://">>, <<"https://">>, [global]),
            IsIframe = binary:match(EmbedCode1, <<"<iframe">>) =/= nomatch,
            Vars = [
                {html, EmbedCode1},
                {is_iframe, IsIframe},
                {medium, Props}
            ],
            {Html, _} = z_template:render_to_iolist("_video_embed.tpl", Vars, Context),
            case z_notifier:first(#media_viewer_consent{
                    id = Id,
                    consent = all,
                    html = Html,
                    viewer_props = Props,
                    viewer_options = Options
                }, Context)
            of
                undefined ->
                    {ok, Html};
                {ok, _} = ConsentHtml ->
                    ConsentHtml
            end;
        _ ->
            undefined
    end;
observe_media_viewer(#media_viewer{}, _Context) ->
    undefined.


-spec observe_media_preview_recreate(#media_preview_recreate{}, z:context()) ->
    z_media_preview_source:result() | undefined.
observe_media_preview_recreate(#media_preview_recreate{props=#{<<"mime">> := ?EMBED_MIME} = Props}, Context) ->
    Service = z_convert:to_binary(maps:get(<<"video_embed_service">>, Props, undefined)),
    EmbedId = z_convert:to_binary(maps:get(<<"video_embed_id">>, Props, undefined)),
    case {Service, EmbedId} of
        {_, <<>>} -> {error, no_embed_id};
        {S, _} when S =:= <<"youtube">>; S =:= <<"vimeo">> ->
            case fetch_video_metadata(Service, EmbedId, Context) of
                {ok, #{<<"thumbnail_url">> := Url}} -> z_media_preview_source:download(Url, Context);
                {ok, _} -> {error, no_thumbnail};
                {error, _} = Error -> Error
            end;
        _ -> {error, unsupported}
    end;
observe_media_preview_recreate(#media_preview_recreate{}, _) ->
    undefined.

%% @doc Return the filename of a still image to be used for image tags.
-spec observe_media_stillimage(#media_stillimage{}, z:context()) -> undefined | {ok, file:filename_all()}.
observe_media_stillimage(#media_stillimage{id=_Id, props= #{ <<"mime">> := ?EMBED_MIME } = Props}, _Context) ->
    case maps:get(<<"preview_filename">>, Props, undefined) of
        PreviewFile when is_binary(PreviewFile), PreviewFile =/= <<>> ->
            {ok, PreviewFile};
        _ ->
            case maps:get(<<"video_embed_service">>, Props, undefined) of
                <<"youtube">> -> {ok, <<"lib/images/youtube.jpg">>};
                <<"vimeo">> -> {ok, <<"lib/images/vimeo.jpg">>};
                _ -> {ok, <<"lib/images/embed.jpg">>}
            end
    end;
observe_media_stillimage(#media_stillimage{}, _Context) ->
    undefined.


%% @doc Import a embedded medium for a rsc_import. Sanitize the provided html.
-spec observe_media_import_medium(#media_import_medium{}, z:context()) -> undefined | ok.
observe_media_import_medium(#media_import_medium{
        id = Id,
        medium = #{
            <<"mime">> := ?EMBED_MIME,
            <<"video_embed_code">> := EmbedCode,
            <<"video_embed_service">> := EmbedService,
            <<"video_embed_id">> := EmbedId
        } = Medium }, Context) ->
    MediaProps = maps:merge(#{
        <<"mime">> => ?EMBED_MIME,
        <<"video_embed_code">> => z_sanitize:html(EmbedCode, Context),
        <<"video_embed_service">> => z_string:to_name(EmbedService),
        <<"video_embed_id">> => EmbedId,
        <<"height">> => as_int(maps:get(<<"height">>, Medium, undefined)),
        <<"width">> => as_int(maps:get(<<"width">>, Medium, undefined)),
        <<"orientation">> => as_int(maps:get(<<"orientation">>, Medium, undefined)),
        <<"media_import">> => z_sanitize:uri( maps:get(<<"media_import">>, Medium, undefined ))
    }, import_video_embed_metadata(Medium)),
    OldMediaProps = m_media:get(Id, Context),
    case OldMediaProps of
        #{ <<"mime">> := ?EMBED_MIME } ->
            case        z_utils:are_equal(maps:get(<<"video_embed_code">>, OldMediaProps, undefined), EmbedCode)
                andalso z_utils:are_equal(maps:get(<<"video_embed_service">>, OldMediaProps, undefined), EmbedService)
            of
                true ->
                    ok;
                false ->
                    ok = m_media:replace(Id, MediaProps, Context),
                    spawn_preview_create(Id, MediaProps, Context)
            end;
        _ ->
            ok = m_media:replace(Id, MediaProps, Context),
            spawn_preview_create(Id, MediaProps, Context)
    end,
    ok;
observe_media_import_medium(#media_import_medium{}, _Context) ->
    undefined.


as_int(undefined) -> undefined;
as_int(N) -> z_convert:to_integer(N).


%% @doc Recognize youtube and vimeo URLs, generate the correct embed code
observe_media_import(#media_import{host_rev=[<<"com">>, <<"youtube">> | _], metadata=MD} = MI, Context) ->
    media_import(<<"youtube">>, ?__("Youtube Video", Context), MD, MI, Context);
observe_media_import(#media_import{host_rev=[<<"com">>, <<"vimeo">> | _], metadata=MD} = MI, Context) ->
    media_import(<<"vimeo">>, ?__("Vimeo Video", Context), MD, MI, Context);
observe_media_import(#media_import{}, _Context) ->
    undefined.

media_import(Service, Descr, MD, MI, Context) ->
    case media_import_1(Service, Descr, MD, MI, Context) of
        undefined ->
            media_import_retry(Service, Descr, MD, MI, Context);
        Imports ->
            Imports
    end.

media_import_1(Service, Descr, MD, MI, Context) ->
    H = z_convert:to_integer(z_url_metadata:p([<<"og:video:height">>, <<"twitter:player:height">>], MD)),
    W = z_convert:to_integer(z_url_metadata:p([<<"og:video:width">>, <<"twitter:player:width">>], MD)),
    VideoId = fetch_videoid_from_url(Service, MI#media_import.url),
    case is_integer(H) andalso is_integer(W) andalso VideoId =/= <<>> of
        true ->
            VideoIdBin = z_convert:to_binary(VideoId),
            VideoMetadata = videoid_metadata(Service, VideoIdBin, Context),
            PreviewUrl = maps:get(<<"thumbnail_url">>, VideoMetadata, undefined),
            [
                media_import_props_video(Service, Descr, MD, MI, H, W, VideoId, PreviewUrl, VideoMetadata, Context),
                media_import_props_image(MD, PreviewUrl, Context)
            ];
        false ->
            undefined
    end.

media_import_retry(<<"youtube">>, Descr, MD, MI, Context) ->
    case z_url_metadata:p(final_url, MD) of
        <<"https://www.youtube.com/embed/", Code/binary>> ->
            URL = case z_url_metadata:p(canonical_url, MD) of
                undefined ->
                    <<"https://www.youtube.com/watch?v=", Code/binary>>;
                CanonicalUrl ->
                    CanonicalUrl
            end,
            case z_url_metadata:fetch(URL) of
                {ok, MD1} ->
                    media_import_1(<<"youtube">>, Descr, MD1, MI, Context);
                {error, _} ->
                    undefined
            end;
        _ ->
            undefined
    end;
media_import_retry(_Service, _Descr, _MD, _MI, _Context) ->
    undefined.

media_import_props_video(Service, Descr, MD, MI, H, W, VideoId, PreviewUrl, VideoMetadata, Context) ->
    JsonLDVideo = json_ld_video(MD),
    VideoIdBin = z_convert:to_binary(VideoId),
    PreviewUrl1 = first_defined([
        PreviewUrl,
        z_url_metadata:p(image, MD),
        json_ld_value(<<"thumbnailUrl">>, JsonLDVideo),
        json_ld_thumbnail_url(JsonLDVideo)
    ]),
    VideoEmbedMetadata = video_embed_metadata(MD, PreviewUrl1, VideoMetadata),
    #media_import_props{
        prio = 1,
        category = video,
        module = ?MODULE,
        description = Descr,
        rsc_props = #{
            <<"title">> => first_defined([
                z_url_metadata:p(title, MD),
                json_ld_value(<<"name">>, JsonLDVideo)
            ]),
            <<"summary">> => first_defined([
                z_url_metadata:p(summary, MD),
                json_ld_value(<<"description">>, JsonLDVideo)
            ]),
            <<"website">> => MI#media_import.url
        },
        medium_props = maps:merge(#{
            <<"mime">> => ?EMBED_MIME,
            <<"width">> => W,
            <<"height">> => H,
            <<"video_embed_service">> => Service,
            <<"video_embed_code">> => embed_code(Service, H, W, VideoId, Context),
            <<"video_embed_id">> => VideoIdBin,
            <<"media_import">> => MI#media_import.url
        }, VideoEmbedMetadata),
        preview_url = PreviewUrl1
    }.

video_embed_metadata(MD, PreviewUrl, VideoMetadata) ->
    JsonLDVideo = json_ld_video(MD),
    filter_metadata(#{
        <<"video_embed_site">> => z_url_metadata:p(site_name, MD),
        <<"video_embed_author">> => first_defined([
            json_ld_author(JsonLDVideo),
            z_url_metadata:p(author, MD)
        ]),
        <<"video_embed_canonical_url">> => z_url_metadata:p(canonical_url, MD),
        <<"video_embed_final_url">> => z_url_metadata:p(final_url, MD),
        <<"video_embed_thumbnail_url">> => first_defined([
            PreviewUrl,
            json_ld_value(<<"thumbnailUrl">>, JsonLDVideo),
            json_ld_thumbnail_url(JsonLDVideo)
        ]),
        <<"duration">> => first_defined([
            duration_seconds(maps:get(<<"duration">>, VideoMetadata, undefined)),
            duration_seconds(json_ld_value(<<"duration">>, JsonLDVideo)),
            duration_seconds(z_url_metadata:p([<<"og:video:duration">>, <<"video:duration">>], MD))
        ]),
        <<"video_embed_published">> => first_defined([
            json_ld_value(<<"datePublished">>, JsonLDVideo),
            json_ld_value(<<"uploadDate">>, JsonLDVideo),
            z_url_metadata:p([
                <<"article:published_time">>,
                <<"video:release_date">>,
                <<"datepublished">>,
                <<"publishdate">>
            ], MD)
        ]),
        <<"video_embed_tags">> => first_defined([
            tags_metadata(json_ld_value(<<"keywords">>, JsonLDVideo)),
            z_url_metadata:p(tags, MD)
        ])
    }).

import_video_embed_metadata(Medium) ->
    filter_metadata(#{
        <<"video_embed_site">> => text_metadata(maps:get(<<"video_embed_site">>, Medium, undefined)),
        <<"video_embed_author">> => text_metadata(maps:get(<<"video_embed_author">>, Medium, undefined)),
        <<"video_embed_canonical_url">> => sanitize_uri(maps:get(<<"video_embed_canonical_url">>, Medium, undefined)),
        <<"video_embed_final_url">> => sanitize_uri(maps:get(<<"video_embed_final_url">>, Medium, undefined)),
        <<"video_embed_thumbnail_url">> => sanitize_uri(maps:get(<<"video_embed_thumbnail_url">>, Medium, undefined)),
        <<"duration">> => duration_seconds(maps:get(<<"duration">>, Medium, undefined)),
        <<"video_embed_published">> => text_metadata(maps:get(<<"video_embed_published">>, Medium, undefined)),
        <<"video_embed_tags">> => tags_metadata(maps:get(<<"video_embed_tags">>, Medium, undefined))
    }).

filter_metadata(Metadata) ->
    maps:filter(
        fun
            (_K, undefined) -> false;
            (_K, <<>>) -> false;
            (_K, []) -> false;
            (_K, _V) -> true
        end,
        Metadata).

first_defined([]) ->
    undefined;
first_defined([undefined | Vs]) ->
    first_defined(Vs);
first_defined([<<>> | Vs]) ->
    first_defined(Vs);
first_defined([V | _]) ->
    V.

tags_metadata(Tags) when is_list(Tags) ->
    [ text_metadata(Tag) || Tag <- Tags, not z_utils:is_empty(Tag) ];
tags_metadata(Tags) when is_binary(Tags) ->
    tags_metadata(binary:split(Tags, <<",">>, [global]));
tags_metadata(_Tags) ->
    undefined.

text_metadata(undefined) ->
    undefined;
text_metadata(Text) ->
    z_convert:to_binary(Text).

sanitize_uri(undefined) ->
    undefined;
sanitize_uri(Uri) ->
    z_sanitize:uri(Uri).

json_ld_video(MD) ->
    json_ld_video(z_url_metadata:p(json_ld, MD), z_url_metadata:p(url, MD)).

json_ld_video(JsonLDs, Url) when is_list(JsonLDs) ->
    case json_ld_by_id(Url, JsonLDs) of
        undefined -> json_ld_video_object(JsonLDs);
        Video -> Video
    end;
json_ld_video(_JsonLDs, _Url) ->
    undefined.

json_ld_by_id(undefined, _JsonLDs) ->
    undefined;
json_ld_by_id(Url, JsonLDs) ->
    lists:foldl(
        fun
            (#{ <<"@id">> := ItemId } = JsonLD, undefined) when ItemId =:= Url -> JsonLD;
            (_JsonLD, Acc) -> Acc
        end,
        undefined,
        JsonLDs).

json_ld_video_object(JsonLDs) ->
    lists:foldl(
        fun
            (#{ <<"@type">> := <<"VideoObject">> } = JsonLD, undefined) -> JsonLD;
            (_JsonLD, Acc) -> Acc
        end,
        undefined,
        JsonLDs).

json_ld_value(_Key, undefined) ->
    undefined;
json_ld_value(Key, JsonLD) when is_map(JsonLD) ->
    case maps:get(Key, JsonLD, undefined) of
        [Value | _] -> Value;
        Value -> Value
    end.

json_ld_author(undefined) ->
    undefined;
json_ld_author(#{ <<"author">> := Author }) when is_map(Author) ->
    first_defined([
        maps:get(<<"name">>, Author, undefined),
        maps:get(<<"url">>, Author, undefined),
        maps:get(<<"@id">>, Author, undefined)
    ]);
json_ld_author(#{ <<"author">> := Author }) ->
    Author;
json_ld_author(_) ->
    undefined.

json_ld_thumbnail_url(#{ <<"thumbnail">> := Thumbnail }) when is_map(Thumbnail) ->
    maps:get(<<"url">>, Thumbnail, undefined);
json_ld_thumbnail_url(_) ->
    undefined.

media_import_props_image(_MD, undefined, _Context) ->
    undefined;
media_import_props_image(MD, PreviewUrl, Context) ->
    #media_import_props{
        prio = 10,
        category = image,
        description = m_rsc:p_no_acl(image, title, Context),
        rsc_props = #{
            <<"title">> => z_url_metadata:p(title, MD),
            <<"summary">> => z_url_metadata:p(summary, MD),
            <<"website">> => z_url_metadata:p(url, MD)
        },
        medium_props = #{
            <<"mime">> => z_convert:to_binary(z_media_identify:guess_mime(PreviewUrl))
        },
        medium_url = z_convert:to_binary(PreviewUrl)
    }.

fetch_videoid_from_embed(_Service, undefined) ->
    {<<>>, undefined};
fetch_videoid_from_embed(_Service, <<>>) ->
    {<<>>, undefined};
fetch_videoid_from_embed(Service, EmbedCode) ->
    case re:run(EmbedCode,
                <<"(src|href)=\"([^\"]*)\"">>,
                [global, notempty, {capture, all, binary}])
    of
        {match, [[_,_,Url]|_]} ->
            case url_to_service(Url) of
                undefined ->
                    {Service, <<>>};
                UrlService ->
                    {z_convert:to_binary(UrlService), fetch_videoid_from_url(UrlService, Url)}
            end;
        nomatch ->
            {Service, <<>>}
    end.

fetch_videoid_from_url(<<"youtube">>, Url) ->
    [Url1|_] = binary:split(Url, <<"?">>),
    case binary:split(Url1, <<"/embed/">>) of
        [_, Code] ->
            Code;
        _ ->
            {_Protocol, _Host, _Path, Qs, _Hash} = mochiweb_util:urlsplit(z_convert:to_list(Url)),
            Qs1 = mochiweb_util:parse_qs(Qs),
            z_convert:to_binary(proplists:get_value("v", Qs1))
    end;
fetch_videoid_from_url(<<"vimeo">>, Url) ->
    case uri_string:parse(Url) of
        #{ path := Path } ->
            case lists:reverse(binary:split(Path, <<"/">>, [global])) of
                [P1|_] ->
                    case z_utils:only_digits(P1) of
                        true -> z_convert:to_binary(P1);
                        false -> <<>>
                    end;
                [] ->
                    <<>>
            end;
        _ ->
            <<>>
    end;
fetch_videoid_from_url(_Service, _Url) ->
    <<>>.

url_to_service(<<"https://", Url/binary>>) -> url_to_service(Url);
url_to_service(<<"http://", Url/binary>>) -> url_to_service(Url);
url_to_service(<<"//", Url/binary>>) -> url_to_service(Url);
url_to_service(<<"www.youtube.com/", _/binary>>) -> <<"youtube">>;
url_to_service(<<"youtube.com/", _/binary>>) -> <<"youtube">>;
url_to_service(<<"www.vimeo.com/", _/binary>>) -> <<"vimeo">>;
url_to_service(<<"vimeo.com/", _/binary>>) -> <<"vimeo">>;
url_to_service(<<"player.vimeo.com/", _/binary>>) -> <<"vimeo">>;
url_to_service(_) -> undefined.


embed_code(<<"youtube">>, H, W, V, Context) ->
    iolist_to_binary([
        <<"<iframe width=\"">>,integer_to_list(W),
        <<"\" height=\"">>,integer_to_list(H),
        <<"\" src=\"//www.youtube.com/embed/">>, z_url:url_encode(V),
        <<"\" sandbox=\"">>, z_sanitize:default_sandbox_attr(Context),
        <<"\" style=\"border:none;\" allowfullscreen></iframe>">>
        ]);
embed_code(<<"vimeo">>, H, W, V, Context) ->
    iolist_to_binary([
        <<"<iframe width=\"">>,integer_to_list(W),
        <<"\" height=\"">>,integer_to_list(H),
        <<"\" src=\"//player.vimeo.com/video/">>, z_url:url_encode(V),
        <<"\" sandbox=\"">>, z_sanitize:default_sandbox_attr(Context),
        <<"\" style=\"border:none;\" allowfullscreen></iframe>">>
        ]).

%% @doc Handle the form submit from the "new media" dialog.  The form is defined in templates/_media_upload_panel.tpl.
-spec event(term(), z:context()) -> z:context() | {ok, integer()}.
event(#submit{message={add_video_embed, EventProps}}, Context) ->
    Actions = proplists:get_value(actions, EventProps, []),
    Id = proplists:get_value(id, EventProps),
    Callback = proplists:get_value(callback, EventProps),
    Stay = z_convert:to_bool(proplists:get_value(stay, EventProps, false)),
    EmbedService = z_context:get_q(<<"video_embed_service">>, Context),
    EmbedCode = z_context:get_q_validated(<<"video_embed_code">>, Context),

    case Id of
        %% Create a new page
        undefined ->
            SubjectId = proplists:get_value(subject_id, EventProps),
            ContentGroupdId = case proplists:get_value(content_group_id, EventProps) of
                                    undefined -> m_rsc:p_no_acl(SubjectId, content_group_id, Context);
                                    CGId -> CGId
                              end,
            Predicate = proplists:get_value(predicate, EventProps, depiction),
            Title   = z_context:get_q_validated(<<"title">>, Context),
            Props = #{
                <<"title">> => Title,
                <<"is_published">> => true,
                <<"category_id">> => video,
                <<"video_embed_service">> => EmbedService,
                <<"video_embed_code">> => EmbedCode,
                <<"content_group_id">> => ContentGroupdId
            },
            case m_rsc:insert(Props, Context) of
                {ok, MediaId} ->
                    spawn_preview_create(MediaId, Props, Context),

                    {_, ContextLink} = mod_admin:do_link(z_convert:to_integer(SubjectId), Predicate,
                                                         MediaId, Callback, Context),

                    ContextRedirect = case SubjectId of
                        undefined ->
                            case Stay of
                                false -> z_render:wire(
                                    {redirect, [
                                        {dispatch, "admin_edit_rsc"}, {id, MediaId}
                                    ]},
                                    ContextLink
                                );
                                true -> ContextLink
                            end;
                        _ -> ContextLink
                    end,
                    z_render:wire([
                        {dialog_close, []},
                        {growl, [{text, "Made the media page."}]}
                        | Actions], ContextRedirect);

                {error, Error} ->
                    ?LOG_ERROR(#{
                        text => <<"Error in add_video_embed">>,
                        in => zotonic_mod_video_embed,
                        result => error,
                        reason => Error,
                        props => Props,
                        subject_id => SubjectId
                    }),
                    z_render:growl_error("Could not create the media page.", Context)
            end;

        %% Update the current page
        N when is_integer(N) ->
            Props = #{
                <<"category_id">> => video,
                <<"video_embed_service">> => EmbedService,
                <<"video_embed_code">> => EmbedCode
            },
            case m_rsc:update(Id, Props, Context) of
                {ok, _} = Ok ->
                    Ok;
                {error, _} ->
                    z_render:growl_error("Could not update the page with the new embed code.", Context)
            end
    end.


%%====================================================================
%% support functions
%%====================================================================


%% Fetch or create a preview for the movie
spawn_preview_create(MediaId, InsertProps, Context) ->
    case z_convert:to_binary(maps:get(<<"video_embed_service">>, InsertProps, undefined)) of
        <<"youtube">> ->
            spawn(fun() -> preview_youtube(MediaId, InsertProps, z_context:prune_for_async(Context)) end);
        <<"vimeo">> ->
            spawn(fun() -> preview_vimeo(MediaId, InsertProps, z_context:prune_for_async(Context)) end);
        _ -> nop
    end.

% @doc Fetch the preview image of a youtube video. The preview is located at: http://img.youtube.com/vi/[code]/0.jpg
% @todo Make this more robust wrt http errors.
preview_youtube(MediaId, InsertProps, Context) ->
    case z_convert:to_binary(maps:get(<<"video_embed_id">>, InsertProps, <<>>)) of
        <<>> ->
            static_preview(MediaId, <<"images/youtube.jpg">>, Context);
        EmbedId ->
            Url = videoid_to_image(<<"youtube">>, EmbedId),
            m_media:save_preview_url(MediaId, Url, Context)
    end.

% @doc Fetch the preview image of a vimeo video.
% @todo Make this more robust wrt http errors.
preview_vimeo(MediaId, InsertProps, Context) ->
    case z_convert:to_binary(maps:get(<<"video_embed_id">>, InsertProps, <<>>)) of
        <<>> ->
            static_preview(MediaId, <<"images/vimeo.jpg">>, Context);
        EmbedId ->
            case videoid_to_image(<<"vimeo">>, EmbedId) of
                undefined ->
                    static_preview(MediaId, <<"images/vimeo.jpg">>, Context);
                ImgUrl ->
                    m_media:save_preview_url(MediaId, ImgUrl, Context)
            end
    end.

videoid_to_image(<<"youtube">>, EmbedId) ->
    "https://img.youtube.com/vi/"++z_convert:to_list(EmbedId)++"/0.jpg";
videoid_to_image(<<"vimeo">>, EmbedId) ->
    maps:get(<<"thumbnail_url">>, videoid_metadata(<<"vimeo">>, EmbedId, undefined), undefined);
videoid_to_image(_, _) ->
    undefined.

videoid_metadata(Service, EmbedId, Context) ->
    case fetch_video_metadata(Service, EmbedId, Context) of
        {ok, Metadata} -> Metadata;
        {error, _} -> #{}
    end.

fetch_video_metadata(<<"youtube">>, EmbedId, _Context) ->
    {ok, #{<<"thumbnail_url">> => videoid_to_image(<<"youtube">>, EmbedId)}};
fetch_video_metadata(<<"vimeo">>, EmbedId, Context) ->
    Url = <<"https://vimeo.com/api/v2/video/", (z_url:url_encode(EmbedId))/binary, ".json">>,
    try z_fetch:fetch_json(Url, [{timeout, 20000}, {max_length, 1048576}], Context) of
        {ok, [JSON | _]} when is_map(JSON) ->
            {ok, filter_metadata(#{
                <<"thumbnail_url">> => vimeo_thumbnail_url(JSON),
                <<"duration">> => maps:get(<<"duration">>, JSON, undefined)
            })};
        {ok, _} -> {error, no_thumbnail};
        {error, _} = Error -> Error
    catch
        error:_ -> {error, invalid_json}
    end;
fetch_video_metadata(_, _, _) ->
    {error, unsupported}.

vimeo_thumbnail_url(#{ <<"thumbnail_large">> := Thumbnail }) when is_binary(Thumbnail) ->
    iolist_to_binary(re:replace(Thumbnail, <<"_[0-9]+(x[0-9]+)?$">>, <<"_1280">>));
vimeo_thumbnail_url(_) ->
    undefined.

duration_seconds(undefined) ->
    undefined;
duration_seconds(<<>>) ->
    undefined;
duration_seconds(N) when is_integer(N) ->
    N;
duration_seconds(<<"PT", _/binary>> = Duration) ->
    iso8601_duration(Duration);
duration_seconds(N) ->
    z_convert:to_integer(N).

iso8601_duration(Duration) ->
    case re:run(Duration, <<"PT(?:(\\d+)H)?(?:(\\d+)M)?(?:(\\d+)S)?">>, [{capture, all_but_first, binary}]) of
        {match, Parts} -> duration_parts(Parts);
        nomatch -> undefined
    end.

duration_parts(Parts) ->
    [Hours, Minutes, Seconds] = pad_duration_parts(Parts),
    3600 * as_int0(Hours) + 60 * as_int0(Minutes) + as_int0(Seconds).

pad_duration_parts([Hours, Minutes, Seconds]) ->
    [Hours, Minutes, Seconds];
pad_duration_parts([Hours, Minutes]) ->
    [Hours, Minutes, <<>>];
pad_duration_parts([Hours]) ->
    [Hours, <<>>, <<>>];
pad_duration_parts([]) ->
    [<<>>, <<>>, <<>>].

as_int0(<<>>) ->
    0;
as_int0(N) ->
    z_convert:to_integer(N).


-spec static_preview( m_rsc:resource_id(), binary(), z:context() ) -> nop | {ok, file:filename_all()} | {error, term()}.
static_preview(MediaId, LibFile, Context) ->
    case z_module_indexer:find(lib, LibFile, Context) of
        {ok, #module_index{filepath=File}} ->
            Mime = z_media_identify:guess_mime(File),
            {ok, Bin} = file:read_file(File),
            m_media:save_preview(MediaId, Bin, Mime, Context);
        {error, enoent} ->
            nop
    end.


test() ->
    Html = <<"<iframe width=\"560\" height=\"315\" src=\"https://www.youtube.com/embed/PSb4ZfKif4Y\" frameborder=\"0\" allowfullscreen></iframe>">>,
    fetch_videoid_from_embed(<<"?">>, Html).
