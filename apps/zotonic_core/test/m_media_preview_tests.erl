%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test stored preview validation and repair with simulated provider responses.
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

-module(m_media_preview_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

preview_status_test() ->
    C = #context{},
    Check = fun(Props) -> z_media_preview_source:check(Props, C) end,
    ?assertEqual({ok, not_applicable}, Check(#{<<"mime">> => <<"image/jpeg">>})),
    ?assertEqual({ok, not_applicable}, Check(#{<<"mime">> => <<"application/pdf">>})),
    Mp4 = #{<<"mime">> => <<"video/mp4">>},
    ?assertEqual({error, no_preview}, Check(Mp4)),
    ?assertEqual({ok, processing}, Check(Mp4#{<<"is_video_processing">> => true})),
    ?assertEqual({error, video_broken}, Check(Mp4#{<<"is_video_broken">> => true})).

repair_test_() -> {timeout, 90, fun repair/0}.

repair() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    {ok, Id} = m_rsc:insert(#{<<"category">> => media}, C),
    Image = filename:join(code:priv_dir(zotonic_site_testsandbox), "files/archive/koe.jpg"),
    {ok, Bytes} = file:read_file(Image),
    %% Give the fixture a private hash so corruption can't affect other media.
    Data = <<Bytes/binary, (z_ids:id())/binary>>,
    ok = m_filestore:install(install, C),
    ok = z_notifier:observe(filestore, {mod_filestore, observe_filestore, []}, self(), 1, C),
    ok = z_notifier:observe(media_preview_recreate, {mod_video_embed, observe_media_preview_recreate}, 1, C),
    ok = z_notifier:observe(media_preview_recreate, {mod_oembed, observe_media_preview_recreate}, 2, C),
    ok = meck:new([z_fetch, oembed_client], [passthrough, no_link]),
    try
        ok = meck:expect(z_fetch, fetch_partial, fun(Url, Options, _) ->
            case z_convert:to_binary(Url) of
                <<"https://img.youtube.com/vi/test/0.jpg">> -> response(Url, Data, Options);
                <<"https://example.org/expired.jpg">> -> response(Url, <<"bad image">>, Options);
                <<"https://example.org/fresh.jpg">> -> response(Url, Data, Options)
            end
        end),
        ok = m_media:replace(Id, #{
            <<"mime">> => <<"text/html-video-embed">>,
            <<"video_embed_service">> => <<"youtube">>,
            <<"video_embed_id">> => <<"test">>
        }, C),
        ?assertEqual({error, no_preview}, m_media:check_preview(Id, C)),
        ?assertEqual({error, eacces}, m_media:ensure_preview(Id, z_context:new(zotonic_site_testsandbox))),
        ?assertEqual({ok, repaired}, m_media:ensure_preview(Id, C)),
        ?assertEqual({ok, unchanged}, m_media:ensure_preview(Id, C)),
        ?assertEqual(1, meck:num_calls(z_fetch, fetch_partial, '_')),
        #{<<"preview_filename">> := Name} = m_media:get(Id, C),
        {ok, Hash} = m_cafs:lookup(Name, C),
        Local = z_path:files_subdir(m_cafs:path(Hash), C),
        decoder_failures(Id, C),
        ok = file:write_file(Local, <<"damaged">>),
        ?assertEqual({error, invalid_image}, m_media:check_preview(Id, C)),
        ?assertEqual({ok, repaired}, m_media:ensure_preview(Id, C)),
        ?assertEqual({ok, Data}, file:read_file(Local)),
        ok = file:delete(Local),
        ?assertEqual({error, enoent}, m_media:check_preview(Id, C)),
        ?assertEqual({ok, repaired}, m_media:ensure_preview(Id, C)),
        legacy_outage(C),
        filestore_failures(Id, Hash, Local, Data, C),
        vimeo_timeout(Id, C),
        Stored = #{<<"type">> => <<"video">>, <<"thumbnail_url">> => <<"https://example.org/expired.jpg">>},
        ok = m_media:replace(Id, #{
            <<"mime">> => <<"text/html-oembed">>,
            <<"oembed_url">> => <<"https://example.org/video">>,
            <<"oembed">> => Stored
        }, C),
        Before = m_media:get(Id, C),
        ok = meck:expect(oembed_client, discover, fun(_, _) -> {error, timeout} end),
        ?assertEqual({error, timeout}, m_media:ensure_preview(Id, C)),
        ?assertEqual(Before, m_media:get(Id, C)),
        ok = meck:expect(oembed_client, discover, fun(_, _) ->
            {ok, Stored#{<<"thumbnail_url">> => <<"https://example.org/fresh.jpg">>}}
        end),
        ?assertEqual({ok, repaired}, m_media:ensure_preview(Id, C)),
        ?assertEqual(Stored, maps:get(<<"oembed">>, m_media:get(Id, C))),
        ?assertEqual(ok, m_media:check_preview(Id, C)),

        %% A replacement during the provider request wins over the late response.
        ok = m_media:replace(Id, #{
            <<"mime">> => <<"text/html-video-embed">>,
            <<"video_embed_service">> => <<"youtube">>,
            <<"video_embed_id">> => <<"old">>
        }, C),
        ok = meck:expect(z_fetch, fetch_partial, fun(Url, Options, _) ->
            ok = m_media:replace(Id, #{<<"mime">> => <<"application/pdf">>}, C),
            response(Url, Data, Options)
        end),
        ?assertEqual({error, stale_medium}, m_media:ensure_preview(Id, C)),
        ?assertEqual({ok, not_applicable}, m_media:check_preview(Id, C)),
        ?assertEqual({ok, unchanged}, m_media:ensure_preview(Id, C))
    after
        meck:unload([z_fetch, oembed_client]),
        z_notifier:detach(filestore, self(), C),
        z_notifier:detach(media_preview_recreate, C),
        m_rsc:delete(Id, C)
    end.

response(Url, Data, Options) ->
    ok = file:write(proplists:get_value(device, Options), Data),
    {ok, {z_convert:to_list(Url), [{"content-type", "image/jpeg"}], byte_size(Data), <<>>}}.

decoder_failures(Id, C) ->
    Before = m_media:get(Id, C),
    ok = meck:new(z_exec, [passthrough, no_link]),
    try
        Fail = fun(Reason) ->
            meck:expect(z_exec, run, fun(imagemagick, _, _, _) -> {error, Reason} end)
        end,
        lists:foreach(fun(Reason) ->
            ok = Fail(Reason),
            ?assertEqual({error, decoder_unavailable}, m_media:ensure_preview(Id, C))
        end, [{sandbox_command, {exit_status, 256}, #{stderr => <<"permission denied">>}},
              {exit_status, 256}, identify]),
        ?assertEqual(1, meck:num_calls(z_fetch, fetch_partial, '_')),
        ?assertEqual(Before, m_media:get(Id, C)),
        ok = Fail({sandbox_command, {exit_status, 256}, #{stderr => <<"Premature end of JPEG file">>}}),
        ?assertEqual({error, invalid_image}, m_media:check_preview(Id, C))
    after
        meck:unload(z_exec)
    end.

legacy_outage(C) ->
    Name = <<"preview/", (z_ids:id())/binary, ".jpg">>,
    Path = <<"archive/", Name/binary>>,
    Props = #{<<"preview_filename">> => Name},
    {ok, StoreId} = m_filestore:store(Path, 123, <<"ftp">>, <<"https://example.test/", Path/binary>>, false, C),
    try
        1 = z_db:q("update filestore set error='timeout', retry_after=now()+interval '1 hour' where id=$1", [StoreId], C),
        ?assertEqual({error, filestore_unavailable}, z_media_preview_source:check(Props, C))
    after
        z_db:q("delete from filestore where id=$1", [StoreId], C)
    end,
    ?assertEqual({error, enoent}, z_media_preview_source:check(Props, C)).

filestore_failures(Id, Hash, Local, Data, C) ->
    Path = m_cafs:path(Hash),
    Location = <<"https://example.test/", Path/binary>>,
    {ok, StoreId} = m_filestore:store(Path, byte_size(Data), <<"ftp">>, Location, false, C),
    Before = m_media:get(Id, C),
    Cached = z_tempfile:new(),
    ok = meck:new([filezcache, filestore_config], [passthrough, no_link]),
    try
        %% Cache hits also require read access to the registered location.
        ok = z_notifier:observe(filestore_credentials_revlookup,
            {mod_filestore, observe_filestore_credentials_revlookup, []}, self(), 1, C),
        ok = meck:expect(filestore_config, service, fun(_) -> <<"ftp">> end),
        ok = meck:expect(filestore_config, s3url, fun(_) -> <<"https://example.test">> end),
        ok = meck:expect(filestore_config, credentials, fun(_) ->
            #{username => <<"test">>, password => <<"test">>, tls_options => []}
        end),
        ok = meck:expect(filestore_config, is_local_keep, fun(_) -> false end),
        ok = file:delete(Local),
        1 = z_db:q("update filestore set error='timeout', retry_after=now()+interval '1 hour' where id=$1", [StoreId], C),
        ?assertEqual({error, filestore_unavailable}, m_media:ensure_preview(Id, C)),
        ?assertEqual(3, meck:num_calls(z_fetch, fetch_partial, '_')),
        1 = z_db:q("update filestore set error=null, retry_after=null where id=$1", [StoreId], C),
        ok = file:write_file(Cached, <<"bad">>),
        ok = meck:expect(filezcache, locate_monitor, fun(Key) when Key =:= Location ->
            {ok, {file, filelib:file_size(Cached), Cached}}
        end),
        %% Even after eviction the backend serves bad bytes. The local staged
        %% copy must not disguise that failure or change the logical filename.
        ok = meck:expect(filezcache, delete, fun(Key) when Key =:= Location -> ok end),
        ?assertEqual({error, corrupt_filestore}, m_media:ensure_preview(Id, C)),
        ?assertEqual(1, meck:num_calls(filezcache, delete, [Location])),
        ?assertEqual(Before, m_media:get(Id, C)),
        ?assertEqual(0, z_db:q1("select count(*) from cafs_pin where hash=$1", [Hash], C)),
        %% A stale cache alone is recoverable on the first fresh read.
        ok = meck:expect(filezcache, delete, fun(Key) when Key =:= Location ->
            file:write_file(Cached, Data)
        end),
        ?assertEqual({ok, repaired}, m_media:ensure_preview(Id, C)),
        ?assertEqual(ok, m_media:check_preview(Id, C))
    after
        z_notifier:detach(filestore_credentials_revlookup, self(), C),
        meck:unload([filezcache, filestore_config]),
        file:delete(Cached),
        z_db:q("delete from filestore where id=$1", [StoreId], C)
    end.

vimeo_timeout(Id, C) ->
    ok = m_media:replace(Id, #{
        <<"mime">> => <<"text/html-video-embed">>,
        <<"video_embed_service">> => <<"vimeo">>,
        <<"video_embed_id">> => <<"123">>
    }, C),
    Before = m_media:get(Id, C),
    ok = meck:expect(z_fetch, fetch_json, fun(<<"https://vimeo.com/api/v2/video/123.json">>, Options, _) ->
        ?assertMatch(T when is_integer(T), proplists:get_value(timeout, Options)),
        ?assertMatch(N when is_integer(N), proplists:get_value(max_length, Options)),
        {error, timeout}
    end),
    ?assertEqual({error, timeout}, m_media:ensure_preview(Id, C)),
    ?assertEqual(Before, m_media:get(Id, C)).

preview_cache_test_() -> {timeout, 30, fun preview_cache/0}.

preview_cache() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    {ok, Parent} = m_rsc:insert(#{<<"category">> => media}, C),
    {ok, Id} = m_media:insert_file(#upload{filename= <<"cache.txt">>, data=z_ids:id()}, #{}, [], C),
    try
        {ok, _} = m_edge:insert(Parent, depiction, Id, C),
        #{<<"filename">> := Filename} = Before = m_media:get(Id, C),
        ?assertEqual(Before, m_media:get_by_filename(Filename, C)),
        ?assertEqual(Before, m_media:depiction(Parent, C)),
        {ok, Data} = file:read_file(filename:join(code:priv_dir(zotonic_site_testsandbox), "files/archive/koe.jpg")),
        {ok, Preview} = m_media:save_preview(Id, Data, <<"image/jpeg">>, C),
        ?assertMatch(#{<<"preview_filename">> := Preview}, m_media:get_by_filename(Filename, C)),
        ?assertMatch(#{<<"preview_filename">> := Preview}, m_media:depiction(Parent, C))
    after
        m_rsc:delete(Parent, C),
        m_rsc:delete(Id, C)
    end.
