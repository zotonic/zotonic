%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test preview maintenance permissions, batch boundaries, dry runs and repairs.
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

-module(z_media_preview_check_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

queue_test() ->
    Anonymous = z_context:new(zotonic_site_testsandbox),
    ?assertEqual({error, eacces}, m_media:check_previews(Anonymous)),
    ?assertEqual({error, eacces}, m_media:check_previews(repair, Anonymous)),
    C = z_acl:sudo(Anonymous),
    %% Exercise the queue's argument callback without starting a site-wide job.
    ok = meck:new(z_pivot_rsc, [passthrough, no_link]),
    try
        ok = meck:expect(z_pivot_rsc, insert_task_after,
            fun(0, z_media_preview_check, run, <<"medium">>, Args, Ctx) ->
                Due = calendar:universal_time(),
                {ok, {Due, [1, dry_run, 0, _, #{}] = Initial}} = Args(undefined, undefined, Due, Ctx),
                ?assertEqual({error, already_running}, Args(Due, Initial, Due, Ctx)),
                {ok, 1}
            end),
        ?assertEqual(ok, m_media:check_previews(C))
    after
        meck:unload(z_pivot_rsc)
    end.

batches_test_() -> {timeout, 60, fun batches/0}.

batches() ->
    Context = z_context:new(zotonic_site_testsandbox),
    C = z_acl:sudo(Context),
    Ids = [begin {ok, Id} = m_rsc:insert(#{<<"category">> => media}, C), Id end
        || _ <- lists:seq(1, 13)],
    [First | Rest] = Ids,
    Last = lists:nth(12, Ids),
    Image = filename:join(code:priv_dir(zotonic_site_testsandbox), "files/archive/koe.jpg"),
    {ok, Data} = file:read_file(Image),
    try
        %% An explicit poster on a non-video counts. An ordinary PDF does not.
        ok = m_media:replace(First, #{<<"mime">> => <<"application/pdf">>}, C),
        {ok, _} = m_media:save_preview(First, Data, <<"image/jpeg">>, C),
        lists:foreach(fun(Id) ->
            ok = m_media:replace(Id, #{<<"mime">> => <<"text/html-video-embed">>,
                <<"video_embed_service">> => <<"youtube">>, <<"video_embed_id">> => <<"test">>}, C)
        end, Rest),
        ok = m_media:replace(Last, #{<<"mime">> => <<"application/pdf">>}, C),
        {delay, 1, [1, dry_run, Cursor, Last, Counts]} =
            z_media_preview_check:run(1, dry_run, First-1, Last, #{}, Context),
        ?assertMatch(#{checked := 10, valid := 1, missing := 9}, Counts),
        ok = z_media_preview_check:run(1, dry_run, Cursor, Last, Counts, Context),
        ?assertMatch(#{state := completed, checked := 11, valid := 1, missing := 10},
            z_media_preview_check:status(C)),
        Target = lists:nth(11, Ids),
        ?assertEqual({error, no_preview}, m_media:check_preview(Target, C)),
        ok = m_filestore:install(install, C),
        ok = z_notifier:observe(filestore, {mod_filestore, observe_filestore, []}, self(), 1, C),
        ok = z_notifier:observe(media_preview_recreate, {mod_video_embed, observe_media_preview_recreate}, 1, C),
        ok = meck:new(z_fetch, [passthrough, no_link]),
        try
            ok = meck:expect(z_fetch, fetch_partial, fun(Url, Options, _) ->
                ok = file:write(proplists:get_value(device, Options), Data),
                {ok, {z_convert:to_list(Url), [], byte_size(Data), <<>>}}
            end),
            %% A Vimeo timeout must leave the following YouTube item repairable.
            ok = m_media:replace(Cursor, #{<<"mime">> => <<"text/html-video-embed">>,
                <<"video_embed_service">> => <<"vimeo">>, <<"video_embed_id">> => <<"123">>}, C),
            ok = meck:expect(z_fetch, fetch_json, fun(_, _, _) -> {error, timeout} end),
            ok = z_media_preview_check:run(1, repair, Cursor-1, Last, #{}, Context),
            ?assertMatch(#{state := completed, checked := 2, missing := 2, repaired := 1, failed := 1},
                z_media_preview_check:status(C)),
            ?assertEqual(ok, m_media:check_preview(Target, C)),
            ?assertEqual({error, no_preview}, m_media:check_preview(lists:last(Ids), C))
        after
            meck:unload(z_fetch),
            z_notifier:detach(filestore, self(), C),
            z_notifier:detach(media_preview_recreate, C)
        end
    after
        z_depcache:flush(z_media_preview_check, C),
        lists:foreach(fun(Id) -> m_rsc:delete(Id, C) end, Ids)
    end.
