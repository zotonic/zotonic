%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for upload preparation and temporary file cleanup.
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

-module(z_media_upload_prepare_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

lifecycle_test() ->
    application:ensure_all_started(gproc),
    meck:new(z_notifier, [passthrough]),
    try
        meck:expect(z_notifier, get_observers, fun(_,_) -> [] end),
        U = #media_upload_preprocess{mime = <<"image/jpeg">>, medium = #{}},
        ?assertEqual(U, z_media_upload_prepare:run(U, [], fun(U1) -> U1 end, #context{})),
        meck:expect(z_notifier, get_observers, fun(_,_) -> [{500,{mod_media_exif,observe_media_upload_prepare,[]}}] end),
        Parent = self(),
        meck:expect(z_notifier, foldl, fun(#media_upload_prepare{temp_dir = Dir}, _, _) ->
            Output = filename:join(Dir, <<"clean.jpg">>),
            ok = file:write_file(Output, <<"clean">>),
            Parent ! {temp, Dir},
            U#media_upload_preprocess{file = Output}
        end),
        Archived = z_media_upload_prepare:run(U, [], fun(#media_upload_preprocess{file = F}) ->
            file:read_file(F)
        end, #context{}),
        ?assertEqual({ok, <<"clean">>}, Archived),
        receive {temp,D1} -> ?assertNot(filelib:is_dir(D1)) end,
        meck:expect(z_notifier, foldl, fun(#media_upload_prepare{temp_dir = Dir}, _, _) ->
            Parent ! {temp, Dir}, {error, metadata_strip_failed}
        end),
        ?assertEqual({error,metadata_strip_failed}, z_media_upload_prepare:run(U, [],
            fun(_) -> error(must_not_archive) end, #context{})),
        receive {temp,D2} -> ?assertNot(filelib:is_dir(D2)) end
    after meck:unload(z_notifier) end.
