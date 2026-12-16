%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test reads while successive writes to the same key are pending.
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

-module(tkvstore_pending_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

%% Act as the writer so acknowledgements can be delivered one at a time.
overlapping_writes_test() ->
    Empty = {state, undefined, self(), dict:new()},
    Put = #tkvstore_put{type = test, key = <<"key">>, value = <<"site">>},
    Get = #tkvstore_get{type = test, key = <<"key">>},
    Delete = #tkvstore_delete{type = test, key = <<"key">>},
    Written = {written, test, <<"key">>},
    {noreply, S1} = mod_tkvstore:handle_cast(Put, Empty),
    {noreply, S2} = mod_tkvstore:handle_cast(Put#tkvstore_put{value = <<"team">>}, S1),
    {noreply, S3} = mod_tkvstore:handle_cast(Written, S2),
    ?assertMatch({reply, <<"team">>, _}, mod_tkvstore:handle_call(Get, undefined, S3)),
    {noreply, S4} = mod_tkvstore:handle_cast(Put, S3),
    {noreply, S5} = mod_tkvstore:handle_cast(Delete, S4),
    {noreply, S6} = mod_tkvstore:handle_cast(Written, S5),
    {noreply, S7} = mod_tkvstore:handle_cast(Written, S6),
    ?assertMatch({reply, undefined, _}, mod_tkvstore:handle_call(Get, undefined, S7)),
    ?assertEqual({noreply, Empty}, mod_tkvstore:handle_cast(Written, S7)).
