%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(auth_passkey_test_support).
-export([await_template/2]).

%% Module activation can overlap an earlier asynchronous index scan.
await_template(Name, C) ->
    await_template(Name, C, 100).

await_template(Name, C, Remaining) ->
    case z_module_indexer:find(template, Name, C) of
        {ok, _} -> ok;
        {error, enoent} when Remaining > 0 ->
            case Remaining rem 10 of
                0 -> z_module_indexer:reindex(C);
                _ -> ok
            end,
            timer:sleep(100),
            await_template(Name, C, Remaining - 1);
        {error, enoent} -> error({template_index_timeout, Name})
    end.
