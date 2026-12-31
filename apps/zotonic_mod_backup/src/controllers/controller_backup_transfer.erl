%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Only a transfer capability grants access, independent of browser cookies.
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

-module(controller_backup_transfer).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "controller", "backup_and_restore", "http", "security"
    ]
}).
-moduledoc("
Serves the source side of a one-use site transfer over HTTPS. Enable manual
backups and backup downloads on the source. Use **Admin → Backup** or
`bin/zotonic backup garden share` to issue the link, then redeem it with
`bin/zotonic backup garden pull` on the destination.

The destination calls `GET /backup/transfer/:action`. It sends the link token
in the `x-zotonic-transfer` header for the claim and uses the returned session
for subsequent requests. Browser login alone cannot authorize a download.
Keep the link and header out of logs. A Move link may authorize private keys.

The first status request starts the snapshot. Responses contain JSON status
or file bytes. The controller disables caching and returns HTTP 403 for denied
requests. Finishing the download closes file access. A Move still requires
a separate completion or cancellation on the destination.
").
-export([allowed_methods/1, content_types_provided/1, process/4]).

allowed_methods(Context) ->
    {[<<"GET">>], Context}.

content_types_provided(Context) ->
    {[{<<"application">>, <<"octet-stream">>, []}], Context}.

process(<<"GET">>, _, _, Context) ->
    Ctx = z_context:set_nocache_headers(z_context:set_noindex_header(Context)),
    Action = z_context:get_q(<<"action">>, Ctx),
    Token = z_context:get_req_header(<<"x-zotonic-transfer">>, Ctx),
    case cowmachine_req:is_ssl(Ctx) andalso backup_config:allow_backup_download(Ctx)
        andalso backup_config:allow_manual_backup(Ctx)
        andalso backup_transfer_source:request(Action, Token, Ctx)
    of
        {file, _} = File -> {File, Ctx};
        Reply when is_map(Reply) -> {z_json:encode(Reply), Ctx};
        _ -> {{halt, 403}, Ctx}
    end.
