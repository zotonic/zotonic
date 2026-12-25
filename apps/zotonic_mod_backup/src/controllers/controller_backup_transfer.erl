%% Only a transfer capability grants access, independent of browser cookies.
-module(controller_backup_transfer).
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
