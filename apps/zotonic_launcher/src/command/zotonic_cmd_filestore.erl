%% @doc Start or inspect a site-local filestore relocation.
-module(zotonic_cmd_filestore).
-export([info/0, run/1]).

info() -> "Move registered media between storage locations or show progress.".

run([Site, "move", From, To]) ->
    move(Site, From, To, false);
run([Site, "move", From, To, "--delete-source"]) ->
    move(Site, From, To, true);
run([Site, "status"]) ->
    case request(Site, status) of
        #{phase := idle} -> io:format("No recent move.~n");
        #{phase := Phase, from := From, to := To, moved := M, failed := F, total := T} = Job ->
            io:format("~s -> ~s (~p)  moved ~B of ~B, failed ~B~n", [From, To, Phase, M, T, F]),
            case maps:find(reason, Job) of
                {ok, Reason} -> fail(Reason);
                error -> ok
            end
    end;
run(_) ->
    io:format(standard_error,
        "Usage: zotonic filestore SITE move FROM TO [--delete-source]~n"
        "       zotonic filestore SITE status~n"
        "Use location names or legacy. Originals are retained unless deletion is requested.~n", []),
    halt(1).

move(Site, From, To, Delete) ->
    {ok, Count} = request(Site, {move, list_to_binary(From), list_to_binary(To), Delete}),
    io:format("Started move of ~B files. Check progress with zotonic filestore ~s status~n", [Count, Site]).

request(Site, Request) ->
    case zotonic_command:net_start() of
        ok ->
            case zotonic_command:rpc(filestore_move, cli, [list_to_atom(Site), Request]) of
                {error, Reason} -> fail(Reason);
                Result -> Result
            end;
        Error -> zotonic_command:format_error(Error)
    end.

fail(Reason) ->
    io:format(standard_error, "Filestore move error: ~p~n", [Reason]),
    halt(1).
