-module(backup_upload_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

invalid_legacy_test() ->
    lists:foreach(fun(Term) ->
        ?assertEqual({error, badarg}, backup_rsc_upload:rsc_upload(
            #rsc_upload{id=123, format=bert, data=term_to_binary(Term)}, #context{}))
    end, [[#{<<"term">> => self()}], {bert, dict, [bad]}]).

invalid_backup_test() ->
    lists:foreach(fun(Data) ->
        ?assertEqual({error, badarg}, backup_rsc_upload:rsc_upload(
            #rsc_upload{id=123, format=json, data=Data}, #context{}))
    end, [<<"{">>, <<"[]">>, <<"[{},{}]">>, <<"{\"zotonic_backup\":2}">>]).
