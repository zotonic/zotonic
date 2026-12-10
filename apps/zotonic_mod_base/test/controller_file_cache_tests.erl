-module(controller_file_cache_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

cache_expiry_test() ->
    lists:foreach(fun({Props, Seconds}) ->
        Before = calendar:datetime_to_gregorian_seconds(calendar:universal_time()),
        {Expires, _} = controller_file:expires(#context{props = maps:from_list(Props)}),
        After = calendar:datetime_to_gregorian_seconds(calendar:universal_time()),
        Expiry = calendar:datetime_to_gregorian_seconds(Expires),
        ?assert(Expiry >= Before + Seconds),
        ?assert(Expiry =< After + Seconds)
    end, [
        {[{root, [lib]}, {path, <<"js/a.js">>}], 3600},
        {[{root, [lib]}, {path, <<"js/a~b.js">>}], 3600},
        {[{root, [lib]}, {path, <<"js/a~123.js">>}], year_seconds()},
        {[{root, [lib]}, {path, <<"js/a.js">>}, {max_age, 60}], 60},
        {[{root, [lib]}, {path, <<"js/a~123.js">>}, {max_age, 1}], 1},
        {[{path, <<"image.jpg">>}], year_seconds()}
    ]).

year_seconds() ->
    Now = calendar:universal_time(),
    calendar:datetime_to_gregorian_seconds(z_datetime:next_year(Now))
        - calendar:datetime_to_gregorian_seconds(Now).
