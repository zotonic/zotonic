-module(bert_removal_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

negotiation_test() ->
    C = #context{},
    lists:foreach(fun(Types) ->
        ?assertNot(lists:member({<<"application">>, <<"x-bert">>, []}, Types)),
        ?assert(lists:member({<<"application">>, <<"json">>, []}, Types))
    end, [Types || {Types, _} <- [
        controller_api:content_types_accepted(C),
        controller_api:content_types_provided(C),
        controller_authentication:content_types_accepted(C),
        controller_authentication:content_types_provided(C),
        controller_mqtt_transport:content_types_accepted(C)
    ]] ++ [export_encoder:content_types(C)]).
