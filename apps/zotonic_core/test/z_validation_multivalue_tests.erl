-module(z_validation_multivalue_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

repeated_values_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    Pickled = z_crypto:pickle({<<"choices">>, <<"choices">>, [{presence, validator_base_presence}]}, C),
    Validation = iolist_to_binary([<<"choices:">>, Pickled]),
    WithValues = fun(Values) -> z_context:set_q_all([{<<"z_v">>, Validation} | [{<<"choices">>, V} || V <- Values]], C) end,
    {ok, Multiple} = z_validation:validate_query_args(WithValues([<<"alpha">>, <<"beta">>])),
    ?assertEqual([<<"alpha">>, <<"beta">>], z_context:get_q_validated(<<"choices">>, Multiple)),
    {ok, Single} = z_validation:validate_query_args(WithValues([<<"alpha">>])),
    ?assertEqual(<<"alpha">>, z_context:get_q_validated(<<"choices">>, Single)),
    ?assertMatch({error, _}, z_validation:validate_query_args(WithValues([]))),
    ?assertMatch({error, _}, z_validation:validate_query_args(WithValues([<<>>, <<>>]))).
