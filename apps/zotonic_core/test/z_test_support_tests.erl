-module(z_test_support_tests).
-include_lib("eunit/include/eunit.hrl").

peer_path_test_() ->
    Paths = code:get_path(),
    z_test_support:isolated(fun() -> ?assertEqual(Paths, code:get_path()) end).

%% The deliberate inner failure must be returned as readable EUnit output,
%% not just an opaque 'error' result from the peer.
peer_failure_report_test_() ->
    z_test_support:isolated(fun() ->
        {error, Output} = z_test_support:run(fun() -> error(deliberate_peer_failure) end),
        ?assert(binary:match(Output, <<"deliberate_peer_failure">>) =/= nomatch),
        ?assert(binary:match(Output, <<"*failed*">>) =/= nomatch)
    end).

config_transaction_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Site = z_context:new(zotonic_site_testsandbox),
    Read = fun(C) -> m_config:get_value(?MODULE, test_setting, C) end,
    ?assertEqual(undefined, Read(Site)),
    ok = z_test_support:with_config_transaction(fun(Tx) ->
        ok = m_config:set_value(?MODULE, test_setting, <<"private">>, Tx),
        %% Simulate a worker reloading committed values before the fixture reads.
        z_depcache:flush(config, Site),
        ?assertEqual(undefined, Read(Site)),
        ?assertEqual(<<"private">>, Read(Tx)),
        ?assertEqual(undefined, Read(Site))
    end, Site),
    z_depcache:flush(config, Site),
    ?assertEqual(undefined, Read(Site)).
