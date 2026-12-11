%% @copyright 2026 Marc Worrell
%% @doc Regression coverage for sitemap paging supplied by query parameters.
-module(seo_sitemap_paging_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include("../include/seo_sitemap.hrl").

-export([paging/0]).

%% Keep VM-global mocks away from running sites and their workers.
paging_test_() ->
    {timeout, 30, fun() ->
        {ok, Peer, _} = peer:start_link(#{connection => standard_io, args => ["-pa" | code:get_path()]}),
        try peer:call(Peer, ?MODULE, paging, [], 25000)
        after peer:stop(Peer)
        end
    end}.

paging() ->
    Context = #context{},
    try
        meck:new(z_notifier, [no_link]),
        meck:new(z_db, [no_link]),
        meck:expect(z_notifier, first, fun(Event, Ctx) ->
            mod_seo_sitemap:observe_seo_sitemap_urlset(Event, Ctx)
        end),
        lists:foreach(
            fun({Offset, Limit, ExpectedOffset, ExpectedLimit}) ->
                meck:expect(z_db, qmap, fun(_, Args, _, _) ->
                    ?assertEqual([ExpectedOffset - 1, ExpectedLimit], Args),
                    {ok, []}
                end),
                ?assertEqual({ok, {[], [<<"rest">>]}}, m_seo_sitemap:m_get(
                    [<<"urlset">>, <<"seo_sitemap">>, Offset, Limit, <<"rest">>],
                    undefined,
                    Context)),
                ?assert(meck:called(z_db, qmap,
                    ['_', [ExpectedOffset - 1, ExpectedLimit], '_', Context]))
            end,
            [
                {undefined, undefined, 1, ?URLSET_SIZE},
                {<<>>, <<>>, 1, ?URLSET_SIZE},
                {"", "", 1, ?URLSET_SIZE},
                {<<"invalid">>, <<"invalid">>, 1, ?URLSET_SIZE},
                {<<"0">>, <<"0">>, 1, 1},
                {<<"-10">>, <<"-20">>, 1, 1},
                {<<"5001">>, <<"100">>, 5001, 100},
                {2, ?URLSET_SIZE + 1, 2, ?URLSET_SIZE}
            ]),
        ?assert(meck:validate(z_notifier)),
        ?assert(meck:validate(z_db))
    after
        meck:unload([z_notifier, z_db])
    end.
