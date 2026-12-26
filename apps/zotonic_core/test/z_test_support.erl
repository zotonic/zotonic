%% @doc Isolate EUnit fixtures from other tests and live sandbox workers.
-module(z_test_support).
-export([isolated/1, run/1, request/0, with_config_transaction/2]).
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("eunit/include/eunit.hrl").

%% @doc Keep temporary configuration private. A sandbox worker can refill
%% the shared cache with committed settings between a test's writes and reads.
%% Conversely, uncommitted settings must never enter the site's cache.
-spec with_config_transaction(fun((z:context()) -> term()), z:context()) -> ok.
with_config_transaction(Fun, Context) ->
    {ok, Cache} = depcache:start_link([]),
    try
        Result = z_db:transaction(fun(C) ->
            Fun(C),
            {rollback, checked}
        end, Context#context{depcache = Cache}),
        ?assertEqual({rollback, checked}, Result)
    after
        gen_server:stop(Cache)
    end.

%% Meck mocks affect every process in a VM, including live testsandbox workers.
%% Run the complete fixture in a peer so setup and cleanup are isolated too.
isolated(Tests) ->
    {setup,
        fun() ->
            %% Rebar can leave removed temporary directories on its code path.
            Paths = [P || P <- code:get_path(), filelib:is_dir(P)],
            {ok, Peer, _} = peer:start_link(#{
                connection => standard_io,
                args => ["-pa" | Paths]
            }),
            %% -pa can reorder existing paths. Preserve the parent order exactly,
            %% so the peer does not load an older beam from a dependency directory.
            true = peer:call(Peer, code, set_path, [Paths]),
            Peer
        end,
        fun peer:stop/1,
        fun(Peer) ->
            {timeout, 65, fun() ->
                {Result, Output} = peer:call(Peer, ?MODULE, run, [Tests], 60000),
                io:put_chars(Output),
                ?assertEqual(ok, Result)
            end}
        end}.


%% Capture the peer's EUnit report explicitly. Its standard_io transport does not
%% forward the report to the outer EUnit test's captured output.
run(Tests) ->
    Path = filename:join(os:getenv("TMPDIR", "/tmp"),
        "zotonic-eunit-" ++ os:getpid() ++ "-" ++
        integer_to_list(erlang:unique_integer([positive, monotonic])) ++ ".log"),
    {ok, Io} = file:open(Path, [write, exclusive]),
    Leader = group_leader(),
    try
        true = group_leader(Io, self()),
        Result = eunit:test(Tests, [verbose]),
        ok = file:sync(Io),
        {ok, Output} = file:read_file(Path),
        {Result, Output}
    after
        group_leader(Leader, self()),
        file:close(Io),
        file:delete(Path)
    end.

%% @doc Minimal complete request for controller tests that set response headers.
-spec request() -> cowboy_req:req().
request() ->
    #{method => <<"GET">>, version => 'HTTP/1.1',
      scheme => <<"https">>, host => <<"localhost">>, port => 443,
      path => <<"/">>, qs => <<>>, headers => #{},
      peer => {{127, 0, 0, 1}, 12345}, sock => {{127, 0, 0, 1}, 443},
      pid => self(), ref => test_listener, streamid => 1,
      cert => undefined, has_body => false, body_length => 0}.
