%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Publish and remove DNS-01 challenges and test records. Publish all
%% values before checking propagation because apex and wildcard authorizations
%% can require two simultaneous TXT values at the same name.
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

-module(z_letsencrypt_dns).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_ssl_letsencrypt/include/mod_ssl_letsencrypt.hrl").

-export([record/4, with_records/3, test_record/2, run_test/3, check_routes/3]).

-spec record(binary(), {binary(), binary()}, map(), binary()) -> #ssl_letsencrypt_dns{}.
record(Domain, {Zone, Provider}, AccountKey, Token) ->
    KeyAuth = z_letsencrypt_jws:keyauth(AccountKey, Token),
    #ssl_letsencrypt_dns{
        action = present,
        provider = Provider,
        zone = Zone,
        name = <<"_acme-challenge.", Domain/binary>>,
        value = z_letsencrypt_utils:b64encode(crypto:hash(sha256, KeyAuth))
    }.

%% A unique owner avoids cached answers and leaves active ACME TXT sets alone.
-spec test_record(binary(), binary()) -> #ssl_letsencrypt_dns{}.
test_record(Zone, Provider) ->
    Id = z_ids:random_id(az09, 16),
    #ssl_letsencrypt_dns{
        action = present, provider = Provider, zone = Zone,
        name = <<"_zotonic-test-", Id/binary, ".", Zone/binary>>,
        value = z_ids:id(32)
    }.

%% Serialize with certificate requests that may update the same DNS zone.
%% Never queue a manual test behind a long-running order.
-spec run_test(pid(), #ssl_letsencrypt_dns{}, z:context()) -> ok.
run_test(Parent, Record, Context) ->
    Result = global:trans({z_letsencrypt_job, self()}, fun() ->
        check_record(Record, Context)
    end, [node() | nodes()], 0),
    Parent ! {dns_test_result, self(), Result},
    ok.

%% Wait for ongoing orders, releasing the lock between zones. Check for
%% cancellation inside the lock as the configuration can change while waiting.
-spec check_routes(pid(), [{binary(), binary()}], z:context()) -> ok.
check_routes(_, [], _) ->
    ok;
check_routes(Parent, [Route | Rest], Context) ->
    Check = fun() -> check_route(Parent, Route, Context) end,
    case global:trans({z_letsencrypt_job, self()}, Check) of
        stop -> ok;
        skip -> check_routes(Parent, Rest, Context);
        aborted ->
            ?LOG_WARNING(#{in => zotonic_mod_ssl_letsencrypt, site => z_context:site(Context),
                text => <<"Daily DNS health check aborted">>});
        Health ->
            Parent ! {dns_health, self(), Route, Health},
            check_routes(Parent, Rest, Context)
    end.

check_route(Parent, {Zone, Provider}, Context) ->
    receive
        {skip_dns_health, Zone} -> skip
    after 0 ->
        case is_process_alive(Parent) of
            false -> stop;
            true ->
                Record = test_record(Zone, Provider),
                Result = check_record(Record, Context),
                Result#{name => Record#ssl_letsencrypt_dns.name, checked_at => calendar:universal_time()}
        end
    end.

check_record(Record, Context) ->
    Result = probe(Record, Context),
    % Settings can change during lookup. The parent may discard this result.
    case Result of
        #{cleanup := failed, check := Check} ->
            ?LOG_WARNING(#{in => zotonic_mod_ssl_letsencrypt, site => z_context:site(Context),
                text => <<"Failed to remove DNS test TXT record">>, result => error,
                zone => Record#ssl_letsencrypt_dns.zone, provider => Record#ssl_letsencrypt_dns.provider,
                hostname => Record#ssl_letsencrypt_dns.name, check => Check});
        _ -> ok
    end,
    Result.

probe(Record, Context) ->
    case z_letsencrypt_dns_provider:present(Record, Context) of
        {ok, Cleanup} ->
            Check = try wait([Record], erlang:monotonic_time(second) + 180) of
                ok -> visible;
                {error, dns_propagation_timeout} -> timeout
            catch _:_ -> lookup_failed end,
            case Cleanup() of
                ok -> #{check => Check, cleanup => ok};
                {error, _} -> #{check => Check, cleanup => failed}
            end;
        {error, cleanup_failed} -> #{check => publish_failed, cleanup => failed};
        {error, _} -> #{check => publish_failed}
    end.

-spec with_records(list(), z:context() | undefined, fun(() -> term())) -> term().
with_records(Records, Context, Validate) ->
    publish(Records, Context, fun() ->
        Deadline = erlang:monotonic_time(second) + 900,
        case wait(Records, Deadline) of
            ok -> Validate();
            Error -> Error
        end
    end).

publish([], _, Fun) -> Fun();
publish([#ssl_letsencrypt_dns{name = Name, provider = Provider} = Record | Rest], Context, Fun) ->
    case z_letsencrypt_dns_provider:present(Record, Context) of
        {ok, Cleanup} ->
            try publish(Rest, Context, Fun)
            after
                case Cleanup() of
                    ok -> ok;
                    {error, Reason} ->
                        ?LOG_ERROR(#{in => zotonic_mod_ssl_letsencrypt, result => error,
                            text => <<"Failed to remove ACME TXT record">>,
                            provider => Provider, hostname => Name, reason => Reason})
                end
            end;
        {error, Reason} ->
            {error, {dns_publish, Provider, Name, Reason}}
    end.

wait(Records, Deadline) ->
    case lists:all(fun visible/1, Records) of
        true -> ok;
        false ->
            case erlang:monotonic_time(second) >= Deadline of
                true -> {error, dns_propagation_timeout};
                false -> timer:sleep(5000), wait(Records, Deadline)
            end
    end.

visible(#ssl_letsencrypt_dns{name = Name, value = Value}) ->
    Answers = inet_res:lookup(binary_to_list(Name) ++ ".", in, txt, [], 5000),
    lists:any(fun(Parts) -> iolist_to_binary(Parts) =:= Value end, Answers).
