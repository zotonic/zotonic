%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Bounded, authoritative DNS checks for the site's public DKIM key.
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

-module(z_email_dkim_dns).
-export([check/2, matches/2]).

-spec check(iodata(), iodata()) -> ok | {error, atom()}.
check(Name0, Expected) ->
    Name = binary_to_list(iolist_to_binary(Name0)),
    {Pid, Ref} = spawn_monitor(fun() ->
        exit({result, check_name(Name, Expected, 5)})
    end),
    receive
        {'DOWN', Ref, process, Pid, {result, Result}} -> Result;
        {'DOWN', Ref, process, Pid, _} -> {error, dns}
    after 10000 ->
        exit(Pid, kill),
        receive {'DOWN', Ref, process, Pid, _} -> ok end,
        {error, timeout}
    end.

check_name(_Name, _Expected, 0) ->
    {error, dns};
check_name(Name, Expected, Remaining) ->
    case nameservers(string:split(Name, ".", all)) of
        [] -> {error, dns};
        Servers -> query_servers(Servers, Name, Expected, Remaining)
    end.

%% Walk up to the nearest delegation. The final TXT lookup goes directly to
%% an authoritative server, never through the recursive resolver's TXT cache.
nameservers([]) -> [];
nameservers([_ | Parent] = Labels) ->
    case inet_res:lookup(string:join(Labels, "."), in, ns, [], 1500) of
        [] -> nameservers(Parent);
        Names ->
            lists:sublist(lists:usort(lists:flatmap(fun(NS) ->
                inet_res:lookup(NS, in, a, [], 1500)
                    ++ inet_res:lookup(NS, in, aaaa, [], 1500)
            end, Names)), 4)
    end.

query_servers([], _Name, _Expected, _Remaining) -> {error, dns};
query_servers([IP | Rest], Name, Expected, Remaining) ->
    Options = [{nameservers, [{IP, 53}]}, {recurse, false}],
    case inet_res:resolve(Name, in, txt, Options, 1500) of
        {ok, Message} ->
            case inet_dns:header(inet_dns:msg(Message, header), aa) of
                true -> check_answers(inet_dns:msg(Message, anlist), Name, Expected, Remaining);
                false -> query_servers(Rest, Name, Expected, Remaining)
            end;
        {error, nxdomain} -> {error, missing};
        _ -> query_servers(Rest, Name, Expected, Remaining)
    end.

check_answers(Answers, Name, Expected, Remaining) ->
    Records = [RR || RR <- Answers,
        string:lowercase(inet_dns:rr(RR, domain)) == string:lowercase(Name)],
    Txt = [inet_dns:rr(RR, data) || RR <- Records, inet_dns:rr(RR, type) == txt],
    case Txt of
        [Value] ->
            case matches(Value, Expected) of
                true -> ok;
                false -> {error, mismatch}
            end;
        [] ->
            case [inet_dns:rr(RR, data) || RR <- Records, inet_dns:rr(RR, type) == cname] of
                [Alias] -> check_name(Alias, Expected, Remaining - 1);
                _ -> {error, missing}
            end;
        _ -> {error, multiple}
    end.

%% TXT records can be split into several strings. Tag order and folding
%% whitespace are immaterial; duplicate tags and revoked keys are rejected.
-spec matches(iodata(), iodata()) -> boolean().
matches(Value, Expected) ->
    case {tags(Value), tags(Expected)} of
        {{ok, Actual}, {ok, Wanted}} ->
            Key = maps:get(<<"p">>, Actual, <<>>),
            Key =/= <<>> andalso Key == maps:get(<<"p">>, Wanted, <<>>)
                andalso maps:get(<<"v">>, Actual, <<"DKIM1">>) == <<"DKIM1">>
                andalso maps:get(<<"k">>, Actual, <<"rsa">>) == <<"rsa">>;
        _ -> false
    end.

tags(Value) ->
    Parts = binary:split(iolist_to_binary(Value), <<";">>, [global]),
    lists:foldl(fun
        (_, error) -> error;
        (Part, {ok, Acc}) ->
            case binary:split(z_string:trim(Part), <<"=">>) of
                [<<>>] -> {ok, Acc};
                [Key0, Val0] ->
                    Key = z_string:trim(Key0),
                    Val = re:replace(Val0, "[ \\t\\r\\n]", "", [global, {return, binary}]),
                    case maps:is_key(Key, Acc) of
                        true -> error;
                        false -> {ok, Acc#{Key => Val}}
                    end;
                _ -> error
            end
    end, {ok, #{}}, Parts).
