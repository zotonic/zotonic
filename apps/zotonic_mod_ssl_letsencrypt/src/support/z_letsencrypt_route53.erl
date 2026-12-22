%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Manage DNS-01 TXT values in Amazon Route 53. Replace the exact old
%% record set with a DELETE and CREATE in one atomic change batch to preserve
%% unrelated values and detect concurrent changes.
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

-module(z_letsencrypt_route53).

-export([present/4]).

-define(HOST, "route53.amazonaws.com").
-define(XMLNS, "https://route53.amazonaws.com/doc/2013-04-01/").

-spec present(binary(), binary(), binary(), map()) -> fun(() -> ok).
present(Zone, Host, Value, #{<<"hosted_zone_id">> := Id} = Config) ->
    Path = <<"/2013-04-01/hostedzone/", Id/binary, "/rrset">>,
    Name = <<Host/binary, ".", Zone/binary, ".">>,
    Txt = <<$", Value/binary, $">>,
    {TTL, Old} = lookup(Path, Name, Config),
    case lists:member(Txt, Old) of
        true -> fun() -> ok end;
        false ->
            change(Path, Name, TTL, Old, [Txt | Old], Config),
            fun() ->
                {CurrentTTL, Current} = lookup(Path, Name, Config),
                change(Path, Name, CurrentTTL, Current, lists:delete(Txt, Current), Config)
            end
    end.

%% ListResourceRecordSets returns the next record if there is no exact match.
lookup(Path, Name, Config) ->
    Query = <<"maxitems=1&name=", Name/binary, "&type=TXT">>,
    Xml = request(get, Path, Query, <<>>, Config, 0),
    case parse(Xml) of
        #{"Name" := Name, "Type" := <<"TXT">>, "TTL" := TTL, "Value" := Values} = Set
                when map_size(Set) =:= 4 ->
            {binary_to_integer(TTL), Values};
        #{"Name" := Name, "Type" := <<"TXT">>} ->
            throw({dns, unsupported_routing_policy});
        _ ->
            {60, []}
    end.

%% SAX keeps remote tag names as strings. Collect only the first set, retaining
%% extra fields so we can refuse weighted, failover or other special records.
parse(Xml) ->
    Options = [disallow_entities, {external_entities, none},
        {event_fun, fun event/3}, {event_state, outside}],
    {ok, Result, Rest} = xmerl_sax_parser:stream(Xml, Options),
    <<>> = string:trim(Rest),
    case Result of
        {done, Set} -> Set;
        outside -> #{}
    end.

event({startElement, _, "ResourceRecordSet", _, _}, _, outside) ->
    {#{}, []};
event({endElement, _, "ResourceRecordSet", _}, _, {Set, _}) ->
    {done, Set};
event(_, _, {done, _} = Done) ->
    Done;
event({characters, Text}, _, {Set, Acc}) ->
    {Set, [Text | Acc]};
event({startElement, _, _, _, _}, _, {Set, _}) ->
    {Set, []};
event({endElement, _, Tag, _}, _, {Set, Acc}) ->
    Value = unicode:characters_to_binary(lists:reverse(Acc)),
    Updated = case Tag of
        "ResourceRecords" -> Set;
        "ResourceRecord" -> Set;
        "Value" -> Set#{Tag => [Value | maps:get(Tag, Set, [])]};
        _ -> Set#{Tag => Value}
    end,
    {Updated, []};
event(_, _, State) -> State.

change(_, _, _, Same, Same, _) -> ok;
change(Path, Name, TTL, Old, New, Config) ->
    Body = iolist_to_binary([
        "<ChangeResourceRecordSetsRequest xmlns=\"" ?XMLNS "\"><ChangeBatch><Changes>",
        action("DELETE", Name, TTL, Old),
        action("CREATE", Name, TTL, New),
        "</Changes></ChangeBatch></ChangeResourceRecordSetsRequest>"
    ]),
    _ = request(post, Path, <<>>, Body, Config, 4),
    ok.

action(_, _, _, []) -> [];
action(Action, Name, TTL, Values) ->
    ["<Change><Action>", Action, "</Action><ResourceRecordSet><Name>", z_xml:escape(Name),
     "</Name><Type>TXT</Type><TTL>", integer_to_binary(TTL), "</TTL><ResourceRecords>",
     [["<ResourceRecord><Value>", z_xml:escape(V), "</Value></ResourceRecord>"] || V <- Values],
     "</ResourceRecords></ResourceRecordSet></Change>"].

request(Method, Path, Query, Body, Config, Retries) ->
    Headers = sign(Method, Path, Query, Body, Config, calendar:universal_time()),
    Url = "https://" ?HOST ++ binary_to_list(Path),
    Req = case Method of
        get -> {Url ++ "?" ++ binary_to_list(Query), Headers};
        post -> {Url, Headers, "application/xml", Body}
    end,
    case z_letsencrypt_dns_provider:http(Method, Req) of
        {200, _, Response} -> Response;
        {400, _, Error} when Retries > 0 ->
            % A second TXT value at the same name can follow the first
            % before Route 53 has finished applying the earlier change.
            case binary:match(Error, <<"<Code>PriorRequestNotComplete</Code>">>) of
                nomatch -> throw({dns, {http, 400}});
                _ ->
                    timer:sleep(1000 bsl (4 - Retries)),
                    request(Method, Path, Query, Body, Config, Retries - 1)
            end;
        {Status, _, _} -> throw({dns, {http, Status}})
    end.

%% AWS Signature Version 4 for the global Route 53 endpoint. The path and
%% sorted query consist entirely of URI-unreserved characters and '/'.
sign(Method, Path, Query, Body, #{<<"access_key_id">> := Key, <<"secret_access_key">> := Secret},
        {{Y, M, D}, {H, Min, S}}) ->
    Date = io_lib:format("~4..0B~2..0B~2..0B", [Y, M, D]),
    Time = [Date, io_lib:format("T~2..0B~2..0B~2..0BZ", [H, Min, S])],
    Scope = [Date, "/us-east-1/route53/aws4_request"],
    {Verb, Content, Signed} = case Method of
        get -> {"GET", "", "host;x-amz-date"};
        post -> {"POST", "content-type:application/xml\n", "content-type;host;x-amz-date"}
    end,
    Canonical = [Verb, "\n", Path, "\n", Query, "\n", Content, "host:" ?HOST "\nx-amz-date:",
        Time, "\n\n", Signed, "\n", hash(Body)],
    ToSign = ["AWS4-HMAC-SHA256\n", Time, "\n", Scope, "\n", hash(Canonical)],
    SigningKey = lists:foldl(fun(Data, K) -> crypto:mac(hmac, sha256, K, Data) end,
        <<"AWS4", Secret/binary>>, [Date, "us-east-1", "route53", "aws4_request"]),
    Signature = binary:encode_hex(crypto:mac(hmac, sha256, SigningKey, ToSign), lowercase),
    Auth = ["AWS4-HMAC-SHA256 Credential=", Key, "/", Scope,
        ", SignedHeaders=", Signed, ", Signature=", Signature],
    [{"x-amz-date", lists:flatten(Time)}, {"Authorization", binary_to_list(iolist_to_binary(Auth))}].

hash(Data) ->
    binary:encode_hex(crypto:hash(sha256, Data), lowercase).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

%% Fixed signatures calculated independently with Python hmac and hashlib.
signature_test() ->
    Config = #{<<"access_key_id">> => <<"example">>, <<"secret_access_key">> => <<"secret">>},
    Path = <<"/2013-04-01/hostedzone/Z123/rrset">>,
    Query = <<"maxitems=1&name=_acme-challenge.example.org.&type=TXT">>,
    Date = {{2026, 12, 22}, {12, 34, 56}},
    Get = sign(get, Path, Query, <<>>, Config, Date),
    Post = sign(post, Path, <<>>, <<"<example/>">>, Config, Date),
    ?assert(lists:suffix("Signature=fdd7edc0fb7cf2822d8fa9d8968889a6e7731d3f81f918420e70fc88e38c7c8a",
        proplists:get_value("Authorization", Get))),
    ?assert(lists:suffix("Signature=6c78387d78df9229f717aba484c4cfe17a8995588869c8871ecef198d6a1dadd",
        proplists:get_value("Authorization", Post))).
-endif.
