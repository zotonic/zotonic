%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Move-only, site-scoped security files. The issuer chooses what a
%% capability can read. The receiver independently chooses what to install.
%% Neither side accepts filesystem paths from the other.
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

-module(backup_transfer_security).
-export([check_options/3, offer/3, download/5, install/1, protect/2, rollback/3]).

-include_lib("kernel/include/file.hrl").
-include_lib("public_key/include/public_key.hrl").

-define(MAX_BUNDLE, 4194304).

%% Catch missing or unsafe extra file lists before either server pauses.
-spec check_options(Side, Policy, Context) -> ok | {error, invalid_security_files} when
    Side :: source | destination, Policy :: [atom()], Context :: z:context().
check_options(Side, Policy, C) ->
    case lists:member(extra, Policy) of
        false -> ok;
        true ->
            try
                lists:foreach(fun({_, P}) ->
                    Exists = regular(safe_path(P)),
                    true = Exists orelse Side =:= destination
                end, paths(extra, Side, C))
            catch _:_ -> {error, invalid_security_files} end
    end.

-spec offer(Policy, Dir, Context) -> {map(), map()} when
    Policy :: [atom()], Dir :: binary(), Context :: z:context().
offer([], _, _) -> {#{}, #{}};
offer(Policy, Dir, C) ->
    try
        Identity = identity(C),
        Files = lists:foldl(fun(Group, Acc) ->
            case read_group(Group, C) of
                [] -> Acc;
                Pairs ->
                    Action = action(Group),
                    Path = filename:join(Dir, Action),
                    Data = z_json:encode(maps:from_list(Pairs)),
                    true = byte_size(Data) =< ?MAX_BUNDLE,
                    ok = write_private(Path, Data),
                    Info = #{size => byte_size(Data), sha256 => z_crypto:hex_sha2(Data)},
                    Acc#{Action => {Path, Info}}
            end
        end, #{}, groups(Policy)),
        {Identity, Files}
    catch _:_ -> error(security_export_failed) end.

identity(C) ->
    {ok, #{hostalias := Aliases}} = z_dispatcher:dispatchinfo(C),
    #{<<"hostname">> => z_string:to_lower(z_context:hostname(C)),
      <<"aliases">> => lists:usort([z_string:to_lower(A) || A <- Aliases]),
      <<"mail">> => z_string:to_lower(z_email:email_domain(C))}.

groups(Policy) ->
    lists:flatmap(fun
        (tls) -> [ca, letsencrypt];
        (dkim) -> [dkim];
        (dns) -> [dns];
        (extra) -> [extra]
    end, lists:usort(Policy)).

action(Group) -> <<"security-", (atom_to_binary(Group))/binary>>.

%% A site can have no certificates or only one of the two TLS providers.
read_group(Group, C) ->
    Paths = paths(Group, source, C),
    Files = lists:filtermap(fun({Key, Ref}) ->
        Path = safe_path(Ref),
        case regular(Path) of
            true ->
                {ok, Data} = file:read_file(Path),
                {true, {Key, base64:encode(Data)}};
            false -> false
        end
    end, Paths),
    case Group of
        extra -> true = length(Files) =:= length(Paths);
        _ -> ok
    end,
    Files.

-spec download(Manifest, Policy, Dir, Fetch, Context) -> {list(), [atom()]} when
    Manifest :: map(), Policy :: [atom()], Dir :: binary(), Fetch :: fun(), Context :: z:context().
download(#{<<"security">> := Remote} = Manifest, Policy, Dir, Fetch, C)
        when is_map(Remote), map_size(Remote) > 0, Policy =/= [] ->
    try
        Local = identity(C),
        Selected = [G || G <- groups(Policy), maps:is_key(action(G), Manifest),
                         matches(G, Remote, Local)],
        Files = lists:flatmap(fun(G) ->
            Action = action(G),
            #{<<"size">> := Size} = Info = maps:get(Action, Manifest),
            true = is_integer(Size) andalso Size > 0 andalso Size =< ?MAX_BUNDLE,
            Tmp = Fetch(Action, Info, filename:join(Dir, Action)),
            {ok, Data} = file:read_file(Tmp),
            Bundle = maps:map(fun(_, B) -> base64:decode(B) end, z_json:decode(Data)),
            validate(G, Bundle, Local),
            destinations(G, Bundle, C)
        end, Selected),
        {Files, Selected}
    catch _:_ -> error(invalid_security_files) end;
download(_, _, _, _, _) -> {[], []}.

matches(dkim, #{<<"mail">> := M}, #{<<"mail">> := M}) when is_binary(M), M =/= <<>> -> true;
matches(dkim, _, _) -> false;
matches(_, #{<<"hostname">> := H, <<"aliases">> := A}, #{<<"hostname">> := H, <<"aliases">> := A})
        when is_binary(H), H =/= <<>>, is_list(A) -> true;
matches(_, _, _) -> false.

destinations(Group, Bundle, C) ->
    Paths = paths(Group, destination, C),
    true = lists:all(fun(K) -> lists:keymember(K, 1, Paths) end, maps:keys(Bundle)),
    lists:filtermap(fun({K, P}) ->
        Exists = regular(safe_path(P)),
        case maps:find(K, Bundle) of
            {ok, Bytes} -> {true, {P, Bytes}};
            error when K =:= <<"chain">>, not Exists -> false;
            error when K =:= <<"chain">> -> {true, {P, remove}};
            error -> error(incomplete_bundle)
        end
    end, Paths).

paths(Group, Side, C) ->
    Root = root(Group, Side, C),
    safe_dir(Root),
    [{Key, {Root, Name}} || {Key, Name} <- names(Group, Root, C)].

%% The TLS providers prefer site code over the writable directory. Read
%% from the effective source, but never overwrite deployed application code.
root(G, Side, C) when G =:= ca; G =:= letsencrypt ->
    Priv = filename:join([z_path:site_dir(C), <<"priv">>, <<"security">>]),
    Dir = filename:join(Priv, atom_to_binary(G)),
    case filelib:is_dir(Dir) of
        true when Side =:= source -> Priv;
        true -> error(certificate_managed_by_deployment);
        false -> site_root(C)
    end;
root(_, _, C) -> site_root(C).

site_root(C) ->
    {ok, Dir} = z_sites_config:security_dir(z_context:site(C)),
    z_convert:to_binary(Dir).

names(dkim, _, _) -> [{<<"key">>, <<"dkim/dkim.key">>}, {<<"pub">>, <<"dkim/dkim.pub">>}];
names(dns, _, _) -> [{<<"dns">>, <<"letsencrypt/dns.json">>}];
names(letsencrypt, _, C) ->
    Host = z_context:hostname(C),
    [{<<"cert">>, <<"letsencrypt/", Host/binary, ".crt">>},
     {<<"key">>, <<"letsencrypt/", Host/binary, ".key">>},
     {<<"chain">>, <<"letsencrypt/", Host/binary, ".ca.crt">>}];
names(ca, Root, _) ->
    Dir = filename:join(Root, <<"ca">>),
    safe_dir(Dir),
    Names = case file:list_dir(Dir) of
        {ok, List} -> [z_convert:to_binary(N) || N <- List];
        {error, enoent} -> []
    end,
    %% mod_ssl_ca accepts arbitrary basenames. Preserve local filenames and
    %% reject ambiguous sets instead of guessing which pair is in service.
    [begin
        Name = case [N || N <- Names, kind(N) =:= K] of [] -> Default; [One] -> One end,
        {K, <<"ca/", Name/binary>>}
    end || {K, Default} <- [{<<"cert">>, <<"site.crt">>}, {<<"key">>, <<"site.key">>},
                             {<<"chain">>, <<"bundle.crt">>}]];
names(extra, _, C) ->
    Names = case m_site:get(backup_transfer_security_files, C) of
        L when is_list(L), L =/= [] -> lists:usort([z_convert:to_binary(N) || N <- L]);
        _ -> error(no_security_allowlist)
    end,
    lists:map(fun(N) ->
        [Top|_] = binary:split(N, <<"/">>),
        false = lists:member(z_string:to_lower(Top), [<<"ca">>, <<"dkim">>, <<"letsencrypt">>]),
        {N, N}
    end, Names).

kind(<<"cabundle.crt">>) -> <<"chain">>;
kind(<<"bundle.crt">>) -> <<"chain">>;
kind(N) ->
    case filename:extension(N) of
        <<".crt">> ->
            case filename:basename(N, <<".ca.crt">>) of N -> <<"cert">>; _ -> <<"chain">> end;
        <<".key">> -> <<"key">>;
        <<".pem">> -> <<"key">>;
        _ -> ignore
    end.

safe_path({Root, Name}) ->
    Parts = binary:split(Name, <<"/">>, [global]),
    true = lists:all(fun(Part) ->
        re:run(Part, <<"\\A[a-zA-Z0-9_-][a-zA-Z0-9_.-]*\\z">>, [{capture, none}]) =:= match
    end, Parts),
    lists:foldl(fun(P, Dir) -> safe_dir(Dir), filename:join(Dir, P) end, Root, Parts).

safe_dir(Dir) ->
    case file:read_link_info(Dir) of
        {ok, #file_info{type = directory}} -> ok;
        {error, enoent} -> ok;
        _ -> error(unsafe_directory)
    end.

regular(Path) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = regular, links = 1, size = N}} when N =< ?MAX_BUNDLE -> true;
        {error, enoent} -> false;
        _ -> error(unsafe_file)
    end.

validate(extra, _, _) -> ok;
validate(dns, #{<<"dns">> := Json}, _) -> true = is_map(z_json:decode(Json));
validate(dkim, #{<<"key">> := Key, <<"pub">> := Pub}, _) ->
    [Entry] = public_key:pem_decode(Pub),
    #'RSAPublicKey'{} = Public = public_key:pem_entry_decode(Entry),
    check_pair(Key, Public);
validate(G, #{<<"key">> := Key, <<"cert">> := Pem} = B, #{<<"hostname">> := H, <<"aliases">> := Aliases})
        when G =:= ca; G =:= letsencrypt ->
    [Leaf|Rest] = certificates(Pem),
    Chain = case maps:find(<<"chain">>, B) of
        {ok, Bundle} -> Rest ++ certificates(Bundle);
        error -> Rest
    end,
    %% The source is trusted by the operator. Validate the validity period
    %% and the supplied chain without requiring a public CA for private PKI.
    [Anchor|Intermediates] = lists:reverse([Leaf|Chain]),
    {ok, {{_, Public, Params}, _}} = public_key:pkix_path_validation(Anchor, Intermediates, []),
    lists:foreach(fun(Host) ->
        true = public_key:pkix_verify_hostname(Leaf, [{dns_id, binary_to_list(Host)}],
            [{match_fun, public_key:pkix_verify_hostname_match_fun(https)}])
    end, [H|Aliases]),
    case Public of
        #'RSAPublicKey'{} -> check_pair(Key, Public);
        #'ECPoint'{} -> check_pair(Key, {Public, Params})
    end.

certificates(Pem) ->
    [_|_] = lists:map(fun({'Certificate', Der, not_encrypted}) -> Der end, public_key:pem_decode(Pem)).

check_pair(Pem, Public) ->
    [Entry] = public_key:pem_decode(Pem),
    Private = public_key:pem_entry_decode(Entry),
    Challenge = crypto:strong_rand_bytes(32),
    true = public_key:verify(Challenge, sha256, public_key:sign(Challenge, sha256, Private), Public).

%% Keep only relative names, modes and digests in the local recovery index.
%% Original bytes are already in the (optionally encrypted) security archive.
-spec protect(list(), z:context()) -> [map()].
protect([], _) -> [];
protect(Files, C) ->
    Root = site_root(C),
    lists:map(fun({{R, Name} = Ref, Data}) ->
        Root = R,
        {Old, Mode} = current(safe_path(Ref)),
        #{<<"name">> => Name, <<"mode">> => Mode, <<"original">> => digest(Old),
          <<"incoming">> => digest(Data)}
    end, Files).

current(Path) ->
    case regular(Path) of
        true ->
            {ok, #file_info{mode = Mode}} = file:read_link_info(Path),
            {ok, Bytes} = file:read_file(Path),
            {Bytes, Mode band 8#777};
        false -> {remove, 0}
    end.

digest(remove) -> <<"absent">>;
digest(Bytes) -> z_crypto:hex_sha2(Bytes).

%% Preflight the complete set. A partial installation or a second recovery
%% can leave some files already in their pre-move state.
-spec rollback([map()], list(), z:context()) -> ok | {error, atom()}.
rollback(Entries, Archive, C) ->
    try
        Root = site_root(C),
        Prefix = "config-" ++ atom_to_list(z_context:site(C)) ++ "/security/",
        Contents = maps:from_list(Archive),
        Actions = lists:filtermap(fun(#{<<"name">> := Name, <<"mode">> := Mode,
                                      <<"original">> := Old, <<"incoming">> := Incoming}) ->
            Ref = {Root, Name},
            {Live, LiveMode} = current(safe_path(Ref)),
            case digest(Live) of
                Old when Mode =:= LiveMode -> false;
                Incoming when Live =:= remove; LiveMode =:= 8#600 ->
                    Saved = maps:get(Prefix ++ binary_to_list(Name), Contents, remove),
                    Old = digest(Saved),
                    {true, {Ref, Saved, Mode, Incoming, LiveMode}};
                _ -> error(security_changed)
            end
        end, Entries),
        lists:foreach(fun({Ref, Data, Mode, Hash, ExpectedMode}) ->
            Path = safe_path(Ref),
            {Live, ExpectedMode} = current(Path),
            Hash = digest(Live),
            ok = replace(Path, Data, Mode)
        end, Actions),
        ssl:clear_pem_cache(),
        ok
    catch
        error:security_changed -> {error, security_changed};
        _:_ -> {error, security_restore_failed}
    end.

%% The destination is offline and its safety backup already contains the
%% original files. Publish by atomic rename and unwind partial replacements.
-spec install(list()) -> ok.
install([]) -> ok;
install([{Ref, Data}|Rest]) ->
    %% Downloads and the safety backup can take hours. Resolve every
    %% parent again at publication and rollback, including for removals.
    Path = safe_path(Ref),
    {Old, Mode} = current(Path),
    ok = replace(Path, Data, 8#600),
    try install(Rest)
    catch _:_ ->
        ok = replace(safe_path(Ref), Old, Mode),
        error(security_install_failed)
    end.

replace(Path, remove, _) -> file:delete(Path);
replace(Path, Bytes, Mode) when is_integer(Mode), Mode >= 0, Mode =< 8#777 ->
    ok = filelib:ensure_dir(Path),
    Tmp = <<Path/binary, ".move-", (z_ids:id())/binary>>,
    try
        ok = write_private(Tmp, Bytes),
        ok = file:change_mode(Tmp, Mode),
        ok = file:rename(Tmp, Path)
    after
        file:delete(Tmp)
    end.

write_private(Path, Data) ->
    {ok, F} = file:open(Path, [exclusive, write, binary]),
    try
        ok = file:change_mode(Path, 8#600),
        ok = file:write(F, Data),
        file:sync(F)
    after
        ok = file:close(F)
    end.
