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

-module(m_auth_passkey).
-moduledoc(#{zotonic_keywords => ["reference", "backend_developer", "model", "authentication", "security"]}).
-moduledoc("
Account-bound passkey storage. The model exposes `get/can_manage` and `get/list`, returning
the current user's active passkey labels and metadata. The list omits credential IDs,
handles and public keys. For example, `{% if m.auth_passkey.can_manage %}`
can guard a link to the management page. `m.auth_passkey.list` returns the
active rows for this account and RP, including name, created, last_used and
backup flags. Unauthorized list access returns `eacces`. The boolean
`m.auth_passkey.can_revoke[id]` checks administrative permission and whether
that target has active credentials. It does not disclose their labels.
`m.auth_passkey.passwordless` indicates whether this owner can use a
passkey to confirm a change because no password is set.

Only trusted Erlang callers may persist a verified registration. They must
establish recent authentication and consume the ceremony before calling
`insert/3`. No browser-supplied map should ever be passed directly.
").
-behaviour(zotonic_model).

-export([passwordless/1, insert_signup/3, can_revoke/2, password_available/2]).
-export([challenge_credentials/3, login_credential/3, record_login/3]).
-export([m_get/3, can_manage/1, user_handle/1, insert/3, lookup/2, list/1, rename/3, revoke/2, manage_schema/2, reconcile/1]).

-include_lib("zotonic_core/include/zotonic.hrl").

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"can_revoke">>, Target | Rest], _Msg, Context) ->
    User = m_rsc:rid(Target, Context),
    Allowed = can_revoke(User, Context) andalso z_db:q1(
        "select exists(select 1 from auth_passkey where rsc_id=$1 and revoked is null)", [User], Context),
    {ok, {Allowed, Rest}};
m_get([<<"passwordless">> | Rest], _Msg, Context) ->
    {ok, {can_manage(Context) andalso passwordless(Context), Rest}};
m_get([<<"can_manage">> | Rest], _Msg, Context) ->
    {ok, {can_manage(Context), Rest}};
m_get([<<"list">> | Rest], _Msg, Context) ->
    case list(Context) of
        {ok, Rows} -> {ok, {Rows, Rest}};
        {error, _} = Error -> Error
    end;
m_get(_, _, _) ->
    {error, unknown_path}.

-spec can_manage(z:context()) -> boolean().
can_manage(Context) ->
    case owner(write, Context) of
        {ok, UserId, _} -> is_binary(m_identity:get_username(UserId, Context));
        _ -> false
    end.

%% Derive the account and RP internally. Never accept a target resource ID
%% from a form, or allow an administrator to enroll on another user's behalf.
owner(Action, Context) ->
    UserId = z_acl:user(Context),
    Options = z_context:get(auth_options, Context, #{}),
    Allowed = is_integer(UserId) andalso UserId > 1
        andalso not z_acl:is_sudo(Context)
        andalso not maps:is_key(sudo_user_id, Options)
        andalso maps:get(auth_service, Options, undefined) =/= <<"sudo">>
        andalso (Action =:= read orelse
            (not z_acl:is_read_only(Context) andalso
             maps:get(auth_service, Options, undefined) =/= <<"autologon_cookie">>))
        andalso z_auth:is_enabled(UserId, Context)
        andalso m_identity:is_user(UserId, Context),
    case Allowed of
        true ->
            maybe
                {ok, #{rp_id := RpId}} ?= z_auth_passkey:rp(Context),
                {ok, UserId, RpId}
            end;
        false -> {error, eacces}
    end.

%% The Zotonic bytea codec wraps values starting with its Erlang term marker.
%% Pass opaque IDs as hex at the SQL boundary so byte lengths and uniqueness
%% constraints always apply to the original bytes, including that prefix.
%% Concurrent first enrollments must both see the same stable random handle.
-spec user_handle(z:context()) -> {ok, binary()} | {error, atom()}.
user_handle(Context) ->
    maybe
        {ok, UserId, RpId} ?= owner(write, Context),
        Args = [UserId, RpId],
        case z_db:q1("select encode(user_handle, 'hex') from auth_passkey_user where rsc_id=$1 and rp_id=$2", Args, Context) of
            undefined -> new_handle(UserId, RpId, Context);
            Hex -> {ok, binary:decode_hex(Hex)}
        end
    end.

new_handle(UserId, RpId, Context) ->
    maybe
        <<_:256>> = Random ?= webauthn_client_data:challenge(),
        <<_:512>> = Hex ?= z_db:q1("
            insert into auth_passkey_user (rsc_id, rp_id, user_handle, identity_id)
            select $1,$2,decode($3, 'hex'),id from identity where rsc_id=$1 and type='username_pw'
            on conflict (rsc_id, rp_id) do update set user_handle = auth_passkey_user.user_handle
            returning encode(user_handle, 'hex')", [UserId, RpId, binary:encode_hex(Random)], Context),
        {ok, binary:decode_hex(Hex)}
    else
        undefined -> {error, eacces};
        Error -> Error
    end.

-spec list(z:context()) -> {ok, [map()]} | {error, term()}.
list(Context) ->
    maybe
        {ok, UserId, RpId} ?= owner(read, Context),
        z_db:qmap("
            select id, name, created, last_used, backup_eligible, backup_state
            from auth_passkey where rsc_id=$1 and rp_id=$2 and revoked is null
            order by id", [UserId, RpId], Context)
    end.

%% Trusted challenge builder only. Never expose this as a model route.
%% The first-factor verifier supplies the account for anonymous step-up.
-spec challenge_credentials(pos_integer(), binary(), z:context()) ->
    {ok, binary(), [binary()]} | {error, term()}.
challenge_credentials(UserId, RpId, Context) when is_integer(UserId), UserId > 1 ->
    case m_identity:is_user(UserId, Context) andalso z_auth:is_enabled(UserId, Context) of
        true ->
            case z_db:q("
                select encode(user_handle, 'hex'), encode(credential_id, 'hex')
                from auth_passkey_user join auth_passkey using (rsc_id, rp_id)
                where rsc_id=$1 and rp_id=$2 and revoked is null order by id limit 65",
                [UserId, RpId], Context)
            of
                [] -> {error, no_credentials};
                [{Handle, _} | _] = Rows when length(Rows) =< 64 ->
                    {ok, binary:decode_hex(Handle), [binary:decode_hex(Id) || {_, Id} <- Rows]};
                _ -> {error, limit}
            end;
        false -> {error, eacces}
    end;
challenge_credentials(_, _, _) -> {error, eacces}.

%% Return the storage shape expected by webauthn:verify_authentication/3.
-spec lookup(binary(), z:context()) -> {ok, map()} | {error, term()}.
lookup(Id, Context) when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 1023 ->
    maybe
        {ok, UserId, RpId} ?= owner(read, Context),
        {ok, Credential} ?= credential(UserId, RpId, Id, Context),
        {ok, maps:without([id, rsc_id], Credential)}
    end;
lookup(_, _) -> {error, enoent}.

%% Internal login verifier only. Resolve the opaque handle under the current
%% RP, then require the credential to belong to that same account.
-spec login_credential(webauthn:assertion(), binary(), z:context()) -> {ok, map()} | {error, term()}.
login_credential(#{user_handle := <<_:256>> = Handle, raw_id := Id}, RpId, Context) ->
    case z_db:q1("select rsc_id from auth_passkey_user
                  where rp_id=$1 and user_handle=decode($2,'hex')",
                 [RpId, binary:encode_hex(Handle)], Context) of
        User when is_integer(User), User > 1 -> credential(User, RpId, Id, Context);
        _ -> {error, enoent}
    end;
login_credential(_, _, _) -> {error, enoent}.

credential(UserId, RpId, Id, Context) ->
    maybe
        {ok, Row} ?= z_db:qmap_row("
            select id, rsc_id, 'public-key'::text as type, rp_id, encode(user_handle,'hex') as user_handle,
                   public_key as credential_public_key_cbor, algorithm, sign_count,
                   uv_initialized, backup_eligible, backup_state, encode(aaguid,'hex') as aaguid, transports
            from auth_passkey join auth_passkey_user using (rsc_id, rp_id)
            where rsc_id=$1 and rp_id=$2 and credential_id=decode($3, 'hex') and revoked is null
              and exists (select 1 from identity i where i.id=identity_id
                          and i.type='username_pw' and i.rsc_id=$1)",
            [UserId, RpId, binary:encode_hex(Id)], [{keys, atom}], Context),
        {ok, Row#{credential_id => Id,
                  user_handle := binary:decode_hex(maps:get(user_handle, Row)),
                  aaguid := binary:decode_hex(maps:get(aaguid, Row))}}
    end.

%% Compare and swap after verification. Concurrent revocation or a changed
%% counter invalidates this attempt. Counterless authenticators can stay at 0.
-spec record_login(map(), webauthn:authentication(), z:context()) -> ok | {error, stale_credential}.
record_login(#{id := Row, rsc_id := User, sign_count := Old},
             #{sign_count := New, backup_state := Backup}, Context) ->
    case z_db:q("update auth_passkey set sign_count=$4, backup_state=$5, last_used=now()
                 where id=$1 and rsc_id=$2 and sign_count=$3 and revoked is null",
                [Row, User, Old, New, Backup], Context) of
        1 -> ok;
        0 -> {error, stale_credential}
    end.

%% Only called inside the new-account transaction. Never attach a signup
%% credential to an existing handle, even if a stale form is resubmitted.
-spec insert_signup(pos_integer(), map(), z:context()) -> {ok, pos_integer()} | {error, atom()}.
insert_signup(User, #{rp_id := RpId, user_handle := Handle} = Key, Context) when User > 1 ->
    maybe
        {ok, #{rp_id := RpId}} ?= z_auth_passkey:rp(Context),
        {ok, Max} ?= z_auth_passkey:max_credentials(Context),
        ok ?= validate(Key, RpId),
        1 ?= z_db:q("insert into auth_passkey_user (rsc_id, rp_id, user_handle, identity_id)
                     select $1,$2,decode($3,'hex'),id from identity
                     where rsc_id=$1 and type='username_pw' on conflict do nothing",
                    [User, RpId, binary:encode_hex(Handle)], Context),
        insert_locked(User, Key, <<"Passkey">>, Max, Context)
    else
        _ -> {error, invalid_credential}
    end.

-spec insert(webauthn:credential(), binary(), z:context()) -> {ok, pos_integer()} | {error, term()}.
insert(Credential, Name, Context) ->
    maybe
        {ok, UserId, RpId} ?= owner(write, Context),
        {ok, Limit} ?= z_auth_passkey:max_credentials(Context),
        ok ?= check_name(Name),
        ok ?= validate(Credential, RpId),
        write(UserId, fun(Ctx) ->
            %% Serialize the quota check and insert on this account's handle.
            HandleHex = z_db:q1("
                select encode(user_handle, 'hex') from auth_passkey_user
                where rsc_id=$1 and rp_id=$2 for update", [UserId, RpId], Ctx),
            case HandleHex =:= binary:encode_hex(maps:get(user_handle, Credential), lowercase) of
                false -> {error, wrong_owner};
                true -> insert_locked(UserId, Credential, Name, Limit, Ctx)
            end
        end, Context)
    end.

%% Preserve the generation checked at the start of management until
%% the credential write has committed, including rename and removal.
write(User, Fun, Context) ->
    Generation = z_auth_generation:snapshot(Context),
    case z_db:transaction(fun(Ctx) ->
        maybe
            ok ?= z_auth_generation:guard(User, Generation, Ctx),
            Fun(Ctx)
        end
    end, Context) of
        {rollback, _} -> {error, database};
        Result -> Result
    end.

validate(#{type := <<"public-key">>, rp_id := RpId, user_handle := <<_:256>>,
           credential_id := Id, credential_public_key_cbor := Key, algorithm := Alg,
           sign_count := Count, uv_initialized := UV, user_verified := UV,
           backup_eligible := BE, backup_state := BS, aaguid := <<_:128>>,
           transports := Hints}, RpId)
        when is_binary(Id), byte_size(Id) > 0, byte_size(Id) =< 1023,
             is_binary(Key), is_integer(Count), Count >= 0, Count =< 16#ffffffff,
             is_boolean(UV), is_boolean(BE), is_boolean(BS), (BE orelse not BS) ->
    maybe
        ok ?= webauthn_options:validate_transports(Hints),
        true ?= lists:all(fun valid_text/1, Hints),
        {ok, _} ?= webauthn_cose:parse(Key, [Alg]),
        ok
    else
        _ -> {error, invalid_credential}
    end;
validate(_, _) -> {error, invalid_credential}.

check_name(Name) when is_binary(Name), byte_size(Name) > 0, byte_size(Name) =< 128 ->
    case valid_text(Name) andalso z_string:trim(Name) =/= <<>> of
        true -> ok;
        false -> {error, invalid_name}
    end;
check_name(_) -> {error, invalid_name}.

valid_text(Text) ->
    binary:match(Text, <<0>>) =:= nomatch andalso is_binary(unicode:characters_to_binary(Text)).

insert_locked(UserId, #{rp_id := RpId, credential_id := Id, credential_public_key_cbor := Key,
                        algorithm := Alg, sign_count := Count, uv_initialized := UV,
                        backup_eligible := BE, backup_state := BS, aaguid := Aaguid,
                        transports := Hints}, Name, Limit, Context) ->
    case z_db:q1("select count(*) from auth_passkey
                  where rsc_id=$1 and rp_id=$2 and revoked is null", [UserId, RpId], Context) of
        N when N >= Limit -> {error, limit};
        _ ->
            case z_db:q1("
                insert into auth_passkey
                    (rsc_id, rp_id, credential_id, public_key, algorithm, sign_count,
                     uv_initialized, backup_eligible, backup_state, aaguid, transports, name)
                values ($1,$2,decode($3,'hex'),$4,$5,$6,$7,$8,$9,decode($10,'hex'),$11,$12)
                on conflict (rp_id, credential_id) do nothing returning id",
                [UserId, RpId, binary:encode_hex(Id), Key, Alg, Count, UV, BE, BS,
                 binary:encode_hex(Aaguid), Hints, Name], Context)
            of
                undefined -> {error, duplicate_credential};
                RowId -> {ok, RowId}
            end
    end.

-spec rename(pos_integer(), binary(), z:context()) -> ok | {error, atom()}.
rename(Id, Name, Context) when is_integer(Id), Id > 0, Id =< 2147483647 ->
    maybe
        {ok, UserId, RpId} ?= owner(write, Context),
        ok ?= check_name(Name),
        write(UserId, fun(Ctx) ->
            case z_db:q("update auth_passkey set name=$4
                         where id=$1 and rsc_id=$2 and rp_id=$3 and revoked is null",
                        [Id, UserId, RpId, Name], Ctx) of
                1 -> ok;
                0 -> {error, enoent}
            end
        end, Context)
    end;
rename(_, _, _) -> {error, enoent}.

%% Serialize with enrollment and other removals. A user with an expired
%% password must restore it before giving up the last usable passkey.
-spec revoke(pos_integer(), z:context()) -> ok | {error, atom()}.
revoke(Id, Context) when is_integer(Id), Id > 0, Id =< 2147483647 ->
    maybe
        {ok, UserId, RpId} ?= owner(write, Context),
        Result = write(UserId, fun(Ctx) ->
            z_db:q("select rsc_id from auth_passkey_user where rsc_id=$1 and rp_id=$2 for update",
                   [UserId, RpId], Ctx),
            case z_db:q("select id from auth_passkey
                         where rsc_id=$1 and rp_id=$2 and revoked is null", [UserId, RpId], Ctx) of
                [{Id}] ->
                    case password_available(UserId, Ctx) of
                        true -> revoke_one(Id, UserId, RpId, Ctx);
                        false -> {error, required_method}
                    end;
                _ -> revoke_one(Id, UserId, RpId, Ctx)
            end
        end, Context),
        case Result of
            ok ->
                _ = mod_auth_passkey:invalidate_user(UserId, Context),
                ok;
            Error -> Error
        end
    end;
revoke(_, _) -> {error, enoent}.

revoke_one(Id, UserId, RpId, Context) ->
    case z_db:q("update auth_passkey set revoked=now()
                 where id=$1 and rsc_id=$2 and rp_id=$3 and revoked is null",
                [Id, UserId, RpId], Context) of
        1 -> ok;
        0 -> {error, enoent}
    end.

%% Distinguish an intentionally absent password from an expired password.
passwordless(Context) ->
    z_db:q1("select propb is null from identity where type='username_pw' and rsc_id=$1",
            [z_acl:user(Context)], Context) =:= true.

password_available(User, Context) ->
    z_db:q1("select true from identity where rsc_id=$1 and type='username_pw'
             and propb is not null and prop1 is distinct from 'password_reset'
             and (expires is null or expires > now()) for update",
            [User], Context) =:= true.

%% Recovery is deliberately separate from owner CRUD. Never give an
%% administrator the ability to enroll, inspect or rename another user's keys.
-spec can_revoke(term(), z:context()) -> boolean().
can_revoke(User, Context) ->
    m_authentication:can_admin_recover(User, Context).

-spec manage_schema(z_module_manager:manage_schema(), z:context()) -> ok.
manage_schema(install, Context) ->
    z_db:q("
        create table if not exists auth_passkey_user (
            rsc_id int not null references rsc(id) on delete cascade check (rsc_id > 1),
            rp_id varchar(253) not null,
            user_handle bytea not null check (octet_length(user_handle) = 32),
            created timestamptz not null default now(),
            primary key (rsc_id, rp_id),
            unique (rp_id, user_handle)
        )", Context),
    z_db:q("
        create table if not exists auth_passkey (
            id serial primary key,
            rsc_id int not null,
            rp_id varchar(253) not null,
            credential_id bytea not null check (octet_length(credential_id) between 1 and 1023),
            public_key bytea not null,
            algorithm int not null check (algorithm in (-7,-8,-19,-257)),
            sign_count bigint not null check (sign_count between 0 and 4294967295),
            uv_initialized boolean not null,
            backup_eligible boolean not null,
            backup_state boolean not null check (not backup_state or backup_eligible),
            aaguid bytea not null check (octet_length(aaguid) = 16),
            transports text[] not null,
            name varchar(128) not null,
            created timestamptz not null default now(),
            last_used timestamptz,
            revoked timestamptz,
            foreign key (rsc_id, rp_id) references auth_passkey_user(rsc_id, rp_id) on delete cascade,
            unique (rp_id, credential_id)
        )", Context),
    z_db:q("create index if not exists auth_passkey_owner on auth_passkey (rsc_id, rp_id)", Context),
    manage_schema({upgrade, 2}, Context);
manage_schema({upgrade, 2}, Context) ->
    %% Once detached, never backfill a handle on reinstall. The identity
    %% must already have existed when a legacy handle was created.
    %% Read the actual table, including DDL in this transaction. Cached
    %% column metadata can predate an install or a repeated upgrade.
    case z_db:q1("select exists(select 1 from pg_attribute
                    where attrelid='auth_passkey_user'::regclass
                    and attname='identity_id' and not attisdropped)", Context) of
        true -> ok;
        false ->
            z_db:q("alter table auth_passkey_user add column identity_id integer
                    references identity(id) on delete set null", Context),
            z_db:q("update auth_passkey_user h set identity_id=i.id from identity i
                    where i.rsc_id=h.rsc_id and i.type='username_pw' and i.created <= h.created", Context)
    end,
    z_db:q("create index if not exists auth_passkey_identity on auth_passkey_user(identity_id)", Context),
    ok.

%% The FK detaches the handle even if the module is disabled. A merge can
%% also move an identity to a different resource. Drop only obsolete handles
%% and their keys, never attach them to a new login on the same resource.
-spec reconcile(z:context()) -> ok.
reconcile(Context) ->
    case z_db:has_connection(Context) of
        false -> ok;
        true ->
            Rows = z_db:q("delete from auth_passkey_user h where not exists (
                            select 1 from identity i where i.id=h.identity_id
                            and i.rsc_id=h.rsc_id and i.type='username_pw')
                           returning h.rsc_id", Context),
            [ ?LOG_NOTICE(#{text => <<"Removed detached passkey handle">>, audit => auth,
                            action => passkey_detached, in => zotonic_mod_auth_passkey, user_id => User})
              || {User} <- Rows ],
            ok
    end.
