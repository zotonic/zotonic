%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(z_auth_generation).
-moduledoc("
Account-wide authentication invalidation. The site clock is read before
the account is known (email login or a discoverable WebAuthn assertion).
Only the affected account advances to that clock value. Unlike a sequence,
the clock update and the credential change become visible at the same commit.

Keep the captured value in trusted server state, including through cookie
issuance. Never refresh it after checking credentials. A recovery that
commits even after the final check still makes the resulting cookie stale.
").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([install/1, clock/1, snapshot/1, capture/1, bind/2, valid/3, valid_session/4, guard/3, invalidate/2, close/2]).

-spec install(z:context()) -> ok.
install(Context) ->
    z_db:q("create table if not exists auth_generation_clock (
                singleton boolean primary key check (singleton),
                generation bigint not null)", Context),
    z_db:q("insert into auth_generation_clock values (true,0) on conflict do nothing", Context),
    z_db:q("create table if not exists auth_generation (
                rsc_id integer primary key references rsc(id) on delete cascade,
                generation bigint not null)", Context),
    ok.

-spec snapshot(z:context()) -> non_neg_integer().
snapshot(Context) ->
    case z_context:get(auth_generation, Context) of
        undefined -> clock(Context);
        Generation -> Generation
    end.

-spec clock(z:context()) -> non_neg_integer().
clock(Context) ->
    case z_db:has_connection(Context) of
        true ->
            N = z_db:q1("select generation from auth_generation_clock", Context),
            true = is_integer(N),
            N;
        false -> 0
    end.

-spec capture(z:context()) -> z:context().
capture(Context) ->
    bind(clock(Context), Context).

-spec bind(non_neg_integer(), z:context()) -> z:context().
bind(Generation, Context) when is_integer(Generation), Generation >= 0 ->
    z_context:set(auth_generation, Generation, Context).

-spec valid(pos_integer(), non_neg_integer(), z:context()) -> boolean().
valid(User, Generation, Context) when is_integer(Generation), Generation >= 0 ->
    case z_db:has_connection(Context) of
        true ->
            z_db:q1("select coalesce(g.generation,0) <= $2::bigint
                     from rsc r left join auth_generation g on g.rsc_id=r.id
                     where r.id=$1", [User, Generation], Context) =:= true;
        false -> User =:= 1 andalso Generation =:= 0
    end.

%% Switched sessions depend on the administrator as well as the target.
-spec valid_session(pos_integer(), map(), non_neg_integer(), z:context()) -> boolean().
valid_session(User, Options, Generation, Context) ->
    valid(User, Generation, Context) andalso
        case maps:get(sudo_user_id, Options, User) of
            User -> true;
            Actor when is_integer(Actor) -> valid(Actor, Generation, Context);
            _ -> false
        end.

%% Serialize credential writes against recovery, including the first
%% invalidation when no auth_generation row exists for the user yet.
-spec guard(pos_integer(), non_neg_integer(), z:context()) -> ok | {error, invalid_challenge}.
guard(User, Generation, #context{dbc = Db} = Context) when Db =/= undefined ->
    case lock(User, Context) andalso valid(User, Generation, Context) of
        true -> ok;
        false -> {error, invalid_challenge}
    end.

lock(User, Context) ->
    z_db:q1("select id from rsc where id=$1 for no key update", [User], Context) =:= User.

-spec invalidate(pos_integer(), z:context()) -> ok | {error, term()}.
invalidate(User, Context) ->
    case z_db:transaction(fun(Ctx) ->
        true = lock(User, Ctx),
        ok = m_identity:delete_by_type(User, auth_secret, Ctx),
        ok = m_identity:delete_by_type(User, auth_autologon_secret, Ctx),
        ok = m_identity:delete_by_type(User, logon_reminder_secret, Ctx),
        1 = z_db:q("with tick as (
                        update auth_generation_clock set generation=generation+1 returning generation
                    )
                    insert into auth_generation (rsc_id,generation) select $1,generation from tick
                    on conflict (rsc_id) do update set generation=excluded.generation", [User], Ctx),
        %% Drop pending challenges immediately. The database check is
        %% authoritative for entries already taken or issued during commit.
        ok = z_notifier:notify_sync({auth_invalidating, User}, Ctx),
        z_notifier:notify({auth_invalidated, User}, Ctx),
        ok
    end, Context) of
        ok -> ok;
        {rollback, _} -> {error, database}
    end.

%% Called after commit, when cached identities can safely be reloaded.
-spec close(pos_integer(), z:context()) -> ok.
close(User, Context) ->
    z_depcache:flush({idn, User}, Context),
    _ = z_mqtt:publish([<<"user">>, integer_to_binary(User), <<"session">>, <<"logoff">>],
                       #{}, z_acl:sudo(Context)),
    ok.
