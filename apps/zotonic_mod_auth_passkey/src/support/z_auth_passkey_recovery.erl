%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0
-module(z_auth_passkey_recovery).
-moduledoc("Invalidate sessions and passkeys during account recovery and resource lifecycle events.").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([admin_revoke/2, account_removed/2, merge/3, recovered/3]).

%% The caller has checked the administrator's current password and postchecks.
%% Recheck target permissions here, even for trusted callers.
-spec admin_revoke(pos_integer(), z:context()) -> {ok, map()} | {error, atom()}.
admin_revoke(User, Context) ->
    case m_auth_passkey:can_revoke(User, Context) of
        true ->
            case revoke(User, admin, Context) of
                {ok, 0} -> {error, enoent};
                {ok, Count} ->
                    completed(admin_revoked, User, Count, Context),
                    {ok, #{revoked => Count}};
                Error -> Error
            end;
        false -> {error, eacces}
    end.

%% Revoke across all RP IDs. Rotating handles prevents a registration
%% authorized before recovery from committing after the revocation.
revoke(User, Reason, Context) ->
    case z_db:transaction(fun(Ctx) ->
        %% Same lock order as registration and assertion completion.
        User = z_db:q1("select id from rsc where id=$1 for no key update", [User], Ctx),
        Rps = z_db:q("select rp_id from auth_passkey_user where rsc_id=$1 order by rp_id for update",
                     [User], Ctx),
        %% An administrator must be able to contain a compromised sole key.
        Count = z_db:q("update auth_passkey set revoked=now()
                        where rsc_id=$1 and revoked is null", [User], Ctx),
        case Count > 0 orelse Reason =/= admin of
            true ->
                lists:foreach(fun({Rp}) ->
                    Handle = binary:encode_hex(crypto:strong_rand_bytes(32)),
                    1 = z_db:q("update auth_passkey_user set user_handle=decode($3,'hex')
                                where rsc_id=$1 and rp_id=$2", [User, Rp, Handle], Ctx)
                end, Rps),
                case Reason of
                    admin -> ok = z_auth_generation:invalidate(User, Ctx);
                    _ -> ok
                end;
            false -> ok
        end,
        {ok, Count}
    end, Context) of
        {rollback, _} -> {error, database};
        Result -> Result
    end.

%% Removing a username can leave the person resource in place. Old keys
%% must not become usable when another username is assigned later.
account_removed(User, Context) ->
    case has_handle(User, Context) of
        true ->
            {ok, Count} = revoke(User, removed, Context),
            z_db:q("delete from auth_passkey_user where rsc_id=$1 and identity_id is null", [User], Context),
            completed(account_removed, User, Count, Context);
        false -> ok
    end.

%% Called before Zotonic moves identities. Never transfer passkeys or
%% session secrets from the losing account. The winner keeps its own keys.
merge(Winner, Loser, Context) ->
    case has_handle(Winner, Context) orelse has_handle(Loser, Context) of
        true ->
            {ok, Count} = revoke(Loser, merge, Context),
            completed(merged, Loser, Count, Context),
            completed(merged, Winner, 0, Context);
        false -> ok
    end.

recovered(User, Reason, Context) ->
    case has_handle(User, Context) of
        true when Reason =:= totp ->
            completed(totp_reset, User, 0, Context);
        true ->
            % Password reset has already rotated secrets in m_identity.
            completed(recovered, User, 0, Context);
        false -> ok
    end.

has_handle(User, Context) ->
    z_db:q1("select exists(select 1 from auth_passkey_user where rsc_id=$1)", [User], Context).

completed(Action, User, Count, Context) ->
    ?LOG_NOTICE(#{text => <<"Passkey account recovery">>, in => zotonic_mod_auth_passkey,
                  audit => auth, action => Action, user_id => User, actor_id => z_acl:user(Context),
                  revoked => Count}),
    z_auth_passkey_manage:notify_owner(Action, User, Context).
