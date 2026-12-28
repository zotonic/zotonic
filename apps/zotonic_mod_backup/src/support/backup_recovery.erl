%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Recover encrypted transfer safety backups after replacing site configuration.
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

-module(backup_recovery).
-export([protect_password/3, password/3]).

-include_lib("kernel/include/file.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

%% A Move replaces the configuration table. Wrap the old password with a
%% destination-only key outside both the backup and the site's security tree.
%% Bind the envelope to its site and generation so it cannot be transplanted.
-spec protect_password(binary() | undefined, map(), z:context()) -> map().
protect_password(undefined, Rollback, _) -> Rollback;
protect_password(Password, Rollback, C) ->
    Key = key(create, C),
    IV = crypto:strong_rand_bytes(12),
    {Cipher, Tag} = crypto:crypto_one_time_aead(aes_256_gcm, Key, IV, Password,
                                              aad(Rollback, C), 16, true),
    Rollback#{<<"wrapped_password">> => base64:encode(<<IV/binary, Tag/binary, Cipher/binary>>)}.

-spec password(map(), list(), z:context()) -> binary() | undefined.
password(#{<<"is_encrypted">> := true, <<"media_rollback">> := Rollback}, Options, C) ->
    case proplists:get_value(recovery_password, Options) of
        Password when is_binary(Password), Password =/= <<>> -> Password;
        undefined ->
            case maps:find(<<"wrapped_password">>, Rollback) of
                error -> backup_config:encrypt_password(C);
                {ok, Envelope} -> unwrap(Envelope, Rollback, C)
            end
    end;
password(#{<<"is_encrypted">> := true}, _, C) -> backup_config:encrypt_password(C);
password(_, _, _) -> undefined.

unwrap(Envelope, Rollback, C) ->
    try
        <<IV:12/binary, Tag:16/binary, Cipher/binary>> = base64:decode(Envelope),
        Password = crypto:crypto_one_time_aead(aes_256_gcm, key(read, C), IV, Cipher,
                                                aad(Rollback, C), Tag, false),
        true = is_binary(Password),
        Password
    catch _:_ -> error(recovery_password_required) end.

aad(#{<<"directory">> := Dir}, C) ->
    [atom_to_binary(z_context:site(C)), 0, Dir].

key(Action, C) ->
    {ok, Root} = z_config_files:security_dir(),
    Dir = filename:join(Root, ".backup-recovery"),
    Site = atom_to_binary(z_context:site(C)),
    Path = filename:join(Dir, <<Site/binary, ".key">>),
    case {Action, file:read_link_info(Dir)} of
        {create, {error, enoent}} ->
            case file:make_dir(Dir) of
                ok -> ok = file:change_mode(Dir, 8#700);
                {error, eexist} -> ok
            end;
        _ -> ok
    end,
    {ok, #file_info{type = directory, mode = DirMode}} = file:read_link_info(Dir),
    true = DirMode band 8#077 =:= 0,
    case file:read_link_info(Path) of
        {ok, #file_info{type = regular, mode = Mode, links = 1, size = 32}} when Mode band 8#077 =:= 0 ->
            {ok, Key} = file:read_file(Path),
            Key;
        {error, enoent} when Action =:= create ->
            Key = crypto:strong_rand_bytes(32),
            {ok, F} = file:open(Path, [exclusive, write, binary]),
            try
                ok = file:change_mode(Path, 8#600),
                ok = file:write(F, Key),
                ok = file:sync(F)
            after
                file:close(F)
            end,
            Key
    end.
