%% Copyright 2026 Marc Worrell. Licensed under the Apache License, Version 2.0.
-module(m_fileuploader_import).
-moduledoc("Folder imports use collection resources and haspart edges. Paths are validated metadata, never filesystem destinations. The collection and link POST endpoints require a writable admin session and normal resource/edge ACLs. Stable names scoped to the user and import make retries idempotent, including after a lost response. No resources from separate imports are merged by title.").
-behaviour(zotonic_model).
-export([m_get/3, m_post/3, insert_file/4, valid_path/1]).
-include_lib("zotonic_core/include/zotonic.hrl").

%% Folder imports expose write operations only.
-spec m_get(Path, Msg, Context) -> Result when
    Path :: list(), Msg :: zotonic_model:opt_msg(), Context :: z:context(),
    Result :: zotonic_model:return().
m_get(_Path, _Msg, _Context) ->
    {error, unknown_path}.

-spec m_post(Path, Msg, Context) -> Result when
    Path :: list(), Msg :: zotonic_model:opt_msg(), Context :: z:context(), Result :: zotonic_model:post_return().
m_post([<<"collection">>], #{payload := Data}, Context) when is_map(Data) ->
    with_import(Data, fun(Path, Name) ->
        transaction(Name, fun(Ctx) ->
            case {collection_category(Data, Ctx), parent(Path, Data, Ctx)} of
                {{ok, Category}, {ok, Parent}} ->
                    Props = (dependent_props(props(Data), Parent, Ctx))#{<<"category_id">> => Category,
                        <<"title">> => lists:last(binary:split(Path, <<"/">>, [global])),
                        <<"name">> => Name, <<"fileuploader_relative_path">> => Path},
                    case existing(Name, Ctx) of
                        undefined -> collection_result(m_rsc:insert(Props, Ctx), Parent, Ctx);
                        Id ->
                            case z_acl:rsc_editable(Id, Ctx) andalso m_rsc:is_a(Id, collection, Ctx) of
                                true -> collection_result({ok, Id}, Parent, Ctx);
                                false -> {error, eacces}
                            end
                    end;
                {{error, _} = Error, _} -> Error;
                {_, {error, _} = Error} -> Error
            end
        end, Context)
    end, Context);
m_post([<<"link">>], #{payload := Data}, Context) when is_map(Data) ->
    with_import(Data, fun(Path, Name) ->
        case {existing(Name, Context), parent(Path, Data, Context)} of
            {Id, {ok, Parent}} when is_integer(Id) ->
                case z_acl:rsc_editable(Id, Context) of
                    true -> link(Parent, Id, Context);
                    false -> {error, eacces}
                end;
            _ -> {error, enoent}
        end
    end, Context);
m_post(_, _, _) -> {error, badarg}.

%% Normal uploads are unchanged. Import files use a stable identity per relative path.
-spec insert_file(File, Props, Data, Context) -> Result when
    File :: file:filename_all(), Props :: map(), Data :: term(), Context :: z:context(),
    Result :: {ok, integer()} | {error, term()}.
insert_file(File, Props, #{<<"import_id">> := _} = Data, Context) ->
    with_import(Data, fun(Path, Name) ->
        transaction(Name, fun(Ctx) ->
            case existing(Name, Ctx) of
                undefined -> m_media:insert_file(File, (file_props(Props, Data, Ctx))#{<<"name">> => Name,
                    <<"fileuploader_relative_path">> => Path}, [], Ctx);
                Id ->
                    case z_acl:rsc_editable(Id, Ctx) andalso m_rsc:is_a(Id, media, Ctx) of
                        true -> {ok, Id};
                        false -> {error, eacces}
                    end
            end
        end, Context)
    end, Context);
insert_file(File, Props, Data, Context) ->
    m_media:insert_file(File, file_props(Props, Data, Context), [], Context).

file_props(Props, #{<<"subject_id">> := Id, <<"predicate">> := <<"haspart">>}, Context) ->
    dependent_props(Props, Id, Context);
file_props(Props, _, _) -> Props.

%% Apply the site default on creation, including folders nested within a new import.
%% Top-level imports and reused resources retain their existing dependency setting.
dependent_props(Props, undefined, _) -> Props;
dependent_props(Props, Parent, Context) ->
    case m_rsc:is_a(Parent, collection, Context)
            andalso m_config:get_boolean(mod_admin, rsc_dialog_is_dependent, Context) of
        true -> Props#{<<"is_dependent">> => true};
        false -> Props
    end.

with_import(#{<<"import_id">> := Import, <<"relative_path">> := Path}, Fun, Context)
        when is_binary(Import), byte_size(Import) >= 16, byte_size(Import) =< 64 ->
    case is_integer(z_acl:user(Context)) andalso not z_acl:is_read_only(Context)
            andalso z_acl:is_allowed(use, mod_admin, Context) of
        false -> {error, eacces};
        true ->
            case valid_path(Path) of
                true -> Fun(Path, name(Import, Path, Context));
                false -> {error, invalid_path}
            end
    end;
with_import(_, _, _) -> {error, badarg}.

-spec valid_path(Path) -> boolean() when Path :: term().
valid_path(Path) when is_binary(Path), byte_size(Path) > 0, byte_size(Path) =< 4096 ->
    Parts = binary:split(Path, <<"/">>, [global]),
    length(Parts) =< 32 andalso z_string:sanitize_utf8(Path) =:= Path
        andalso lists:all(fun(P) ->
            P =/= <<>> andalso P =/= <<".">> andalso P =/= <<"..">>
                andalso byte_size(P) =< 255
                andalso re:run(P, <<"[\\\\\\x00-\\x1f\\x7f]">>, [{capture, none}]) =:= nomatch
        end, Parts);
valid_path(_) -> false.

name(Import, Path, Context) ->
    Hash = binary:encode_hex(crypto:hash(sha256, term_to_binary({z_acl:user(Context), Import, Path})), lowercase),
    <<"upload_", Hash/binary>>.

existing(Name, Context) ->
    %% Read within the transaction, bypassing cached misses after another request.
    z_db:q1("select id from rsc where name = $1", [Name], Context).

parent(Path, #{<<"nested">> := true, <<"import_id">> := Import} = Data, Context) ->
    case binary:split(Path, <<"/">>, [global]) of
        [_] -> root_parent(Data, Context);
        Parts ->
            ParentPath = iolist_to_binary(lists:join(<<"/">>, lists:droplast(Parts))),
            case existing(name(Import, ParentPath, Context), Context) of
                undefined -> {error, missing_parent};
                Id ->
                    case z_acl:rsc_editable(Id, Context) andalso m_rsc:is_a(Id, collection, Context) of
                        true -> {ok, Id};
                        false -> {error, eacces}
                    end
            end
    end;
parent(_, Data, Context) -> root_parent(Data, Context).

%% Only collection containment supports folder imports into an existing page.
root_parent(#{<<"subject_id">> := Id, <<"predicate">> := <<"haspart">>}, Context)
        when is_integer(Id) ->
    case z_acl:rsc_editable(Id, Context) andalso m_rsc:is_a(Id, collection, Context) of
        true -> {ok, Id};
        false -> {error, eacces}
    end;
root_parent(#{<<"subject_id">> := _}, _) -> {error, badarg};
root_parent(_, _) -> {ok, undefined}.

%% Category names or ids are accepted, but only within the collection hierarchy.
%% m_rsc:insert still enforces the caller's insert ACL for the chosen category.
collection_category(#{<<"subject_id">> := Id, <<"predicate">> := <<"haspart">>}, Context) ->
    %% Use the original destination for every level, not the newly created parent.
    %% Query collections contain a query definition, which uploaded folders lack.
    Category = case m_rsc:is_a(Id, query, Context) of
        true -> collection;
        false -> m_rsc:p(Id, category_id, Context)
    end,
    validate_collection_category(Category, Context);
collection_category(Data, Context) ->
    validate_collection_category(maps:get(<<"collection_category">>, Data, collection), Context).

validate_collection_category(Category, Context) ->
    case is_atom(Category) orelse is_binary(Category) orelse is_integer(Category) of
        true ->
            case m_category:name_to_id(Category, Context) of
                {ok, Id} ->
                    case m_category:is_a(Id, collection, Context) of
                        true -> {ok, Id};
                        false -> {error, invalid_collection_category}
                    end;
                {error, _} -> {error, invalid_collection_category}
            end;
        false -> {error, invalid_collection_category}
    end.

props(Data) ->
    Base = #{<<"is_published">> => z_convert:to_bool(maps:get(<<"is_published">>, Data, false))},
    case maps:get(<<"content_group_id">>, Data, undefined) of
        Id when is_integer(Id) -> Base#{<<"content_group_id">> => Id};
        _ -> Base
    end.

collection_result({ok, Id}, Parent, Context) ->
    case link(Parent, Id, Context) of
        {ok, _} -> {ok, #{id => Id, url => z_html:unescape(z_dispatcher:url_for(admin_edit_rsc, [{id, Id}], Context))}};
        {error, _} = Error -> throw({rollback, Error})
    end;
collection_result(Error, _, _) -> Error.

link(undefined, _Id, _Context) -> {ok, true};
link(Parent, Id, Context) -> m_edge:insert(Parent, haspart, Id, Context).

transaction(Name, Fun, Context) ->
    case z_db:transaction(fun(Ctx) ->
        z_db:q("select pg_advisory_xact_lock(hashtext($1))", [Name], Ctx),
        case Fun(Ctx) of
            {error, _} = Error -> throw({rollback, Error});
            Result -> Result
        end
    end, Context) of
        {rollback, {error, _} = Error} -> Error;
        {rollback, _} -> {error, import_failed};
        Result -> Result
    end.
