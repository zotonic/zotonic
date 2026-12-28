%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2026 Marc Worrell
%% @doc Model for the zotonic config table. Performs a fallback to the site configuration when
%% a key is not defined in the configuration table.
%% @end

%% Copyright 2009-2026 Marc Worrell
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

-module(m_config).
-moduledoc(#{
    zotonic_keywords => ["reference", "backend_developer", "model", "configuration", "configure"]
}).
-moduledoc("
Zotonic has two places where a site's configuration is kept:

*   the site's [config file](/id/doc_developerguide_configuration_site_configuration#ref-site-configuration) (accessible through `model#site`)
*   the site's `config` database table. Entries in the config table overrule any module settings from the config file.

::: note
Configuration keys are only accessible from templates using `{{ m.config }}` for users with administrator rights. To
access other configs, use or add specific models.
:::

All m_config keys can be thought of as tuples `{Module, Key,
Value}`, where Value is a complex value that can have a text value but also any other properties. Only configuration
with text values can be edited in admin.

The config model table has different access methods. Below are examples of what is possible and how to access the configuration.



Fetch the value of a config key
-------------------------------

Example, fetching the config key value of mod_emailer.from_email:


```django
{{ m.config.mod_emailer.email_from.value }}
```

Or, from Erlang:


```django
m_config:get_value(mod_emailer, email_from, Context).
```

Where m.config.mod_emailer.email_from returns a property list which is much like:


```django
[
    {id,5},
    {module,<<\"mod_emailer\">>},
    {key,<<\"email_from\">>},
    {value,<<\"no-reply@example.com\">>},
    {props,undefined},
    {created,{{2009,11,7},{20,48,27}}},
    {modified,{{2009,11,7},{20,48,27}}}
]
```

If the database does not contain a `mod_email.email_from` configuration parameter, Zotonic falls back to the [site
config file](/id/doc_developerguide_configuration_site_configuration#ref-site-configuration) and tries to find the
parameter there.

When the config key would have any extra value (besides the value property) then they would be visible as extra
properties and the property \"props\" would not have been present.

When the configuration comes from the site config then the id property is not present.



Fetching all configurations of a module
---------------------------------------

This only returns configurations from the config table; configuration keys from the site config are not mixed in. This
might change in the futurr:


```django
{% for key, value in m.config.mod_emailer %}
    ...
{% endfor %}
```



Fetching all configurations
---------------------------

This only returns configurations from the config table. Configurations from the site config are not mixed in. This might
change in the future:


```django
{% for mod,keys in m.config %}
    {% for key,value in keys %}
    ...
    {% endfor %}
{% endfor %}
```



Listening for config changes
----------------------------

Transactions reuse cached settings for unchanged keys. Reads of changed keys
and cache misses use the transaction's connection and never populate the
shared cache. After replacing configuration with direct SQL, call
`z_db:flush_on_commit(config, Context)` before reading settings again. A successful
outer commit invalidates the shared configuration cache once before sending
change notifications. Rolling back discards the pending invalidation and events.

Use `m_config:memo/4` for values derived from site configuration. It skips
shared caching in transactions and expires derived values with the configuration.

m_config uses z_notifier to broadcast events when values are changed or deleted:


```django
#m_config_update{module=Module, key=Key, value=Value}
```

for \"complex\" property value updates/inserts a slighly different notification is used:


```django
#m_config_update_prop{module=Module, key=Key, prop=Prop, value=Value}
```

For config key deletes, the `#m_config_update{}` record is broadcast with `undefined` for the value:


```django
#m_config_update{module=Module, key=Key, value=undefined}
```

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/` | Return all site config values grouped by module (admin only). No further lookups. |
| `get` | `/+module` | Return all site config key/value pairs for module `+module` (admin only). No further lookups. |
| `get` | `/+module/+key/...` | Return site config value for key `+key` in module `+module` (admin only). |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").
-author("Marc Worrell <marc@worrell.nl").

-behaviour(zotonic_model).

%% interface functions
-export([
    m_get/3,
    all/1,
    uncached/1,
    memo/4,
    get/2,
    get/3,
    get_value/3,
    get_value/4,

    get_boolean/3,
    get_boolean/4,

    set_value/4,
    set_default_value/4,
    set_prop/5,
    set_default_prop/5,
    get_prop/4,

    delete/3,
    get_id/3,

    is_public_config_key/1
]).

-include_lib("zotonic.hrl").
-include_lib("depcache/include/depcache.hrl").

%% @doc Fetch the value for the key from a model source
-spec m_get( list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {all(Context), []}};
        false -> {error, eacces}
    end;
m_get([ Module ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {get(Module, Context), []}};
        false -> {error, eacces}
    end;
m_get([ Module, Key | Rest ], _Msg, Context) ->
    case is_public_config_key(Key) orelse z_acl:is_admin(Context) of
        true -> {ok, {get(Module, Key, Context), Rest}};
        false -> {error, eacces}
    end;
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.

%% @doc Return all configurations from the configuration table. Returns a nested proplist (module, key)
%% @todo Change proplists to maps
-spec all( z:context() ) -> list().
all(#context{dbc = undefined} = Context) ->
    cached_all(cache_key(Context), Context);
all(Context) ->
    case transaction_cache(all, Context) of
        {ok, Cs} -> Cs;
        undefined ->
            case load_all(Context) of
                undefined -> [];
                Cs -> Cs
            end
    end.

%% Capture the generation before starting the query. A delayed reader can
%% only populate its own generation, never the one created after a flush.
cache_key(Context) ->
    Generation = z_depcache:memo(
        fun() -> erlang:unique_integer([monotonic, positive]) end,
        config_generation, ?DAY, [config], Context),
    {config, Generation}.

%% @doc Cache a value derived solely from site configuration. Even a warm
%% derived value can depend on a key changed by the current transaction.
-spec memo(Fun, Key, MaxAge, Context) -> Value when
    Fun :: fun(() -> Value),
    Key :: term(),
    MaxAge :: non_neg_integer(),
    Context :: z:context(),
    Value :: term().
memo(Fun, Key, MaxAge, #context{dbc = undefined} = Context) ->
    {config, Gen} = CacheKey = cache_key(Context),
    Compute = fun() ->
        Value = Fun(),
        case z_depcache:get(config_generation, Context) of
            {ok, Gen} -> Value;
            _ -> #memo{value = Value, max_age = 0}
        end
    end,
    z_depcache:memo(Compute, {CacheKey, Key}, MaxAge, [config], Context);
memo(Fun, _, _, _) ->
    Fun().

cached_all(CacheKey, Context) ->
    case z_depcache:get(CacheKey, Context) of
        {ok, Cs} -> Cs;
        undefined ->
            case load_all(Context) of
                undefined ->
                    %% Retire this generation so a surrounding memo/4 cannot
                    %% publish a fallback computed from a failed read.
                    z_depcache:flush(config_generation, Context),
                    [];
                Cs ->
                    case cache_key(Context) of
                        CacheKey -> z_depcache:set(CacheKey, Cs, ?DAY, [config], Context);
                        _ -> ok
                    end,
                    Cs
            end
    end.

%% An empty table is cacheable. An unavailable database or a missing table
%% during installation must be retried on the next read.
load_all(Context) ->
    case z_db:has_connection(Context) of
        true ->
            try
                Rows = z_db:assoc_props("select * from config order by module, key", Context),
                true = is_list(Rows),
                Rows
            of
                Cs -> [{z_convert:to_atom(M), index_module(Group)}
                    || {M, Group} <- z_utils:group_proplists(module, Cs)]
            catch
                _:_ -> undefined
            end;
        false -> undefined
    end.

index_module(Rows) ->
    [{z_convert:to_atom(K), set_is_secret(z_convert:to_binary(K), Vs)}
        || {K, Vs} <- z_utils:index_proplist(key, Rows)].

%% @doc Fetch configuration from the transaction after acquiring a database
%% lock. The preceding writer may have committed just before cache invalidation.
-spec uncached(z:context()) -> z:context().
uncached(#context{dbc = C} = Context) when is_pid(C) ->
    z_context:set(config_uncached, true, Context).

%% A transaction may consume a warm snapshot, but must never publish one.
transaction_cache(_, #context{props = #{config_uncached := true}}) ->
    undefined;
transaction_cache(Scope, Context) ->
    case z_db:pending_flush(config, Context) of
        all -> undefined;
        #{Scope := _} -> undefined;
        _ -> cached_scope(Scope, z_depcache:get(config_generation, Context), Context)
    end.

cached_scope(_, undefined, _) -> undefined;
cached_scope(all, {ok, Gen}, C) -> z_depcache:get({config, Gen}, C);
cached_scope({module, Module}, {ok, Gen}, C) -> z_depcache:get_subkey({config, Gen}, Module, C);
cached_scope({key, Module, _}, Gen, C) -> cached_scope({module, Module}, Gen, C).

%% A write affects both listings, but sibling keys remain cacheable.
changed(Module, Key, Context) ->
    z_db:flush_on_commit(config, [all, {module, Module}, {key, Module, Key}], Context).

module_config(Module, #context{dbc = undefined} = Context) ->
    CacheKey = cache_key(Context),
    case z_depcache:get_subkey(CacheKey, Module, Context) of
        {ok, undefined} -> [];
        {ok, Cs} -> Cs;
        undefined -> proplists:get_value(Module, cached_all(CacheKey, Context), [])
    end;
module_config(Module, Context) ->
    case transaction_cache({module, Module}, Context) of
        {ok, undefined} -> [];
        {ok, Cs} -> Cs;
        undefined ->
            index_module(z_db:assoc_props("select * from config where module = $1 order by key", [Module], Context))
    end.

key_config(Module, Key, #context{dbc = undefined} = Context) ->
    proplists:get_value(Key, module_config(Module, Context));
key_config(Module, Key, Context) ->
    case transaction_cache({key, Module, Key}, Context) of
        {ok, undefined} -> undefined;
        {ok, Cs} -> proplists:get_value(Key, Cs);
        undefined ->
            Sql = "select * from config where module = $1 and key = $2",
            case z_db:assoc_props_row(Sql, [Module, Key], Context) of
                undefined -> undefined;
                Row -> set_is_secret(atom_to_binary(Key, utf8), Row)
            end
    end.

%% @doc Get the list of configuration key for the module.
%%      Returns the empty list for non existing keys, otherwise
%%      a property list with all the module settings.
%% @todo Change proplists to maps.
-spec get(Module, Context) -> Configs when
    Module :: atom() | binary() | undefined,
    Context :: z:context(),
    Configs :: proplists:proplist().
get(undefined, _Context) ->
    [];
get(Module, Context) when is_atom(Module) ->
    ConfigProps = module_config(Module, Context),
    case m_site:get(Module, Context) of
        L when is_list(L) -> z_convert:to_list(ConfigProps) ++ L;
        _ -> ConfigProps
    end;
get(Module, Context) when is_binary(Module) ->
    try
        Module1 = binary_to_existing_atom(Module, utf8),
        get(Module1, Context)
    catch
        error:badarg ->
            []
    end.

%% @doc Get a configuration value for the given module/key combination.
-spec get(Module, Key, Context) -> Config when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Context :: z:context(),
    Config :: proplists:proplist() | undefined.
get(zotonic, Key, _Context) when is_atom(Key) ->
    [ {value, z_config:get(Key)} ];
get(Module, Key, Context) when is_atom(Module), is_atom(Key) ->
    case key_config(Module, Key, Context) of
        undefined ->
            case m_site:get(Module, Key, Context) of
                undefined -> undefined;
                [H|_] = V when not is_integer(H) -> [ {list, V} ];
                V -> [ {value, maybe_convert_to_binary(V)} ]
            end;
        Value ->
            Value
    end;
get(Module, Key, Context) when is_binary(Module) ->
    try
        Module1 = binary_to_existing_atom(Module, utf8),
        get(Module1, Key, Context)
    catch
        error:badarg ->
            undefined
    end;
get(Module, Key, Context) when is_binary(Key) ->
    try
        Key1 = binary_to_existing_atom(Key, utf8),
        get(Module, Key1, Context)
    catch
        error:badarg ->
            undefined
    end.

%% @doc Get the value of a config key. Returns undefined when the key is not found
%% in either the config table or the site config.
-spec get_value(Module, Key, Context) -> term() when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Context :: z:context().
get_value(Module, Key, Context) when is_atom(Module), is_atom(Key) ->
    case get(Module, Key, Context) of
        undefined -> undefined;
        Cfg -> proplists:get_value(value, Cfg)
    end;
get_value(Module, Key, Context) when is_binary(Module) ->
    try
        Module1 = binary_to_existing_atom(Module, utf8),
        get_value(Module1, Key, Context)
    catch
        error:badarg ->
            undefined
    end;
get_value(Module, Key, Context) when is_binary(Key) ->
    try
        Key1 = binary_to_existing_atom(Key, utf8),
        get_value(Module, Key1, Context)
    catch
        error:badarg ->
            undefined
    end.

-spec get_value(Module, Key, Default, Context) -> term() when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Default :: term(),
    Context :: z:context().
get_value(Module, Key, Default, Context) ->
    case get_value(Module, Key, Context) of
        undefined -> Default;
        Value -> Value
    end.

-spec get_boolean(Module, Key, Context) -> boolean() when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Context :: z:context().
get_boolean(Module, Key, Context) ->
    z_convert:to_bool(get_value(Module, Key, Context)).

-spec get_boolean(Module, Key, Default, Context) -> boolean() when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Default :: term(),
    Context :: z:context().
get_boolean(Module, Key, Default, Context) ->
    z_convert:to_bool(get_value(Module, Key, Default, Context)).


%% @doc Set the value of a config iff the current value is 'undefined'. Useful for initialization
%% of new module data schemas.
-spec set_default_value(Module, Key, Value, Context) -> ok | {error, Reason} when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Value :: string() | binary() | atom(),
    Context :: z:context(),
    Reason :: term().
set_default_value(Module, Key, Value, Context) when is_atom(Module), is_atom(Key) ->
    case get_value(Module, Key, Context) of
        undefined ->
            case z_db:has_connection(Context) of
                true ->
                    set_value_db(Module, Key, Value, false, Context);
                false ->
                    m_site:put(Module, Key, Value, Context),
                    changed(Module, Key, Context),
                    z_notifier:notify(#m_config_update{module = Module, key = Key, value = Value}, Context),
                    ok
            end;
        _Value ->
            ok
    end;
set_default_value(Module, Key, Value, Context) ->
    set_default_value(z_convert:to_atom(Module), z_convert:to_atom(Key), Value, Context).


%% @doc Set a "simple" config value.
-spec set_value(Module, Key, Value, Context) -> ok | {error, Reason} when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Value :: string() | binary() | atom(),
    Context :: z:context(),
    Reason :: term().
set_value(Module, Key, Value, Context) when is_atom(Module), is_atom(Key) ->
    case z_db:has_connection(Context) of
        true ->
            set_value_db(Module, Key, Value, true, Context);
        false ->
            m_site:put(Module, Key, Value, Context),
            changed(Module, Key, Context),
            z_notifier:notify(#m_config_update{module = Module, key = Key, value = Value}, Context),
            ok
    end;
set_value(Module, Key, Value, Context) ->
    set_value(z_convert:to_atom(Module), z_convert:to_atom(Key), Value, Context).

-spec set_value_db(Module, Key, Value, IsAllowUpdate, Context) -> ok | {error, Reason} when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Value :: string() | binary() | atom(),
    IsAllowUpdate :: boolean(),
    Context :: z:context(),
    Reason :: no_database_connection | term().
set_value_db(Module, Key, Value0, IsAllowUpdate, Context) when is_atom(Module), is_atom(Key) ->
    IsSecretKey = is_secret_key(Module, Key, Context),
    Value = z_convert:to_binary(Value0),
    Result = z_db:transaction(
        fun(Ctx) ->
            case z_db:q1("
                select value
                from config
                where module = $1
                  and key = $2",
                [ Module, Key ],
                Ctx)
            of
                Value ->
                    no_change;
                undefined ->
                    Props = #{
                        <<"module">> => Module,
                        <<"key">> => Key,
                        <<"value">> => Value,
                        <<"is_secret">> => IsSecretKey
                    },
                    {ok, _} = z_db:insert(config, Props, Ctx),
                    insert;
                OldValue when IsAllowUpdate ->
                    1 = z_db:q("
                        update config
                        set value = $1,
                            modified = now()
                        where module = $2
                          and key = $3",
                        [ Value, Module, Key ],
                        Ctx),
                    {update, OldValue};
                _ ->
                    % Ignore
                    no_change
            end
        end,
        Context),
    case Result of
        no_change ->
            ok;
        insert ->
            changed(Module, Key, Context),
            z_notifier:notify(#m_config_update{module=Module, key=Key, value=Value}, Context),
            z:info(
                "Configuration key '~p.~p' inserted, new value: '~s'",
                [ Module, Key, safe_log_value(IsSecretKey, Key, Value) ],
                [ {module, ?MODULE}, {line, ?LINE} ],
                Context),
            ok;
        {update, OldV} ->
            changed(Module, Key, Context),
            z_notifier:notify(#m_config_update{module=Module, key=Key, value=Value}, Context),
            z:info(
                "Configuration key '~p.~p' changed, new value: '~s', old value '~s'",
                [ Module, Key, safe_log_value(IsSecretKey, Key, Value), safe_log_value(IsSecretKey, Key, OldV) ],
                [ {module, ?MODULE}, {line, ?LINE} ],
                Context),
            ok;
        {rollback,{no_database_connection, _Trace}} ->
            {error, no_database_connection};
        {rollback, {error, _} = Error} ->
            Error;
        {rollback, Error} ->
            {error, Error}
    end;
set_value_db(Module, Key, Value, IsAllowUpdate, Context) ->
    set_value_db(z_convert:to_atom(Module), z_convert:to_atom(Key), Value, IsAllowUpdate, Context).

%% @doc Set a "complex" config value. The property is a (binary) key in the serialized props
%% of the config key.
-spec set_prop(Module, Key, Prop, PropValue, Context) -> ok | {error, Reason} when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Prop :: atom() | binary(),
    PropValue :: term(),
    Context :: z:context(),
    Reason :: term().
set_prop(Module, Key, Prop, PropValue, Context) ->
    set_prop_db(Module, Key, Prop, PropValue, true, Context).

%% @doc Set a "complex" config value. The property is a (binary) key in the serialized props
%% of the config key. Do not set if the prop already has a value.
-spec set_default_prop(Module, Key, Prop, PropValue, Context) -> ok | {error, Reason} when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Prop :: atom() | binary(),
    PropValue :: term(),
    Context :: z:context(),
    Reason :: term().
set_default_prop(Module, Key, Prop, PropValue, Context) ->
    set_prop_db(Module, Key, Prop, PropValue, false, Context).

set_prop_db(Module, Key, Prop, PropValue, IsAllowUpdate, Context) when is_atom(Module), is_atom(Key), is_atom(Prop) ->
    IsSecretKey = is_secret_key(Module, Key, Context),
    Result = z_db:transaction(
        fun(Ctx) ->
            PropB = z_convert:to_binary(Prop),
            case z_db:qmap_props_row("
                select *
                from config
                where module = $1
                  and key = $2",
                [ Module, Key ],
                Ctx)
            of
                {error, enoent} ->
                    Ins = #{
                        <<"module">> => Module,
                        <<"key">> => Key,
                        <<"is_secret">> => IsSecretKey,
                        z_convert:to_binary(Prop) => PropValue
                    },
                    z_db:insert(config, Ins, Ctx);
                {ok, #{ PropB := _ }} when not IsAllowUpdate ->
                    {ok, no_change};
                {ok, #{ <<"id">> := Id } } ->
                    Upd = #{
                        PropB => PropValue
                    },
                    z_db:update(config, Id, Upd, Ctx)
            end
        end,
        Context),
    case Result of
        {ok, no_change} ->
            ok;
        {ok, _} ->
            changed(Module, Key, Context),
            z_notifier:notify(
                #m_config_update_prop{module = Module, key = Key, prop = Prop, value = PropValue},
                Context
            ),
            SafeLogValue = safe_log_value(IsSecretKey, Prop, PropValue),
            z:info(
                "Configuration key '~p.~p' changed, update property '~p' value: ~p",
                [ Module, Key, Prop, SafeLogValue ],
                [ {module, ?MODULE}, {line, ?LINE} ],
                Context),
            ok;
        {error, _} = Error ->
            Error;
        {rollback,{no_database_connection, _Trace}} ->
            {error, no_database_connection};
        {rollback, {error, _} = Error} ->
            Error;
        {rollback, Error} ->
            {error, Error}
    end;
set_prop_db(Module, Key, Prop, PropValue, IsAllowUpdate, Context) ->
    set_prop_db(z_convert:to_atom(Module), z_convert:to_atom(Key), z_convert:to_atom(Prop), PropValue, IsAllowUpdate, Context).

set_is_secret(Key, CMs) ->
    case proplists:get_value(is_secret, CMs) of
        undefined ->
            [ {is_secret, is_secret_key(Key)} | proplists:delete(is_secret, CMs) ];
        _IsSet ->
            CMs
    end.

%% @doc Return true if the key is a secret key. This is used to determine if the value
%% should be hidden in the log and admin UI.
-spec is_secret_key(Module, Key, Context) -> boolean() when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Context :: z:context().
is_secret_key(Module, Key, Context) ->
    case is_secret_key(Key) of
        true -> true;
        false ->
            case m_config:get(Module, Key, Context) of
                undefined -> false;
                Ps -> proplists:get_value(is_secret, Ps, false)
            end
    end.

%% @doc Return true if the key is a secret key. This is used to determine if the value
%% should be hidden in the log and admin UI.
-spec is_secret_key(Key) -> boolean() when
    Key :: atom() | binary().
is_secret_key(Key) when is_atom(Key) -> is_secret_key(atom_to_binary(Key, utf8));
is_secret_key(<<"public_", _/binary>>) -> false;
is_secret_key(<<"password_min_length">>) -> false;
is_secret_key(<<"password_regex">>) -> false;
is_secret_key(<<"s3key">>) -> false;
is_secret_key(K) ->
    binary:match(K, <<"password">>) /= nomatch
    orelse binary:match(K, <<"secret">>) /= nomatch
    orelse binary:match(K, <<"key">>) /= nomatch.


%% @doc Get a "complex" config value.
-spec get_prop(Module, Key, Prop, Context) -> Value | undefined when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Prop :: atom() | binary(),
    Context :: z:context(),
    Value :: term().
get_prop(Module, Key, Prop, Context) ->
    case m_config:get(Module, Key, Context) of
        undefined ->
            undefined;
        Config ->
            proplists:get_value(z_convert:to_atom(Prop), Config)
    end.

%% @doc Delete the specified module/key combination
-spec delete(Module, Key, Context) -> ok when
    Module :: atom() | binary(),
    Key :: atom() | binary(),
    Context :: z:context().
delete(Module, Key, Context) when is_atom(Module), is_atom(Key) ->
    z_db:q("delete from config where module = $1 and key = $2", [Module, Key], Context),
    changed(Module, Key, Context),
    z_notifier:notify(
        #m_config_update{module = Module, key = Key, value = undefined},
        Context
    ),
    z:info(
        "Configuration key '~p.~p' deleted",
        [ Module, Key ],
        [ {module, ?MODULE}, {line, ?LINE} ],
        Context),
    ok;
delete(Module, Key, Context) ->
    delete(z_convert:to_atom(Module), z_convert:to_atom(Key), Context).


%% @doc Lookup the unique id in the config table from the module/key combination.
get_id(Module, Key, Context) ->
    z_db:q1("select id from config where module = $1 and key = $2", [Module, Key], Context).

%% @doc Return true if the argument is a public readable configuration key "public_" prefix.
-spec is_public_config_key(Key) -> boolean() when
    Key :: atom() | binary().
is_public_config_key(Key) when is_atom(Key) ->
    is_public_config_key(atom_to_binary(Key, utf8));
is_public_config_key(<<"public_", _/binary>>) ->
    true;
is_public_config_key(_) ->
    false.

%% Create a safe value for the log. Secret values are abbreviated.
safe_log_value(true, _Key, Value) ->
    safe_log_value(Value);
safe_log_value(false, Key, Value) ->
    case is_secret_key(z_convert:to_binary(Key)) of
        true -> safe_log_value(Value);
        false -> Value
    end.

safe_log_value(Value) when is_binary(Value) andalso size(Value) > 6 ->
    <<First:3/binary, _/binary>> = Value,
    <<First/binary, "****">>;
safe_log_value(_) ->
    <<"****">>.

maybe_convert_to_binary(V) when is_list(V) ->
    unicode:characters_to_binary(V);
maybe_convert_to_binary(V) ->
    V.
