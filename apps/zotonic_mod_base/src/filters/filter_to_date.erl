%% @copyright 2026
%% @doc Convert a date string or timestamp to a datetime tuple.
-module(filter_to_date).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "template_filter", "date_and_time", "transform"]
}).
-moduledoc("
Convert a date string, Unix timestamp (seconds), date tuple or datetime tuple
into `{{Year, Month, Day}, {Hour, Minute, Second}}`.

For example, `{{ q.date|to_date|date:\"Y-m-d\" }}` formats a query-string date.
A date without a time uses midnight. Empty or invalid values return `undefined`.
Uses `z_datetime:to_datetime/1`, including its relative-date syntax. No site
timezone conversion is applied; timestamps and relative dates use UTC.
").
-export([to_date/2]).
-include_lib("zotonic_core/include/zotonic.hrl").

-spec to_date(term(), z:context()) -> calendar:datetime() | undefined.
to_date(#trans{} = Tr, Context) ->
    to_date(z_trans:lookup_fallback(Tr, Context), Context);
to_date(Value, _Context) ->
    try z_datetime:to_datetime(Value) of
        {{Y, M, D} = Date, {H, I, S}} = DT
            when is_integer(Y), is_integer(M), is_integer(D),
                 is_integer(H), H >= 0, H < 24,
                 is_integer(I), I >= 0, I < 60,
                 is_integer(S), S >= 0, S < 60 ->
            case calendar:valid_date(Date) of
                true -> DT;
                false -> undefined
            end;
        _ -> undefined
    catch
        error:_ -> undefined
    end.
